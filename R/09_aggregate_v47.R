# v47: aggregate, exploratory and mathematical audit reporting.
# The participant rows are inputs only; the Analyzed workbooks contain aggregate results.
source("R/00_common.R")

bart47_inference <- function(cfg) {
 (identical(tolower(as.character(cfg$analysis$sample_status %||% "testing")),"research") && truth(cfg$analysis$enable_inference %||% FALSE)) ||
 (identical(tolower(as.character(cfg$analysis$sample_status %||% "testing")),"testing") && truth(cfg$analysis$allow_provisional_tests %||% FALSE))
}
bart47_reporting <- function(cfg) cfg$analysis$aggregate_reporting %||% list()
bart47_measurements <- function(cfg) as.character(vapply(cfg$analysis$outcomes,function(x)x$name,character(1)))
bart47_mean <- function(x) num_mean(as_num(x))
bart47_sd <- function(x) num_sd(as_num(x))
bart47_numeric <- function(x) {v<-as_num(x); v[is.finite(v)]}
bart47_bind <- function(rows) if(length(rows)) {d<-do.call(rbind,rows); rownames(d)<-NULL; d} else data.frame()

# A single row per outcome/contrast; one 'overall' cohort and one per assigned
# presentation-order group. Within-person tests are re-run for the subset;
# between-subject designs require the corresponding subset of scored conditions.
bart47_strata <- function(a,score,cfg) {
 overall<-bart_cohort_results(a,run_tests(a,cfg,score),cfg,score)
 if(nrow(overall)){overall$stratum_type<-"overall";overall$stratum<-"All participants";overall$participants_in_stratum<-nrow(a)}
 sections<-list(overall=overall,order=data.frame());rows<-list()
 opt<-bart47_reporting(cfg)
 if(truth(opt$by_assigned_group %||% TRUE) && "assigned_group" %in% names(a)) {
   levels<-unique(as.character(a$assigned_group)); levels<-levels[!is.na(levels) & nzchar(levels)]
   for(group in levels){
     keep<-as.character(a$assigned_group)==group
     z<-a[keep,,drop=FALSE]
     sc<-score
     if(!is.null(sc$condition) && nrow(sc$condition))sc$condition<-sc$condition[sc$condition$participant_number %in% z$participant_number,,drop=FALSE]
     if(!is.null(sc$trials) && nrow(sc$trials))sc$trials<-sc$trials[sc$trials$participant_number %in% z$participant_number,,drop=FALSE]
     t<-run_tests(z,cfg,sc); result<-bart_cohort_results(z,t,cfg,sc)
     if(nrow(result)) {result$stratum_type<-"assigned_group"; result$stratum<-group; result$participants_in_stratum<-nrow(z);rows[[length(rows)+1L]]<-result}
   }
 }
 sections$order<-bart47_bind(rows)
 move<-function(d){if(!nrow(d))return(d); pref<-c("stratum_type","stratum","participants_in_stratum","family","outcome","contrast");d[,c(intersect(pref,names(d)),setdiff(names(d),pref)),drop=FALSE]}
 lapply(sections,move)
}

bart47_demographic_results <- function(a,cfg,demo) {
 categories<-bart_demo_categories(a,cfg)
 frequency<-demo$frequencies
 if(nrow(frequency)){
   frequency$rank_within_variable<-ave(-frequency$n,frequency$variable,FUN=function(x)rank(x,ties.method="min"))
   frequency<-frequency[order(match(frequency$variable,names(categories)),frequency$rank_within_variable),,drop=FALSE]
 }
 exact<-data.frame(); bands<-data.frame()
 age_field<-as.character(bart_demo_cfg(cfg)$age_column %||% "age")
 if(age_field %in% names(a)){
   x<-as_num(a[[age_field]]); good<-is.finite(x)
   if(any(good)){t<-table(x[good]);exact<-data.frame(age_years=as.numeric(names(t)),n=as.integer(t),percent_of_all=100*as.integer(t)/nrow(a),percent_of_reported=100*as.integer(t)/sum(good))}
   # Band counts include explicit refusal and Missing as categories on the
   # consolidated demographics sheet (no silent disappearance of respondents).
   if("age_group" %in% names(categories)){
     v<-categories$age_group; t<-table(v)
     bands<-data.frame(age_band=names(t),n=as.integer(t),percent_of_all=100*as.integer(t)/nrow(a))
   }
 }
 list(frequencies=frequency, age_exact=exact,age_bands=bands,by_order=demo$by_group,
      subgroup_outcomes=demo$outcomes,completeness=demo$missingness)
}

# Pairwise associations: the same participant is the unit. No p-values in test mode.
bart47_correlations <- function(a,cfg) {
 opt<-cfg$analysis$associations %||% list()
 if(!truth(opt$enabled %||% TRUE) || !nrow(a))return(data.frame())
 variables<-as.character(unlist(opt$variables %||% c("red_intended_mean","gray_intended_mean","red_minus_gray_intended_mean","red_minus_gray_earned_dollars","red_minus_gray_exploded_count","red_minus_gray_actual_mean","red_minus_gray_intended_sd","age")))
 variables<-unique(intersect(variables,names(a)))
 min_n<-as.integer(opt$minimum_n %||% 5L); if(!is.finite(min_n) || min_n<3)stop("associations.minimum_n must be >= 3")
 rows<-list()
 if(length(variables)<2)return(data.frame())
 for(i in seq_len(length(variables)-1L))for(j in seq.int(i+1L,length(variables))){
   x<-as_num(a[[variables[i]]]);y<-as_num(a[[variables[j]]]);keep<-is.finite(x)&is.finite(y);n<-sum(keep)
   ok<-n>=min_n && is.finite(num_sd(x[keep])) && num_sd(x[keep])>0 && num_sd(y[keep])>0
   r<-if(ok)stats::cor(x[keep],y[keep],method="pearson")else NA_real_
   rho<-if(ok)stats::cor(x[keep],y[keep],method="spearman")else NA_real_
   p<-if(ok && bart47_inference(cfg))stats::cor.test(x[keep],y[keep],method="pearson")$p.value else NA_real_
   rows[[length(rows)+1L]]<-data.frame(variable_1=variables[i],variable_2=variables[j],n=n,pearson_r=r,spearman_rho=rho,p_value=p,
       status=if(!ok)"insufficient_n_or_variation" else if(!bart47_inference(cfg))"descriptive_testing_mode" else "exploratory_tested",stringsAsFactors=FALSE)
 }
 bart47_bind(rows)
}

# Fully configurable models; factors use their labeled values, missing and refusal
# excluded by default. A coefficient is NOT a causal effect and tests are gated.
# Omnibus demographic associations with each configured BART outcome.
# This tests heterogeneity among respondents, NOT a causal demographic effect.
bart47_demographic_tests <- function(a,cfg) {
  opt<-cfg$analysis$demographics %||% list()
  if(!truth(opt$omnibus_enabled %||% TRUE))return(data.frame())
  categories<-bart_demo_categories(a,cfg); metrics<-bart_demo_metrics(a,cfg)
  fields<-as.character(unlist(opt$omnibus_fields %||% names(categories)))
  fields<-intersect(fields,names(categories));rows<-list()
  minimum_group<-as.integer(opt$minimum_group_n %||% 3L)
  for(field in fields)for(target in metrics){
    x<-as.character(categories[[field]]);y<-as_num(a[[target]])
    ok<-is.finite(y)&!is.na(x)&!x %in% c("Missing","Prefer not to answer","")
    group<-factor(x[ok]);v<-y[ok];counts<-table(group)
    n<-length(v);k<-length(counts)
    pass<-k>=2 && all(counts>=minimum_group) && n>=max(as.integer(cfg$analysis$minimum_n),k+3)
    ssb<-if(k>1)sum(counts*(tapply(v,group,mean)-mean(v))^2) else NA_real_
    sst<-if(n>1)sum((v-mean(v))^2)else NA_real_
    eta<-if(is.finite(ssb)&&is.finite(sst)&&sst>0)ssb/sst else NA_real_
    fval<-p<-df1<-df2<-NA_real_
    if(pass&&is.finite(eta)&&eta<1) {
      df1<-k-1;df2<-n-k;fval<-(ssb/df1)/((sst-ssb)/df2)
      if(bart47_inference(cfg))p<-stats::pf(fval,df1,df2,lower.tail=FALSE)
    }
    rows[[length(rows)+1L]]<-data.frame(demographic=field,outcome=target,n_valid=n,n_categories=k,
      category_sizes=paste(names(counts),counts,sep="=",collapse="; "),eta_squared=eta,
      f_statistic=if(bart47_inference(cfg))fval else NA_real_,df_between=df1,df_within=df2,p_value=p,
      status=if(!pass)"insufficient_subgroup_sizes" else if(!bart47_inference(cfg))"descriptive_eta_squared_only" else "exploratory_omnibus_tested",stringsAsFactors=FALSE)
  }
  bart47_bind(rows)
}

bart47_regressions <- function(a,cfg) {
 opt<-cfg$analysis$regressions %||% list()
 if(!truth(opt$enabled %||% FALSE))return(data.frame())
 models<-opt$models %||% list();rows<-list()
 minimum<-as.integer(opt$minimum_n %||% max(10L,as.integer(cfg$analysis$minimum_n %||% 6)))
 for(model in models){
   name<-as.character(model$name %||% "unnamed_model"); outcome<-as.character(model$outcome)
   predictors<-unique(as.character(unlist(model$predictors %||% character())))
   if(!length(predictors) || !all(c(outcome,predictors)%in%names(a))){
     rows[[length(rows)+1L]]<-data.frame(model=name,formula=if(length(predictors))paste(outcome,"~",paste(predictors,collapse=" + ")) else NA_character_,outcome=outcome,term=NA_character_,n=0L,estimate=NA_real_,std_error=NA_real_,t=NA_real_,df=NA_real_,p_value=NA_real_,r_squared=NA_real_,adjusted_r_squared=NA_real_,status="missing_columns",stringsAsFactors=FALSE);next
   }
   dat<-a[,unique(c(outcome,predictors)),drop=FALSE]
   dat[[outcome]]<-as_num(dat[[outcome]])
   for(pred in predictors){
     numeric_predictor<-pred %in% as.character(unlist(model$numeric_predictors %||% "age"))
     if(numeric_predictor)dat[[pred]]<-as_num(dat[[pred]])
     else { z<-as.character(dat[[pred]]);z[z %in% c("","Missing","Prefer not to answer") | is.na(z)]<-NA_character_;dat[[pred]]<-factor(z) }
   }
   dat<-dat[stats::complete.cases(dat),,drop=FALSE]; n<-nrow(dat)
   varying<-vapply(predictors,function(p){z<-dat[[p]];length(unique(z))>1},logical(1))
   if(n<minimum || !all(varying)){
     rows[[length(rows)+1L]]<-data.frame(model=name,formula=if(length(predictors))paste(outcome,"~",paste(predictors,collapse=" + ")) else NA_character_,outcome=outcome,term=NA_character_,n=n,estimate=NA_real_,std_error=NA_real_,t=NA_real_,df=NA_real_,p_value=NA_real_,r_squared=NA_real_,adjusted_r_squared=NA_real_,status=if(n<minimum)"insufficient_n"else"no_predictor_variation",stringsAsFactors=FALSE);next
   }
   formula<-stats::reformulate(predictors,response=outcome)
   fit<-tryCatch(stats::lm(formula,data=dat),error=function(e)NULL)
   if(is.null(fit)||fit$df.residual<max(3L,as.integer(opt$minimum_residual_df %||% 5L)) || fit$rank < length(stats::coef(fit))){
     rows[[length(rows)+1L]]<-data.frame(model=name,formula=if(length(predictors))paste(outcome,"~",paste(predictors,collapse=" + ")) else NA_character_,outcome=outcome,term=NA_character_,n=n,estimate=NA_real_,std_error=NA_real_,t=NA_real_,df=NA_real_,p_value=NA_real_,r_squared=NA_real_,adjusted_r_squared=NA_real_,status="insufficient_residual_df_or_singular",stringsAsFactors=FALSE);next
   }
   sm<-summary(fit);co<-sm$coefficients
   for(j in seq_len(nrow(co)))rows[[length(rows)+1L]]<-data.frame(model=name,formula=paste(deparse(formula),collapse=""),outcome=outcome,term=rownames(co)[j],n=n,
     estimate=unname(co[j,1]),std_error=unname(co[j,2]),t=if(bart47_inference(cfg))unname(co[j,3]) else NA_real_,df=fit$df.residual,
     p_value=if(bart47_inference(cfg))unname(co[j,4]) else NA_real_,r_squared=unname(sm$r.squared),adjusted_r_squared=unname(sm$adj.r.squared),
     status=if(bart47_inference(cfg))"exploratory_ols_tested"else"exploratory_ols_descriptive_only",stringsAsFactors=FALSE)
 }
 bart47_bind(rows)
}

bart47_math_audit <- function(a, score, cfg, groups) {
 # Participant-level source values for reproducibility; no hidden calculations.
 variables<-unique(c(unlist(lapply(cfg$analysis$contrasts,function(z)unlist(lapply(c(z$treatment,z$control,z$name),function(prefix)paste0(prefix,"_",bart47_measurements(cfg)))))),
   paste0("overall_",bart47_measurements(cfg)),"period1_intended_mean","period2_intended_mean"))
 variables<-intersect(variables,names(a)); values<-a[,unique(c("participant_number","assigned_group",variables)),drop=FALSE]
 detail<-list()
 strata<-list("All participants"=seq_len(nrow(a)))
 if("assigned_group" %in% names(a))strata<-c(strata,split(seq_len(nrow(a)),a$assigned_group))
 for(g in names(strata))for(field in variables){x<-bart47_numeric(a[[field]][strata[[g]]]);n<-length(x)
   detail[[length(detail)+1L]]<-data.frame(stratum=g,field=field,n=n,sum_x=if(n)sum(x)else NA_real_,sum_x_squared=if(n)sum(x*x)else NA_real_,
     mean=if(n)mean(x)else NA_real_,sample_sd=if(n>1)stats::sd(x)else NA_real_,sample_se=if(n>1)stats::sd(x)/sqrt(n)else NA_real_,
     formula_mean="sum_x / n",formula_sample_sd="sqrt((sum_x_squared - sum_x^2/n)/(n-1))",stringsAsFactors=FALSE)
 }
 testinputs<-list()
 for(ct in cfg$analysis$contrasts)for(outcome in cfg$analysis$outcomes){
   xcol<-paste0(ct$treatment,"_",outcome$name);ycol<-paste0(ct$control,"_",outcome$name)
   if(!all(c(xcol,ycol)%in%names(a)))next
   x<-as_num(a[[xcol]]);y<-as_num(a[[ycol]]);keep<-is.finite(x)&is.finite(y)
   for(i in which(keep))testinputs[[length(testinputs)+1L]]<-data.frame(participant_number=a$participant_number[i],contrast=ct$name,outcome=outcome$name,
     treatment=x[i],control=y[i],difference=x[i]-y[i],squared_difference=(x[i]-y[i])^2,stringsAsFactors=FALSE)
 }
 dictionary<-data.frame(metric=c("condition_mean","sample_sd","paired_difference","paired_t","cohen_dz","pearson_r","ols","age_band","rt_flag"),
   calculation=c("sum of participant condition values divided by number with values","sqrt(sum((x-mean(x))^2)/(n-1))","treatment - control for each participant","mean(d)/(sd(d)/sqrt(n)) with df=n-1","mean(d)/sd(d)","cor(x,y) using complete pairs","lm(y ~ configured predictors), listwise complete cases","cut(age, configured boundaries, right=FALSE)","fraction of usable decisions meeting thresholds, requires minimum valid trials"),
   qualifications=c("participant is unit; not balloons","NA if n<2","n paired complete participants","inferential statistics only in research mode","undefined for zero SD","not a causal estimate","OLS diagnostics and assumptions must be checked","refusals and missing remain distinct","review only by default; help-inclusive times are not pure RT"),stringsAsFactors=FALSE)
 list(inputs=values,arithmetic=bart47_bind(detail),paired_inputs=bart47_bind(testinputs),dictionary=dictionary)
}

# Human-scan-friendly overview: exactly one row for the whole included sample;
# and one row per assigned order. Long outcome-by-outcome summaries remain nearby.
bart47_wide_overview <- function(long,grouped=FALSE) {
  if(!is.data.frame(long) || !nrow(long))return(data.frame())
  parts<-if(grouped)split(long,as.character(long$stratum)) else list("All participants"=long)
  rows<-list()
  for(label in names(parts)){
    z<-parts[[label]]
    r<-data.frame(stratum=label,participants_in_stratum=unique(z$participants_in_stratum)[1],stringsAsFactors=FALSE)
    for(i in seq_len(nrow(z))){
      key<-gsub("[^A-Za-z0-9_]","_",paste(z$contrast[i],z$outcome[i],sep="__"))
      for(field in c("treatment_mean","control_mean","overall_mean","mean_difference","sd_difference","se_difference","effect_size","hedges_g","t","df","p_value","p_holm","treatment_total","control_total","overall_total"))
        if(field %in% names(z))r[[paste0(key,"__",field)]]<-z[[field]][i]
    }
    rows[[length(rows)+1L]]<-r
  }
  # The same configured outcomes appear in each group, even where inference is
  # suppressed. Missing keys are filled with NA instead of dropping a column.
  fields<-unique(unlist(lapply(rows,names)));rows<-lapply(rows,function(x){for(k in setdiff(fields,names(x)))x[[k]]<-NA_real_;x[,fields,drop=FALSE]})
  bart47_bind(rows)
}

bart47_test_math <- function(a,cfg,groups) {
  if(cfg$experiment$design$type!="within")return(data.frame())
  strata<-list("All participants"=seq_len(nrow(a)))
  if("assigned_group" %in% names(a))strata<-c(strata,split(seq_len(nrow(a)),as.character(a$assigned_group)))
  rows<-list()
  for(g in names(strata))for(ct in cfg$analysis$contrasts)for(outcome in cfg$analysis$outcomes){
    first<-paste0(ct$treatment,"_",outcome$name);second<-paste0(ct$control,"_",outcome$name)
    if(!all(c(first,second)%in%names(a)))next
    i<-strata[[g]];x<-as_num(a[[first]][i]);y<-as_num(a[[second]][i]);d<-(x-y)[is.finite(x)&is.finite(y)]
    n<-length(d);sd<-if(n>1)stats::sd(d)else NA_real_;se<-if(n>1)sd/sqrt(n)else NA_real_
    val<-if(is.finite(se)&&se>0)mean(d)/se else NA_real_
    rows[[length(rows)+1L]]<-data.frame(stratum=g,contrast=ct$name,outcome=outcome$name,n_paired=n,
      sum_d=if(n)sum(d)else NA_real_,sum_d_squared=if(n)sum(d*d)else NA_real_,mean_d=num_mean(d),
      sd_d=sd,se_d=se,t_calculated=val,df=if(n>1)n-1 else NA_real_,cohen_dz=if(is.finite(sd)&&sd>0)mean(d)/sd else NA_real_,
      alternative=if(truth(outcome$primary))cfg$analysis$primary_alternative else "two.sided",
      inference_eligible=bart47_inference(cfg) && n>=as.integer(cfg$analysis$minimum_n),
      p_value=if(bart47_inference(cfg)&&is.finite(val)&&n>=as.integer(cfg$analysis$minimum_n))
         if(truth(outcome$primary) && cfg$analysis$primary_alternative %in% c("less","greater"))stats::pt(val,df=n-1,lower.tail=cfg$analysis$primary_alternative=="less") else 2*stats::pt(-abs(val),df=n-1) else NA_real_,stringsAsFactors=FALSE)
  }
  bart47_bind(rows)
}

# v49: data-driven sheets only. The prior Read_Me sheet was the FIRST tab
# and made an otherwise-populated workbook appear to contain only explanations.
bart49_outcome_summary <- function(long) {
  if(!is.data.frame(long) || !nrow(long)) return(data.frame())
  fields <- c("family","outcome","participants_in_stratum","treatment","control",
    "treatment_n","control_n","treatment_mean","control_mean","overall_mean",
    "mean_difference","median_difference","sd_difference","se_difference", "n_paired","t","df","effect_size","effect_size_type","hedges_g",
    "ci_lower","ci_upper","p_value","p_holm","test_status")
  long[,intersect(fields,names(long)),drop=FALSE]
}

bart49_order_sheets <- function(sheets,cfg,which) {
  # Researchers can change sheet order without editing R. Unlisted sheets remain
  # accessible AFTER the explicitly ranked ones.
  rules <- bart47_reporting(cfg)$sheet_order %||% list()
  requested <- as.character(unlist(rules[[which]] %||% character()))
  ordered <- unique(c(intersect(requested,names(sheets)),names(sheets)))
  sheets[ordered]
}

bart49_archive_analyzed_files <- function(dest,base,cfg) {
  if(!truth(bart47_reporting(cfg)$archive_prior_analyzed %||% TRUE))return(invisible(NULL))
  root<-file.path(dest,"data")
  if(!dir.exists(root))return(invisible(NULL))
  candidate<-list.files(root,pattern="^Analyzed_.*\\.(csv|xlsx)$",full.names=TRUE)
  # Analyzed outputs are generated products; never archive Original or Processed.
  if(!length(candidate))return(invisible(NULL))
  archive<-file.path(dest,"_previous_rendered_reports",
    paste0(format(Sys.time(),"%Y%m%d_%H%M%S"),"_analyzed"))
  set_dir(archive)
  for(old in candidate) {
    target<-file.path(archive,basename(old))
    if(!file.rename(old,target))warning("Unable to archive earlier analyzed file: ",old)
  }
  invisible(length(candidate))
}

bart47_write_workbooks <- function(dest,base,dat,cfg) {
  opt<-bart47_reporting(cfg)
  # No 'Read_Me' first tab, no topic/explanation as a default analysis output.
  overall_summary<-bart49_outcome_summary(dat$overall)
  combined<-list(Experiment_Summary=overall_summary,
    Experiment_Overall=dat$overall,Experiment_By_Order=dat$order,
    Overall_One_Row=dat$wide_overall,Order_One_Row_Each=dat$wide_order,
    Demographic_Counts=dat$demo$frequencies,
    Demographic_Condition_Effects=dat$demographic_effects,
    Demographic_Outcomes=dat$demo$subgroup_outcomes,
    Demographic_By_Order=dat$demo$by_order,
    Age_Bands=dat$demo$age_bands,Age_Exact=dat$demo$age_exact,
    Demographic_Completeness=dat$demo$completeness,
    Demographic_Associations=dat$demographic_tests,
    Demographic_Order_Adjusted=dat$demographic_models,
    Age_Outcome_Correlations=dat$demographic_age_correlations,
    Demographic_Disclosure=dat$demographic_disclosure,
    Correlations=dat$correlations,Regressions=dat$regressions)
  experiments<-list(Experiment_Summary=overall_summary,
    Experiment_Overall=dat$overall,Experiment_By_Order=dat$order,
    Overall_One_Row=dat$wide_overall,Order_One_Row_Each=dat$wide_order,
    Correlations=dat$correlations,Regressions=dat$regressions)
  demographics<-list(Demographic_Counts=dat$demo$frequencies,
    Demographic_Condition_Effects=dat$demographic_effects,
    Age_Bands=dat$demo$age_bands,Age_Exact=dat$demo$age_exact,
    Demographic_Outcomes=dat$demo$subgroup_outcomes,
    Demographic_By_Order=dat$demo$by_order,
    Demographic_Associations=dat$demographic_tests,
    Demographic_Order_Adjusted=dat$demographic_models,
    Age_Outcome_Correlations=dat$demographic_age_correlations,
    Demographic_Disclosure=dat$demographic_disclosure,
    Demographic_Completeness=dat$demo$completeness)
  if(truth(opt$include_math_sheet %||% FALSE)) {
    combined$Math_Dictionary<-dat$math$dictionary
    experiments$Math_Dictionary<-dat$math$dictionary
  }
  if(truth(opt$include_documentation_sheet %||% FALSE)) {
    # Only at the END when explicitly requested.
    combined$Definitions<-dat$readme
    experiments$Definitions<-dat$readme
    demographics$Definitions<-dat$readme
  }
  clean<-function(sheets) {
    sheets<-Filter(function(x)is.data.frame(x)&&ncol(x)>0&&nrow(x)>0,sheets)
    if(!length(sheets))stop("No aggregate results available to write. Check participant inclusion and analysis configuration.")
    sheets
  }
  combined<-bart49_order_sheets(clean(combined),cfg,"combined")
  experiments<-bart49_order_sheets(clean(experiments),cfg,"experiment")
  demographics<-bart49_order_sheets(clean(demographics),cfg,"demographics")
  # Keep documentation in a separate audit text file, not an analysis sheet.
  if(is.data.frame(dat$readme)&&nrow(dat$readme)) {
    note<-paste(dat$readme$topic,dat$readme$explanation,sep=" - ")
    write_text(note,file.path(dest,"audit",paste0("WORKBOOK_FIELD_GUIDE_",base,".txt")))
  }
  if(truth(cfg$processing$save_analyzed)) {
    bart49_archive_analyzed_files(dest,base,cfg)
    writexl::write_xlsx(combined,file.path(dest,"data",paste0("Analyzed_",base,".xlsx")))
    if(truth(opt$separate_workbooks %||% TRUE)) {
      writexl::write_xlsx(experiments,file.path(dest,"data",paste0("Analyzed_Experiment_",base,".xlsx")))
      writexl::write_xlsx(demographics,file.path(dest,"data",paste0("Analyzed_Demographics_",base,".xlsx")))
    }
  }
  if(truth(cfg$processing$save_csv))for(nm in names(combined)) {
    write_csv(combined[[nm]],file.path(dest,"data",paste0("Analyzed_",nm,"_",base,".csv")))
  }
  invisible(combined)
}
