# v48 demographic outcome sensitivity analysis; study-independent condition/contrast names.
# All calculations are at the participant level. No balloon-level pseudoreplication.
source("R/00_common.R")

bart48_demo_options <- function(cfg) cfg$analysis$demographic_exploration %||% list()
bart48_demo_measures <- function(cfg) {
  opts <- bart48_demo_options(cfg)
  names <- as.character(unlist(opts$outcomes %||% vapply(cfg$analysis$outcomes, function(z) as.character(z$name), character(1))))
  unique(names[nzchar(names)])
}
bart48_demo_fields <- function(categories,cfg) {
  opts <- bart48_demo_options(cfg)
  fields <- as.character(unlist(opts$fields %||% names(categories)))
  intersect(unique(fields), names(categories))
}
bart48_summary <- function(x) {
  y <- as_num(x); y <- y[is.finite(y)]
  c(n=length(y), mean=if(length(y))mean(y) else NA_real_, sd=if(length(y)>1)stats::sd(y) else NA_real_,
    median=if(length(y))stats::median(y) else NA_real_)
}

# One row per reported demographic category, configured outcome and contrast.
# Contains TREATMENT, CONTROL and paired difference, unlike the v47 single-DV table.
bart48_demographic_effects <- function(a,cfg) {
  if(!nrow(a) || !length(cfg$analysis$contrasts))return(data.frame())
  options <- bart48_demo_options(cfg)
  if(!truth(options$enabled %||% TRUE))return(data.frame())
  cats <- bart_demo_categories(a,cfg)
  fields <- bart48_demo_fields(cats,cfg)
  if(!length(fields))return(data.frame())
  minimum <- as.integer(options$minimum_n_for_inference %||% cfg$analysis$minimum_n %||% 6L)
  warning_n <- as.integer(options$small_cell_below_n %||% 5L)
  level <- as.numeric(options$confidence_level %||% cfg$analysis$confidence_level %||% .95)
  if(!is.finite(level) || level<=0 || level>=1)stop("demographic_exploration.confidence_level must be between 0 and 1")
  if(!is.finite(minimum) || minimum<2)stop("demographic_exploration.minimum_n_for_inference must be >= 2")
  infer <- bart47_inference(cfg)
  res<-list();index<-0L
  for(field in fields) {
    catval<-as.character(cats[[field]]); catval[is.na(catval)|!nzchar(catval)]<-"Missing"
    # Keep refusal/missing categories as descriptive responses. Never interpret as an age or numeric predictor.
    for(category in unique(catval))for(ct in cfg$analysis$contrasts)for(metric in bart48_demo_measures(cfg)) {
      tr<-as.character(ct$treatment);co<-as.character(ct$control)
      c1<-paste0(tr,"_",metric);c0<-paste0(co,"_",metric)
      if(!all(c(c1,c0)%in%names(a)))next
      idx<-which(catval==category)
      x<-as_num(a[[c1]][idx]);y<-as_num(a[[c0]][idx]);valid<-is.finite(x)&is.finite(y)
      s1<-bart48_summary(x);s0<-bart48_summary(y)
      nx<-sum(is.finite(x));ny<-sum(is.finite(y))
      within<-identical(cfg$experiment$design$type,"within")
      n<-if(within)sum(valid)else NA_integer_
      dx<-if(within)x[valid]-y[valid]else numeric()
      d_mean<-if(within && length(dx))mean(dx)else if(nx>0 && ny>0)unname(s1["mean"]-s0["mean"])else NA_real_
      sd_diff<-if(within && length(dx)>=2)stats::sd(dx) else NA_real_
      se<-if(within && length(dx)>=2)sd_diff/sqrt(n) else if(!within && nx>=2 && ny>=2)
        sqrt(stats::var(x[is.finite(x)])/nx+stats::var(y[is.finite(y)])/ny) else NA_real_
      dz<-if(within && length(dx)>=2 && is.finite(sd_diff) && sd_diff>0)d_mean/sd_diff else NA_real_
      pooled_sd<-if(!within && nx>=2 && ny>=2)sqrt(((nx-1)*stats::var(x[is.finite(x)]) +
        (ny-1)*stats::var(y[is.finite(y)]))/(nx+ny-2)) else NA_real_
      cohen_d<-if(!within && is.finite(pooled_sd) && pooled_sd>0)d_mean/pooled_sd else NA_real_
      refused<-category %in% c("Missing","Prefer not to answer")
      eligible<-if(within)length(dx)>=minimum else nx>=minimum && ny>=minimum
      ok_test<-infer && !refused && eligible && is.finite(se) && se>0
      # Exploratory demographic comparisons are TWO-SIDED, irrespective of main directional hypothesis.
      critical<-if(ok_test && within)stats::qt((1+level)/2,n-1)else NA_real_
      tt<-if(ok_test && !within)tryCatch(stats::t.test(x[is.finite(x)],y[is.finite(y)],
                              alternative="two.sided",conf.level=level),error=function(e)NULL)else NULL
      tval<-if(ok_test && within)d_mean/se else if(!is.null(tt))unname(tt$statistic) else NA_real_
      p<-if(ok_test && within)2*stats::pt(-abs(tval),n-1)else if(!is.null(tt))tt$p.value else NA_real_
      ci_low<-if(ok_test && within)d_mean-critical*se else if(!is.null(tt))tt$conf.int[1]else NA_real_
      ci_high<-if(ok_test && within)d_mean+critical*se else if(!is.null(tt))tt$conf.int[2]else NA_real_
      df<-if(ok_test && within)n-1 else if(!is.null(tt))unname(tt$parameter)else NA_real_
      index<-index+1L
      res[[index]]<-data.frame(demographic=field,category=category,contrast=as.character(ct$name),outcome=metric,
        design=if(within)"within_paired"else"between_independent",
        n_category=length(idx),percent_of_cohort=100*length(idx)/nrow(a),n_paired=n,
        n_treatment=nx,n_control=ny,
        treatment=tr,treatment_mean=unname(s1["mean"]),treatment_sd=unname(s1["sd"]),
        control=co,control_mean=unname(s0["mean"]),control_sd=unname(s0["sd"]),
        mean_condition_difference=d_mean,mean_paired_difference=if(within)d_mean else NA_real_,
        sd_paired_difference=sd_diff,se_difference=se,cohen_dz=dz,cohen_d_independent=cohen_d,
        ci_lower=ci_low,ci_upper=ci_high,t=if(ok_test)tval else NA_real_,df=df,p_value=p,
        status=if(refused)"refusal_or_missing_descriptive" else if(length(idx)<warning_n)"small_cell_descriptive" else if(!infer)"descriptive_testing_mode" else if(!ok_test)"insufficient_n_or_variation" else if(within)"exploratory_paired_test"else"exploratory_welch_test",
        stringsAsFactors=FALSE)
    }
  }
  if(length(res)) {z<-do.call(rbind,res);rownames(z)<-NULL;z} else data.frame()
}

# Difference-in-differences across demographic groups, order-adjusted regression.
# This is an observational effect-modification sensitivity model, NOT causal evidence.
bart48_demographic_models <- function(a,cfg) {
  opt<-bart48_demo_options(cfg)
  if(!truth(opt$enabled %||% TRUE) || !truth(opt$adjusted_models$enabled %||% TRUE) || !nrow(a))return(data.frame())
  cats<-bart_demo_categories(a,cfg)
  fields<-bart48_demo_fields(cats,cfg)
  exclude<-as.character(unlist(opt$adjusted_models$exclude_fields %||% c("assigned_group","age_group")))
  fields<-setdiff(fields,exclude)
  minimum<-as.integer(opt$adjusted_models$minimum_n %||% 20L)
  min_cell<-as.integer(opt$adjusted_models$minimum_category_n %||% 3L)
  min_df<-as.integer(opt$adjusted_models$minimum_residual_df %||% 5L)
  covar<-as.character(opt$adjusted_models$order_covariate %||% "assigned_group")
  res<-list()
  for(ct in cfg$analysis$contrasts)for(metric in bart48_demo_measures(cfg)) {
    diff<-paste0(ct$name,"_",metric)
    if(!diff %in% names(a))next
    for(field in fields) {
      observed<-as.character(cats[[field]])
      keep<-!is.na(observed)&!observed %in% c("","Missing","Prefer not to answer") & is.finite(as_num(a[[diff]]))
      use_order<-truth(opt$adjusted_models$adjust_for_order %||% TRUE) && covar %in% names(a) && field!=covar
      if(use_order)keep<-keep & !is.na(a[[covar]]) & nzchar(as.character(a[[covar]]))
      d<-data.frame(response=as_num(a[[diff]][keep]),subgroup=factor(observed[keep]))
      if(use_order)d$order<-factor(as.character(a[[covar]][keep]))
      levels_n<-table(d$subgroup)
      status<-"ok"
      if(nrow(d)<minimum)status<-"insufficient_n"
      else if(length(levels_n)<2)status<-"one_reported_category"
      else if(any(levels_n<min_cell))status<-"small_category"
      else if(use_order && nlevels(d$order)<2)status<-"one_order_category"
      model_label<-paste0("paired_diff(",ct$name,",",metric,") ~ ",field,if(use_order)paste0(" + ",covar)else"")
      if(status!="ok") {
        res[[length(res)+1L]]<-data.frame(outcome=metric,contrast=as.character(ct$name),demographic=field,model=model_label,term="",
          n=nrow(d),number_of_categories=length(levels_n),estimate=NA_real_,se=NA_real_,p_value=NA_real_,
          r_squared=NA_real_,status=status,stringsAsFactors=FALSE)
        next
      }
      formula<-if(use_order)response ~ subgroup + order else response ~ subgroup
      fit<-tryCatch(stats::lm(formula,data=d),error=function(e)NULL)
      if(is.null(fit)||fit$df.residual<min_df||fit$rank<length(stats::coef(fit))) {
        res[[length(res)+1L]]<-data.frame(outcome=metric,contrast=as.character(ct$name),demographic=field,model=model_label,term="",
          n=nrow(d),number_of_categories=length(levels_n),estimate=NA_real_,se=NA_real_,p_value=NA_real_,
          r_squared=NA_real_,status="insufficient_df_or_singular",stringsAsFactors=FALSE)
        next
      }
      co<-summary(fit)$coefficients
      for(i in seq_len(nrow(co))) {
        res[[length(res)+1L]]<-data.frame(outcome=metric,contrast=as.character(ct$name),demographic=field,model=model_label,
          term=rownames(co)[i],n=nrow(d),number_of_categories=length(levels_n),estimate=unname(co[i,1]),se=unname(co[i,2]),
          p_value=if(bart47_inference(cfg))unname(co[i,4])else NA_real_,r_squared=unname(summary(fit)$r.squared),
          status=if(bart47_inference(cfg))"exploratory_adjusted_model"else"descriptive_adjusted_model",stringsAsFactors=FALSE)
      }
    }
  }
  if(length(res)){z<-do.call(rbind,res);rownames(z)<-NULL;z}else data.frame()
}

# Configured numeric demographics vs configured BART scores (complete-case correlations).
bart48_age_associations <- function(a,cfg) {
  opt<-bart48_demo_options(cfg)$continuous_predictors %||% list()
  if(!truth(opt$enabled %||% TRUE))return(data.frame())
  predictors<-as.character(unlist(opt$fields %||% "age"))
  cols<-as.character(unlist(opt$outcomes %||% character()))
  if(!length(cols)) {
    cols<-unique(unlist(lapply(cfg$analysis$contrasts,function(ct)unlist(lapply(bart48_demo_measures(cfg),function(m)paste0(c(ct$treatment,ct$control,ct$name),"_",m))))))
  }
  min_n<-as.integer(opt$minimum_n %||% 5L)
  result<-list()
  for(pred in predictors)for(outcome in cols) {
    if(!all(c(pred,outcome)%in%names(a)))next
    x<-as_num(a[[pred]]);y<-as_num(a[[outcome]]);keep<-is.finite(x)&is.finite(y);n<-sum(keep)
    good<-n>=min_n && num_sd(x[keep])>0 && num_sd(y[keep])>0
    r<-if(good)stats::cor(x[keep],y[keep])else NA_real_
    rho<-if(good)stats::cor(x[keep],y[keep],method="spearman")else NA_real_
    p<-if(good&&bart47_inference(cfg))stats::cor.test(x[keep],y[keep])$p.value else NA_real_
    result[[length(result)+1L]]<-data.frame(predictor=pred,outcome=outcome,n_complete=n,pearson_r=r,spearman_rho=rho,p_value=p,
       status=if(!good)"insufficient_n_or_variation"else if(!bart47_inference(cfg))"descriptive_testing_mode"else"exploratory_correlation",stringsAsFactors=FALSE)
  }
  if(length(result))do.call(rbind,result)else data.frame()
}

# Full reproducible sums for the new demographic paired-difference table.
bart48_demographic_math <- function(a,cfg) {
  if(!identical(cfg$experiment$design$type,"within"))return(data.frame())
  results<-bart48_demographic_effects(a,cfg)
  if(!nrow(results))return(data.frame())
  cats<-bart_demo_categories(a,cfg)
  rows<-list()
  for(i in seq_len(nrow(results))) {
    z<-results[i,,drop=FALSE]
    field<-as.character(z$demographic);label<-as.character(z$category)
    x<-as.character(cats[[field]]);x[is.na(x)|!nzchar(x)]<-"Missing"
    tr<-paste0(z$treatment,"_",z$outcome);co<-paste0(z$control,"_",z$outcome)
    s<-as_num(a[[tr]][x==label]);t<-as_num(a[[co]][x==label]);d<-(s-t)[is.finite(s)&is.finite(t)]
    n<-length(d)
    rows[[length(rows)+1L]]<-data.frame(demographic=field,category=label,contrast=z$contrast,outcome=z$outcome,
      n_paired=n,sum_difference=if(n)sum(d)else NA_real_,sum_squared_difference=if(n)sum(d*d)else NA_real_,
      mean_difference=if(n)sum(d)/n else NA_real_,sd_difference=if(n>1)stats::sd(d)else NA_real_,
      standard_error=if(n>1)stats::sd(d)/sqrt(n)else NA_real_,
      formula_mean="sum_difference / n_paired",
      formula_sample_sd="sqrt((sum_squared_difference - sum_difference^2/n_paired)/(n_paired-1))",
      formula_cohen_dz="mean_difference / sample_sd_difference",stringsAsFactors=FALSE)
  }
  do.call(rbind,rows)
}

# Sensitivity to demographic nonresponse: how does the within-person contrast
# change if only those providing a particular demographic are retained?
# This is a selection diagnostic, not a demographic treatment effect.
bart48_disclosure_sensitivity <- function(a,cfg) {
  opt<-bart48_demo_options(cfg)
  if(!truth(opt$disclosure_sensitivity$enabled %||% TRUE)||!nrow(a))return(data.frame())
  categories<-bart_demo_categories(a,cfg)
  fields<-bart48_demo_fields(categories,cfg)
  fields<-setdiff(fields,"assigned_group")
  rows<-list()
  for(field in fields)for(ct in cfg$analysis$contrasts)for(outcome in bart48_demo_measures(cfg)) {
    nm<-paste0(ct$name,"_",outcome)
    if(!nm %in% names(a))next
    v<-as_num(a[[nm]]);cat<-as.character(categories[[field]])
    available<-!is.na(cat) & !cat %in% c("","Missing","Prefer not to answer")
    all_values<-v[is.finite(v)];reported<-v[is.finite(v)&available]
    rows[[length(rows)+1L]]<-data.frame(demographic=field,contrast=as.character(ct$name),outcome=outcome,
       n_complete_outcome=length(all_values),n_disclosed_and_complete=length(reported),
       n_not_disclosed_with_outcome=length(all_values)-length(reported),
       difference_mean_all=num_mean(all_values),difference_mean_disclosed=num_mean(reported),
       shift_from_complete_case=if(length(reported))mean(reported)-num_mean(all_values) else NA_real_,
       interpretation="descriptive_selection_sensitivity_not_causal",stringsAsFactors=FALSE)
  }
  if(length(rows))do.call(rbind,rows)else data.frame()
}
