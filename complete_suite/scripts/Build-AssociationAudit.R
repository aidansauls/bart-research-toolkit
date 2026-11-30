#!/usr/bin/env Rscript
# Independent post-analysis audit: demographic associations and researcher-level checks.
# No changes to approved participants, original data, or the primary statistical pipeline.
options(stringsAsFactors=FALSE)
a<-commandArgs(trailingOnly=TRUE)
if(length(a)!=4L)stop('Usage: Build-AssociationAudit.R <private_report> <association_audit.yml> <new_output_folder> <run_name>',call.=FALSE)
for(pkg in c('yaml','readxl','ggplot2'))if(!requireNamespace(pkg,quietly=TRUE))stop('Missing required R package: ',pkg,call.=FALSE)
private<-normalizePath(a[[1]],mustWork=TRUE); cfg_path<-normalizePath(a[[2]],mustWork=TRUE)
output<-a[[3]]; run_name<-a[[4]]
if(!grepl('^[A-Za-z][A-Za-z0-9_-]{1,63}$',run_name))stop('Invalid run identifier',call.=FALSE)
config<-yaml::read_yaml(cfg_path)$association_audit
if(is.null(config)||!isTRUE(config$enabled))stop('Association audit disabled in YAML',call.=FALSE)
assert<-function(cond,msg)if(!isTRUE(cond))stop(msg,call.=FALSE)
get<-function(z,key,default)if(is.null(z[[key]]))default else z[[key]]
file_in<-function(...)file.path(private,...)
read_input<-function(path){
 if(!file.exists(path))stop('Required input missing: ',path,call.=FALSE)
 utils::read.csv(path,check.names=FALSE,fileEncoding='UTF-8-BOM',stringsAsFactors=FALSE)
}
primary<-read_input(file_in('03_Processed','Primary_Participant_Summaries.csv'))
ss<-list.files(file_in('03_Processed'),pattern='^Sensitivity_.*_Participant_Summaries\\.csv$',full.names=TRUE)
assert(length(ss)==1L,'Expected exactly one approved sensitivity cohort')
sensitivity<-read_input(ss[[1]])
core<-c('Mean intended pumps','Earnings ($)','Explosions','Mean actual pumps','Intended-pump SD')
for(d in list(primary,sensitivity)){
 assert(all(c('Participant ID','Condition order',unlist(lapply(c('Gray','Red'),function(z)paste0(z,': ',core))))%in%names(d)),
 'Required corrected participant and condition-summary fields missing')
 assert(!anyDuplicated(as.character(d[['Participant ID']])),'Repeated corrected participant ID')
}
primary_ids<-as.character(primary[['Participant ID']]);sensitivity_ids<-as.character(sensitivity[['Participant ID']])
assert(length(primary_ids)>=4L && all(primary_ids%in%sensitivity_ids),'Primary cohort not contained in sensitivity')
for(metric in core)for(cond in c('Gray','Red')){
 field<-paste0(cond,': ',metric)
 assert(all(is.finite(as.numeric(primary[[field]]))) && all(is.finite(as.numeric(sensitivity[[field]]))),
        paste('Invalid core metric:',field))
 assert(isTRUE(all.equal(as.numeric(primary[[field]]),as.numeric(sensitivity[[field]][match(primary_ids,sensitivity_ids)]),
       check.attributes=FALSE,tolerance=1e-8)),paste('Primary/sensitivity mismatch for',field))
}
wb<-file_in('01_Verification','00_Verification_Master.xlsx')
if(!file.exists(wb))stop('Full verification workbook required to audit corrected researchers and trial-level exploratory outcomes',call.=FALSE)
fd<-as.data.frame(readxl::read_excel(wb,sheet='Final_Decisions'),stringsAsFactors=FALSE,check.names=FALSE)
vb<-as.data.frame(readxl::read_excel(wb,sheet='Verified_Balloons'),stringsAsFactors=FALSE,check.names=FALSE)
assert(all(c('source_row','final_participant_id','final_researcher_id','final_include','identity_justification')%in%names(fd)),
 'Approved corrected ID / researcher fields missing from verification')
assert(all(c('source_row','condition','trial','intended_pumps','actual_pumps','exploded','decision_ms')%in%names(vb)),
 'Verified balloon inventory missing trial outcomes or decision time')
assert(!anyDuplicated(fd$source_row),'Verification has duplicated source rows')
fd$participant_id<-as.character(fd$final_participant_id)
fd$researcher<-gsub('[^A-Z]','',toupper(trimws(as.character(fd$final_researcher_id))))
fd$researcher[fd$researcher%in%c('NA','N/A','NULL','')]<-NA_character_
relevant<-fd[fd$participant_id%in%sensitivity_ids & !is.na(fd$participant_id),,drop=FALSE]
assert(nrow(relevant)==length(sensitivity_ids) && !anyDuplicated(relevant$participant_id),
 'Approved researcher mapping does not cover sensitivity cohort one-to-one')
assert(all(!is.na(relevant$researcher)),'One or more approved participants lack corrected researcher assignment; review before making comparisons')
assert(all(as.logical(relevant$final_include[relevant$participant_id%in%primary_ids])),
 'Primary inclusion disagrees with Final_Decisions')
ix<-match(as.character(vb$source_row),as.character(fd$source_row))
assert(all(!is.na(ix)),'Verified balloons contain source rows absent from approved decisions')
vb$participant_id<-fd$participant_id[ix]
vb<-vb[vb$participant_id%in%sensitivity_ids,,drop=FALSE]
vb$condition<-tolower(trimws(as.character(vb$condition)))
assert(all(vb$condition%in%c('gray','red')),'Unexpected color in verified balloons')
assert(!anyDuplicated(paste(vb$participant_id,vb$condition,vb$trial,sep='|')),
 'Repeated verified balloon trial after ID correction')
trial_counts<-table(factor(vb$participant_id,levels=sensitivity_ids),factor(vb$condition,levels=c('gray','red')))
assert(all(trial_counts>=2L),'Verified trial coverage incomplete for exploratory statistics')

# Derive EXPLORATORY outcomes from verified trials in both cohorts, never native summaries.
exploratory<-list()
for(id in sensitivity_ids){
 z<-vb[vb$participant_id==id,,drop=FALSE]
 o<-list(participant_id=id)
 for(col in c('gray','red')){
  w<-z[z$condition==col,,drop=FALSE]
  decision<-suppressWarnings(as.numeric(w$decision_ms))/1000
  decision<-decision[is.finite(decision)&decision>0]
  intended<-as.numeric(w$intended_pumps);actual<-as.numeric(w$actual_pumps);burst<-as.numeric(w$exploded)
  assert(all(is.finite(c(intended,actual,burst))),'Invalid verified trial measure')
  o[[paste0(col,'_mean_intended_pumps')]]<-mean(intended)
  o[[paste0(col,'_median_intended_pumps')]]<-stats::median(intended)
  o[[paste0(col,'_explosion_rate')]]<-mean(burst)
  o[[paste0(col,'_median_actual_pumps')]]<-stats::median(actual)
  o[[paste0(col,'_mean_decision_time_s')]]<-if(length(decision))mean(decision) else NA_real_
  o[[paste0(col,'_median_decision_time_s')]]<-if(length(decision))stats::median(decision) else NA_real_
 }
 exploratory[[length(exploratory)+1L]]<-as.data.frame(o,stringsAsFactors=FALSE)
}
explore_df<-do.call(rbind,exploratory)
for(d in list(primary,sensitivity))for(col in c('Gray','Red')){
 field<-paste0(col,': Mean intended pumps'); ex<-paste0(tolower(col),'_mean_intended_pumps')
 assert(isTRUE(all.equal(as.numeric(d[[field]]),as.numeric(explore_df[[ex]][match(as.character(d[['Participant ID']]),explore_df$participant_id)]),
 tolerance=1e-8,check.attributes=FALSE)),paste('Verified trials do not reproduce approved',field))
}

outcome_specs<-data.frame(
 metric=c('mean_intended_pumps','earnings_dollars','explosions','mean_actual_pumps','intended_pumps_sd',
 'median_intended_pumps','explosion_rate','median_actual_pumps','mean_decision_time_s','median_decision_time_s'),
 label=c('Mean intended pumps','Earnings ($)','Explosions','Mean actual pumps','Intended-pump SD',
 'Median intended pumps','Explosion rate','Median actual pumps','Mean decision time (s)','Median decision time (s)'),
 family=c('Primary',rep('Secondary',4),rep('Exploratory',5)),stringsAsFactors=FALSE)
requested<-unlist(get(config,'outcomes',list()),use.names=FALSE)
if(length(requested)==0L)requested<-outcome_specs$metric
assert(!anyDuplicated(requested)&&all(requested%in%outcome_specs$metric),'Invalid or repeated outcome in YAML')
outcome_specs<-outcome_specs[outcome_specs$metric%in%requested,,drop=FALSE]
forms<-unlist(get(config,'outcome_forms',c('red_minus_gray')),use.names=FALSE)
assert(all(forms%in%c('red_minus_gray','red','gray')) && !anyDuplicated(forms),'Invalid outcome_forms in YAML')
pred_names<-unlist(get(config,'predictors',c('age','driving','gender','race_ethnicity','education','education_field')),use.names=FALSE)
assert(length(pred_names)>0 && !anyDuplicated(pred_names)&&all(pred_names%in%c('age','driving','gender','race_ethnicity','education','education_field')),
 'Unknown or repeated demographic predictor')
conf_min<-as.integer(get(config,'minimum_category_n_for_p',3L));assert(conf_min>=2 && conf_min<=25,'Invalid minimum category size')
reps<-as.integer(get(get(config,'researcher',list()),'permutation_reps',999L))
assert(is.finite(reps)&&reps>=99L&&reps<=9999L,'Permutation count must be between 99 and 9999')

make_data<-function(d,cohort){
 ids<-as.character(d[['Participant ID']]);v<-data.frame(participant_id=ids,cohort=cohort,
 condition_order=as.character(d[['Condition order']]),stringsAsFactors=FALSE)
 v$researcher<-relevant$researcher[match(ids,relevant$participant_id)]
 v$assignment_note<-as.character(relevant$identity_justification[match(ids,relevant$participant_id)])
 v$assignment_quality<-ifelse(is.na(v$assignment_note)|!nzchar(trimws(v$assignment_note)),
  'No identity-repair note','Identity-repair note: inspect source')
 for(field in pred_names){
  source_col<-switch(field,age='age',driving='driving',gender='gender reporting',
   race_ethnicity='race ethnicity reporting',education='education reporting',education_field='education field reporting')
  if(!source_col%in%names(d)){
   # Sensitivity summary is intentionally compact (12 columns). Reuse exact
   # primary-cohort demographics for shared participants; add-back survey
   # demographics are NOT present in this approved report source, so record NA.
   v[[field]]<-if(source_col%in%names(primary))
     primary[[source_col]][match(ids,primary_ids)] else rep(NA_character_,length(ids))
  }else v[[field]]<-d[[source_col]]
  v[[field]]<-as.character(v[[field]])
  v[[field]][is.na(v[[field]]) | trimws(v[[field]])%in%c('','Missing','Prefer not to answer','NA')]<-NA_character_
  if(field=='age'){
   v[[field]]<-suppressWarnings(as.numeric(v[[field]]))
   v[[field]][!is.finite(v[[field]]) | v[[field]]<18 | v[[field]]>110]<-NA_real_
  }
 }
 for(i in seq_len(nrow(outcome_specs))){
  metric<-outcome_specs$metric[[i]];lab<-outcome_specs$label[[i]]
  if(metric%in%c('mean_intended_pumps','earnings_dollars','explosions','mean_actual_pumps','intended_pumps_sd')){
   ygray<-as.numeric(d[[paste0('Gray: ',lab)]])
   yred<-as.numeric(d[[paste0('Red: ',lab)]])
  } else {
   ygray<-as.numeric(explore_df[[paste0('gray_',metric)]][match(ids,explore_df$participant_id)])
   yred<-as.numeric(explore_df[[paste0('red_',metric)]][match(ids,explore_df$participant_id)])
  }
  v[[paste0('gray_',metric)]]<-ygray;v[[paste0('red_',metric)]]<-yred
  v[[paste0('red_minus_gray_',metric)]]<-yred-ygray
 }
 v
}
cohorts<-list(Primary=make_data(primary,'Primary'),Sensitivity=make_data(sensitivity,'Sensitivity'))

# Reader-facing within-subgroup paired comparisons, separate from the
# between-group demographic association tests. Never run independent-samples
# t tests on two observations from the same participant.
subgroup_paired<-function(gray,red,minimum){
 ok<-is.finite(gray)&is.finite(red)
 gray<-as.numeric(gray[ok]);red<-as.numeric(red[ok]);delta<-red-gray
 n<-length(delta)
 ans<-list(n=n,gray_mean=if(n)mean(gray)else NA_real_,
  gray_sd=if(n>1)stats::sd(gray)else NA_real_,
  red_mean=if(n)mean(red)else NA_real_,
  red_sd=if(n>1)stats::sd(red)else NA_real_,
  mean_difference=if(n)mean(delta)else NA_real_,
  difference_sd=if(n>1)stats::sd(delta)else NA_real_,
  ci_lower=NA_real_,ci_upper=NA_real_,cohens_dz=NA_real_,t=NA_real_,df=NA_real_,
  p_two_sided=NA_real_,status='')
 if(n<minimum){ans$status<-'descriptive_only_small_n';return(ans)}
 if(!is.finite(stats::sd(delta))||stats::sd(delta)<1e-10){
  ans$status<-'paired_differences_essentially_constant';return(ans)
 }
 fit<-tryCatch(stats::t.test(delta,mu=0,alternative='two.sided',conf.level=.95),error=function(e)NULL)
 if(is.null(fit)){ans$status<-'paired_t_not_estimable';return(ans)}
 ans$ci_lower<-fit$conf.int[[1]];ans$ci_upper<-fit$conf.int[[2]]
 ans$cohens_dz<-mean(delta)/stats::sd(delta)
 ans$t<-unname(fit$statistic);ans$df<-unname(fit$parameter)
 ans$p_two_sided<-fit$p.value;ans$status<-'estimated'
 ans
}

# Only a reporting convenience grouping; age itself remains continuous for
# Pearson correlations. Do NOT claim these are validated/reviewed age bins.
age_bin<-function(age){
 a<-suppressWarnings(as.numeric(age))
 ifelse(!is.finite(a),NA_character_,ifelse(a<25,'18-24 years',ifelse(a<35,'25-34 years','35+ years')))
}

# Only one primary inferential column per demographic/outcome. Numeric = Pearson;
# binary = point-biserial; categorical >=3 groups = eta^2, F p when cells support it.
test_assoc<-function(x,y,method,min_cell){
 keep<-is.finite(y) & !is.na(x)
 x<-x[keep];y<-y[keep];n<-length(y)
 empty<-list(n_complete=n,levels=NA_integer_,statistic=NA_real_,p=NA_real_,
  statistic_type=method,category_0='',category_1='',warning='')
 if(n<5 || !is.finite(stats::sd(y)) || stats::sd(y)<1e-10){empty$warning<-'too_few_or_constant_outcome';return(empty)}
 if(method=='numeric'){
  xx<-as.numeric(x);ok<-is.finite(xx);xx<-xx[ok];yy<-y[ok];empty$n_complete<-length(xx)
  if(length(xx)<5 || length(unique(xx))<3L || stats::sd(xx)<1e-10){empty$warning<-'too_few_or_constant_predictor';return(empty)}
  ct<-suppressWarnings(stats::cor.test(xx,yy,method='pearson'))
  empty$statistic<-unname(ct$estimate);empty$p<-ct$p.value;empty$statistic_type<-'Pearson r'
  return(empty)
 }
 f<-factor(as.character(x));counts<-table(f);empty$levels<-nlevels(f)
 if(nlevels(f)<2L){empty$warning<-'single_category';return(empty)}
 if(nlevels(f)==2L){
  xx<-as.numeric(f)-1L
  empty$category_0<-levels(f)[[1]];empty$category_1<-levels(f)[[2]]
  empty$statistic_type<-'Point-biserial r (level 1 vs 0)'
  empty$statistic<-unname(stats::cor(xx,y))
  if(min(counts)<min_cell){empty$warning<-'small_category_n; descriptive_only';return(empty)}
  empty$p<-suppressWarnings(stats::cor.test(xx,y,method='pearson')$p.value)
  return(empty)
 }
 means<-tapply(y,f,mean);ssbetween<-sum(as.numeric(counts)*(means-mean(y))^2)
 empty$statistic_type<-'Eta squared (nominal categories)';empty$statistic<-ssbetween/sum((y-mean(y))^2)
 if(min(counts)<min_cell || (n-nlevels(f))<2){empty$warning<-'small_category_n; descriptive_only';return(empty)}
 empty$p<-stats::anova(stats::lm(y~f))$`Pr(>F)`[[1]]
 empty
}

# For researcher comparisons, examine difference scores (red - gray), and
# condition-order adjustment. Freedman-Lane residual-permutation F gives
# an exploratory order-adjusted check without a normality claim.
researcher_test<-function(y,group,order,permutations,minimum){
 keep<-is.finite(y)&!is.na(group)&!is.na(order)&nzchar(as.character(group))
 y<-as.numeric(y[keep]);group<-factor(group[keep]);order<-factor(order[keep])
 n<-length(y);sz<-table(group);empty<-list(n=n,groups=nlevels(group),smallest_group=if(length(sz))min(sz) else 0,
  eta_squared=NA_real_,partial_eta2_order_adjusted=NA_real_,F_order_adjusted=NA_real_,
  p_parametric_order_adjusted=NA_real_,p_permutation_order_adjusted=NA_real_,warning='')
 if(n<8 || nlevels(group)<2 || !is.finite(stats::sd(y)) || stats::sd(y)<1e-10){empty$warning<-'insufficient_groups_or_variation';return(empty)}
 means<-tapply(y,group,mean);empty$eta_squared<-sum(as.numeric(sz)*(means-mean(y))^2)/sum((y-mean(y))^2)
 if(min(sz)<minimum){empty$warning<-'small_researcher_cell; descriptive_only';return(empty)}
 m0<-stats::model.matrix(~order);m1<-stats::model.matrix(~order+group)
 qr0<-qr(m0);qr1<-qr(m1);df1<-qr1$rank-qr0$rank;df2<-n-qr1$rank
 if(df1<1||df2<3){empty$warning<-'researcher_and_order_not_separately_estimable';return(empty)}
 ftest<-function(yy){
  rss0<-sum(qr.resid(qr0,yy)^2);rss1<-sum(qr.resid(qr1,yy)^2)
  if(rss1<=1e-12)return(Inf)
  max(0,(rss0-rss1)/df1)/(rss1/df2)
 }
 obs<-ftest(y);empty$F_order_adjusted<-obs
 rss0<-sum(qr.resid(qr0,y)^2);rss1<-sum(qr.resid(qr1,y)^2)
 empty$partial_eta2_order_adjusted<-max(0,rss0-rss1)/rss0
 empty$p_parametric_order_adjusted<-stats::pf(obs,df1,df2,lower.tail=FALSE)
 fitted0<-as.numeric(qr.fitted(qr0,y));residual0<-as.numeric(qr.resid(qr0,y))
 perm<-replicate(permutations,ftest(fitted0+sample(residual0,length(residual0),replace=FALSE)))
 empty$p_permutation_order_adjusted<-(1+sum(perm>=obs))/(permutations+1)
 empty
}

render_audit<-function(){
parent<-dirname(output);dir.create(parent,recursive=TRUE,showWarnings=FALSE)
assert(!file.exists(output) && !dir.exists(output),'Requested build folder already exists; use a fresh version/timestamp')
stage<-tempfile('AssociationAudit_stage_',tmpdir=parent);dir.create(stage)
on.exit(unlink(stage,recursive=TRUE,force=TRUE),add=TRUE)
index<-list()
put<-function(dat,name,meaning,preserve_schema=FALSE){
 assert(is.data.frame(dat) && nrow(dat)>0 && ncol(dat)>0,paste('Empty output not allowed:',name))
 # Reader-facing interface tables must retain headers even when all values are missing.
 # Optional technical tables retain the historical compact export behavior.
 if(!preserve_schema){
  keep<-vapply(dat,function(z)any(!is.na(z)&nzchar(trimws(as.character(z)))),logical(1))
  dat<-dat[,keep,drop=FALSE]
 }
 f<-file.path(stage,name);dir.create(dirname(f),recursive=TRUE,showWarnings=FALSE)
 utils::write.csv(dat,f,row.names=FALSE,na='')
 index[[length(index)+1L]]<<-data.frame(file=name,kind='table',rows=nrow(dat),columns=ncol(dat),description=meaning)
}
add_figure<-function(g,name,w,h,meaning){
 file<-file.path(stage,name);dir.create(dirname(file),recursive=TRUE,showWarnings=FALSE)
 ggplot2::ggsave(file,g,width=w,height=h,dpi=220,limitsize=TRUE)
 index[[length(index)+1L]]<<-data.frame(file=name,kind='figure',rows=NA_integer_,columns=NA_integer_,description=meaning)
}

assoc_rows<-list(); group_rows<-list(); researcher_rows<-list(); research_tests<-list(); pairs<-list(); mapping_rows<-list(); subgroup_rows<-list()
for(cohort in names(cohorts)){
 d<-cohorts[[cohort]]; n<-nrow(d);cohort_map<-d[,c('participant_id','researcher','condition_order','assignment_quality',pred_names),drop=FALSE]
 mapping_rows[[cohort]]<-cohort_map
 for(predictor in pred_names){
  xx<-d[[predictor]];typ<-if(predictor=='age')'numeric' else 'categorical'
  for(i in seq_len(nrow(outcome_specs))){
   metric<-outcome_specs$metric[[i]];family<-outcome_specs$family[[i]]
   for(form in forms){
    column<-paste0(form,'_',metric);yy<-as.numeric(d[[column]])
    a<-test_assoc(xx,yy,typ,conf_min)
    assoc_rows[[length(assoc_rows)+1L]]<-data.frame(cohort=cohort,predictor=predictor,
     outcome_family=family,outcome=metric,outcome_form=form,n_complete=a$n_complete,
     n_categories=a$levels,measure=a$statistic_type,effect_estimate=a$statistic,
     reference_level=a$category_0,comparison_level=a$category_1,p_unadjusted=a$p,warning=a$warning)
    if(typ=='categorical'){
     valid<-!is.na(xx)&is.finite(yy)
     if(any(valid))for(g in unique(as.character(xx[valid]))){
      u<-yy[valid & as.character(xx)==g]
      group_rows[[length(group_rows)+1L]]<-data.frame(cohort=cohort,predictor=predictor,category=g,
        outcome_family=family,outcome=metric,outcome_form=form,n=length(u),mean=mean(u),sd=if(length(u)>1)stats::sd(u)else NA_real_)
     }
    }
   }
  }
 }
 # Every subgroup gets GRAY and RED means/SDs and a within-person
 # paired t-test when estimable. Missing demographic data never form an
 # inferential group. Source demographic categories are not re-coded here.
 for(predictor in c(setdiff(pred_names,'age'),if('age'%in%pred_names)'age_band')){
  x<-if(predictor=='age_band')age_bin(d$age)else as.character(d[[predictor]])
  categories<-sort(unique(x[!is.na(x)&nzchar(trimws(x))]))
  for(category in categories){
   ii<-which(!is.na(x)&x==category)
   for(j in seq_len(nrow(outcome_specs))){
    metric<-outcome_specs$metric[[j]]
    estimate<-subgroup_paired(as.numeric(d[[paste0('gray_',metric)]][ii]),
      as.numeric(d[[paste0('red_',metric)]][ii]),conf_min)
    subgroup_rows[[length(subgroup_rows)+1L]]<-data.frame(
      cohort=cohort,predictor=predictor,category=category,
      outcome_family=outcome_specs$family[[j]],outcome=metric,
      n=estimate$n,gray_mean=estimate$gray_mean,gray_sd=estimate$gray_sd,
      red_mean=estimate$red_mean,red_sd=estimate$red_sd,
      mean_red_minus_gray=estimate$mean_difference,difference_sd=estimate$difference_sd,
      ci95_lower=estimate$ci_lower,ci95_upper=estimate$ci_upper,
      cohens_dz=estimate$cohens_dz,t=estimate$t,df=estimate$df,
      p_two_sided=estimate$p_two_sided,test_status=estimate$status,
      stringsAsFactors=FALSE)
   }
  }
 }
 for(metric in outcome_specs$metric){
  yy<-as.numeric(d[[paste0('red_minus_gray_',metric)]])
  rr<-researcher_test(yy,d$researcher,d$condition_order,reps,conf_min)
  research_tests[[length(research_tests)+1L]]<-data.frame(cohort=cohort,outcome_family=outcome_specs$family[match(metric,outcome_specs$metric)],
    outcome=metric,n=rr$n,researchers=rr$groups,smallest_researcher_n=rr$smallest_group,
    unadjusted_eta_squared=rr$eta_squared,order_adjusted_partial_eta_squared=rr$partial_eta2_order_adjusted,
    F_order_adjusted=rr$F_order_adjusted,p_order_adjusted=rr$p_parametric_order_adjusted,
    p_permutation_order_adjusted=rr$p_permutation_order_adjusted,warning=rr$warning)
 }
 for(rname in sort(unique(d$researcher))){
  subset<-d[d$researcher==rname,,drop=FALSE];len<-nrow(subset)
  obj<-data.frame(cohort=cohort,researcher=rname,n=len,
     gray_then_red=sum(subset$condition_order=='Gray then Red'),
     red_then_gray=sum(subset$condition_order=='Red then Gray'),
     n_identity_note=sum(subset$assignment_quality!='No identity-repair note'),
     mean_age=if(all(is.na(subset$age)))NA_real_ else mean(subset$age,na.rm=TRUE),
     stringsAsFactors=FALSE)
  researcher_rows[[length(researcher_rows)+1L]]<-obj
  for(i in seq_len(nrow(outcome_specs))){
   name<-outcome_specs$metric[[i]];x<-subset[[paste0('red_minus_gray_',name)]]
   x<-as.numeric(x[is.finite(x)])
   if(!length(x))next
   fit<-subgroup_paired(as.numeric(subset[[paste0('gray_',name)]]),
                         as.numeric(subset[[paste0('red_',name)]]),conf_min)
   ci<-c(fit$ci_lower,fit$ci_upper)
   pairs[[length(pairs)+1L]]<-data.frame(cohort=cohort,researcher=rname,
    outcome_family=outcome_specs$family[[i]],outcome=name,n=length(x),
    mean_red_minus_gray=mean(x),sd=if(length(x)>1)stats::sd(x) else NA_real_,
    gray_mean=fit$gray_mean,gray_sd=fit$gray_sd,red_mean=fit$red_mean,red_sd=fit$red_sd,
    ci_lower=ci[[1]],ci_upper=ci[[2]],paired_p_two_sided=fit$p_two_sided,
    paired_test_status=fit$status)
  }
 }
}
assoc<-do.call(rbind,assoc_rows);research_t<-do.call(rbind,research_tests)
assoc$p_BH<-rep(NA_real_,nrow(assoc));research_t$p_BH_permutation<-rep(NA_real_,nrow(research_t))
# Correct for exploratory multiplicity across all tested predictors/outcomes in each cohort.
for(cohort in unique(assoc$cohort)){
 hit<-which(assoc$cohort==cohort & is.finite(assoc$p_unadjusted))
 assoc$p_BH[hit]<-stats::p.adjust(assoc$p_unadjusted[hit],method='BH')
}
for(cohort in unique(research_t$cohort)){
 hit<-which(research_t$cohort==cohort & is.finite(research_t$p_permutation_order_adjusted))
 research_t$p_BH_permutation[hit]<-stats::p.adjust(research_t$p_permutation_order_adjusted[hit],method='BH')
}
# Make the primary statistical questions answerable without joining files.
# 1. Is a demographic associated with a condition effect?
# 2. Within each demographic subgroup, is the red-gray difference estimable?
# A subgroup's within-person p is NOT a between-subgroup interaction p.
subgroups<-if(length(subgroup_rows))do.call(rbind,subgroup_rows)else data.frame()
assert(nrow(subgroups)>0,'No demographic subgroups available for reader-facing table')
subgroups$p_BH_within_cohort<-rep(NA_real_,nrow(subgroups))
for(cohort in unique(subgroups$cohort)){
 hit<-which(subgroups$cohort==cohort & is.finite(subgroups$p_two_sided))
 subgroups$p_BH_within_cohort[hit]<-stats::p.adjust(subgroups$p_two_sided[hit],'BH')
}
subgroups$nominal_p_below_0_05<-ifelse(is.finite(subgroups$p_two_sided),
 ifelse(subgroups$p_two_sided<.05,'yes','no'),'not_tested')
subgroups$BH_p_below_0_05<-ifelse(is.finite(subgroups$p_BH_within_cohort),
 ifelse(subgroups$p_BH_within_cohort<.05,'yes','no'),'not_tested')
assoc$nominal_p_below_0_05<-ifelse(is.finite(assoc$p_unadjusted),
 ifelse(assoc$p_unadjusted<.05,'yes','no'),'not_tested')
assoc$BH_p_below_0_05<-ifelse(is.finite(assoc$p_BH),
 ifelse(assoc$p_BH<.05,'yes','no'),'not_tested')
# Readable association table keeps every configured outcome, including rows
# where the test was withheld because of sparse demographics.
association_overview<-data.frame(cohort=assoc$cohort,predictor=assoc$predictor,
 outcome_family=assoc$outcome_family,outcome=assoc$outcome,
 n=assoc$n_complete,measure=assoc$measure,effect=assoc$effect_estimate,
 p=assoc$p_unadjusted,p_BH=assoc$p_BH,
 nominal_significant=assoc$nominal_p_below_0_05,
 BH_significant=assoc$BH_p_below_0_05,
 reason_not_tested=assoc$warning,stringsAsFactors=FALSE)
put(association_overview,'01_Demographics/03_ASSOCIATION_START_HERE.csv',
 'Does the red-gray effect VARY WITH each demographic? One row per demographic/outcome, with raw and BH p',preserve_schema=TRUE)
put(subgroups,'01_Demographics/04_SUBGROUP_MEANS_AND_P.csv',
 'Within EACH subgroup: n, gray/red means and SDs, paired difference, CI, dz, two-sided p and BH; not an interaction test',preserve_schema=TRUE)
count_records<-list()
for(kind in c('Association between demographic and difference','Paired difference within demographic subgroup')){
 src<-if(kind=='Association between demographic and difference')assoc else subgroups
 raw<-if(kind=='Association between demographic and difference')src$p_unadjusted else src$p_two_sided
 adj<-if(kind=='Association between demographic and difference')src$p_BH else src$p_BH_within_cohort
 for(cohort in sort(unique(src$cohort)))for(family in c('Primary','Secondary','Exploratory')){
  ix<-which(src$cohort==cohort & src$outcome_family==family)
  count_records[[length(count_records)+1L]]<-data.frame(
   cohort=cohort,test_type=kind,outcome_family=family,
   comparisons_listed=length(ix),p_values_estimable=sum(is.finite(raw[ix])),
   nominal_p_below_0_05=sum(is.finite(raw[ix])&raw[ix]<.05),
   BH_p_below_0_05=sum(is.finite(adj[ix])&adj[ix]<.05),
   not_testable=sum(!is.finite(raw[ix])),stringsAsFactors=FALSE)
 }
}
counts<-do.call(rbind,count_records)
put(counts,'01_Demographics/05_HOW_MANY_TESTS_ARE_SIGNIFICANT.csv',
 'Exploratory counts of p<.05; separate nominal from within-cohort BH; no causal or confirmatory inference',preserve_schema=TRUE)
# Targeted predictor-level overview: quickly answers "Does age/gender/etc.
# correlate with ANY outcome?" while exposing false-positive multiplicity.
summary_rows<-list()
for(cohort in sort(unique(assoc$cohort)))for(predictor in pred_names){
 ix<-which(assoc$cohort==cohort & assoc$predictor==predictor)
 tested<-ix[is.finite(assoc$p_unadjusted[ix])]
 best<-if(length(tested))tested[which.min(assoc$p_unadjusted[tested])]else integer(0)
 summary_rows[[length(summary_rows)+1L]]<-data.frame(
  cohort=cohort,predictor=predictor,listed=length(ix),tested=length(tested),
  p_below_0_05=sum(assoc$p_unadjusted[tested]<.05),
  BH_below_0_05=sum(assoc$p_BH[tested]<.05,na.rm=TRUE),
  smallest_p=if(length(best))assoc$p_unadjusted[best]else NA_real_,
  smallest_p_outcome=if(length(best))assoc$outcome[best]else '',
  smallest_p_BH=if(length(best))assoc$p_BH[best]else NA_real_,
  note=if(!length(tested))'No estimable tests: inspect small or missing demographic cells'
       else 'Exploratory; count is NOT a probability of a real relationship',stringsAsFactors=FALSE)
}
put(do.call(rbind,summary_rows),'01_Demographics/06_DEMOGRAPHIC_ANY_ASSOCIATION.csv',
 'Per demographic: how many outcome associations testable, nominal/BH significant, and the strongest observed p',preserve_schema=TRUE)
put(do.call(rbind,mapping_rows),'01_Demographics/00_Inputs_And_Researcher_Mapping.csv',
 'PRIVATE corrected participant-level demographic fields and researcher mapping')
put(assoc,'01_Demographics/01_Demographic_Outcome_Associations.csv',
 'Pearson r for age, point-biserial r for binary groups, eta squared for nominal groups; BH within cohort')
if(length(group_rows))put(do.call(rbind,group_rows),'01_Demographics/02_Category_Means.csv',
 'Descriptive category mean and SD for every outcome; rare categories retained but p suppressed')
put(outcome_specs,'00_Outcome_Dictionary.csv','Primary / secondary / exploratory outcome definitions')
# Descriptive researcher demographic mix, revealing recruitment/assignment
# imbalance without attributing it causally to an experimenter.
mix<-list(); omit<-list()
for(cohort in names(cohorts)){
 d<-cohorts[[cohort]]
 for(rname in sort(unique(d$researcher))){
  r<-d[d$researcher==rname,,drop=FALSE]
  for(predictor in setdiff(pred_names,'age')){
   vals<-as.character(r[[predictor]]);vals[is.na(vals)]<-'Missing / not recorded'
   counts<-table(vals)
   for(category in names(counts))mix[[length(mix)+1L]]<-data.frame(cohort=cohort,researcher=rname,
    predictor=predictor,category=category,n=as.integer(counts[[category]]),researcher_n=nrow(r),
    share=as.integer(counts[[category]])/nrow(r))
  }
  if(nrow(d)-nrow(r)>=3L){
   for(metric in outcome_specs$metric){
    v<-as.numeric(d[[paste0('red_minus_gray_',metric)]][d$researcher!=rname])
    test<-if(length(v)>=3L && stats::sd(v)>1e-10)stats::t.test(v,mu=0,alternative='two.sided')else NULL
    omit[[length(omit)+1L]]<-data.frame(cohort=cohort,researcher_omitted=rname,
      outcome_family=outcome_specs$family[match(metric,outcome_specs$metric)],outcome=metric,
      retained_n=length(v),retained_difference=mean(v),
      retained_dz=if(length(v)>1 && stats::sd(v)>1e-10)mean(v)/stats::sd(v)else NA_real_,
      two_sided_p=if(is.null(test))NA_real_ else test$p.value)
   }
  }
 }
}
if(length(mix))put(do.call(rbind,mix),'03_Researcher_Audit/04_Demographic_Mix.csv',
 'Researcher-by-demographic recruitment composition; categories with n=1 retained descriptively')
if(length(omit))put(do.call(rbind,omit),'03_Researcher_Audit/05_Leave_One_Researcher_Out.csv',
 'Excludes all sessions associated with each researcher; not causal and not an exclusion recommendation')
# Does presentation order itself have evidence of nonrandom allocation by researcher?
set.seed(827164L)
for(cohort in names(cohorts)){
 d<-cohorts[[cohort]]
 tab<-table(d$researcher,d$condition_order)
 if(ncol(tab)>=2 && nrow(tab)>=2){
  ft<-suppressWarnings(stats::fisher.test(tab,simulate.p.value=TRUE,B=4999))
  put(data.frame(cohort=cohort,n=nrow(d),researcher_groups=nrow(tab),order_groups=ncol(tab),
    fisher_monte_carlo_p=ft$p.value,simulated_tables=4999L,
    note='Order balance by researcher, exploratory; small cells/strata may lack power'),
    file.path('03_Researcher_Audit',paste0('00_Order_Balance_',cohort,'.csv')),
    'Monte Carlo Fisher test of researcher by randomized condition-order allocation')
 }
}
put(do.call(rbind,researcher_rows),'03_Researcher_Audit/01_Enrollment_And_Order.csv',
 'Researcher sample sizes, presentation order allocation, identity note counts and average ages')
put(do.call(rbind,pairs),'03_Researcher_Audit/02_Outcome_Differences_By_Researcher.csv',
 'Descriptive within-person red-minus-gray differences by researcher with t confidence intervals',preserve_schema=TRUE)
put(research_t,'03_Researcher_Audit/03_Researcher_Heterogeneity_Tests.csv',
 'Researcher-by-color heterogeneity, adjusted for randomized color presentation order; exploratory')

# Associations among all configured core and exploratory outcome differences.
for(cohort in names(cohorts)){
 d<-cohorts[[cohort]];fields<-paste0('red_minus_gray_',outcome_specs$metric)
 rows<-list()
 for(i in seq_along(fields))for(j in seq_along(fields))if(i<j){
  x<-as.numeric(d[[fields[[i]]]]);y<-as.numeric(d[[fields[[j]]]])
  valid<-is.finite(x)&is.finite(y);x<-x[valid];y<-y[valid]
  if(length(x)>=5 && stats::sd(x)>1e-10 && stats::sd(y)>1e-10){
   pearson<-suppressWarnings(stats::cor.test(x,y,method='pearson'))
   spearman<-suppressWarnings(stats::cor.test(x,y,method='spearman',exact=FALSE))
   r<-unname(pearson$estimate);rho<-unname(spearman$estimate)
   p1<-pearson$p.value;p2<-spearman$p.value
  }else{r<-rho<-p1<-p2<-NA_real_}
  rows[[length(rows)+1L]]<-data.frame(cohort=cohort,outcome_1=outcome_specs$metric[[i]],
   outcome_2=outcome_specs$metric[[j]],n=length(x),pearson_r=r,pearson_p=p1,
   spearman_rho=rho,spearman_p=p2)
 }
 if(length(rows)){
  corr<-do.call(rbind,rows)
  corr$pearson_p_BH<-rep(NA_real_,nrow(corr))
  hit<-which(is.finite(corr$pearson_p));corr$pearson_p_BH[hit]<-stats::p.adjust(corr$pearson_p[hit],'BH')
  put(corr,file.path('02_Outcome_Correlations',paste0(cohort,'_Pairwise.csv')),
     'Pearson/Spearman correlation among within-person outcome differences, BH per cohort')
 }
}

# Compact figures for immediate reviewer inspection. No outside datasets or labels.
plot_rows<-do.call(rbind,pairs)
plot_primary<-plot_rows[plot_rows$cohort=='Primary'&plot_rows$outcome=='mean_intended_pumps',,drop=FALSE]
if(nrow(plot_primary)){
 fig<-ggplot2::ggplot(plot_primary,ggplot2::aes(x=mean_red_minus_gray,y=reorder(researcher,mean_red_minus_gray)))+
  ggplot2::geom_vline(xintercept=0,linetype='dotted',colour='#9B9B9B')+
  ggplot2::geom_segment(ggplot2::aes(x=ci_lower,xend=ci_upper,y=reorder(researcher,mean_red_minus_gray),yend=reorder(researcher,mean_red_minus_gray)),colour='#444C56',linewidth=.85)+
  ggplot2::geom_point(size=2.8,colour='#243D59')+
  ggplot2::labs(x='Mean intended pumps: red minus gray',y='Researcher (corrected initials)')+
  ggplot2::theme_minimal(base_size=12)
 add_figure(fig,'04_Figures/01_Primary_Effect_By_Researcher.png',7.4,4.7,
  'Descriptive researcher-specific mean paired differences, 95% t CI where estimable; NOT evidence of bias')
}
rplot<-do.call(rbind,researcher_rows);rplot<-rplot[rplot$cohort=='Primary',,drop=FALSE]
if(nrow(rplot)){
 ord<-rbind(data.frame(researcher=rplot$researcher,order='Gray then Red',n=rplot$gray_then_red),
  data.frame(researcher=rplot$researcher,order='Red then Gray',n=rplot$red_then_gray))
 fig<-ggplot2::ggplot(ord,ggplot2::aes(x=researcher,y=n,fill=order))+
  ggplot2::geom_col(width=.7)+ggplot2::scale_fill_manual(values=c('Gray then Red'='#858585','Red then Gray'='#B74E54'))+
  ggplot2::labs(x='Researcher',y='Number of participants',fill='Condition order')+
  ggplot2::theme_minimal(base_size=12)
 add_figure(fig,'04_Figures/02_Order_Balance_By_Researcher.png',7.4,4.6,
  'Balance of counterbalanced condition order across corrected researcher assignments')
}
if('age'%in%pred_names){
 d<-cohorts[['Primary']];d<-d[is.finite(d$age),,drop=FALSE]
 if(nrow(d)>4){
  fig<-ggplot2::ggplot(d,ggplot2::aes(x=age,y=red_minus_gray_mean_intended_pumps))+
   ggplot2::geom_hline(yintercept=0,linetype='dotted',colour='#B8B8B8')+
   ggplot2::geom_point(ggplot2::aes(shape=condition_order),size=2,colour='#354A61')+
   ggplot2::geom_smooth(method='lm',se=TRUE,colour='#3267A1',fill='#B9D4E9')+
   ggplot2::labs(x='Participant age (years)',y='Intended-pump difference: red - gray',shape='Order')+
   ggplot2::theme_minimal(base_size=11)
  add_figure(fig,'04_Figures/03_Age_And_Primary_Outcome.png',7.4,4.8,
   'Exploratory age association with the primary paired difference')
 }
}

readme<-c('BART ASSOCIATIONS AND RESEARCHER AUDIT — FRESH, PRIVATE BUILD','',
 paste('Run:',run_name),paste('Primary N:',nrow(primary),'| Sensitivity N:',nrow(sensitivity)),
 paste('Version:',get(config,'version','v58_19_8')),'',
 '01_Demographics/03_ASSOCIATION_START_HERE.csv: Does the red-gray effect VARY BY demographic? Pearson r / point-biserial r / eta squared, p and BH.',
 '01_Demographics/04_SUBGROUP_MEANS_AND_P.csv: Within each demographic subgroup, gray/red means and SD, paired t, CI, dz and p; NOT between-group p.',
 '01_Demographics/05_HOW_MANY_TESTS_ARE_SIGNIFICANT.csv: Tests eligible, raw p<.05 and BH-adjusted p<.05 separately.',
 '01_Demographics/06_DEMOGRAPHIC_ANY_ASSOCIATION.csv: one row per predictor with counts and strongest observed association.',
 '01_Demographics/: Every configured demographic predictor vs each primary, secondary and exploratory outcome.',
 '  Numeric age -> Pearson r; binary predictors -> point-biserial r with stated direction;',
 '  3+ unordered categories -> eta squared (NOT a fake Pearson correlation).',
 '  Rare categories are descriptive only when any group falls below minimum_n_for_p.',
 '02_Outcome_Correlations/: Pearson r and Spearman rho among within-person red-minus-gray outcomes.',
 '03_Researcher_Audit/: corrected researcher initials, allocation balance, descriptive effect differences,',
 '  order-adjusted researcher heterogeneity and reproducible residual-permutation checks.',
 '04_Figures/: researcher effect ranges, condition-order distribution, age vs primary difference.','',
 'CAUTION: Researcher associations CANNOT show actual experimenter bias or misconduct.',
 'Recruitment, location, participant characteristics and device may confound researcher comparisons.',
 'Researcher identifiers are normalized to uppercase with punctuation removed.',
 'Any record carrying a researcher/identity repair note is flagged for manual review, not treated as confirmed misassignment.',
 'Small, sparse cells are explicitly flagged. Tests are exploratory; BH q values account for multiplicity.',
 'Sensitivity add-back survey demographics are unavailable in the compact approved export; missing values are explicit.',
 'Original review and analysis outputs are unchanged. This folder is private, not anonymized/public.',
 'Decision-time measures include time reviewing on-screen help/instructions; not pure cognitive reaction time.',
 'Study source may still be tagged PROVISIONAL / SYNTHETIC; this audit does not alter inference status.',
 paste('Source report:',private),paste('Config:',cfg_path))
writeLines(readme,file.path(stage,'START_HERE.txt'),useBytes=TRUE)
index_df<-do.call(rbind,index);index_df<-index_df[order(index_df$file),,drop=FALSE]
utils::write.csv(index_df,file.path(stage,'00_FILE_INDEX.csv'),row.names=FALSE,na='')
assert(all(file.exists(file.path(stage,index_df$file))),'File index includes missing outputs')
assert(all(file.info(file.path(stage,index_df$file))$size>0),'File index includes empty outputs')
if(!file.rename(stage,output))stop('Could not publish fresh audit output; old analysis untouched',call.=FALSE)
cat('ASSOCIATION AUDIT COMPLETE: ',nrow(index_df),' indexed files; primary N=',nrow(primary),
 '; sensitivity N=',nrow(sensitivity),'; researchers=',length(unique(relevant$researcher)),
 '; demographic tests=',nrow(assoc),'; group tests=',nrow(research_t),'\n',sep='')
cat('FRESH OUTPUT: ',output,'\n',sep='')

}
render_audit()
