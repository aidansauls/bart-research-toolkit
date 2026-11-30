#!/usr/bin/env Rscript
# Post-analysis reporting ONLY. Reads approved, already-generated sources.
# Produces a small, analysis-facing view; never modifies source or approvals.
options(stringsAsFactors=FALSE)
a<-commandArgs(trailingOnly=TRUE)
if(length(a)!=3L)stop('Usage: Rscript Build-ReadableReport.R <run-output> <private-report> <report_view.yml>',call.=FALSE)
out<-normalizePath(a[[1]],mustWork=TRUE)
src<-normalizePath(a[[2]],mustWork=TRUE)
conf<-normalizePath(a[[3]],mustWork=TRUE)
for(p in c('yaml','ggplot2'))if(!requireNamespace(p,quietly=TRUE))stop('Missing R package: ',p,call.=FALSE)
settings<-yaml::read_yaml(conf)$readable_report
if(is.null(settings) || !isTRUE(settings$enabled)){message('Reader-facing report is disabled.');quit(status=0)}
val<-function(v,default)if(is.null(v))default else v
assert<-function(ok,msg)if(!isTRUE(ok))stop(msg,call.=FALSE)
source_file<-function(...)file.path(src,...)
read_csv<-function(f,required=TRUE){
 if(!file.exists(f)){
  if(required)stop('Missing report source: ',f,call.=FALSE)
  return(NULL)
 }
 utils::read.csv(f,check.names=FALSE,stringsAsFactors=FALSE,fileEncoding='UTF-8-BOM')
}
processed<-source_file('03_Processed')
p<-read_csv(file.path(processed,'Primary_Participant_Summaries.csv'))
ss<-list.files(processed,pattern='^Sensitivity_.*_Participant_Summaries\\.csv$',full.names=TRUE)
assert(length(ss)==1L,'Exactly one sensitivity cohort summary required; do not guess the correct group.')
s<-read_csv(ss[[1]])
metrics<-c('Mean intended pumps','Earnings ($)','Explosions','Mean actual pumps','Intended-pump SD')
fields<-c('mean_intended_pumps','earnings_dollars','explosions','mean_actual_pumps','intended_pumps_sd')
needed<-c('Participant ID','Condition order',unlist(lapply(c('Gray','Red'),function(col)paste0(col,': ',metrics))))
for(d in list(p,s)){
 assert(all(needed%in%names(d)),paste('Missing expected columns:',paste(setdiff(needed,names(d)),collapse=', ')))
 assert(!anyDuplicated(as.character(d[['Participant ID']])),'Participant ID duplicated in a cohort')
 for(f in needed[-(1:2)])assert(all(is.finite(suppressWarnings(as.numeric(d[[f]])))),paste('Invalid outcome values:',f))
}
key<-function(d)as.character(d[['Participant ID']])
assert(all(key(p)%in%key(s)),'Primary members not all present in sensitivity cohort')
for(f in needed[-(1:2)])assert(isTRUE(all.equal(as.numeric(p[[f]]),as.numeric(s[[f]][match(key(p),key(s))]),
 tolerance=1e-9,check.attributes=FALSE)),paste('Primary and sensitivity disagree on participant:',f))
assert(nrow(p)>=3 && nrow(s)>=nrow(p),'Insufficient observations for the configured report')
# Empty columns are never written; all reading-facing datasets have clear roles.
nonempty<-function(d){
 keep<-vapply(d,function(x)any(!is.na(x) & nzchar(trimws(as.character(x)))),logical(1))
 d[,keep,drop=FALSE]
}
write_tbl<-function(d,rel,stage,preserve_schema=FALSE){
 if(!preserve_schema)d<-nonempty(d)
 assert(ncol(d)>0 && nrow(d)>0,paste('Refusing to emit empty table:',rel))
 dest<-file.path(stage,rel);dir.create(dirname(dest),recursive=TRUE,showWarnings=FALSE)
 utils::write.csv(d,dest,row.names=FALSE,na='')
 data.frame(file=rel,rows=nrow(d),columns=ncol(d),stringsAsFactors=FALSE)
}
# Verification source: prefer full verified balloon inventory (including
# add-back cases), use only the already-approved corrected participant IDs.
# A missing verification workbook is NOT permission to invent sensitivity RT.
trial_src<-source_file('02_Preprocessed','Balloon_Trials_Long.csv')
wb<-source_file('01_Verification','00_Verification_Master.xlsx')
rt_source<-'No decision-time source available'
trials<-NULL
if(file.exists(wb) && requireNamespace('readxl',quietly=TRUE)){
 vb<-as.data.frame(readxl::read_excel(wb,sheet='Verified_Balloons'),stringsAsFactors=FALSE)
 fd<-as.data.frame(readxl::read_excel(wb,sheet='Final_Decisions'),stringsAsFactors=FALSE)
 assert(all(c('source_row','condition','trial','decision_ms','period','overall_exposure')%in%names(vb)),
        'Verification workbook missing expected verified balloon fields')
 assert(all(c('source_row','final_participant_id')%in%names(fd)),
        'Verification workbook missing approved corrected participant ID map')
 assert(!anyDuplicated(fd$source_row),'Final ID map has duplicate source rows')
 ix<-match(as.character(vb$source_row),as.character(fd$source_row))
 ids<-as.character(fd$final_participant_id[ix])
 good<-!is.na(ix) & !is.na(ids) & ids%in%key(s)
 trials<-data.frame(participant_id=ids[good],condition=tolower(as.character(vb$condition[good])),
  trial=as.integer(vb$trial[good]),period=as.integer(vb$period[good]),
  overall_exposure=as.integer(vb$overall_exposure[good]),
  decision_ms=as.numeric(vb$decision_ms[good]),stringsAsFactors=FALSE)
 rt_source<-'Verified_Balloons + approved corrected ID crosswalk'
} else if(file.exists(trial_src)){
 td<-read_csv(trial_src)
 assert(all(c('Participant ID','condition','trial','decision ms')%in%names(td)),'Primary long-format trials lack RT fields')
 rt_source<-'Primary long-format trials'
 trials<-data.frame(participant_id=as.character(td[['Participant ID']]),
  condition=tolower(as.character(td$condition)),trial=as.integer(td$trial),
  period=if('period'%in%names(td))as.integer(td$period) else NA_integer_,
  overall_exposure=if('overall exposure'%in%names(td))as.integer(td[['overall exposure']]) else NA_integer_,
  decision_ms=suppressWarnings(as.numeric(td[['decision ms']])),stringsAsFactors=FALSE)
}
# Additional safety: source rows must represent actual conditions and trial keys.
if(!is.null(trials)){
 trials<-trials[trials$participant_id%in%key(s),,drop=FALSE]
 assert(nrow(trials)>0,'No RT records for approved cohort')
 assert(all(trials$condition%in%c('gray','red')),'RT input has unexpected condition labels')
 assert(!anyDuplicated(paste(trials$participant_id,trials$condition,trials$trial,sep='|')),
        'Duplicate corrected participant / color / trial in RT inputs')
 assert(all(trials$trial>=1 & is.finite(trials$trial)),'RT input contains invalid trial indices')
}
rt_config<-val(settings$reaction_time,list())
warn_low<-as.numeric(val(rt_config$fast_warning_ms,250))
warn_high<-as.numeric(val(rt_config$slow_warning_ms,60000))
assert(length(warn_low)==1L && length(warn_high)==1L && is.finite(warn_low) && is.finite(warn_high) &&
 warn_low>=0 && warn_high>warn_low,'Invalid reaction-time warning thresholds')
# Compute availability flags BEFORE asking whether cohort RT coverage exists.
# v58.19.5 checked trials$usable while that column did not exist,
# silently omitting sensitivity means/medians and their plots from a complete run.
if(!is.null(trials)){
 trials$decision_seconds<-trials$decision_ms/1000
 trials$rt_flag<-ifelse(is.na(trials$decision_ms),'missing',
   ifelse(trials$decision_ms<=0,'non_positive',
   ifelse(trials$decision_ms<warn_low,'short_warning',ifelse(trials$decision_ms>warn_high,'long_warning','ok'))))
 trials$usable<-is.finite(trials$decision_ms) & trials$decision_ms>0
}
rt_complete_for<-function(ids){
 if(is.null(trials))return(FALSE)
 assert('usable'%in%names(trials),'RT availability column was not initialized')
 all(vapply(ids,function(id)all(vapply(c('gray','red'),function(col)
  any(trials$participant_id==id & trials$condition==col & trials$usable),logical(1))),logical(1)))
}
rt_full<-rt_complete_for(key(s))
rt_primary<-rt_complete_for(key(p))
# Build compact participant summaries, with the same schema for both cohorts.
compact<-function(d){
 ans<-data.frame(participant_id=as.character(d[['Participant ID']]),
  condition_order=as.character(d[['Condition order']]),stringsAsFactors=FALSE)
 for(i in seq_along(metrics)){
  m<-metrics[[i]];nm<-fields[[i]]
  gray<-as.numeric(d[[paste0('Gray: ',m)]]);red<-as.numeric(d[[paste0('Red: ',m)]])
  ans[[paste0('gray_',nm)]]<-gray;ans[[paste0('red_',nm)]]<-red
  ans[[paste0('red_minus_gray_',nm)]]<-red-gray
 }
 ans[order(ans$participant_id),,drop=FALSE]
}
primary_processed<-compact(p);sens_processed<-compact(s)
if(rt_full){
 # Participant-level decision-time means and medians, computed from verified trials.
 rtagg<-function(id){
  z<-trials[trials$participant_id==id & trials$usable,,drop=FALSE]
  get<-function(color,fun){x<-z$decision_seconds[z$condition==color];if(length(x))fun(x)else NA_real_}
  c(gray_mean_rt_s=get('gray',mean),red_mean_rt_s=get('red',mean),
    gray_median_rt_s=get('gray',stats::median),red_median_rt_s=get('red',stats::median))
 }
 rtvalues<-as.data.frame(t(vapply(key(s),rtagg,numeric(4))),stringsAsFactors=FALSE)
 rtvalues$participant_id<-key(s)
 add_rt<-function(d){
  r<-rtvalues[match(d$participant_id,rtvalues$participant_id),,drop=FALSE]
  for(nm in names(r)[names(r)!='participant_id'])d[[nm]]<-r[[nm]]
  d
 }
 primary_processed<-add_rt(primary_processed);sens_processed<-add_rt(sens_processed)
}
# Keep an external technical archive completely untouched. Output a fresh,
# small reader-facing folder built in a staging directory first.
publish_report<-function(){
stage<-tempfile('BART_Readable_Stage_',tmpdir=out)
dir.create(stage,recursive=TRUE,showWarnings=FALSE)
dir.create(file.path(stage,'05_Exploratory','Reaction_Time'),recursive=TRUE,showWarnings=FALSE)
on.exit(unlink(stage,recursive=TRUE,force=TRUE),add=TRUE)
rows<-list()
put<-function(d,rel,preserve_schema=FALSE){rows[[length(rows)+1L]]<<-write_tbl(d,rel,stage,preserve_schema)}
put(primary_processed,'02_Processed/Primary_Analysis_Ready.csv')
put(sens_processed,'02_Processed/Sensitivity_Analysis_Ready.csv')
# The older source tables contain a repeated PROVISIONAL status string. It is
# not a result and may render as mojibake when Excel guesses legacy encodings.
# Publish that source inference status ONCE, separately from numeric results.
result_paths<-c('04_Analysis/red_minus_gray/Primary/Outcome_Results.csv',
 file.path('04_Analysis','red_minus_gray',sub('_Participant_Summaries[.]csv$','',basename(ss[[1]])),'Outcome_Results.csv'))
assert(grepl('^Sensitivity_[A-Za-z0-9_-]+_Participant_Summaries[.]csv$',basename(ss[[1]])),'Invalid sensitivity summary name')
result_names<-c('Primary_Outcome_Tests.csv','Sensitivity_Outcome_Tests.csv')
source_statuses<-character()
dir_cfg<-val(settings$one_sided_primary,list(enabled=FALSE))
if(isTRUE(dir_cfg$enabled)){
 assert(identical(as.character(dir_cfg$outcome),'Mean intended pumps'),
   'Configured directional primary outcome must match the certified BART primary DV; refusing to silently use a secondary outcome')
 assert(as.character(dir_cfg$alternative)%in%c('less','greater'),
   'Directional primary alternative must be less or greater')
}
for(i in seq_along(result_paths)){
 result<-read_csv(source_file(result_paths[[i]]),required=TRUE)
 assert(nrow(result)>0,'Empty source outcome table')
 assert(all(c('outcome','t','df','Two-sided p','status')%in%names(result)),
   'Source outcome results missing required statistical/provenance columns')
 source_statuses<-unique(c(source_statuses,as.character(result$status)))
 result_cols<-c('outcome','N','Control mean','Treatment mean','Mean difference','95% CI lower','95% CI upper',
   "Cohen's dz","Hedges' gz",'t','df','Two-sided p','Bonferroni p')
 result<-result[,intersect(result_cols,names(result)),drop=FALSE]
 assert(!anyDuplicated(result$outcome),'Duplicated outcome in source results')
 # One-sided p is a supplemental directional calculation for the primary DV
 # only. Nonprimary rows are explicitly N/A. No p-value is halved indiscriminately:
 # use the signed t statistic and saved degrees of freedom.
 if(isTRUE(dir_cfg$enabled)){
   alt<-as.character(dir_cfg$alternative)
   chosen<-which(result$outcome==as.character(dir_cfg$outcome))
   assert(length(chosen)==1L,'Exactly one configured directional primary outcome required per cohort')
   tval<-suppressWarnings(as.numeric(result$t[[chosen]]))
   dval<-suppressWarnings(as.numeric(result$df[[chosen]]))
   twop<-suppressWarnings(as.numeric(result[['Two-sided p']][[chosen]]))
   assert(length(tval)==1L && is.finite(tval) && is.finite(dval) && dval>=1 &&
       is.finite(twop) && twop>=0 && twop<=1,'Invalid primary t/df/two-sided p in saved source table')
   expected2<-2*stats::pt(-abs(tval),df=dval)
   assert(abs(expected2-twop)<1e-6,'Saved two-sided primary p disagrees with t and df; refusing directional inference')
   onep<-if(alt=='less')stats::pt(tval,df=dval) else stats::pt(tval,df=dval,lower.tail=FALSE)
   # Readable text column because requested nonprimary entries are N/A.
   label<-if(alt=='less')'One-sided p (red < gray)' else 'One-sided p (red > gray)'
   result[[label]]<-rep('N/A',nrow(result))
   result[[label]][[chosen]]<-sprintf('%.12g',onep)
 }
 put(result,file.path('01_Results',result_names[[i]]))
}
# Explicitly retain the source's test/provisional designation; do not promote
# existing test-mode results into authorized research inference.
source_provisional<-any(grepl('PROVISIONAL|SYNTHETIC|TEST',source_statuses,ignore.case=TRUE))
status_lines<-c('RESULTS STATUS AND TEST DIRECTION',
  paste0('Saved result rows examined: ',length(result_paths),' cohort tables.'),
  if(source_provisional)'ATTENTION: The original analysis results are tagged PROVISIONAL / TEST-SYNTHETIC.' else
     'Source rows did not contain a provisional/test marker.',
  'This reader-facing report reproduces the saved numeric results and does not alter their inferential eligibility.',
  'The source analysis configuration used for this run must be verified before manuscript inference.',
  'For a saved run, inspect the run snapshot analysis.yml fields: sample_status, enable_inference, allow_provisional_tests.',
  'The repeated source status column is omitted from outcome tables and summarized here to avoid encoding issues.',
  'Both source two-sided p and Bonferroni p are preserved, without recalculation.',
  if(isTRUE(dir_cfg$enabled))paste('SUPPLEMENTAL directional p: ',dir_cfg$outcome,
    '| alternative: red - gray ',if(as.character(dir_cfg$alternative)=='less')'< 0' else '> 0',
    '| only the configured primary outcome gets a value, others N/A.') else
    'Directional p not requested; none calculated.',
  'The directional result is supplemental to, not a replacement for, the instructed two-sided primary test.')
writeLines(status_lines,file.path(stage,'01_Results','00_Analysis_Status.txt'),useBytes=TRUE)
rows[[length(rows)+1L]]<-data.frame(file='01_Results/00_Analysis_Status.txt',rows=NA_integer_,columns=NA_integer_)
# Native summary comparisons belong to VERIFICATION, never processed data.
native<-read_csv(source_file('06_Diagnostics','Tables','Native_Reconciliation.csv'),required=FALSE)
if(!is.null(native) && nrow(native)){
 assert(all(c('field','exported','reconstructed')%in%names(native)),'Malformed native reconciliation')
 ne<-suppressWarnings(as.numeric(native$exported));nc<-suppressWarnings(as.numeric(native$reconstructed))
 native$absolute_difference<-abs(ne-nc)
 native$interpretation<-ifelse(!is.finite(ne) | !is.finite(nc),'not_numeric',
  ifelse(native$absolute_difference<=1e-8,'exact',
  ifelse(native$absolute_difference<=.5000001,'within_half_unit_native_export',
  ifelse(grepl('SD',native$field,fixed=TRUE) & native$absolute_difference<=.525,
   'small_sd_precision_difference_check_method',
  ifelse(grepl('Red - Gray:|period2 minus period1',native$field) & native$absolute_difference<=1.01,
   'rounded_native_contrast_check_inputs','requires_manual_review')))))
 put(native,'03_Verification/Native_vs_Recomputed.csv')
 gr<-split(native,native$field)
 summarize<-function(d)data.frame(field=d$field[[1]],compared=nrow(d),
  exact=sum(d$interpretation=='exact'),within_half_unit=sum(d$interpretation=='within_half_unit_native_export'),
  small_sd_method_difference=sum(d$interpretation=='small_sd_precision_difference_check_method'),
  rounded_native_contrast=sum(d$interpretation=='rounded_native_contrast_check_inputs'),
  requires_review=sum(d$interpretation%in%c('requires_manual_review','not_numeric')),
  maximum_abs_difference=if(all(!is.finite(d$absolute_difference)))NA_real_ else max(d$absolute_difference,na.rm=TRUE))
 put(do.call(rbind,lapply(gr,summarize)),'03_Verification/Native_Comparison_Summary.csv')
}
for(src_name in c('Mechanical_Checks','Trial_Field_Missingness')){
 dat<-read_csv(source_file('06_Diagnostics','Tables',paste0(src_name,'.csv')),required=FALSE)
 if(!is.null(dat) && nrow(dat))put(dat,file.path('03_Verification',paste0(src_name,'.csv')))
}
# Demographic summaries are exploratory. Preserve reviewed categories and
# expose the source coding decisions separately from demographic statistics.
# Do not regenerate categories or override the approved review ledger here.
if(isTRUE(val(val(settings$demographics,list())$enabled,TRUE))){
 dem_sources<-list(
  '04_Demographics/01_Reviewed_Category_Counts.csv'=c('04_Analysis','Demographics','Reviewed_Category_Counts.csv'),
  '04_Demographics/02_Demographic_Counts.csv'=c('04_Analysis','Exploratory','Demographic_Counts.csv'),
  '04_Demographics/03_Age_Bands.csv'=c('04_Analysis','Exploratory','Age_Bands.csv'),
  '04_Demographics/04_Outcome_By_Demographic_Category.csv'=c('04_Analysis','Exploratory','Demographic_Condition_Effects.csv'),
  '04_Demographics/05_Demographic_Associations.csv'=c('04_Analysis','Exploratory','Demographic_Associations.csv'),
  '04_Demographics/06_Order_Adjusted_Exploratory.csv'=c('04_Analysis','Exploratory','Demographic_Order_Adjusted.csv'))
 found_dem<-character()
 for(rel in names(dem_sources)){
  d<-read_csv(do.call(source_file,as.list(dem_sources[[rel]])),required=FALSE)
  if(!is.null(d)&&nrow(d)>0){put(d,rel);found_dem<-c(found_dem,basename(rel))}
 }
 assert(length(found_dem)==length(dem_sources),
   'Enabled demographics report is missing source tables. Check the original report/ZIP, or disable demographics explicitly in report_view.yml.')
 # The verification workbook contains certified category coding decisions and
 # approved category memberships; expose both with source rows (PRIVATE ONLY).
 group_wb<-source_file('01_Verification','03_Demographic_Groupings.xlsx')
 if(file.exists(group_wb) && requireNamespace('readxl',quietly=TRUE)){
  sheets<-readxl::excel_sheets(group_wb)
  for(spec in list(c('Coding_Decisions','03_Verification/Demographic_Coding_Decisions.csv'),
                   c('Approved_Membership','03_Verification/Demographic_Approved_Membership.csv'))){
   if(spec[[1]]%in%sheets){
    dat<-as.data.frame(readxl::read_excel(group_wb,sheet=spec[[1]]),check.names=FALSE)
    if(nrow(dat)>0)put(dat,spec[[2]])
   }
  }
 }
 dem_readme<-c('DEMOGRAPHICS - EXPLORATORY / PRIMARY COHORT',
  '01_Reviewed_Category_Counts: approved free-text/category groupings and participant counts.',
  '02_Demographic_Counts: age/gender/education and other reported category counts.',
  '03_Age_Bands: sample distribution.',
  '04_Outcome_By_Demographic_Category: descriptive group differences for outcomes.',
  '05_Demographic_Associations: exploratory associations; p-values not confirmatory.',
  '06_Order_Adjusted_Exploratory: exploratory adjusted models; small cells can make estimates unstable.',
  'Original free text and approved category membership are in 03_Verification/, not processed metrics.',
  'Participants may appear in more than one educational/race category when multi-category coding is applied.',
  'Do not interpret many small-category tests as independent confirmatory hypotheses.',
  'The publication-ready demographics must be manually checked against the approved coding ledger.',
  if(length(found_dem))paste('Source tables found:',paste(found_dem,collapse=', ')) else
     'WARNING: No demographic source tables found in current report source.')
 dest<-file.path(stage,'04_Demographics','START_HERE.txt');dir.create(dirname(dest),recursive=TRUE,showWarnings=FALSE)
 writeLines(dem_readme,dest,useBytes=TRUE)
 rows[[length(rows)+1L]]<-data.frame(file='04_Demographics/START_HERE.txt',rows=NA_integer_,columns=NA_integer_)
}
# Correlations already computed by the main engine. Do not generate an
# unrequested new family of significance tests in this reporting layer.
if(isTRUE(val(val(settings$correlations,list())$enabled,TRUE))){
 correlations<-list(
  '05_Exploratory/Correlations/Outcome_Correlations.csv'=c('04_Analysis','Exploratory','Outcome_Correlations.csv'),
  '05_Exploratory/Correlations/Age_Correlations.csv'=c('04_Analysis','Exploratory','Age_Correlations.csv'))
 found_corr<-character()
 for(rel in names(correlations)){
  d<-read_csv(do.call(source_file,as.list(correlations[[rel]])),required=FALSE)
  if(!is.null(d)&&nrow(d)>0){put(d,rel);found_corr<-c(found_corr,basename(rel))}
 }
 assert(length(found_corr)==length(correlations),
   'Enabled correlations report is missing source tables. Check the original report/ZIP, or disable correlations explicitly in report_view.yml.')
 dest<-file.path(stage,'05_Exploratory','Correlations','START_HERE.txt')
 dir.create(dirname(dest),recursive=TRUE,showWarnings=FALSE)
 writeLines(c('CORRELATIONS - EXPLORATORY',
   'Outcome_Correlations: original R-computed Pearson r, Spearman rho and unadjusted p-values.',
   'Age_Correlations: continuous age versus condition outcomes, original R-computed coefficients.',
   'Correlations are associations, not causal tests of balloon color.',
   'Multiple exploratory tests, possible small cells and non-independence require careful interpretation.',
   'These tables preserve the source calculations; this reader does not add hypotheses or inferential corrections.',
   if(length(found_corr))paste('Found:',paste(found_corr,collapse=', ')) else
    'WARNING: Correlation source tables missing; inspect detailed analysis output.'),dest,useBytes=TRUE)
 rows[[length(rows)+1L]]<-data.frame(file='05_Exploratory/Correlations/START_HERE.txt',rows=NA_integer_,columns=NA_integer_)
}
if(!is.null(trials)){
 # Always preserve positive/negative/missing times as-is; flag rather than delete.
 trial_export<-trials[,c('participant_id','condition','trial','period','overall_exposure',
    'decision_ms','decision_seconds','rt_flag'),drop=FALSE]
 put(trial_export,'05_Exploratory/Reaction_Time/Decision_Times_By_Trial.csv')
 coverage<-do.call(rbind,lapply(list(Primary=key(p),Sensitivity=key(s)),function(ids){
  d<-trials[trials$participant_id%in%ids,,drop=FALSE]
  data.frame(participants_expected=length(ids),participants_with_trials=length(unique(d$participant_id)),
   trial_rows=nrow(d),valid=sum(d$usable),missing=sum(d$rt_flag=='missing'),
   non_positive=sum(d$rt_flag=='non_positive'),short_warning=sum(d$rt_flag=='short_warning'),
   long_warning=sum(d$rt_flag=='long_warning'),stringsAsFactors=FALSE)
 }))
 coverage$cohort<-c('Primary','Sensitivity')
 coverage$input_source<-rt_source
 put(coverage[,c('cohort','input_source','participants_expected','participants_with_trials','trial_rows',
  'valid','missing','non_positive','short_warning','long_warning')],
  '05_Exploratory/Reaction_Time/RT_Data_Quality.csv')
 # RT inferential summaries are EXPLORATORY and unadjusted, not part of five-DV family.
 participant_rt<-function(ids,cohort){
  d<-trials[trials$participant_id%in%ids & trials$usable,,drop=FALSE]
  by_id<-split(d,d$participant_id)
  form<-function(id){
   z<-by_id[[id]]
   if(is.null(z))return(NULL)
   one<-function(color){t<-z$decision_seconds[z$condition==color];
     c(n=length(t),mean=if(length(t))mean(t)else NA_real_,
        median=if(length(t))stats::median(t)else NA_real_)}
   x<-one('gray');y<-one('red')
   data.frame(cohort=cohort,participant_id=id,
    gray_n=unname(x['n']),red_n=unname(y['n']),
    gray_mean_s=unname(x['mean']),red_mean_s=unname(y['mean']),
    gray_median_s=unname(x['median']),red_median_s=unname(y['median']),
    stringsAsFactors=FALSE)
  }
  z<-lapply(ids,form);z<-Filter(Negate(is.null),z)
  if(length(z))do.call(rbind,z)else NULL
 }
 prt<-participant_rt(key(p),'Primary')
 srt<-if(rt_full)participant_rt(key(s),'Sensitivity')else NULL
 both<-Filter(Negate(is.null),list(prt,srt))
 if(length(both)){
  person_rt<-do.call(rbind,both)
  person_rt$red_minus_gray_mean_s<-person_rt$red_mean_s-person_rt$gray_mean_s
  person_rt$red_minus_gray_median_s<-person_rt$red_median_s-person_rt$gray_median_s
  put(person_rt,'05_Exploratory/Reaction_Time/RT_By_Participant.csv')
  compare<-function(d,method){
   x<-d[[paste0('red_',method,'_s')]]-d[[paste0('gray_',method,'_s')]]
   x<-x[is.finite(x)]
   n<-length(x);lo<-hi<-tstat<-pv<-NA_real_
   test_status<-'not_estimable_fewer_than_three_pairs'
   if(n>=3){
    spread<-stats::sd(x)
    # R's t.test raises 'data are essentially constant' when differences
    # have negligible variation relative to their mean. A user-level
    # contrast with zero variance has NO finite t-statistic or valid p;
    # retain descriptives and flag the inference as not estimable.
    effectively_constant<-!is.finite(spread) ||
      spread<=1e-10*max(1,abs(mean(x)))
    if(effectively_constant){
     test_status<-'not_estimable_essentially_constant_pairs'
    }else{
     tt<-tryCatch(stats::t.test(x,mu=0,alternative='two.sided',conf.level=.95),
       error=function(e){
        if(grepl('essentially constant',conditionMessage(e),fixed=TRUE))return(NULL)
        stop(e)
       })
     if(is.null(tt)){
      test_status<-'not_estimable_essentially_constant_pairs'
     }else{
      lo<-unname(tt$conf.int[1]);hi<-unname(tt$conf.int[2])
      tstat<-unname(tt$statistic);pv<-unname(tt$p.value)
      test_status<-'estimated'
     }
    }
   }
   data.frame(cohort=unique(d$cohort),measure=paste0(method,' decision time (s)'),
    n_paired=n,gray_mean_of_participants=mean(d[[paste0('gray_',method,'_s')]],na.rm=TRUE),
    red_mean_of_participants=mean(d[[paste0('red_',method,'_s')]],na.rm=TRUE),
    paired_red_minus_gray=mean(x),paired_ci_low=lo,paired_ci_high=hi,
    t=tstat,two_sided_p=pv,test_status=test_status,
    status='EXPLORATORY; unadjusted; not a preregistered outcome',stringsAsFactors=FALSE)
  }
  comparisons<-do.call(rbind,lapply(split(person_rt,person_rt$cohort),function(d)
    do.call(rbind,lapply(c('mean','median'),function(method)compare(d,method)))))
  put(comparisons,'05_Exploratory/Reaction_Time/RT_Exploratory_Condition_Comparison.csv',preserve_schema=TRUE)
  plot_rt<-function(d,cohort){
   w<-d[is.finite(d$gray_median_s) & is.finite(d$red_median_s),,drop=FALSE]
   if(nrow(w)<2)return(invisible(NULL))
   mean_line<-data.frame(x=c(1,2),y=c(mean(w$gray_median_s),mean(w$red_median_s)))
   gp<-ggplot2::ggplot()+
     ggplot2::geom_segment(data=w,ggplot2::aes(x=1,y=gray_median_s,xend=2,yend=red_median_s),
       colour='#636B74',alpha=.35,linewidth=.45)+
     ggplot2::geom_point(data=w,ggplot2::aes(x=1,y=gray_median_s),colour='#62666B',size=1.3,alpha=.7)+
     ggplot2::geom_point(data=w,ggplot2::aes(x=2,y=red_median_s),colour='#B74E54',size=1.3,alpha=.7)+
     ggplot2::geom_line(data=mean_line,ggplot2::aes(x=x,y=y),linewidth=1.25)+
     ggplot2::geom_point(data=mean_line,ggplot2::aes(x=x,y=y),size=3)+
     ggplot2::scale_x_continuous(breaks=1:2,labels=c('Gray','Red'))+
     ggplot2::labs(x=NULL,y='Median decision time per participant (s)')+
     ggplot2::theme_classic(base_size=12)+
     ggplot2::theme(panel.grid.major.y=ggplot2::element_line(colour='#E9E9E9',linewidth=.3))
   dest<-file.path(stage,'05_Exploratory','Reaction_Time',paste0('RT_Paired_Median_',cohort,'.png'))
   ggplot2::ggsave(dest,gp,width=7,height=5.2,dpi=180,limitsize=TRUE)
   rows[[length(rows)+1L]]<<-data.frame(file=paste0('05_Exploratory/Reaction_Time/RT_Paired_Median_',cohort,'.png'),
     rows=NA_integer_,columns=NA_integer_,stringsAsFactors=FALSE)
  }
  if(!is.null(prt))plot_rt(prt,'Primary')
  if(!is.null(srt))plot_rt(srt,'Sensitivity')
  trend<-trials[trials$participant_id%in%key(p) & trials$usable,,drop=FALSE]
  trend<-aggregate(trend$decision_seconds,list(condition=trend$condition,trial=trend$trial),
   FUN=function(x)c(mean=mean(x),median=stats::median(x),n=length(x)))
  vals<-as.data.frame(trend$x); names(vals)<-c('mean_s','median_s','n')
  trend<-cbind(trend[c('condition','trial')],vals)
  trend<-trend[order(trend$condition,trend$trial),,drop=FALSE]
  put(trend,'05_Exploratory/Reaction_Time/RT_Trial_Trend_Primary.csv')
  gp<-ggplot2::ggplot(trend,ggplot2::aes(x=trial,y=median_s,colour=condition))+
   ggplot2::geom_line(linewidth=.82)+ggplot2::geom_point(size=1.5)+
   ggplot2::scale_colour_manual(values=c(gray='#737B82',red='#B74E54'),breaks=c('gray','red'))+
   ggplot2::labs(x='Balloon position within color block',y='Median decision time (s)',colour='Condition')+
   ggplot2::theme_classic(base_size=12)+
   ggplot2::theme(panel.grid.major.y=ggplot2::element_line(colour='#E9E9E9',linewidth=.3))
  ggplot2::ggsave(file.path(stage,'05_Exploratory','Reaction_Time','RT_Trend_Primary.png'),gp,width=7.4,height=4.8,dpi=180)
  rows[[length(rows)+1L]]<-data.frame(file='05_Exploratory/Reaction_Time/RT_Trend_Primary.png',rows=NA_integer_,columns=NA_integer_)
 }
}
coverage_note<-if(rt_full)'Primary and sensitivity cohorts have observed decision-time trials.' else
 if(rt_primary)'Decision times cover primary participants only; sensitivity RT was NOT inferred.' else
 'Decision time source does not cover all primary participants; see RT_Data_Quality.csv.'
writeLines(c('REACTION TIME IS EXPLORATORY',
 'Decision time is measured from the target selection screen to confirmed Enter and includes help/instruction visits.',
 'It is NOT a pure motor or perceptual reaction-time measurement.',
 'No RT-based participant exclusions, winsorization or post hoc outlier removals are applied.',
 paste0('Warning flags: shorter than ',warn_low,' ms; longer than ',warn_high,' ms; these are NOT exclusion rules.'),
 coverage_note,
 'Condition comparisons use paired participant-level mean and median times and are NOT confirmatory.',
 'Study may contain period, order and sequential learning effects; interpret these descriptively.'),
 file.path(stage,'05_Exploratory','Reaction_Time','READ_ME_RT.txt'),useBytes=TRUE)
rows[[length(rows)+1L]]<-data.frame(file='05_Exploratory/Reaction_Time/READ_ME_RT.txt',rows=NA_integer_,columns=NA_integer_)
# A single readable starting point, no redundant CSV/XLSX copies.
readme<-c('BART - READER-FACING REPORT','',
 sprintf('Primary N: %d | Sensitivity N: %d | Added back: %d',nrow(p),nrow(s),nrow(s)-nrow(p)),
 '', '00_MAIN_FIGURES/ (sibling of this folder): manuscript figures.',
 '01_Results/: five main outcomes with two-sided p and configured primary-only one-sided p.',
 '01_Results/00_Analysis_Status.txt: READ THIS; saved source was marked provisional/test.',
 '02_Processed/: compact analysis-ready per-participant metrics, matching schemas.',
 '03_Verification/: original vs calculated checks and reviewed demographic coding.',
 '04_Demographics/: category counts, outcome breakdowns and exploratory models.',
 '05_Exploratory/Correlations/: outcome and age correlations.',
 '05_Exploratory/Reaction_Time/: decision time, quality flags, paired plots and trends.',
 '', 'These are the files to read first. Detailed source reports remain unchanged in outputs/_reports/<run>.',
 'The original 794-column trial-wide table and 118-column internal summary are NOT used as reader-facing results.',
 'The pipeline does NOT change certified participant exclusions, condition outcomes, or p-values.',
 'Source results may be provisional; 01_Results/00_Analysis_Status.txt explains this once.',
 'Do not interpret reaction-time exploratory p-values as confirmatory evidence.',
 '',paste('RT source:',rt_source),coverage_note,
 paste('Source private report:',src))
writeLines(readme,file.path(stage,'START_HERE.txt'),useBytes=TRUE)
index<-do.call(rbind,rows)
index<-index[order(index$file),,drop=FALSE]
utils::write.csv(index,file.path(stage,'REPORT_INDEX.csv'),row.names=FALSE,na='')
# Verify before replacing a prior reader-facing report.
assert(all(file.exists(file.path(stage,index$file))),'Incomplete reader-facing report')
assert(all(file.info(file.path(stage,index$file))$size>0),'Empty reader-facing report file')
final<-file.path(out,'01_RESEARCH_REPORT')
old<-tempfile('BART_previous_reader_report_',tmpdir=out)
if(dir.exists(final))assert(file.rename(final,old),'Cannot stage prior reader-facing report; source untouched')
if(!file.rename(stage,final)){
 if(dir.exists(old))file.rename(old,final)
 stop('Failed to publish reader-facing report; restored prior version if present',call.=FALSE)
}
if(dir.exists(old))unlink(old,recursive=TRUE,force=TRUE)
writeLines(c('READ THESE TWO FOLDERS FIRST:',
 '00_MAIN_FIGURES - primary, secondary and cohort-overlay figures',
 '01_RESEARCH_REPORT - results, processed, verification, demographics and exploratory RT/correlations',
 'Other_Figures and outputs/_reports contain detailed technical/legacy outputs; do not confuse with manuscript-ready outputs.',
 'No source data or approved decisions were modified.'),file.path(out,'START_HERE_REPORTS.txt'))
message('READABLE REPORT COMPLETE: ',nrow(index),' indexed files; RT data source: ',rt_source,
 '; primary n=',nrow(p),'; sensitivity n=',nrow(s))

}
publish_report()
