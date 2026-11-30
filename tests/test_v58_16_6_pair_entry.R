# Independent fictional reservation/reconciliation exercise; not a study roster.
options(warn=1, stringsAsFactors=FALSE)
for(p in list.files('R',pattern='[.]R$',full.names=TRUE))parse(file=p,encoding='UTF-8')
for(f in c('00_common','01_preprocess','02_scoring','03_statistics','05_logs','06_demographics','07_layout','08_cohort_results','09_aggregate_v47','10_quality_v47','17_advanced_methods_v53','19_preflight_v55','21_design_diagnostics_v56'))source(file.path('R',paste0(f,'.R')))
raw<-data.frame(pid=c('318','unreadable','314','lab@example.invalid','352',NA,'363','367','365'),res=c('KT','DP','OLD','JF','KT',NA,'RW','AG','AG'))
flow<-data.frame(row_in_source=seq_len(nrow(raw)),participant_number=raw$pid,reason=c('','identity_invalid_format','','identity_invalid_format','','identity_missing','','',''))
roster<-data.frame(participant_id=c('352','370','336','318','374','325','367','341','372','378','363'),
  researcher_id=c('DP','JF','JF','KT',NA,'RW','AG','AG','RW','KT','RW'),
  completion=c('Complete','','Completed','done',NA,'Done','complete','Done','withdrawn','Done','Done'),
  eligibility=rep('',11),reason=c('','','checked sign-in','','','','','check-in verified','booking cancelled','spare station',''))
ctx<-list(enabled=TRUE,roster=roster,idcolumn='pid',researcher_column='res',regex='^[0-9]{3}$',table=data.frame(source_row=flow$row_in_source,original_participant_id=raw$pid,original_researcher_id=raw$res))
opts<-list(identity_context=ctx,pre=list(raw=raw,flow=flow),cfg=list())
a<-data.frame(source_row=3L,confirmed_participant_id='325',confirmed_researcher_id='RW',justification='fictional sign-in log',reviewed_at='test')
before<-serialize(opts,NULL); before_a<-serialize(a,NULL)
# Actual prompt implementation: no source writes; return values are draft corrections.
check<-function(row,answers,initial=a) {
  old<-bart55_prompt; n<-0L; prompts<-character()
  on.exit(assign('bart55_prompt',old,envir=.GlobalEnv),add=TRUE)
  assign('bart55_prompt',function(message){n<<-n+1L;prompts<<-c(prompts,message);if(n>length(answers))stop('Unexpected prompt: ',message);answers[n]},envir=.GlobalEnv)
  lines<-capture.output(result<-bart57_reconcile_one(row,opts,initial))
  stopifnot(n==length(answers),sum(grepl('Roster choices',lines,fixed=TRUE))==1L)
  list(result=result,lines=lines,prompts=prompts)
}
assert_pair<-function(result,row,id,res) {
  j<-match(row,result$source_row);stopifnot(!is.na(j),result$confirmed_participant_id[j]==id,result$confirmed_researcher_id[j]==res,nzchar(result$justification[j]),nzchar(result$reviewed_at[j]))
}
z<-check(2L,c('JF,336','6'));assert_pair(z$result,2L,'336','JF')
stopifnot(nrow(z$result)==2L,identical(z$result[z$result$source_row==3L,],a),!any(grepl('IDENTITY RECONCILIATION',z$lines,fixed=TRUE)),any(grepl('JF,336',z$lines,fixed=TRUE)))
z<-check(2L,c('336',''));assert_pair(z$result,2L,'336','JF')
z<-check(2L,c('JF 336','6'));assert_pair(z$result,2L,'336','JF')
z<-check(2L,c('RW,325','JF,wrong','JF,336','6'));assert_pair(z$result,2L,'336','JF')
stopifnot(any(grepl('already claimed',z$lines,fixed=TRUE)),any(grepl('Invalid entry',z$lines,fixed=TRUE)))
z<-check(2L,c('XX,336','','JF,336','6'));assert_pair(z$result,2L,'336','JF')
z<-check(4L,c('341','4'));assert_pair(z$result,4L,'341','AG');stopifnot(any(grepl('lab@example.invalid',z$lines,fixed=TRUE)))
z<-check(5L,c('352','5'));assert_pair(z$result,5L,'352','DP')
z<-check(2L,c('L','B'));stopifnot(identical(z$result,a),any(grepl('FULL ROSTER',z$lines,fixed=TRUE)))
z<-check(2L,c('370','','B'));stopifnot(identical(z$result,a),any(grepl('completion is not confirmed',z$lines,fixed=TRUE)))
z<-check(2L,c('JF,336','B'));stopifnot(identical(z$result,a))
# Additional explicit override, completion override and reset coverage.
z<-check(2L,c('XX,336','Y','C','fictional alternate sign-in'));assert_pair(z$result,2L,'336','XX')
stopifnot(z$result$justification[z$result$source_row==2L]=='fictional alternate sign-in')
z<-check(2L,c('370','Y','1'));assert_pair(z$result,2L,'370','JF')
z<-check(3L,c('RESET'));stopifnot(nrow(z$result)==0L,identical(names(z$result),names(a)))
stopifnot(!bart58166_pair_input('JF,','unreadable',ctx$regex)$ok,
 !bart58166_pair_input('JF,336,341','unreadable',ctx$regex)$ok,
 !bart58166_pair_input('4155550123','unreadable','^[0-9]+$')$ok,
 identical(before,serialize(opts,NULL)),identical(before_a,serialize(a,NULL)))
cat('SINGLE PAIR / PID AUTOFILL / RETRY / COLLISION / MISMATCH / CANCEL / CONTACT DETECTION / OVERRIDE / RESET / AUDIT PASS\n')
