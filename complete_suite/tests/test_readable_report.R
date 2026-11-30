# Purely synthetic regression fixture for the reader-facing reporting pipeline.
a<-commandArgs(trailingOnly=TRUE)
stopifnot(length(a)==4L)
renderer<-a[[1]];generator<-a[[2]];cfg<-a[[3]];base<-a[[4]]
invisible(parse(file=renderer))
root<-file.path(base,'ReadableFixture');dir.create(root,recursive=TRUE,showWarnings=FALSE)
rscript<-file.path(R.home('bin'),'Rscript.exe')
if(!file.exists(rscript))rscript<-file.path(R.home('bin'),'Rscript')
run<-function(args){res<-system2(rscript,args,stdout=TRUE,stderr=TRUE);cat(paste(res,collapse='\n'),'\n');status<-attr(res,'status');if(is.null(status))status<-0L;stopifnot(status==0L)}
run(c(shQuote(generator),shQuote(root)))
priv<-file.path(root,'Private_Report');trials<-utils::read.csv(file.path(root,'Synthetic_Trials_For_Verification.csv'),check.names=FALSE)
# Full RT coverage in one synthetic long-format file. No original study data.
set.seed(715)
out<-data.frame('Participant ID'=trials$participant,condition=tolower(trials$condition),
 trial=trials$trial,period=ifelse(trials$condition=='Gray',1L,2L),
 'overall exposure'=trials$trial+ifelse(trials$condition=='Gray',0L,30L),
 'decision ms'=as.integer(round(5000 + 350*(trials$condition=='Red') +
             110*(30-trials$trial) + stats::rnorm(nrow(trials),0,550))),check.names=FALSE)
dest<-file.path(priv,'02_Preprocessed');dir.create(dest,recursive=TRUE,showWarnings=FALSE)
utils::write.csv(out,file.path(dest,'Balloon_Trials_Long.csv'),row.names=FALSE)
# Native comparison is intentionally verification-only.
ver<-file.path(priv,'06_Diagnostics','Tables');dir.create(ver,recursive=TRUE,showWarnings=FALSE)
vals<-data.frame('Participant ID'=1:5,field=c('Red: Mean intended pumps','Gray: Mean intended pumps',
 'Red: Intended-pump SD','Red - Gray: Mean intended pumps','Gray: earned cents'),
 exported=c(24,40,16,5,1500),reconstructed=c(24.25,40.48,15.49,4.3,1500),
 status=c('different','different','different','different','match'),match=c(FALSE,FALSE,FALSE,FALSE,TRUE),
 check.names=FALSE)
utils::write.csv(vals,file.path(ver,'Native_Reconciliation.csv'),row.names=FALSE)
utils::write.csv(data.frame(check='Burst rule',issues=0,`cases checked`=840,check.names=FALSE),
 file.path(ver,'Mechanical_Checks.csv'),row.names=FALSE)
for(cohort in c('Primary','Sensitivity_color_recognition')){
 d<-utils::read.csv(file.path(priv,'03_Processed',if(cohort=='Primary')'Primary_Participant_Summaries.csv' else 'Sensitivity_color_recognition_Participant_Summaries.csv'),check.names=FALSE)
 res<-data.frame(outcome=c('Mean intended pumps','Earnings ($)','Explosions','Mean actual pumps','Intended-pump SD'),
  N=nrow(d),`Control mean`=rep(0,5),`Treatment mean`=rep(0,5),`Mean difference`=rep(0,5),
  t=c(-2.25,-1.1,-.9,-1.5,-.7),df=rep(nrow(d)-1,5),
  `Two-sided p`=2*stats::pt(-abs(c(-2.25,-1.1,-.9,-1.5,-.7)),df=nrow(d)-1),
  `Bonferroni p`=rep(.5,5),status='PROVISIONAL - SYNTHETIC ONLY',check.names=FALSE)
 x<-file.path(priv,'04_Analysis','red_minus_gray',cohort);dir.create(x,recursive=TRUE,showWarnings=FALSE)
 utils::write.csv(res,file.path(x,'Outcome_Results.csv'),row.names=FALSE)
}
# Synthetic tables that exercise demographic, category and correlation sections.
expdir<-file.path(priv,'04_Analysis','Exploratory');dir.create(expdir,recursive=TRUE,showWarnings=FALSE)
for(spec in list(
 list('Demographic_Counts.csv',data.frame(variable='gender',category=c('Woman','Man'),N=c(6L,6L),`total n`=12L,check.names=FALSE)),
 list('Age_Bands.csv',data.frame(`age band`=c('18-24','25-34'),N=c(8L,4L),check.names=FALSE)),
 list('Demographic_Condition_Effects.csv',data.frame(demographic='gender',category='Woman',outcome='Mean intended pumps',`mean condition difference`=-3.5,check.names=FALSE)),
 list('Demographic_Associations.csv',data.frame(demographic='gender',outcome='Mean intended pumps',`eta squared`=.08,`p value`=.4,check.names=FALSE)),
 list('Demographic_Order_Adjusted.csv',data.frame(outcome='Mean intended pumps',demographic='gender',estimate=-2,`p value`=.5,check.names=FALSE)),
 list('Outcome_Correlations.csv',data.frame(`variable 1`='red pumps',`variable 2`='gray pumps',N=12L,`pearson r`=.7,`p value`=.01,check.names=FALSE)),
 list('Age_Correlations.csv',data.frame(predictor='age',outcome='red pumps',`pearson r`=.2,`p value`=.6,check.names=FALSE))
 ))utils::write.csv(spec[[2]],file.path(expdir,spec[[1]]),row.names=FALSE)
demdir<-file.path(priv,'04_Analysis','Demographics');dir.create(demdir,recursive=TRUE,showWarnings=FALSE)
utils::write.csv(data.frame(field='education completed',category='Some college',`n participants`=12L,check.names=FALSE),
 file.path(demdir,'Reviewed_Category_Counts.csv'),row.names=FALSE)
test_cfg<-yaml::read_yaml(cfg);test_cfg$readable_report$one_sided_primary<-list(enabled=TRUE,outcome='Mean intended pumps',alternative='less');cfg<-file.path(root,'Fictional_Directional_Test.yml');yaml::write_yaml(test_cfg,cfg)
run(c(shQuote(renderer),shQuote(root),shQuote(priv),shQuote(cfg)))
rdir<-file.path(root,'01_RESEARCH_REPORT')
ix<-utils::read.csv(file.path(rdir,'REPORT_INDEX.csv'))
stopifnot(nrow(ix)>=10,all(file.exists(file.path(rdir,ix$file))),
  all(file.info(file.path(rdir,ix$file))$size>0),
  !any(grepl('Native',ix$file) & !grepl('03_Verification/',ix$file,fixed=TRUE)),
  all(grepl('03_Verification/',ix$file[grepl('Native',ix$file)])))
# The directional result is only shown for the single configured primary DV;
# all other rows explicitly report N/A. The source two-sided p is preserved.
for(cohort in c('Primary','Sensitivity')){
 d<-utils::read.csv(file.path(rdir,'01_Results',paste0(cohort,'_Outcome_Tests.csv')),check.names=FALSE)
 stopifnot(nrow(d)==5L,!('status'%in%names(d)),
  all(c('One-sided p (red < gray)','Two-sided p','Bonferroni p')%in%names(d)))
 m<-d$outcome=='Mean intended pumps'
 stopifnot(sum(m)==1L,all(d[['One-sided p (red < gray)']][!m]=='N/A'),
  isTRUE(all.equal(as.numeric(d[['One-sided p (red < gray)']][m]),
    stats::pt(as.numeric(d$t[m]),df=as.numeric(d$df[m])),tolerance=1e-9)))
}
status_txt<-readLines(file.path(rdir,'01_Results','00_Analysis_Status.txt'),warn=FALSE)
stopifnot(any(grepl('PROVISIONAL',status_txt,fixed=TRUE)))
for(f in c('04_Demographics/01_Reviewed_Category_Counts.csv',
'04_Demographics/05_Demographic_Associations.csv',
'05_Exploratory/Correlations/Outcome_Correlations.csv',
'05_Exploratory/Correlations/Age_Correlations.csv')){
 stopifnot(file.exists(file.path(rdir,f)),nrow(utils::read.csv(file.path(rdir,f)))>0)
}
pr<-utils::read.csv(file.path(rdir,'02_Processed','Primary_Analysis_Ready.csv'))
se<-utils::read.csv(file.path(rdir,'02_Processed','Sensitivity_Analysis_Ready.csv'))
stopifnot(nrow(pr)==12L,nrow(se)==14L,identical(names(pr),names(se)),
 all(!vapply(pr,function(z)all(is.na(z) | z==''),logical(1))),
 !any(grepl('native|reconstructed|exported',names(pr),ignore.case=TRUE)))
q<-utils::read.csv(file.path(rdir,'05_Exploratory','Reaction_Time','RT_Data_Quality.csv'))
stopifnot(identical(as.integer(q$trial_rows),c(720L,840L)),
 identical(as.integer(q$participants_with_trials),c(12L,14L)),
 all(as.integer(q$missing)==0L))
rt<-utils::read.csv(file.path(rdir,'05_Exploratory','Reaction_Time','RT_Exploratory_Condition_Comparison.csv'))
stopifnot(nrow(rt)==4L,
  identical(sort(as.character(rt$cohort)),c('Primary','Primary','Sensitivity','Sensitivity')),
  identical(sort(as.character(rt$measure)),
    c('mean decision time (s)','mean decision time (s)',
      'median decision time (s)','median decision time (s)')),
  identical(sort(as.integer(rt$n_paired)),c(12L,12L,14L,14L)),
  all(rt$status=='EXPLORATORY; unadjusted; not a preregistered outcome'),
  all(is.finite(rt$two_sided_p)))
rt_person<-utils::read.csv(file.path(rdir,'05_Exploratory','Reaction_Time','RT_By_Participant.csv'))
stopifnot(nrow(rt_person)==26L,
  identical(as.integer(table(rt_person$cohort)[c('Primary','Sensitivity')]),c(12L,14L)),
  all(is.finite(rt_person$gray_mean_s)),all(is.finite(rt_person$red_mean_s)),
  all(is.finite(rt_person$gray_median_s)),all(is.finite(rt_person$red_median_s)),
  all(rt_person$gray_n==30L),all(rt_person$red_n==30L))
# Independently recompute participant means from the trial CSV; the report
# must not merely contain the requested rows, but the correct measurements.
trial_report<-utils::read.csv(file.path(rdir,'05_Exploratory','Reaction_Time','Decision_Times_By_Trial.csv'))
for(i in seq_len(nrow(rt_person))){
  row<-rt_person[i,]
  td<-trial_report[as.character(trial_report$participant_id)==as.character(row$participant_id),]
  stopifnot(isTRUE(all.equal(mean(td$decision_seconds[td$condition=='gray']),
      row$gray_mean_s,tolerance=1e-9)),
    isTRUE(all.equal(mean(td$decision_seconds[td$condition=='red']),
      row$red_mean_s,tolerance=1e-9)))
}
for(f in c('05_Exploratory/Reaction_Time/RT_Trend_Primary.png','05_Exploratory/Reaction_Time/RT_Paired_Median_Primary.png',
 '05_Exploratory/Reaction_Time/RT_Paired_Median_Sensitivity.png'))stopifnot(file.info(file.path(rdir,f))$size>1000)
# Deterministic second render, no duplicate files or changed cohort membership.
test_cfg<-yaml::read_yaml(cfg);test_cfg$readable_report$one_sided_primary<-list(enabled=TRUE,outcome='Mean intended pumps',alternative='less');cfg<-file.path(root,'Fictional_Directional_Test.yml');yaml::write_yaml(test_cfg,cfg)
run(c(shQuote(renderer),shQuote(root),shQuote(priv),shQuote(cfg)))
ix2<-utils::read.csv(file.path(rdir,'REPORT_INDEX.csv'))
stopifnot(nrow(ix2)==nrow(ix),!anyDuplicated(ix2$file),identical(sort(ix2$file),sort(ix$file)))
# Real study releases use the verified-balloon workbook, rather than the
# primary-only trial CSV. Test that correction-and-addback mapping separately.
if(requireNamespace('writexl',quietly=TRUE) && requireNamespace('readxl',quietly=TRUE)){
 verified<-data.frame(source_row=match(trials$participant,unique(trials$participant)),
  condition=tolower(trials$condition),trial=trials$trial,
  period=out$period,overall_exposure=out[['overall exposure']],
  decision_ms=out[['decision ms']],stringsAsFactors=FALSE)
 idmap<-data.frame(source_row=seq_along(unique(trials$participant)),
  final_participant_id=unique(trials$participant),stringsAsFactors=FALSE)
 vdir<-file.path(priv,'01_Verification');dir.create(vdir,recursive=TRUE,showWarnings=FALSE)
 writexl::write_xlsx(list(Verified_Balloons=verified,Final_Decisions=idmap),
   file.path(vdir,'00_Verification_Master.xlsx'))
 test_cfg<-yaml::read_yaml(cfg);test_cfg$readable_report$one_sided_primary<-list(enabled=TRUE,outcome='Mean intended pumps',alternative='less');cfg<-file.path(root,'Fictional_Directional_Test.yml');yaml::write_yaml(test_cfg,cfg)
run(c(shQuote(renderer),shQuote(root),shQuote(priv),shQuote(cfg)))
 quality<-utils::read.csv(file.path(rdir,'05_Exploratory','Reaction_Time','RT_Data_Quality.csv'))
 stopifnot(all(grepl('Verified_Balloons',quality$input_source,fixed=TRUE)),
   identical(as.integer(quality$trial_rows),c(720L,840L)),
   identical(as.integer(quality$valid),c(720L,840L)))
 cat('VERIFIED BALLOON WORKBOOK + CORRECTED ID CROSSWALK RT PASS\n')
}
cat('READER REPORT: concise schema, verified RT, native-only verification, exact second run PASS\n')
