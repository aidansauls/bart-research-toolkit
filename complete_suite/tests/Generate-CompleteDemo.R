#!/usr/bin/env Rscript
# Complete self-contained synthetic demo; absolutely no private study data.
args<-commandArgs(trailingOnly=TRUE)
if(length(args)!=1L)stop('Usage: Generate-CompleteDemo.R <target-Private_Report>',call.=FALSE)
private<-normalizePath(args[[1]],winslash='/',mustWork=FALSE)
dir.create(file.path(private,'03_Processed'),recursive=TRUE,showWarnings=FALSE)
dir.create(file.path(private,'01_Verification'),recursive=TRUE,showWarnings=FALSE)
metrics<-c('Mean intended pumps','Earnings ($)','Explosions','Mean actual pumps','Intended-pump SD')
set.seed(619593)
N<-21L; K<-11L; rate<-8L; excluded<-c(4L,9L,15L,20L)
trial_rows<-list(); summary_rows<-list()
for(id in seq_len(N)){
 order<-if(id%%2L==0L)'Gray then Red' else 'Red then Gray'
 item<-list('Participant ID'=id,'Condition order'=order)
 for(cond in c('gray','red')){
  z<-list()
  for(j in seq_len(K)){
   offset<-as.integer(cond=='red')
   intended<-10+(id*13+j*7+offset*(9+id*5))%%47
   threshold<-17+(id*3+j*11+offset*13)%%48
   exploded<-as.integer(intended>=threshold)
   actual<-min(intended,threshold)
   cents<-if(exploded==1L)0 else intended*rate
   r<-data.frame(source_row=id,condition=cond,trial=j,intended_pumps=intended,
    actual_pumps=actual,exploded=exploded,decision_ms=860+(id*71+j*163+offset*(id*83+j*37))%%2700)
   trial_rows[[length(trial_rows)+1L]]<-r
   z[[length(z)+1L]]<-r
  }
  z<-do.call(rbind,z)
  names<-c('Mean intended pumps','Earnings ($)','Explosions','Mean actual pumps','Intended-pump SD')
  vals<-c(mean(z$intended_pumps),sum(ifelse(z$exploded==0,z$intended_pumps*rate,0))/100,
    sum(z$exploded),mean(z$actual_pumps),stats::sd(z$intended_pumps))
  for(k in seq_along(names))item[[paste0(tools::toTitleCase(cond),': ',names[[k]])]]<-vals[[k]]
 }
 item$age<-if(id==7L)'Prefer not to answer' else as.character(20+(id*7)%%42)
 item$driving<-if(id%%3L==0L)'No' else 'Yes'
 item[['gender reporting']]<-if(id%%2L==0L)'Woman' else 'Man'
 item[['race ethnicity reporting']]<-c('Category A','Category B','Category C','Prefer not to answer')[[(id%%4L)+1L]]
 item[['education reporting']]<-c('Certificate','Undergraduate degree','Graduate degree')[[id%%3L+1L]]
 item[['education field reporting']]<-c('Engineering','History','Missing')[[id%%3L+1L]]
 summary_rows[[length(summary_rows)+1L]]<-as.data.frame(item,optional=TRUE,stringsAsFactors=FALSE)
}
trials<-do.call(rbind,trial_rows)
summary<-do.call(rbind,summary_rows)
summary[['Participant ID']]<-as.integer(summary[['Participant ID']])
primary<-summary[!summary[['Participant ID']]%in%excluded,,drop=FALSE]
sens<-summary[,c('Participant ID','Condition order',unlist(lapply(c('Gray','Red'),function(c)paste0(c,': ',metrics)))),drop=FALSE]
write.csv(primary,file.path(private,'03_Processed','Primary_Participant_Summaries.csv'),row.names=FALSE,na='')
write.csv(sens,file.path(private,'03_Processed','Sensitivity_protocol_review_Participant_Summaries.csv'),row.names=FALSE,na='')
fd<-data.frame(source_row=seq_len(N),final_participant_id=as.character(seq_len(N)),
 final_researcher_id=c('DEMO_A','DEMO_B','demo_c')[1+(seq_len(N)-1)%%3],
 final_include=!seq_len(N)%in%excluded,
 identity_justification=ifelse(seq_len(N)==19,'Fictional station-label normalization',NA_character_))
fd$final_researcher_id[[19]]<-'D.E.M.O_A'
# The shipped XLSX is deterministic and matches every trial/ID above.
# This avoids requiring writexl just for an end-to-end example.
script_arg<-grep('^--file=',commandArgs(trailingOnly=FALSE),value=TRUE)
if(length(script_arg)!=1L)stop('Cannot locate synthetic workbook beside demo generator',call.=FALSE)
fixture<-file.path(dirname(normalizePath(sub('^--file=','',script_arg[[1]]))),
                   'Synthetic_Verification_Master.xlsx')
if(!file.exists(fixture))stop('Bundled synthetic verification workbook missing',call.=FALSE)
if(!file.copy(fixture,file.path(private,'01_Verification','00_Verification_Master.xlsx'),overwrite=TRUE))
 stop('Cannot copy bundled synthetic verification workbook',call.=FALSE)
# Early schema-and-content preflight: the demo must match the real verified
# workbook contract BEFORE spending time rendering the configured figures. This checks
# the fixture actually shipped, not just expected column names in this code.
if(!requireNamespace('readxl',quietly=TRUE))
 stop('Demo preflight requires readxl (already required by the audit)',call.=FALSE)
demo_wb<-file.path(private,'01_Verification','00_Verification_Master.xlsx')
demo_vb<-as.data.frame(readxl::read_excel(demo_wb,sheet='Verified_Balloons'),check.names=FALSE)
demo_fd<-as.data.frame(readxl::read_excel(demo_wb,sheet='Final_Decisions'),check.names=FALSE)
required_vb<-c('source_row','condition','trial','intended_pumps','actual_pumps',
 'exploded','decision_ms','period','overall_exposure')
required_fd<-c('source_row','final_participant_id','final_researcher_id','final_include','identity_justification')
missing_vb<-setdiff(required_vb,names(demo_vb))
missing_fd<-setdiff(required_fd,names(demo_fd))
if(length(missing_vb)||length(missing_fd))stop(paste0(
 'Synthetic verification fixture schema mismatch: Verified_Balloons missing [',
 paste(missing_vb,collapse=', '),']; Final_Decisions missing [',
 paste(missing_fd,collapse=', '),']'),call.=FALSE)
if(nrow(demo_vb)!=nrow(trials) || nrow(demo_fd)!=N ||
 anyDuplicated(demo_fd$source_row) || anyDuplicated(paste(demo_vb$source_row,demo_vb$condition,demo_vb$trial)))
 stop('Synthetic verification fixture has incorrect trial count / source key uniqueness',call.=FALSE)
fixture_keys<-paste(demo_vb$source_row,demo_vb$condition,demo_vb$trial)
expected_keys<-paste(trials$source_row,trials$condition,trials$trial)
matching<-match(expected_keys,fixture_keys)
if(anyNA(matching) || anyNA(match(as.character(seq_len(N)),as.character(demo_fd$final_participant_id))))
 stop('Synthetic verified balloon / corrected participant IDs do not match generated data',call.=FALSE)
fd_match<-match(fd$source_row,demo_fd$source_row)
if(anyNA(fd_match))stop('Fictional decision row keys mismatch',call.=FALSE)
for(field in required_fd){
  if(!identical(as.character(demo_fd[[field]][fd_match]),as.character(fd[[field]])))
    stop(paste('Fictional verification decision mismatch:',field),call.=FALSE)
}
for(field in c('intended_pumps','actual_pumps','exploded','decision_ms')){
 observed<-as.numeric(demo_vb[[field]][matching])
 expected<-as.numeric(trials[[field]])
 if(anyNA(observed) || !isTRUE(all.equal(observed,expected,tolerance=1e-10,check.attributes=FALSE)))
  stop(paste('Synthetic fixture does not match regenerated trial values:',field),call.=FALSE)
}
demo_period<-ifelse(demo_vb$source_row %% 2L==0L,
 ifelse(demo_vb$condition=='gray',1L,2L),ifelse(demo_vb$condition=='red',1L,2L))
demo_exposure<-(demo_period-1L)*K+as.integer(demo_vb$trial)
if(anyNA(demo_vb$period)||anyNA(demo_vb$overall_exposure)||
 !isTRUE(all.equal(as.numeric(demo_vb$period),as.numeric(demo_period),check.attributes=FALSE))||
 !isTRUE(all.equal(as.numeric(demo_vb$overall_exposure),as.numeric(demo_exposure),check.attributes=FALSE)))
 stop('Synthetic trial period / overall exposure does not match assigned GR/RG order',call.=FALSE)
cat('SYNTHETIC VERIFIED WORKBOOK PREFLIGHT PASS: 21 IDs; 462 verified trials; period/exposure + outcomes consistent\n')

# The integration demo must exercise real paired RT inference, rather than an
# artificial constant treatment shift that makes t.test() undefined.
for(rt_method in c('mean','median')){
 rt_fun<-if(rt_method=='mean')base::mean else stats::median
 contrasts<-vapply(seq_len(N),function(pid){
  rows<-demo_vb[demo_vb$source_row==pid,,drop=FALSE]
  rt_fun(as.numeric(rows$decision_ms[rows$condition=='red']))-
   rt_fun(as.numeric(rows$decision_ms[rows$condition=='gray']))
 },numeric(1))
 if(!all(is.finite(contrasts)) || stats::sd(contrasts)<1)
  stop(paste('Synthetic',rt_method,'RT paired contrasts do not vary enough for a valid t-test'),call.=FALSE)
}
cat('SYNTHETIC RT INFERENCE PREFLIGHT PASS: participant mean/median contrasts vary\n')


# Create deliberately TEST-marked saved result tables for both cohorts.
metrics<-c('Mean intended pumps','Earnings ($)','Explosions','Mean actual pumps','Intended-pump SD')
for(cohort in c('Primary','Sensitivity_protocol_review')){
 d<-if(cohort=='Primary')primary else summary
 rows<-lapply(metrics,function(metric){
  gray<-as.numeric(d[[paste0('Gray: ',metric)]])
  red<-as.numeric(d[[paste0('Red: ',metric)]])
  diff<-red-gray
  if(stats::sd(diff)<1e-10){
   tst<-0;degree<-length(diff)-1;pv<-1;ci<-c(0,0);dz<-0
  }else{
   tt<-stats::t.test(diff,alternative='two.sided')
   tst<-unname(tt$statistic);degree<-unname(tt$parameter)
   pv<-unname(tt$p.value);ci<-unname(tt$conf.int);dz<-mean(diff)/stats::sd(diff)
  }
  data.frame(outcome=metric,N=length(diff),`Control mean`=mean(gray),`Treatment mean`=mean(red),
   `Mean difference`=mean(diff),`95% CI lower`=ci[[1]],
   `95% CI upper`=ci[[2]],`Cohen's dz`=dz,
   `Hedges' gz`=dz*(1-3/(4*(length(diff)-1)-1)),
   t=tst,df=degree,`Two-sided p`=pv,
   `Bonferroni p`=min(1,5*pv),
   status='PROVISIONAL - SYNTHETIC TEST DATA; NOT RESEARCH INFERENCE',check.names=FALSE)
 })
 d<-do.call(rbind,rows)
 dst<-file.path(private,'04_Analysis','red_minus_gray',cohort)
 dir.create(dst,recursive=TRUE,showWarnings=FALSE)
 utils::write.csv(d,file.path(dst,'Outcome_Results.csv'),row.names=FALSE)
}
# Demographic descriptive and correlation source tables. These are synthetic
# smoke-test placeholders, not empirical demographic/correlation estimates.
ex<-file.path(private,'04_Analysis','Exploratory');dir.create(ex,recursive=TRUE,showWarnings=FALSE)
dem<-file.path(private,'04_Analysis','Demographics');dir.create(dem,recursive=TRUE,showWarnings=FALSE)
sources<-list(
  Demographic_Counts=data.frame(variable='gender',category=c('Woman','Man'),n=as.integer(table(factor(primary[['gender reporting']],levels=c('Woman','Man'))))),
  Age_Bands=data.frame(age_band=c('18-29','30-64'),n=as.integer(table(cut(suppressWarnings(as.numeric(primary$age)),breaks=c(18,30,65),right=FALSE)))),
  Demographic_Condition_Effects=data.frame(demographic='gender',category='Woman',outcome='Mean intended pumps',mean_red_minus_gray=-2),
  Demographic_Associations=data.frame(demographic='age',outcome='Mean intended pumps',effect=.12,p_value=.5),
  Demographic_Order_Adjusted=data.frame(demographic='gender',outcome='Mean intended pumps',coefficient=1.2,p_value=.4),
  Outcome_Correlations=data.frame(outcome_1='intended pumps',outcome_2='earnings',pearson_r=.3,p_value=.3),
  Age_Correlations=data.frame(predictor='age',outcome='intended pumps',pearson_r=.2,p_value=.4))
for(nm in names(sources))utils::write.csv(sources[[nm]],file.path(ex,paste0(nm,'.csv')),row.names=FALSE)
utils::write.csv(data.frame(demographic='gender',category=c('Woman','Man'),n=as.integer(table(factor(primary[['gender reporting']],levels=c('Woman','Man'))))),
 file.path(dem,'Reviewed_Category_Counts.csv'),row.names=FALSE)
diag<-file.path(private,'06_Diagnostics','Tables');dir.create(diag,recursive=TRUE,showWarnings=FALSE)
utils::write.csv(data.frame(field=c('Gray: Mean intended pumps','Red: Mean intended pumps'),
 exported=c(27,31),reconstructed=c(27.4,30.9)),file.path(diag,'Native_Reconciliation.csv'),row.names=FALSE)
utils::write.csv(data.frame(check='trial constraints',issues=0,comparisons=nrow(trials)),
 file.path(diag,'Mechanical_Checks.csv'),row.names=FALSE)
utils::write.csv(data.frame(field='decision_ms',missing=0,checked=nrow(trials)),
 file.path(diag,'Trial_Field_Missingness.csv'),row.names=FALSE)
writeLines('SYNTHETIC EXAMPLE ONLY. NO REAL PARTICIPANTS OR VALID INFERENCE.',file.path(private,'SYNTHETIC_ONLY.txt'))
cat('COMPLETE DEMO SOURCE GENERATED: 17 primary, 21 sensitivity, ',nrow(trials),' trial rows\n',sep='')
