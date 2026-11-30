#!/usr/bin/env Rscript
options(stringsAsFactors=FALSE)
a<-commandArgs(trailingOnly=TRUE)
if(length(a)!=3L)stop('Test requires: <auditor.R> <config.yml> <scratchdir>')
auditor<-normalizePath(a[[1]],mustWork=TRUE);config<-normalizePath(a[[2]],mustWork=TRUE)
root<-file.path(a[[3]],paste0('AssociationAuditFixture_',Sys.getpid()))
dir.create(root,recursive=TRUE,showWarnings=FALSE)
on.exit(unlink(root,recursive=TRUE,force=TRUE),add=TRUE)
if(!requireNamespace('writexl',quietly=TRUE))stop('Synthetic audit test requires writexl')
private<-file.path(root,'Private_Report');dir.create(file.path(private,'03_Processed'),recursive=TRUE)
dir.create(file.path(private,'01_Verification'),recursive=TRUE)
metrics<-c('Mean intended pumps','Earnings ($)','Explosions','Mean actual pumps','Intended-pump SD')
set.seed(827164)
trial_rows<-list(); summary_rows<-list()
for(id in 1:18){
 researcher<-c('ZQA','ZQB','zqc')[[1+(id-1)%/%6]]
 if(id==17)researcher<-'Z.Q.C'
 order<-if(id%%2L==0L)'Gray then Red' else 'Red then Gray'
 item<-list('Participant ID'=id,'Condition order'=order)
 for(cond in c('gray','red')){
  z<-list()
  for(j in 1:30){
   intended<-25+id*2+((j*7+id)%%23)+if(cond=='red')(-6+(id%%5)+((id-1)%/%6)*2)else 0
   threshold<-30+((j*13)%%29)
   exploded<-as.integer(intended>=threshold)
   actual<-min(intended,threshold)
   cents<-if(exploded==1L)0 else intended*5
   r<-data.frame(source_row=id,condition=cond,trial=j,intended_pumps=intended,
    actual_pumps=actual,exploded=exploded,decision_ms=1000+id*30+j*97+if(cond=='red')320 else 0)
   trial_rows[[length(trial_rows)+1L]]<-r
   z[[length(z)+1L]]<-r
  }
  z<-do.call(rbind,z)
  names<-c('Mean intended pumps','Earnings ($)','Explosions','Mean actual pumps','Intended-pump SD')
  vals<-c(mean(z$intended_pumps),sum(ifelse(z$exploded==0,z$intended_pumps*5,0))/100,
    sum(z$exploded),mean(z$actual_pumps),stats::sd(z$intended_pumps))
  for(k in seq_along(names))item[[paste0(tools::toTitleCase(cond),': ',names[[k]])]]<-vals[[k]]
 }
 item$age<-if(id==3L)'Prefer not to answer' else as.character(18+id)
 item$driving<-if(id%%4L==0L)'No' else 'Yes'
 item[['gender reporting']]<-if(id%%2L==0L)'Woman' else 'Man'
 item[['race ethnicity reporting']]<-c('White','Asian','Black or African American','Prefer not to answer')[[(id%%4L)+1L]]
 item[['education reporting']]<-c('Some college','High school diploma or GED',"Bachelor's degree")[[id%%3L+1L]]
 item[['education field reporting']]<-c('Geology','Music','Missing')[[id%%3L+1L]]
 summary_rows[[length(summary_rows)+1L]]<-as.data.frame(item,optional=TRUE,stringsAsFactors=FALSE)
}
trials<-do.call(rbind,trial_rows)
summary<-do.call(rbind,summary_rows)
summary[['Participant ID']]<-as.integer(summary[['Participant ID']])
primary<-summary[summary[['Participant ID']]<=16L,,drop=FALSE]
sens<-summary[,c('Participant ID','Condition order',unlist(lapply(c('Gray','Red'),function(c)paste0(c,': ',metrics)))),drop=FALSE]
write.csv(primary,file.path(private,'03_Processed','Primary_Participant_Summaries.csv'),row.names=FALSE,na='')
write.csv(sens,file.path(private,'03_Processed','Sensitivity_color_recognition_Participant_Summaries.csv'),row.names=FALSE,na='')
fd<-data.frame(source_row=1:18,final_participant_id=as.character(1:18),
 final_researcher_id=ifelse(1:18<=6,'ZQA',ifelse(1:18<=12,'ZQB','zqc')),
 final_include=1:18<=16,
 identity_justification=ifelse(1:18%%7==0,'Fictional duplicate-label resolution',NA_character_))
fd$final_researcher_id[[17]]<-'Z.Q.C'
writexl::write_xlsx(list(Final_Decisions=fd,Verified_Balloons=trials),
 file.path(private,'01_Verification','00_Verification_Master.xlsx'))
inputs<-c(file.path(private,'03_Processed','Primary_Participant_Summaries.csv'),
 file.path(private,'03_Processed','Sensitivity_color_recognition_Participant_Summaries.csv'),
 file.path(private,'01_Verification','00_Verification_Master.xlsx'))
before<-tools::md5sum(inputs)
rscript<-file.path(R.home('bin'),'Rscript.exe');if(!file.exists(rscript))rscript<-file.path(R.home('bin'),'Rscript')
if(!file.exists(rscript))rscript<-Sys.which('Rscript')
run<-function(destination,expected_fail=FALSE){
 command<-c('--vanilla',shQuote(auditor),shQuote(private),shQuote(config),shQuote(destination),'SYNTHETIC_AUDIT')
 logs<-suppressWarnings(system2(rscript,command,stdout=TRUE,stderr=TRUE))
 code<-attr(logs,'status');if(is.null(code))code<-0L
 if(expected_fail){if(code==0L)stop('Negative test erroneously succeeded')}
 else if(code!=0L)stop(paste(c('Auditor synthetic fixture failed:',logs),collapse='\n'))
 invisible(logs)
}
build<-file.path(root,'FreshBuild001');run(build)
stopifnot(any(grepl('Researcher identifiers are normalized to uppercase with punctuation removed.',readLines(file.path(build,'START_HERE.txt'),warn=FALSE),fixed=TRUE)))
read<-function(rel)utils::read.csv(file.path(build,rel),check.names=FALSE)
ix<-read('00_FILE_INDEX.csv');stopifnot(!anyDuplicated(ix$file),all(file.exists(file.path(build,ix$file))))
for(f in c('01_Demographics/00_Inputs_And_Researcher_Mapping.csv',
'01_Demographics/01_Demographic_Outcome_Associations.csv',
'03_Researcher_Audit/01_Enrollment_And_Order.csv',
'03_Researcher_Audit/02_Outcome_Differences_By_Researcher.csv',
'03_Researcher_Audit/03_Researcher_Heterogeneity_Tests.csv',
'03_Researcher_Audit/04_Demographic_Mix.csv',
'03_Researcher_Audit/05_Leave_One_Researcher_Out.csv',
'02_Outcome_Correlations/Primary_Pairwise.csv',
'02_Outcome_Correlations/Sensitivity_Pairwise.csv',
'04_Figures/01_Primary_Effect_By_Researcher.png',
'04_Figures/02_Order_Balance_By_Researcher.png'))stopifnot(file.info(file.path(build,f))$size>0)
x<-read('01_Demographics/01_Demographic_Outcome_Associations.csv')
stopifnot(nrow(x)==120L,identical(sort(unique(x$cohort)),c('Primary','Sensitivity')),
 all(c('age','driving','gender','race_ethnicity','education','education_field')%in%unique(x$predictor)),
 all(c('Primary','Secondary','Exploratory')%in%unique(x$outcome_family)))
row<-x[x$cohort=='Primary'&x$predictor=='age'&x$outcome=='mean_intended_pumps',,drop=FALSE]
dy<-primary[['Red: Mean intended pumps']]-primary[['Gray: Mean intended pumps']]
valid<-is.finite(suppressWarnings(as.numeric(primary$age)))
ct<-cor.test(as.numeric(primary$age[valid]),dy[valid],method='pearson')
stopifnot(nrow(row)==1L,abs(row$effect_estimate-unname(ct$estimate))<1e-12,
 abs(row$p_unadjusted-ct$p.value)<1e-12)
researchers<-read('03_Researcher_Audit/01_Enrollment_And_Order.csv')
stopifnot(nrow(researchers)==6L,!('Z.Q.C'%in%researchers$researcher),
 all(c('ZQA','ZQB','ZQC')%in%researchers$researcher),
 sum(researchers$n[researchers$cohort=='Primary'])==16L,
 sum(researchers$n[researchers$cohort=='Sensitivity'])==18L)
res<-read('03_Researcher_Audit/03_Researcher_Heterogeneity_Tests.csv')
stopifnot(nrow(res)==20L,
 all(res$p_permutation_order_adjusted[is.finite(res$p_permutation_order_adjusted)]>=0 &
     res$p_permutation_order_adjusted[is.finite(res$p_permutation_order_adjusted)]<=1),
 any(is.finite(res$p_permutation_order_adjusted[res$outcome=='mean_intended_pumps'])),
 any(is.na(res$p_permutation_order_adjusted[res$outcome=='mean_decision_time_s'])))
stopifnot(identical(unname(tools::md5sum(inputs)),unname(before)))
# Second isolated build must not overwrite the first. Invalid input must fail
# before generating a partial build, instead of silently changing the cohort.
run(file.path(root,'FreshBuild002'))
stopifnot(dir.exists(build),!dir.exists(file.path(build,'Previous')))
primary[['Gray: Mean intended pumps']][[1]]<-primary[['Gray: Mean intended pumps']][[1]]+1
write.csv(primary,inputs[[1]],row.names=FALSE,na='')
run(file.path(root,'MismatchRejected'),expected_fail=TRUE)
stopifnot(!dir.exists(file.path(root,'MismatchRejected')))
cat('ASSOCIATION/RESEARCHER AUDIT: DEMOGRAPHIC EFFECTS + PERMUTATIONS + ISOLATED BUILDS + TAMPER BLOCK PASS\n')
