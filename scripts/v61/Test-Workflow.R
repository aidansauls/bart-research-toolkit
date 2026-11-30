args<-commandArgs(trailingOnly=TRUE);stopifnot(length(args)==1);dest<-args[1];dir.create(dest,recursive=TRUE,showWarnings=FALSE)
self<-sub('^--file=','',grep('^--file=',commandArgs(FALSE),value=TRUE)[1]);here<-dirname(normalizePath(self));repo<-normalizePath(file.path(here,'../..'));conf<-file.path(repo,'configs/examples/statistical_expansion')
# Keep the child-process executable and script path in a private closure.
# Test result tables in the global environment must never replace either path.
run_cli<-local({
 executable<-file.path(R.home('bin'),if(.Platform$OS.type=='windows')'Rscript.exe'else'Rscript')
 script<-file.path(here,'Run.R')
 if(length(executable)!=1L||!file.exists(executable)||!file.exists(script))stop('CLI test executable or script missing')
 force(executable);force(script)
 function(args,capture=FALSE){
  stopifnot(is.character(args),!anyNA(args))
  argv<-c('--vanilla',shQuote(script),shQuote(args))
  if(capture)return(suppressWarnings(system2(executable,argv,stdout=TRUE,stderr=TRUE)))
  status<-system2(executable,argv)
  if(status!=0L)stop('CLI test failed: ',status,'; executable: ',executable,'; arguments: ',paste(args,collapse=' '))
  invisible(status)
 }
})
if(!requireNamespace('yaml',quietly=TRUE))stop('yaml required');cfg<-yaml::read_yaml(file.path(conf,'paired_report.yml'));i<-1:12;d<-data.frame(id=sprintf('SYN-%03d',i),check.names=FALSE);names(d)<-cfg$participant_id
for(j in seq_along(cfg$outcomes)){o<-cfg$outcomes[[j]];d[[o$reference]]<-20+i*j/3;d[[o$treatment]]<-d[[o$reference]]-j+(i%%3)}
d[['age']]<-as.character(20+i);d[['age']][1]<-'Prefer not to answer';d[['gender']]<-rep(c('Man','Woman'),6);d[['driving']]<-rep(c('Yes','No'),each=6);d[['overall Mean intended pumps']]<-(d[['Red: Mean intended pumps']]+d[['Gray: Mean intended pumps']])/2;d[['overall Mean actual pumps']]<-(d[['Red: Mean actual pumps']]+d[['Gray: Mean actual pumps']])/2;d[['Red - Gray: Mean intended pumps']]<-d[['Red: Mean intended pumps']]-d[['Gray: Mean intended pumps']]
input<-file.path(dest,'SYNTHETIC_summary.csv');write.csv(d,input,row.names=FALSE)
output<-file.path(dest,'statistical_report');run_cli(c('--mode=report',paste0('--config=',file.path(conf,'paired_report.yml')),paste0('--input=',input),paste0('--output=',output),'--status=provisional'))
a<-read.csv(file.path(output,'01_Condition_Comparisons.csv'));stopifnot(nrow(a)==5,all(a$n_pairs==12),all(a$family_planned==5),all(a$inference_context=='provisional'),all(is.finite(a$Cohen_d_av)),all(is.finite(a$Cohen_dz)),all(is.na(a$p_one_sided[-1])),all(abs(a$p_bonferroni-pmin(1,a$p_two_sided*5))<1e-10))
b<-read.csv(file.path(output,'02_Demographic_Comparisons.csv'));stopifnot(nrow(b)==6,all(b$n_treatment==6),all(b$n_reference==6))
c<-read.csv(file.path(output,'03_Correlations.csv'));stopifnot(nrow(c)==6)
# Regression: legitimate refusal affects only age-related complete-case n.
stopifnot(all(c$n[c$variable_1=='age'|c$variable_2=='age']==11),all(c$n[c$variable_1!='age'&c$variable_2!='age']==12))
audit<-read.csv(file.path(output,'00_Numeric_Field_Audit.csv'));age<-audit[audit$field=='age',];stopifnot(nrow(age)==1,age$mapped_nonresponse==1,age$finite==11)
# Unrecognized age text and invalid pump values must still fail. No general coercion.
for(field in c('age',cfg$outcomes[[1]]$treatment)){
 bad<-d;bad[[field]]<-as.character(bad[[field]]);bad[[field]][2]<-if(field=='age')'unrecognized text'else'Prefer not to answer'
 badfile<-file.path(dest,paste0('invalid_',if(field=='age')'age'else'outcome','.csv'));write.csv(bad,badfile,row.names=FALSE)
 badout<-file.path(dest,paste0('reject_',if(field=='age')'age'else'outcome'))
 log<-run_cli(c('--mode=report',paste0('--config=',file.path(conf,'paired_report.yml')),paste0('--input=',badfile),paste0('--output=',badout),'--status=provisional'),capture=TRUE)
 stopifnot(!is.null(attr(log,'status')),attr(log,'status')!=0,!dir.exists(badout),any(grepl('Invalid numeric field',log,fixed=TRUE)))
}
# Sensitivity-style export intentionally has only IDs and ten paired outcome columns.
slim<-d[,c(cfg$participant_id,unlist(lapply(cfg$outcomes,function(o)c(o$treatment,o$reference)))),drop=FALSE];sf<-file.path(dest,'SYNTHETIC_slim.csv');write.csv(slim,sf,row.names=FALSE)
so<-file.path(dest,'slim_report');run_cli(c('--mode=report',paste0('--config=',file.path(conf,'paired_report.yml')),paste0('--input=',sf),paste0('--output=',so),'--status=descriptive'))
sa<-read.csv(file.path(so,'01_Condition_Comparisons.csv'));su<-read.csv(file.path(so,'00_Numeric_Field_Audit.csv'));stopifnot(nrow(sa)==5,all(sa$n_pairs==12),all(is.na(sa$p_two_sided)),su$status[su$field=='age']=='not_available_in_cohort')
cat('NUMERIC NONRESPONSE, STRICT INVALID VALUE AND SLIM COHORT REGRESSIONS PASS\n')
# v63 quality outputs on the ordinary report path, including suppressed inference.
qa<-read.csv(file.path(dest,'statistical_report','05_Paired_Diagnostics.csv'));qi<-read.csv(file.path(dest,'statistical_report','06_Summary_Integrity.csv'));stopifnot(nrow(qa)==5,all(qa$complete_pairs==12),all(qa$excluded_from_comparison==0),any(qi$status=='not_available'),any(qi$status=='mismatch'),all(a$Cohen_dz_CI_status=='calculated'),all(a$Cohen_d_av_bootstrap_valid>=1900),all(a$Cohen_dz_CI_lower<=a$Cohen_dz_CI_upper),all(b$Cohen_d_CI_status=='calculated'),all(is.na(sa$Cohen_dz_CI_lower)),all(sa$Cohen_dz_CI_status=='inference_disabled'),file.exists(file.path(dest,'statistical_report','Effective_Report_Config.yml')),any(grepl('REVIEW REQUIRED',readLines(file.path(dest,'statistical_report','00_READ_FIRST.txt')),fixed=TRUE)))
# Disabled legacy reporting: original columns/values unchanged, no quality outputs.
oldcfg<-cfg;oldcfg$quality_report<-NULL;oldfile<-file.path(dest,'legacy_report.yml');yaml::write_yaml(oldcfg,oldfile);oldout<-file.path(dest,'legacy_report');run_cli(c('--mode=report',paste0('--config=',oldfile),paste0('--input=',file.path(dest,'SYNTHETIC_summary.csv')),paste0('--output=',oldout),'--status=provisional'));oldtab<-read.csv(file.path(oldout,'01_Condition_Comparisons.csv'));stopifnot(identical(a[,names(oldtab)],oldtab),!file.exists(file.path(oldout,'00_READ_FIRST.txt')))
cat('V63 REPORT QUALITY, EFFECT INTERVALS AND BACKWARD COMPATIBILITY PASS\n')


output<-file.path(dest,'study_plan');run_cli(c('--mode=plan',paste0('--config=',file.path(conf,'power_plan.yml')),paste0('--output=',output)));p<-read.csv(file.path(output,'02_Required_Sample_Size.csv'));stopifnot(nrow(p)==18,all(p$power>=p$target_power),file.info(file.path(output,'Power_Curves.png'))$size>1000)
d<-expand.grid(participant_id=paste0('SYN-',1:12),cell=c('A0B0','A0B1','A1B0','A1B1'),stringsAsFactors=FALSE);i<-as.integer(sub('SYN-','',d$participant_id));d$value<-i+c(A0B0=0,A0B1=1,A1B0=2,A1B1=5)[d$cell]+ifelse(d$cell=='A1B1',i/10,0);input<-file.path(dest,'SYNTHETIC_factorial.csv');write.csv(d,input,row.names=FALSE);output<-file.path(dest,'factorial');run_cli(c('--mode=contrast',paste0('--config=',file.path(conf,'factorial_within.yml')),paste0('--input=',input),paste0('--output=',output),'--status=provisional'));f<-read.csv(file.path(output,'Planned_Within_Contrasts.csv'));stopifnot(nrow(f)==3,all(f$n_complete==12),abs(f$estimate[3]-2.65)<1e-10)
cat('V61 SYNTHETIC CLI REPORT, PLAN AND FACTORIAL CONTRAST PASS\n')

# Extended default planning must traverse the real CLI, not just isolated formulas.
e<-file.path(dest,'study_plan','Extended_Planning');g<-read.csv(file.path(e,'01_Power_Grid.csv'));extended_required<-read.csv(file.path(e,'02_Required_Sample_Size.csv'));v<-read.csv(file.path(e,'03_Precision_Grid.csv'));q<-read.csv(file.path(e,'04_Required_N_for_Precision.csv'));w<-read.csv(file.path(e,'05_Trial_Count_Sensitivity.csv'));m<-read.csv(file.path(e,'06_Welch_Monte_Carlo.csv'))
stopifnot(length(unique(g$scenario_id))==6,nrow(extended_required)==18,all(extended_required$power>=extended_required$target_power),nrow(v)==14,nrow(q)==2,all(q$half_width<=q$target_half_width),nrow(w)==36,nrow(m)==8,all(m$failed==0),file.info(file.path(e,'01_Power_Curves.png'))$size>1000)
# Old configs still work without any extra outputs.
# Deliberately introduce the original shadowing condition before launching again.
r<-extended_required
stopifnot(is.data.frame(r),is.function(run_cli),is.character(environment(run_cli)$executable),length(environment(run_cli)$executable)==1L)
legacy<-yaml::read_yaml(file.path(conf,'power_plan.yml'));legacy$extended_planning<-NULL;lc<-file.path(dest,'legacy_plan.yml');yaml::write_yaml(legacy,lc);lo<-file.path(dest,'legacy_plan');run_cli(c('--mode=plan',paste0('--config=',lc),paste0('--output=',lo)));stopifnot(!dir.exists(file.path(lo,'Extended_Planning')),identical(read.csv(file.path(lo,'02_Required_Sample_Size.csv')),p))
cat('V62 EXTENDED PLAN AND LEGACY CONFIG CLI REGRESSIONS PASS\n')

# Extended-only profile needs no artificial paired-study section.
solo<-yaml::read_yaml(file.path(conf,'power_plan.yml'));solo$planning<-NULL;solo$extended_planning$power<-solo$extended_planning$power[1];solo$extended_planning$precision<-NULL;solo$extended_planning$trial_count<-NULL;solo$extended_planning$welch_simulation<-NULL
sc<-file.path(dest,'extended_only.yml');yaml::write_yaml(solo,sc);so<-file.path(dest,'extended_only');run_cli(c('--mode=plan',paste0('--config=',sc),paste0('--output=',so)));stopifnot(!file.exists(file.path(so,'01_Power_Grid.csv')),nrow(read.csv(file.path(so,'Extended_Planning','02_Required_Sample_Size.csv')))==3,file.exists(file.path(so,'Effective_Planning_Config.yml')))
cat('V62 EXTENDED-ONLY CONFIG AND CLI EXECUTABLE ISOLATION PASS\n')

source(file.path(here,'Test-Factorial.R'));b64_test_cli(dest,run_cli,conf)
