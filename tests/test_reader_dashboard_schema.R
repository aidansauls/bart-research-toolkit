# Standalone reader contract: blank values are allowed; missing headers are not.
# Purely fictional minimal tables, unrelated to any study or trial fixture.
run_dashboard_contract<-function(){
 root<-tempfile('dashboard_contract_');dir.create(root)
 on.exit(unlink(root,recursive=TRUE,force=TRUE),add=TRUE)
 script<-normalizePath('complete_suite/scripts/Build-ReaderDashboard.R',mustWork=TRUE)
 rscript<-file.path(R.home('bin'),if(.Platform$OS.type=='windows')'Rscript.exe' else 'Rscript')
 write<-function(rel,d){f<-file.path(root,rel);dir.create(dirname(f),recursive=TRUE,showWarnings=FALSE);write.csv(d,f,row.names=FALSE,na='')}
 cohort<-c('Primary','Sensitivity')
 write('02_Results/Primary_Outcome_Tests.csv',data.frame(N=rep(8,5),metric=letters[1:5]))
 write('02_Results/Sensitivity_Outcome_Tests.csv',data.frame(N=rep(11,5),metric=letters[1:5]))
 ar<-data.frame(cohort=cohort,predictor='example',outcome_family='Primary',outcome='mean_intended_pumps',n=c(8,11),measure='Pearson r',effect=c(.2,.3),p=c(.3,.4),p_BH=c(.6,.6),reason_not_tested='')
 assocfile<-'04_Demographics/00_Association_Overview.csv'
 sg<-data.frame(cohort=cohort,predictor='example',category='sample',outcome='mean_intended_pumps',n=c(8,11),gray_mean=6,gray_sd=2,red_mean=7,red_sd=2,mean_red_minus_gray=1,ci95_lower=NA_real_,ci95_upper=NA_real_,cohens_dz=NA_real_,p_two_sided=NA_real_,p_BH_within_cohort=NA_real_,test_status='descriptive_only')
 write('04_Demographics/00_Subgroup_Paired_Results.csv',sg)
 counts<-expand.grid(cohort=cohort,test_type=c('Association','Paired'),outcome_family=c('Primary','Secondary','Exploratory'),stringsAsFactors=FALSE)
 counts$comparisons_listed<-1L;counts$p_values_estimable<-0L;counts$nominal_p_below_0_05<-0L;counts$BH_p_below_0_05<-0L;counts$not_testable<-1L
 write('04_Demographics/00_Significance_Counts.csv',counts)
 write('04_Demographics/00_Any_Association.csv',data.frame(cohort=cohort,predictor='example',tested=0L,p_below_0_05=0L,BH_below_0_05=0L,smallest_p=NA_real_,smallest_p_outcome='',smallest_p_BH=NA_real_))
 write('06_Researcher_Audit/02_Outcome_Differences_By_Researcher.csv',data.frame(cohort=cohort,researcher='fixture',outcome='mean_intended_pumps',n=3L,gray_mean=6,gray_sd=2,red_mean=7,red_sd=2,mean_red_minus_gray=1,ci_lower=NA_real_,ci_upper=NA_real_,paired_p_two_sided=NA_real_,paired_test_status='descriptive_only'))
 write('05_Exploratory/02_Reaction_Time/RT_Exploratory_Condition_Comparison.csv',data.frame(cohort=cohort,measure='median',n_paired=3,paired_red_minus_gray=.1,two_sided_p=NA_real_,test_status='not_estimable'))
 write('01_Figures/Figure_Index.csv',data.frame(relative_to_build_root=paste0('01_Figures/fixture',1:42,'.png'),figure_id=paste0('fixture',1:42),cohort='Primary',style='example'))
 run<-function(fail=FALSE){
  out<-file.path(root,'00_READ_THIS_FIRST.html');unlink(out)
  log<-suppressWarnings(system2(rscript,c('--vanilla',shQuote(script),shQuote(root)),stdout=TRUE,stderr=TRUE))
  code<-attr(log,'status');if(is.null(code))code<-0L
  if(fail){stopifnot(code!=0L,!file.exists(out),any(grepl('Dashboard table missing required columns: reason_not_tested',log,fixed=TRUE)));return(invisible(NULL))}
  if(code!=0L)stop(paste(log,collapse='\n'))
  stopifnot(file.exists(out));paste(readLines(out,warn=FALSE,encoding='UTF-8'),collapse='\n')
 }
 write(assocfile,ar);html<-run()
 stopifnot(grepl('0.3000',html,fixed=TRUE),grepl('3 participants added back',html,fixed=TRUE),grepl('All 42 canonical manuscript figures',html,fixed=TRUE),grepl('<b>42</b>Canonical figures',html,fixed=TRUE),grepl('N/A',html,fixed=TRUE))
 stopifnot(grepl('href="01_Figures/fixture42.png"',html,fixed=TRUE))
 write('01_Figures/Figure_Index.csv',data.frame(relative_to_build_root=paste0('01_Figures/',rep(c('Manuscript','Poster'),each=42),'/fixture',1:84,'.png'),figure_id=paste0('fixture',1:84),cohort='Primary',style='example',presentation=rep(c('manuscript','poster'),each=42)))
 html<-run();stopifnot(grepl('<b>84</b>Canonical figures',html,fixed=TRUE),grepl('<th>Presentation</th>',html,fixed=TRUE),grepl('href="01_Figures/Poster/fixture84.png"',html,fixed=TRUE))
 write('01_Figures/Figure_Index.csv',data.frame(relative_to_build_root='01_Figures/fixture1.png',figure_id='fixture1',cohort='Primary',style='example'))
 html<-run();stopifnot(grepl('All 1 canonical manuscript figures',html,fixed=TRUE),grepl('<b>1</b>Canonical figures',html,fixed=TRUE))
 ar$p<-NA_real_;ar$p_BH<-NA_real_;ar$effect<-NA_real_;ar$reason_not_tested<-'small_sample'
 write(assocfile,ar);html<-run();stopifnot(grepl('No matching rows.',html,fixed=TRUE))
 ar$reason_not_tested<-NULL;write(assocfile,ar);run(TRUE)
 cat('READER DASHBOARD SCHEMA: all-estimable, none-estimable, missing-header rejection PASS\n')
}
run_dashboard_contract()
