# Synthetic regression; never reads private study files. Exercise actual report
# renderer with two cohorts, verify numbers, plot index, and export allowlist.
for(f in c(list.files('R',pattern='\\.R$',full.names=TRUE),'run_pipeline.R'))parse(f)
cat('ALL R SOURCES PARSE PASS\n')
source('R/00_common.R');source('R/17_advanced_methods_v53.R');source('R/30_publication_v58_18.R')
stopifnot(requireNamespace('ggplot2',quietly=TRUE),requireNamespace('gridExtra',quietly=TRUE),requireNamespace('writexl',quietly=TRUE))
cfg<-list(experiment=list(design=list(type='within',condition_names=c('red','gray'))),survey=list(fields=list(age=list(column='age'))),analysis=list(sample_status='research',enable_inference=TRUE,minimum_n=3,contrasts=list(list(name='red_minus_gray',treatment='red',control='gray')),outcomes=list(list(name='intended_mean',primary=TRUE),list(name='earned_dollars',primary=FALSE))))
a<-data.frame(participant_number=paste0('PRIVATE_ID_',1:6),assigned_group=rep(c('Gray then Red','Red then Gray'),3),gray_intended_mean=c(30,42,55,65,45,53),red_intended_mean=c(22,36,52,60,37,40),gray_earned_dollars=c(20,25,34,23,42,36),red_earned_dollars=c(20,24,22,29,39,32),age=21,secret_raw='PRIVATE_CONTACT_SENTINEL',empty_col=NA_character_,stringsAsFactors=FALSE)
z<-rbind(a,transform(a[1,,drop=FALSE],participant_number='PRIVATE_ID_7',gray_intended_mean=30,red_intended_mean=65,gray_earned_dollars=25,red_earned_dollars=34),transform(a[2,,drop=FALSE],participant_number='PRIVATE_ID_8',gray_intended_mean=32,red_intended_mean=55,gray_earned_dollars=22,red_earned_dollars=33))
# Optional publication templates and defaults are independently specified.
full_policy<-bart18_policy('configs/examples/publication_full')
basic_policy<-bart18_policy('configs/examples/publication_basic')
stopifnot(identical(full_policy$selected_outcomes,c('exploded_count','actual_mean')),
 identical(full_policy$colors$control,'#4477AA'),full_policy$axis_steps$earned_dollars==2,
 full_policy$dpi==320,identical(basic_policy$styles,c('bar','paired_advanced')),
 !isTRUE(basic_policy$secondary_panels),basic_policy$dpi==240)
ct<-cfg$analysis$contrasts[[1]];p<-bart18_defaults();p$dpi<-72
# Explicitly select the outcomes present in this unit-test experiment.
p$selected_outcomes<-c('intended_mean','earned_dollars')
stopifnot(length(bart18_sets(p$styles,TRUE))==7,length(bart18_sets(p$styles,FALSE))==3)
pairs<-bart18_pairs(a,ct,'intended_mean',a$participant_number);s<-bart18_stat(pairs,cfg,'intended_mean',ct,'Primary');t<-stats::t.test(a$red_intended_mean,a$gray_intended_mean,paired=TRUE)
stopifnot(abs(s$p_two_sided-t$p.value)<1e-12,abs(s$cohens_dz-mean(a$red_intended_mean-a$gray_intended_mean)/sd(a$red_intended_mean-a$gray_intended_mean))<1e-12,abs(s$hedges_gz)<abs(s$cohens_dz),s$hedges_gz<0)
stopifnot(abs(bart18_family(rbind(s,s),p)$p_bonferroni[1]-min(1,2*s$p_two_sided))<1e-12)
off<-cfg;off$analysis$enable_inference<-FALSE;stopifnot(is.na(bart18_stat(pairs,off,'intended_mean',ct,'Primary')$p_two_sided))
stopifnot(!'empty_col'%in%names(bart18_clean(a)),all(bart18_slug(c('a b','c d'))==c('a_b','c_d')))
cat('PAIRED T / DZ / GZ / BONFERRONI / EMPTY COLUMN / GATE PASS\n')
root<-tempfile('bart18_');dir.create(root)
# Delivery must verify a freshly rendered file, not a previous output.
probe<-file.path(root,'delivery.png')
bart_png_deliver(probe,function(tmp){
  grDevices::png(tmp,width=300,height=300)
  tryCatch({graphics::plot.new();graphics::text(.5,.5,"Fictional delivery")},finally=grDevices::dev.off())
})
stopifnot(bart_png_complete(probe))
prior<-unname(tools::md5sum(probe))
missing<-tryCatch(bart_png_deliver(probe,function(tmp)invisible(NULL)),error=identity)
stopifnot(inherits(missing,'error'),grepl('complete new image',conditionMessage(missing),fixed=TRUE),identical(prior,unname(tools::md5sum(probe))))
corrupt<-tryCatch(bart_png_deliver(probe,function(tmp)writeLines('not an image',tmp)),error=identity)
stopifnot(inherits(corrupt,'error'),identical(prior,unname(tools::md5sum(probe))))
blocked<-file.path(root,'blocked.png');dir.create(blocked)
err<-tryCatch(bart_png_deliver(blocked,function(tmp)stop('must not render')),error=identity)
stopifnot(inherits(err,'error'),grepl('destination unavailable',conditionMessage(err),fixed=TRUE))
cat('FRESH PNG DELIVERY / STALE FILE / INVALID IMAGE / BLOCKED DESTINATION PASS\n')

# All seven actual combination layouts for one outcome, no redundant panels.
p$secondary_panels<-FALSE;p$all_outcome_panels<-FALSE;p$selected_panels<-FALSE
sm<-bart18_figure_suite(list(intended_mean=pairs),ct,file.path(root,'variants'),p,'intended_mean',list(intended_mean=c(20,90)))
stopifnot(nrow(sm)==7,all(file.exists(file.path(root,'variants',sm$file))))
cat('SEVEN ACTUAL FIGURE COMBINATIONS RENDER PASS\n')
# Entire report with actual added cases, all three styles, and QA figures.
p$combinations<-FALSE;p$secondary_panels<-TRUE;p$all_outcome_panels<-TRUE;p$selected_panels<-TRUE;p$exploratory<-TRUE;p$legacy_figures<-FALSE
engine<-file.path(root,'engine');dir.create(engine);g<-file.path(engine,'analyzed','sensitivity','groups','color_recognition');dir.create(g,recursive=TRUE)
expanded<-data.frame(participant_number=z$participant_number,cohort=ifelse(z$participant_number%in%a$participant_number,'registered_primary','sensitivity_only_addback'))
bart18_capture(engine,z,expanded);bart18_capture(g,z,expanded)
native_qc<-data.frame(participant_number=c('PRIVATE_ID_1','PRIVATE_ID_2'),field=c('intended_mean','earned_dollars'),exported=c('30','PRIVATE_CONTACT_SENTINEL'),reconstructed=c(31,25),status=c('different','native_non_numeric'),match=c(FALSE,FALSE),stringsAsFactors=FALSE)
report<-bart18_publish(a,list(summary=a[,c('participant_number','gray_intended_mean','red_intended_mean','gray_earned_dollars','red_earned_dollars')],trials=data.frame()),list(),cfg,engine,root,p,data.frame(),list(),list(),list(),native_qc=native_qc)
stopifnot(file.exists(file.path(report,'PUBLICATION_COMPLETE.txt')))
# Regression: the exploratory two-order path must render actual plots.
for (cohort in c('Primary','Sensitivity_color_recognition')) {
  for (outcome in c('intended_mean','earned_dollars')) {
    plot_file <- file.path(report,'Private_Report','05_Figures','red_minus_gray',cohort,'By_Order',paste0(outcome,'.png'))
    stopifnot(file.exists(plot_file), file.info(plot_file)$size > 0)
  }
}
cat('EXPLORATORY BY-ORDER PUBLICATION FIGURES PASS\n')
share<-file.path(report,'Shareable_Candidate');priv<-file.path(report,'Private_Report')
stopifnot(file.exists(file.path(priv,'06_Diagnostics','Tables','Native_Discrepancies_Only.csv')),any(grepl('REVIEW REQUIRED',readLines(file.path(priv,'00_Overview','DATA_QUALITY.txt')),fixed=TRUE)),any(grepl('Discrepant/non-numeric: 2',readLines(file.path(share,'Logs','Data_Quality.txt')),fixed=TRUE)))
stopifnot(file.exists(file.path(share,'Participant_Summaries','Sensitivity_color_recognition.csv')),!file.exists(file.path(share,'Participant_Summaries','Sensitivity_Combined.csv')))
for(f in list.files(share,pattern='\\.(csv|txt|yml)$',recursive=TRUE,full.names=TRUE)){
 x<-readLines(f,warn=FALSE);stopifnot(!any(grepl('PRIVATE_ID_|PRIVATE_CONTACT_SENTINEL|secret_raw',x)))
}
stopifnot(file.exists(file.path(priv,'06_Diagnostics','red_minus_gray','Primary','Figures','Leave_One_Out','Effect_Size.png')))
stopifnot(file.exists(file.path(share,'Diagnostics','red_minus_gray','Sensitivity_color_recognition','Tables','Leave_One_Out_Full.csv')))
privs<-read.csv(file.path(priv,'03_Processed','Primary_Participant_Summaries.csv'),check.names=FALSE);stopifnot(!'empty col'%in%names(privs),'Participant ID'%in%names(privs))
# An image delivery failure must abort publication before replacing the old report.
previous_files<-sort(list.files(report,recursive=TRUE,full.names=TRUE));previous_hashes<-tools::md5sum(previous_files)
original_save<-bart18_save
bart18_save<-function(g,path,p,w=4,h=3.5)bart_png_deliver(path,function(tmp)invisible(NULL))
failed<-tryCatch(bart18_publish(a,list(summary=a[,c('participant_number','gray_intended_mean','red_intended_mean','gray_earned_dollars','red_earned_dollars')],trials=data.frame()),list(),cfg,engine,root,p,data.frame(),list(),list(),list(),native_qc=native_qc),error=identity,finally={bart18_save<-original_save})
stopifnot(inherits(failed,'error'),grepl('complete new image',conditionMessage(failed),fixed=TRUE),identical(previous_files,sort(list.files(report,recursive=TRUE,full.names=TRUE))),identical(previous_hashes,tools::md5sum(previous_files)))
cat('FAILED FIGURE BUILD PRESERVES PREVIOUS PUBLICATION PASS\n')
unlink(root,recursive=TRUE)
cat('SYNTHETIC REPORT / EXPANDED COHORT / NO DUPLICATE COMBINED COHORT / SHAREABLE ALLOWLIST / DIAGNOSTICS PASS\n')
