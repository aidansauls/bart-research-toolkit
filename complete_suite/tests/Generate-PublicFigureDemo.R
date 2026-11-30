#!/usr/bin/env Rscript
# Reproducible synthetic-only example. Does NOT use private paired_demo data.
args<-commandArgs(trailingOnly=TRUE)
if(length(args)!=1L)stop('Usage: Rscript Generate-PublicFigureDemo.R <output-folder>',call.=FALSE)
root<-normalizePath(args[[1]],winslash='/',mustWork=FALSE)
processed<-file.path(root,'Private_Report','03_Processed')
dir.create(processed,recursive=TRUE,showWarnings=FALSE)
set.seed(827173)
thresholds<-17L+(seq_len(30L)*37L)%%101L
fields<-c('Mean intended pumps','Earnings ($)','Explosions','Mean actual pumps','Intended-pump SD')
participants<-14L;rows<-vector('list',participants);trials<-vector('list',participants*2L)
for(i in seq_len(participants)) {
 id<-paste0('SYN',sprintf('%02d',i))
 order<-if(i%%2L) 'Gray then Red' else 'Red then Gray'
 one<-data.frame('Participant ID'=id,'Condition order'=order,check.names=FALSE)
 latent<-stats::rnorm(1,0,7)
 for(cond in c('Gray','Red')){
  shift<-if(cond=='Gray')0 else 4
  if(i>12L && cond=='Red')shift<-shift-9
  intended<-pmin(90L,pmax(10L,as.integer(round(43+latent+shift+stats::rnorm(30,0,9)))))
  burst<-as.integer(intended>=thresholds)
  actual<-pmin(intended,thresholds)
  earned<-ifelse(burst==1L,0L,5L*intended)
  vals<-c(mean(intended),sum(earned)/100,sum(burst),mean(actual),stats::sd(intended))
  for(j in seq_along(fields))one[[paste0(cond,': ',fields[[j]])]]<-vals[[j]]
  trials[[2L*(i-1L)+if(cond=='Gray')1L else 2L]]<-data.frame(participant=id,condition=cond,trial=seq_len(30),threshold=thresholds,
    intended_pumps=intended,actual_pumps=actual,exploded=burst,earned_cents=earned,stringsAsFactors=FALSE)
 }
 rows[[i]]<-one
}
d<-do.call(rbind,rows)
utils::write.csv(d[1:12,,drop=FALSE],file.path(processed,'Primary_Participant_Summaries.csv'),row.names=FALSE)
utils::write.csv(d,file.path(processed,'Sensitivity_color_recognition_Participant_Summaries.csv'),row.names=FALSE)
utils::write.csv(do.call(rbind,trials),file.path(root,'Synthetic_Trials_For_Verification.csv'),row.names=FALSE)
writeLines(c('PUBLIC SYNTHETIC FIGURE DEMO. All participant IDs and responses were generated in code.',
  'No study participant, survey, demographic, or experimenter data were used.',
  'RunPublicFigureExample.ps1 uses these processed synthetic summaries and main_figures.yml.',
  'This proves figure generation and config routing. It does not by itself verify PsyToolkit import, identity review, or analysis of raw inputs.',
  'For the standard raw-input examples, use BART.bat -Action Examples.'),file.path(root,'README_SYNTHETIC.txt'))
cat('SYNTHETIC DATA GENERATED: primary n=12, expanded n=14; 840 balloon trials in separate verification file.\n')
