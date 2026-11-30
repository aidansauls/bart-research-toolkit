# Synthetic test of trial structure, adjacency and subject-level inferential outputs. No human records.
args<-commandArgs(trailingOnly=TRUE)
if(length(args)<2)stop('Usage: Test-TrialDynamics.R Explore-TrialDynamics.R output-parent')
script<-args[1]; parent<-args[2]
dir.create(parent,recursive=TRUE,showWarnings=FALSE)
rows<-list()
for(i in 1:8)for(c in c('red','gray'))for(t in 1:12){
 target<-round(21+i+(if(c=='red') -4 else 3)+2*t+((i*t)%%8)+ifelse(t%%4==0,4,0))
 rows[[length(rows)+1]]<-data.frame(`Participant ID`=sprintf('SYN-QA-%03d',i),condition=c,
      period=if(c=='red') 1 else 2,trial=t,`intended pumps`=target,
      exploded=as.integer(t%%5==0 || (i%%3==0 && t%%4==0)),`decision ms`=1100+30*t+i*19,check.names=FALSE)
}
d<-do.call(rbind,rows)
input<-file.path(parent,'SYNTHETIC_TRIAL_QA.csv');output<-file.path(parent,'result')
write.csv(d,input,row.names=FALSE)
rscript<-file.path(R.home('bin'),if(.Platform$OS.type=='windows')'Rscript.exe' else 'Rscript')
cmd<-c('--vanilla',shQuote(normalizePath(script)),paste0('--input=',shQuote(normalizePath(input))),
       paste0('--output=',shQuote(normalizePath(output,mustWork=FALSE))), '--status=SYNTHETIC_QA')
status<-suppressWarnings(system2(rscript,cmd,stdout=TRUE,stderr=TRUE)); exitcode<-attr(status,'status')
if(is.null(exitcode))exitcode<-0
if(exitcode!=0)stop('Trial dynamics test failed: ',paste(status,collapse='\n'))
read<-function(n)read.csv(file.path(output,n),check.names=FALSE)
qc<-read('00_Data_Coverage.csv')
get<-function(k)as.character(qc$value[qc$metric==k])
stopifnot(get('source_rows')=='192',get('unique_participants')=='8',get('valid_transitions')=='176',
          get('participants_with_both_explosion_statuses')=='8')
slopes<-read('02_Trial_Trend_Tests.csv')
post<-read('07_Post_Explosion_Paired_Tests.csv')
stopifnot(nrow(slopes)==3,nrow(post)==3,
          all(slopes$n==8),all(post$n==8),
          all(c('bonferroni_p','p_two_sided','cohens_dz','ci95_lower','ci95_upper')%in%names(post)),
          all(file.exists(file.path(output,'Figures',c('01_Intended_Pumps_Across_Trials.png','02_Change_After_Explosion.png')))))
# Missing explosion data must NOT be classified as no-explosion trials.
d$exploded<-NA_integer_;write.csv(d,input,row.names=FALSE)
out2<-file.path(parent,'missing_burst')
cmd[3]<-paste0('--input=',shQuote(normalizePath(input)))
cmd[4]<-paste0('--output=',shQuote(normalizePath(out2,mustWork=FALSE)))
status2<-suppressWarnings(system2(rscript,cmd,stdout=TRUE,stderr=TRUE));code2<-attr(status2,'status');if(is.null(code2))code2<-0
if(code2!=0)stop('Missing-explosion smoke failed: ',paste(status2,collapse='\n'))
q2<-read.csv(file.path(out2,'00_Data_Coverage.csv'))
stopifnot(as.numeric(q2$value[q2$metric=='valid_transitions'])==0)
cat('TRIAL-DYNAMICS SYNTHETIC QA PASS: 8 paired participants, 192 trials, 176 transitions; missing-explosion guard.\n')
