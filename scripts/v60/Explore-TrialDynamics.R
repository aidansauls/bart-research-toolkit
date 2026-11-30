#!/usr/bin/env Rscript
# Exploratory analyses: trial-by-trial intended-pump trends and post-explosion changes.
# Only subject-level statistics are used for inference; never treat trials as independent people.
# Base R only, no external dependencies.
args <- commandArgs(trailingOnly = TRUE)
arg <- function(key, default=NULL) {
  val <- grep(paste0('^--',key,'='), args, value=TRUE)
  if (length(val)) substring(tail(val,1), nchar(key)+4) else default
}
input <- arg('input')
out <- arg('output')
status <- arg('status','exploratory')
if (is.null(input) || !file.exists(input)) stop('Required --input=<Balloon_Trials_Long.csv> missing')
if (is.null(out) || !nzchar(out)) stop('Required --output=<folder> missing')
dir.create(out,recursive=TRUE,showWarnings=FALSE)
figdir <- file.path(out,'Figures'); dir.create(figdir,recursive=TRUE,showWarnings=FALSE)
colnames_clean <- function(x) gsub('^_+|_+$','',gsub('[^a-z0-9]+','_',tolower(trimws(x))))
source <- read.csv(input, check.names=FALSE,stringsAsFactors=FALSE,na.strings=c('','NA','NaN','NULL'))
names(source) <- colnames_clean(names(source))
required <- c('participant_id','condition','trial','intended_pumps')
missing <- setdiff(required,names(source))
if(length(missing)) stop('Missing required trial columns: ',paste(missing,collapse=', '))
if(!'period' %in% names(source)) source$period <- NA_integer_
if(!'exploded' %in% names(source)) source$exploded <- NA_real_
if(!'decision_ms' %in% names(source)) source$decision_ms <- NA_real_
source$participant_id <- trimws(as.character(source$participant_id))
source$condition <- tolower(trimws(as.character(source$condition)))
source$trial <- suppressWarnings(as.integer(source$trial))
source$period <- suppressWarnings(as.integer(source$period))
source$intended_pumps <- suppressWarnings(as.numeric(source$intended_pumps))
source$exploded <- suppressWarnings(as.numeric(source$exploded))
source$decision_ms <- suppressWarnings(as.numeric(source$decision_ms))
source <- source[!is.na(source$participant_id) & nzchar(source$participant_id) &
  !is.na(source$condition) & nzchar(source$condition) & is.finite(source$trial),,drop=FALSE]
if(!nrow(source)) stop('No trials with valid participant, condition and trial')
# A valid within-condition transition must be between adjacent trial numbers.
key <- paste(source$participant_id, source$condition, source$period, source$trial,sep='|')
if(anyDuplicated(key)) stop('Duplicate participant/condition/period/trial keys: analysis would double count rows')
source <- source[order(source$participant_id,source$condition,source$period,source$trial),,drop=FALSE]
writeout <- function(d,file){write.csv(d,file.path(out,file),row.names=FALSE,na='')}
empty <- function(cols){a <- as.data.frame(setNames(replicate(length(cols),character(0),simplify=FALSE),cols));a}
ci <- function(x){x<-x[is.finite(x)];n<-length(x);s<-if(n>=2)sd(x)else NA_real_;m<-if(n)mean(x)else NA_real_;margin<-if(n>=2)qt(0.975,n-1)*s/sqrt(n)else NA_real_;c(n=n,mean=m,sd=s,lower=m-margin,upper=m+margin)}
testvec <- function(x,label){
 x<-x[is.finite(x)];n<-length(x);a<-ci(x);p<-NA_real_;tt<-NA_real_;df<-if(n>=2)n-1 else NA_real_;d<-NA_real_;gz<-NA_real_;why<-'insufficient_n'
 if(n>=3 && a[['sd']]>1e-12){z<-t.test(x,mu=0,alternative='two.sided',conf.level=.95);p<-z$p.value;tt<-unname(z$statistic);d<-a[['mean']]/a[['sd']];gz<-d*(1-3/(4*(n-1)-1));why<-'exploratory_two_sided'}
 else if(n>=3){why<-'constant_difference_no_t_test'}
 data.frame(contrast=label,n=n,mean_difference=unname(a['mean']),sd_difference=unname(a['sd']),
   ci95_lower=unname(a['lower']),ci95_upper=unname(a['upper']),t=tt,df=df,p_two_sided=p,
   cohens_dz=d,hedges_gz=gz,status=why,stringsAsFactors=FALSE)
}
# Subject-level slopes (pumps per trial); do not pool all repeated observations into one regression.
splitpc <- split(source,interaction(source$participant_id,source$condition,drop=TRUE,lex.order=TRUE))
slopes <- lapply(splitpc,function(d){
 d<-d[is.finite(d$intended_pumps),,drop=FALSE]; if(nrow(d)<4 || length(unique(d$trial))<4)return(NULL)
 data.frame(participant_id=d$participant_id[1],condition=d$condition[1],n_trials=nrow(d),
            mean_pumps=mean(d$intended_pumps),slope_pumps_per_trial=unname(coef(lm(intended_pumps~trial,data=d))[2]),stringsAsFactors=FALSE)
})
slopes<-Filter(Negate(is.null),slopes)
slopes<-if(length(slopes))do.call(rbind,slopes)else empty(c('participant_id','condition','n_trials','mean_pumps','slope_pumps_per_trial'))
writeout(slopes,'01_Participant_Slopes_PRIVATE.csv')
slope_tests<-list()
for(condition in sort(unique(as.character(slopes$condition)))){
 x<-as.numeric(slopes$slope_pumps_per_trial[slopes$condition==condition]);slope_tests[[length(slope_tests)+1]]<-testvec(x,paste0(condition,' slope versus zero'))
}
if(all(c('red','gray')%in%slopes$condition)){
 a<-slopes[slopes$condition=='red',c('participant_id','slope_pumps_per_trial')]
 b<-slopes[slopes$condition=='gray',c('participant_id','slope_pumps_per_trial')]
 v<-merge(a,b,by='participant_id',suffixes=c('_red','_gray'))
 slope_tests[[length(slope_tests)+1]]<-testvec(v$slope_pumps_per_trial_red-v$slope_pumps_per_trial_gray,'red minus gray slopes (paired)')
}
slope_tests<-if(length(slope_tests))do.call(rbind,slope_tests)else empty(c('contrast','n','mean_difference','sd_difference','ci95_lower','ci95_upper','t','df','p_two_sided','cohens_dz','hedges_gz','status'))
slope_tests$bonferroni_p<-p.adjust(slope_tests$p_two_sided,'bonferroni')
writeout(slope_tests,'02_Trial_Trend_Tests.csv')
# Per-trial summaries; each participant contributes at most one observation at each trial/color.
bytrial<-split(source,interaction(source$condition,source$trial,drop=TRUE))
trend<-lapply(bytrial,function(d){q<-ci(d$intended_pumps);data.frame(condition=d$condition[1],trial=d$trial[1],n_participants=q['n'],
 mean_intended_pumps=q['mean'],sd_intended_pumps=q['sd'],ci95_lower=q['lower'],ci95_upper=q['upper'])})
trend<-if(length(trend))do.call(rbind,trend)else empty(c('condition','trial','n_participants','mean_intended_pumps','sd_intended_pumps','ci95_lower','ci95_upper'))
trend<-trend[order(trend$condition,trend$trial),,drop=FALSE]
writeout(trend,'03_Intended_Pumps_By_Trial.csv')
# One transition is t-1 -> t, within participant, condition and period, only when adjacent.
trans <- list()
for(d in splitpc){d<-d[order(d$period,d$trial),,drop=FALSE];if(nrow(d)<2)next
 for(i in 2:nrow(d)){
  prev<-d[i-1,,drop=FALSE];now<-d[i,,drop=FALSE]
  if(is.finite(prev$period) && is.finite(now$period) && prev$period!=now$period)next
  if(now$trial!=prev$trial+1 || !is.finite(now$intended_pumps) || !is.finite(prev$intended_pumps) ||
     !is.finite(prev$exploded) || !(prev$exploded %in% c(0,1)))next
  trans[[length(trans)+1]]<-data.frame(participant_id=now$participant_id,condition=now$condition,
        previous_trial=prev$trial,trial=now$trial,previous_explosion=as.integer(prev$exploded),
        delta_intended_pumps=now$intended_pumps-prev$intended_pumps, stringsAsFactors=FALSE)
 }
}
trans<-if(length(trans))do.call(rbind,trans)else empty(c('participant_id','condition','previous_trial','trial','previous_explosion','delta_intended_pumps'))
writeout(trans,'04_Transitions_PRIVATE.csv')
# Equal weighting of eligible participants, not of transitions, for inference.
cellmean <- function(d) data.frame(participant_id=d$participant_id[1],condition=d$condition[1],previous_explosion=d$previous_explosion[1],
 n_transitions=nrow(d),mean_delta=mean(d$delta_intended_pumps))
cells<-if(nrow(trans))do.call(rbind,lapply(split(trans,interaction(trans$participant_id,trans$condition,trans$previous_explosion,drop=TRUE)),cellmean)) else
 empty(c('participant_id','condition','previous_explosion','n_transitions','mean_delta'))
writeout(cells,'05_Participant_Transition_Means_PRIVATE.csv')
postsummary<-list();posttests<-list()
for(condition in c(sort(unique(as.character(cells$condition))),'overall')){
 d<-if(condition=='overall')cells else cells[cells$condition==condition,,drop=FALSE]
 if(!nrow(d))next
 # Overall participant summary pools color-specific transition observations, but every participant gets one weight.
 if(condition=='overall'){
   # Sum counts to build within-person weighted average across conditions (prevents duplicate participant/status rows).
   d <- do.call(rbind,lapply(split(d,interaction(d$participant_id,d$previous_explosion,drop=TRUE)),function(x)
    data.frame(participant_id=x$participant_id[1],condition='overall',previous_explosion=x$previous_explosion[1],
      n_transitions=sum(x$n_transitions),mean_delta=weighted.mean(x$mean_delta,x$n_transitions))))
 }
 for(burst in c(0L,1L)){
   a<-d[d$previous_explosion==burst,,drop=FALSE];q<-ci(a$mean_delta)
   postsummary[[length(postsummary)+1]]<-data.frame(condition=condition,previous_explosion=burst,
     n_participants=unname(q['n']),n_transitions=sum(a$n_transitions),mean_participant_delta=unname(q['mean']),
     sd_participant_delta=unname(q['sd']),ci95_lower=unname(q['lower']),ci95_upper=unname(q['upper']))
 }
 yes<-d[d$previous_explosion==1,c('participant_id','mean_delta')]
 no<-d[d$previous_explosion==0,c('participant_id','mean_delta')]
 paired<-merge(yes,no,by='participant_id',suffixes=c('_after_explosion','_after_no_explosion'))
 posttests[[length(posttests)+1]]<-testvec(paired$mean_delta_after_explosion-paired$mean_delta_after_no_explosion,
  paste0(condition,': post-explosion minus post-nonexplosion change'))
}
postsummary<-if(length(postsummary))do.call(rbind,postsummary)else empty(c('condition','previous_explosion','n_participants','n_transitions','mean_participant_delta','sd_participant_delta','ci95_lower','ci95_upper'))
posttests<-if(length(posttests))do.call(rbind,posttests)else empty(c('contrast','n','mean_difference','sd_difference','ci95_lower','ci95_upper','t','df','p_two_sided','cohens_dz','hedges_gz','status'))
posttests$bonferroni_p<-p.adjust(posttests$p_two_sided,'bonferroni')
writeout(postsummary,'06_Post_Explosion_Descriptives.csv')
writeout(posttests,'07_Post_Explosion_Paired_Tests.csv')
paired_overall <- if(nrow(posttests))posttests$n[posttests$contrast=='overall: post-explosion minus post-nonexplosion change'] else integer(0)
if(length(paired_overall)!=1L) paired_overall<-0L
qc <- data.frame(metric=c('source_rows','unique_participants','valid_pump_trials','valid_decision_ms','recorded_explosions','valid_transitions','unique_participants_with_transitions',
  'participants_with_both_explosion_statuses','sample_context'),
 value=as.character(c(nrow(source),length(unique(source$participant_id)),sum(is.finite(source$intended_pumps)),
 sum(is.finite(source$decision_ms)),sum(source$exploded==1,na.rm=TRUE),nrow(trans),length(unique(trans$participant_id)),
 paired_overall,status)),stringsAsFactors=FALSE)
writeout(qc,'00_Data_Coverage.csv')
fmt <- function(x, digits=3){if(length(x)!=1L || !is.finite(x)) 'N/A' else formatC(x,format='f',digits=digits)}
summary <- c('EXPLORATORY TRIAL DYNAMICS — reader summary',
 paste('Source participants:',length(unique(source$participant_id)),'| recorded trial rows:',nrow(source)),
 paste('Sample:',status),
 'Unit of inference: participant, not balloon trial. Two-sided tests, Bonferroni p within each displayed family.',
 '')
r <- slope_tests[slope_tests$contrast=='red minus gray slopes (paired)',,drop=FALSE]
if(nrow(r)==1){
 summary <- c(summary,paste0('Red minus gray intended-pump slope difference: ',fmt(r$mean_difference),' pumps/trial; N=',r$n,
   '; 95% CI [',fmt(r$ci95_lower),', ',fmt(r$ci95_upper),']; p=',fmt(r$p_two_sided,4),
   '; Bonferroni p=',fmt(r$bonferroni_p,4),'.'))
}else summary<-c(summary,'Red minus gray paired slope contrast unavailable for this design / incomplete data.')
r <- posttests[posttests$contrast=='overall: post-explosion minus post-nonexplosion change',,drop=FALSE]
if(nrow(r)==1){
 summary <- c(summary,paste0('After-explosion minus after-nonexplosion change in next intended target: ',fmt(r$mean_difference),
  ' pumps; N=',r$n,'; 95% CI [',fmt(r$ci95_lower),', ',fmt(r$ci95_upper),']; p=',fmt(r$p_two_sided,4),
  '; Bonferroni p=',fmt(r$bonferroni_p,4),'.'))
}else summary<-c(summary,'Post-explosion paired contrast unavailable: missing status data or insufficient within-person variation.')
summary<-c(summary,'',
 'Trend and post-explosion analyses are observational/exploratory, not preregistered or causal.',
 'Explosions follow higher selected pump targets more often; regression to the mean may explain part of the negative next-trial change.',
 'Do not replace the original study primary endpoint with these post-hoc outcomes.',
 'An earlier report may state these analyses were unavailable. This appendix provides them for the listed data/participants only.')
writeLines(summary,file.path(out,'00_FINDINGS_SUMMARY.txt'),useBytes=TRUE)
# Figures: reader-friendly, no individual identities.
if(nrow(trend)){
 png(file.path(figdir,'01_Intended_Pumps_Across_Trials.png'),width=1500,height=900,res=170)
 op<-par(mar=c(5,5,2,1)+.1)
 cs<-unique(as.character(trend$condition));pal<-c(red='#b44647',gray='#52798c')
 yr<-range(c(trend$ci95_lower,trend$ci95_upper,trend$mean_intended_pumps),na.rm=TRUE)
 plot(NA,xlim=range(trend$trial),ylim=yr,xlab='Balloon number within color block',ylab='Mean intended pumps',las=1)
 grid(col='#dedede')
 for(j in seq_along(cs)){
  d<-trend[trend$condition==cs[j],];col<-if(cs[j]%in%names(pal))pal[cs[j]] else c('#50826e','#9a7144')[((j-1)%%2)+1]
  ok<-is.finite(d$ci95_lower)&is.finite(d$ci95_upper)
  if(sum(ok)>=2)polygon(c(d$trial[ok],rev(d$trial[ok])),c(d$ci95_lower[ok],rev(d$ci95_upper[ok])),col=adjustcolor(col,alpha.f=.17),border=NA)
  lines(d$trial,d$mean_intended_pumps,col=col,lwd=2.7)
 }
 legend('topright',legend=cs,col=vapply(cs,function(x)if(x%in%names(pal))pal[x] else '#50826e',character(1)),lwd=2.8,bty='n',title='Condition')
 par(op);dev.off()
}
if(nrow(postsummary)){
 png(file.path(figdir,'02_Change_After_Explosion.png'),width=1500,height=900,res=170)
 op<-par(mar=c(7,5,2,1)+.1)
 d<-postsummary[postsummary$condition!='overall',];if(!nrow(d))d<-postsummary
 d$label<-paste0(d$condition,ifelse(d$previous_explosion==1,' / after burst',' / after nonburst'))
 values<-d$mean_participant_delta;values[!is.finite(values)]<-0
 ymax<-max(c(values,d$ci95_upper,0),na.rm=TRUE);ymin<-min(c(values,d$ci95_lower,0),na.rm=TRUE)
 bars<-barplot(values,names.arg=d$label,las=2,ylim=c(ymin-1,ymax+1),col=ifelse(d$previous_explosion==1,'#ad696a','#7199ab'),
  ylab='Mean change in intended pumps on next balloon',cex.names=.85,axes=FALSE)
 axis(2,las=1);abline(h=0,col='#555555')
 ok<-is.finite(d$ci95_lower)&is.finite(d$ci95_upper)
 if(any(ok))arrows(bars[ok],d$ci95_lower[ok],bars[ok],d$ci95_upper[ok],angle=90,code=3,length=.06,lwd=2)
 par(op);dev.off()
}
readme<-c(
 'TRIAL-LEVEL EXPLORATORY ANALYSES — not preregistered or causal',
 paste('Input:',normalizePath(input,mustWork=TRUE)),paste('Sample context:',status),
 'Intended-pump trend: each participant/color receives an OLS slope in pumps per trial; one-sample and paired t tests use participants as the units.',
 'Post-explosion: change = intended target on next balloon MINUS current target, within one uninterrupted color/period block.',
 'The post-explosion contrast is each participant\'s mean change after an explosion MINUS after a non-explosion.',
 'Only participants with both event types enter the paired comparison. All p values two-sided, exploratory, plus Bonferroni within each analysis family.',
 'Negative change means fewer intended pumps on the next balloon. Does NOT establish explosions caused that change.',
 'Previous high targets influence explosion odds; regression to mean, fixed thresholds, fatigue, trial order, and selection are confounds.',
 'Decision_ms includes help/instruction access; it does not measure pure motor reaction time.',
 'PRIVATE denotes participant-level data and belongs in private verification, never a public repository export.',
 'No missing values or absent explosion flags are silently interpreted as non-explosions.',
 'These results supplement the existing descriptive RT and trial-learning outputs; they do not overwrite primary tests.'
)
writeLines(readme,file.path(out,'READ_ME.txt'),useBytes=TRUE)
cat('TRIAL DYNAMICS COMPLETE:',nrow(source),'trials;',length(unique(source$participant_id)),'participants;',nrow(trans),'transitions\n')
cat('RESULTS:',normalizePath(out,mustWork=TRUE),'\n')
