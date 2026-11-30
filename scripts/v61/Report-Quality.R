# v63: report-only evidence and uncertainty. No change to scoring or cohort membership.
b63_options <- function(cfg){
 o<-cfg$quality_report
 if(is.null(o)||identical(o$enabled,FALSE))return(NULL)
 if(!isTRUE(o$enabled))stop('quality_report.enabled must be true or false')
 if(is.null(o$bootstrap_reps))o$bootstrap_reps<-2000L
 if(is.null(o$seed))o$seed<-6301L
 if(is.null(o$minimum_valid_fraction))o$minimum_valid_fraction<-.95
 stopifnot(length(o$bootstrap_reps)==1,is.finite(o$bootstrap_reps),o$bootstrap_reps>=200L,o$bootstrap_reps<=50000L,o$bootstrap_reps==floor(o$bootstrap_reps),length(o$seed)==1,is.finite(o$seed),o$seed>=0,o$seed<2147483647,o$seed==floor(o$seed),length(o$minimum_valid_fraction)==1,is.finite(o$minimum_valid_fraction),o$minimum_valid_fraction>0,o$minimum_valid_fraction<=1)
 o
}
b63_effect_names <- function(paired)if(paired)c('Cohen_d_av','Cohen_dz','Hedges_gz','Glass_delta')else c('Cohen_d','Hedges_g','Glass_delta')
b63_effects <- function(x,y,paired){
 delta<-mean(x)-mean(y);sx<-sd(x);sy<-sd(y);nx<-length(x);ny<-length(y)
 if(paired){dz<-b61_div(delta,sd(x-y));return(c(Cohen_d_av=b61_div(delta,(sx+sy)/2),Cohen_dz=dz,Hedges_gz=dz*b61_J(nx-1),Glass_delta=b61_div(delta,sy)))}
 d<-b61_div(delta,sqrt(((nx-1)*sx^2+(ny-1)*sy^2)/(nx+ny-2)))
 c(Cohen_d=d,Hedges_g=d*b61_J(nx+ny-2),Glass_delta=b61_div(delta,sy))
}
b63_effect_ci <- function(x,y,paired,level,min_n,infer,opt){
 nm<-b63_effect_names(paired);B<-as.integer(opt$bootstrap_reps);seed<-as.integer(opt$seed)
 x<-b61_num(x);y<-b61_num(y)
 if(paired){stopifnot(length(x)==length(y));k<-is.finite(x)&is.finite(y);x<-x[k];y<-y[k]}else{x<-x[is.finite(x)];y<-y[is.finite(y)]}
 nx<-length(x);ny<-length(y)
 mat<-matrix(NA_real_,nrow=B,ncol=length(nm),dimnames=list(NULL,nm));reason<-if(!infer)'inference_disabled'else if(min(nx,ny)<min_n)'insufficient_sample'else 'calculated'
 est<-setNames(rep(NA_real_,length(nm)),nm)
 if(min(nx,ny)>=2)est<-b63_effects(x,y,paired)
 if(reason=='calculated'&&any(is.finite(est))){
  # Preserve the caller's RNG state and kind; no impact on other analyses.
  had<-exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE);if(had)old<-get('.Random.seed',envir=.GlobalEnv);kind<-RNGkind()
  on.exit({do.call(RNGkind,as.list(kind));if(had)assign('.Random.seed',old,envir=.GlobalEnv)else if(exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)},add=TRUE)
  set.seed(seed,kind='Mersenne-Twister',normal.kind='Inversion',sample.kind='Rejection')
  for(i in seq_len(B)){ix<-sample.int(nx,nx,replace=TRUE);iy<-if(paired)ix else sample.int(ny,ny,replace=TRUE);mat[i,]<-b63_effects(x[ix],y[iy],paired)}
 }
 ans<-list(effect_CI_method='participant percentile bootstrap (pointwise)',effect_CI_level=level,effect_bootstrap_reps_requested=B,effect_bootstrap_seed=seed)
 for(j in seq_along(nm)){
  v<-mat[,j];v<-v[is.finite(v)];s<-reason;ci<-c(NA_real_,NA_real_)
  if(s=='calculated'){
   if(!is.finite(est[j]))s<-'undefined_point_estimate' else if(length(v)<ceiling(B*opt$minimum_valid_fraction))s<-'too_many_undefined_resamples' else ci<-unname(quantile(v,c((1-level)/2,(1+level)/2),type=7))
  }
  ans[[paste0(nm[j],'_CI_lower')]]<-ci[1];ans[[paste0(nm[j],'_CI_upper')]]<-ci[2];ans[[paste0(nm[j],'_bootstrap_valid')]]<-length(v);ans[[paste0(nm[j],'_CI_status')]]<-s
 }
 as.data.frame(ans,stringsAsFactors=FALSE,check.names=FALSE)
}
b63_pair_diagnostic <- function(x,y,infer){
 stopifnot(length(x)==length(y));x<-b61_num(x);y<-b61_num(y);k<-is.finite(x)&is.finite(y);z<-x[k]-y[k];n<-length(z);s<-b61_sd(z);m<-b61_mean(z)
 loo<-if(n>=2)(sum(z)-z)/(n-1)else numeric();q<-if(n)unname(quantile(z,c(.25,.5,.75),type=7))else rep(NA_real_,3)
 sh<-NA_real_;sh_status<-if(!infer)'inference_disabled'else if(n<3||n>5000||!is.finite(s)||s==0)'not_estimable'else 'calculated'
 if(sh_status=='calculated'){sh<-tryCatch(shapiro.test(z)$p.value,error=function(e)NA_real_);if(!is.finite(sh))sh_status<-'not_estimable'}
 data.frame(participant_rows=length(x),complete_pairs=n,missing_treatment=sum(!is.finite(x)),missing_reference=sum(!is.finite(y)),excluded_from_comparison=sum(!k),difference_sd=s,difference_Q1=q[1],difference_median=q[2],difference_Q3=q[3],difference_IQR=q[3]-q[1],difference_min=if(n)min(z)else NA_real_,difference_max=if(n)max(z)else NA_real_,difference_skewness_moment=if(n>=3&&is.finite(s)&&s>0)mean((z-m)^3)/mean((z-m)^2)^1.5 else NA_real_,paired_correlation=if(n>=3&&sd(x[k])>0&&sd(y[k])>0)cor(x[k],y[k])else NA_real_,shapiro_p=sh,shapiro_status=sh_status,leave_one_out_mean_min=if(length(loo))min(loo)else NA_real_,leave_one_out_mean_max=if(length(loo))max(loo)else NA_real_,leave_one_out_max_abs_change=if(length(loo))max(abs(loo-m))else NA_real_,leave_one_out_sign_change=if(length(loo)&&m!=0)any(sign(loo)!=sign(m))else NA,stringsAsFactors=FALSE)
}
# All checks are explicitly declared. Missing fields/observations are never counted as passes.
b63_integrity <- function(d,rules){
 if(is.null(rules)||!length(rules))return(NULL)
 rows<-lapply(rules,function(r){
  type<-r$type;label<-r$label;stopifnot(is.character(label),length(label)==1,nzchar(label),length(type)==1,type%in%c('difference','sum','equal_count_mean','expected','le','range'))
  fields<-unlist(r$fields,use.names=FALSE);need<-switch(type,difference=3L,sum=3L,equal_count_mean=5L,expected=1L,le=2L,range=1L)
  stopifnot(is.character(fields),length(fields)==need,all(nzchar(fields)),!anyDuplicated(fields))
  tol<-if(is.null(r$tolerance))1e-8 else r$tolerance;stopifnot(length(tol)==1,is.finite(tol),tol>=0)
  if(type=='expected')stopifnot(length(r$value)==1,is.finite(r$value))
  if(type=='range')stopifnot(length(r$lower)==1,length(r$upper)==1,is.finite(r$lower),is.finite(r$upper),r$lower<=r$upper)
  n<-nrow(d);available<-all(fields%in%names(d));eligible<-logical(n);bad<-logical(n);err<-numeric();reason<-''
  if(available){
   v<-lapply(fields,function(f){a<-b61_num(d[[f]]);if(any(!is.na(a)&!is.finite(a)))stop('Nonfinite integrity field: ',f);a});eligible<-Reduce(`&`,lapply(v,is.finite))
   if(type=='equal_count_mean'){eligible<-eligible&v[[4]]==v[[5]]&v[[4]]>0;eligible[is.na(eligible)]<-FALSE}
   e<-switch(type,difference=abs(v[[1]]-(v[[2]]-v[[3]])),sum=abs(v[[1]]-(v[[2]]+v[[3]])),equal_count_mean=abs(v[[1]]-(v[[2]]+v[[3]])/2),expected=abs(v[[1]]-r$value),le=pmax(0,v[[1]]-v[[2]]),range=pmax(0,r$lower-v[[1]],v[[1]]-r$upper))
   err<-e[eligible];bad[eligible]<-err>tol
   if(sum(eligible)<n)reason<-'Some rows lack necessary finite values or equal positive trial counts.'
  }else reason<-paste('Missing fields:',paste(setdiff(fields,names(d)),collapse='; '))
  count<-sum(eligible);fail<-sum(bad);status<-if(!available)'not_available'else if(!count)'not_estimable'else if(fail)'mismatch'else if(count<n)'partial_match'else 'match'
  data.frame(check=label,type=type,participant_rows=n,checked=count,matches=count-fail,mismatches=fail,not_checked=n-count,max_absolute_discrepancy=if(count)max(err)else NA_real_,tolerance=tol,status=status,reason=reason,stringsAsFactors=FALSE)
 })
 do.call(rbind,rows)
}
b63_order_effects <- function(tab,paired){
 # Keep existing point-estimate columns together, then uncertainty metadata before family/status.
 extra<-grep('(_CI_(lower|upper|status)$|_bootstrap_valid$|^effect_CI_|^effect_bootstrap_)',names(tab),value=TRUE)
 if(!length(extra))return(tab)
 anchor<-match('Glass_delta',names(tab));base<-setdiff(names(tab),extra);anchor<-match('Glass_delta',base)
 tab[,append(base,extra,after=anchor),drop=FALSE]
}
b63_summary <- function(stage,tab,diag,checks,audit,cohort,status,level){
 fmt<-function(x)ifelse(is.finite(x),formatC(x,digits=3,format='f'),'N/A')
 p<-function(x)ifelse(is.finite(x),format.pval(x,digits=3,eps=.0001),'N/A')
 lines<-c('START HERE: statistical evidence and data-quality review',paste('Cohort:',cohort,'| inference:',status),paste('Participant rows:',diag$participant_rows[1]),'', 'DATA QUALITY (participant-summary scope only)',paste('All configured participant IDs are present and unique. Numeric outcome parsing passed.'),paste('Complete pairs per outcome:',paste(paste(diag$outcome,diag$complete_pairs,sep=' = '),collapse='; ')))
 if(length(audit)){a<-do.call(rbind,audit);m<-a[!is.na(a$mapped_nonresponse)&a$mapped_nonresponse>0,,drop=FALSE];if(nrow(m))lines<-c(lines,paste('Configured nonresponse:',paste(paste(m$field,m$mapped_nonresponse,sep=' = '),collapse='; ')));u<-a$field[a$status=='not_available_in_cohort'];if(length(u))lines<-c(lines,paste('Unavailable numeric fields:',paste(u,collapse='; ')))}
 if(!is.null(checks)){
  lines<-c(lines,paste('Configured arithmetic/coverage checks:',sum(checks$status=='match'),'complete matches;',sum(checks$status=='mismatch'),'with mismatches;',sum(!checks$status%in%c('match','mismatch')),'partial/unavailable.'),if(any(checks$status=='mismatch'))paste('REVIEW REQUIRED:',paste(checks$check[checks$status=='mismatch'],collapse='; '))else 'No mismatches among evaluated summary checks.', 'See 06_Summary_Integrity.csv for exact coverage and reasons.')
 }
 lines<-c(lines,'These are checks of the supplied processed summaries, not independent verification of original logs, eligibility, randomization, or measurement validity. Consult the existing mechanical verification report for those checks.','','CONDITION COMPARISONS (treatment minus reference)',paste0('Pointwise ',100*level,'% CIs; adjusted p-values are based on the two-sided configured family.'))
 for(i in seq_len(nrow(tab))){a<-tab[i,];lines<-c(lines,paste0(a$outcome,': n=',a$n_pairs,', treatment M=',fmt(a$mean_treatment),' (SD ',fmt(a$sd_treatment),'); reference M=',fmt(a$mean_reference),' (SD ',fmt(a$sd_reference),'); difference=',fmt(a$mean_difference),' [',fmt(a$CI_lower),', ',fmt(a$CI_upper),']; t(',fmt(a$df),')=',fmt(a$t),'; two-sided p=',p(a$p_two_sided),if(is.finite(a$p_one_sided))paste0('; configured one-sided p=',p(a$p_one_sided))else '',if('p_bonferroni'%in%names(a))paste0('; Bonferroni p=',p(a$p_bonferroni))else '', '; status=',a$status),paste0('  d_av=',fmt(a$Cohen_d_av),' [',fmt(a$Cohen_d_av_CI_lower),', ',fmt(a$Cohen_d_av_CI_upper),']; dz=',fmt(a$Cohen_dz),' [',fmt(a$Cohen_dz_CI_lower),', ',fmt(a$Cohen_dz_CI_upper),']; CI status: ',a$Cohen_d_av_CI_status,' / ',a$Cohen_dz_CI_status))}
 lines<-c(lines,'','ROBUSTNESS AND LIMITATIONS','05_Paired_Diagnostics.csv: paired-difference distributions, Shapiro-Wilk (if inference enabled), and leave-one-participant-out mean range. These are diagnostics, not automatic exclusion rules.',paste('Outcomes with leave-one-out direction changes:',sum(diag$leave_one_out_sign_change,na.rm=TRUE),'of',sum(!is.na(diag$leave_one_out_sign_change)),'estimable.'),'Effect-size intervals resample whole participant pairs, or independent participants within each group. Percentile intervals are approximate and may be unreliable with small or degenerate samples. They are not simultaneous intervals. Undefined intervals are explicitly labeled.','Data consistency does not establish scientific validity, adequate precision, generalizability, or absence of bias. No observed post hoc power is used.','Existing main results, figures, and approved review decisions are preserved. For full exploratory, sensitivity, and trial-level results, use the normal study report.')
 writeLines(lines,file.path(stage,'00_READ_FIRST.txt'),useBytes=TRUE)
}
