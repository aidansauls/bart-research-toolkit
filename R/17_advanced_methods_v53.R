# BART v53: participant-level inference, robust alternatives, randomization diagnostics.
# Uses base R, no added packages. Never treats balloons as independent participants.
source('R/00_common.R')

bart53_options <- function(cfg) cfg$analysis$advanced_methods %||% list()
bart53_provisional <- function(cfg) {
  identical(tolower(as.character(cfg$analysis$sample_status %||% 'testing')),'testing') &&
    truth(cfg$analysis$allow_provisional_tests %||% FALSE)
}
bart53_inference_allowed <- function(cfg) {
  (identical(tolower(as.character(cfg$analysis$sample_status %||% 'testing')),'research') &&
     truth(cfg$analysis$enable_inference %||% FALSE)) || bart53_provisional(cfg)
}
bart53_mode <- function(cfg) {
  if(bart53_provisional(cfg))'PROVISIONAL — TEST/SYNTHETIC DATA; NOT RESEARCH INFERENCE'
  else if(bart53_inference_allowed(cfg))'RESEARCH — CONDITIONAL ON COHORT VALIDATION'
  else 'DESCRIPTIVE ONLY — INFERENCE DISABLED'
}
bart53_numeric <- function(x) { y<-suppressWarnings(as.numeric(x)); y[is.finite(y)] }
bart53_ci <- function(x,conf=.95) {
  x<-bart53_numeric(x); n<-length(x)
  if(n<2L)return(c(NA_real_,NA_real_))
  se<-stats::sd(x)/sqrt(n)
  if(!is.finite(se))return(c(NA_real_,NA_real_))
  mean(x)+c(-1,1)*stats::qt((1+conf)/2,n-1)*se
}
bart53_p_for_stat <- function(v,obs,alternative) {
  if(alternative=='less')return(mean(v<=obs+1e-12))
  if(alternative=='greater')return(mean(v>=obs-1e-12))
  mean(abs(v)>=abs(obs)-1e-12)
}
# Exact sign-flipping is enumeration of the 2^N participant-level sign assignments.
# Monte Carlo option uses +1 correction and a recorded seed/repetition count.
bart53_flip <- function(d,alternative,seed=827165L,replications=9999L,exact_max_n=16L) {
 d<-bart53_numeric(d);n<-length(d)
 if(n<2L)return(list(p=NA_real_,method='insufficient_n',reps=0L,mc_se=NA_real_))
 obs<-mean(d)
 if(n<=exact_max_n && n<=20L) {
   reps<-as.integer(2^n)
   values<-numeric(reps)
   for (i in 0:(reps-1L)) {
     bits<-as.integer(intToBits(i))[seq_len(n)]
     values[i+1L]<-mean(d*ifelse(bits==1L,1,-1))
   }
   return(list(p=bart53_p_for_stat(values,obs,alternative),method='exact_sign_flip',reps=reps,mc_se=0))
 }
 reps<-max(1000L,as.integer(replications));set.seed(as.integer(seed))
 values<-replicate(reps,mean(d*sample(c(-1,1),n,replace=TRUE)))
 raw_p<-bart53_p_for_stat(values,obs,alternative)
 list(p=(1+round(raw_p*reps))/(reps+1),method='monte_carlo_sign_flip_plus_one',reps=reps,
      mc_se=sqrt(raw_p*(1-raw_p)/reps))
}
bart53_boot <- function(d,conf=.95,seed=827165L,replications=2000L) {
 d<-bart53_numeric(d);n<-length(d)
 if(n<2L)return(list(lower=NA_real_,upper=NA_real_,dz_lower=NA_real_,dz_upper=NA_real_,reps=0L))
 reps<-max(100L,as.integer(replications));set.seed(as.integer(seed))
 means<-numeric(reps);dz<-numeric(reps)
 for(i in seq_len(reps)){
   v<-sample(d,n,replace=TRUE);means[i]<-mean(v)
   s<-stats::sd(v);dz[i]<-if(is.finite(s)&&s>0)mean(v)/s else NA_real_
 }
 probs<-c((1-conf)/2,1-(1-conf)/2)
 quant<-function(x){if(sum(is.finite(x))<50L)return(c(NA_real_,NA_real_));
     unname(stats::quantile(x[is.finite(x)],probs=probs,names=FALSE,type=7))}
 b<-quant(means);e<-quant(dz)
 list(lower=b[1],upper=b[2],dz_lower=e[1],dz_upper=e[2],reps=reps)
}
bart53_within_one <- function(d,alternative,cfg,seed) {
 o<-bart53_options(cfg);x<-bart53_numeric(d);n<-length(x)
 conf<-as.numeric(cfg$analysis$confidence_level %||% .95)
 alpha<-1-conf
 out<-list(n=n,mean=if(n)mean(x)else NA_real_,median=if(n)median(x)else NA_real_,
   sd=if(n>1L)stats::sd(x)else NA_real_,
   cohens_dz=if(n>1L&&stats::sd(x)>0)mean(x)/stats::sd(x)else NA_real_,
   se=if(n>1L)stats::sd(x)/sqrt(n)else NA_real_,
   n_negative=sum(x<0),n_zero=sum(x==0),n_positive=sum(x>0),
   shapiro_p=NA_real_,paired_t_p=NA_real_,paired_t_t=NA_real_,paired_t_df=if(n>=2L)n-1L else NA_real_,
   wilcoxon_signed_rank_p=NA_real_,rank_biserial=NA_real_,sign_test_p=NA_real_,
   permutation_p=NA_real_,permutation_method='',permutation_draws=0L,permutation_mc_se=NA_real_,
   t_ci_lower=NA_real_,t_ci_upper=NA_real_,boot_ci_lower=NA_real_,boot_ci_upper=NA_real_,
   boot_dz_lower=NA_real_,boot_dz_upper=NA_real_,boot_reps=0L,
   median_difference=if(n)median(x)else NA_real_,trimmed_mean_20=if(n)mean(x,trim=.2)else NA_real_,
   analysis_status='not_tested')
 if(n<2L){out$analysis_status<-'insufficient_n';return(out)}
 if(n>=3L&&n<=5000L&&stats::sd(x)>0){
   out$shapiro_p<-tryCatch(stats::shapiro.test(x)$p.value,error=function(e)NA_real_)
 }
 if(!bart53_inference_allowed(cfg)){
   out$analysis_status<-'descriptive_inference_disabled';return(out)
 }
 minimum<-as.integer(cfg$analysis$minimum_n %||% 6L)
 if(n<minimum){out$analysis_status<-paste0('below_minimum_n_',minimum);return(out)}
 tt<-tryCatch(stats::t.test(x,alternative=alternative,conf.level=conf),error=function(e)NULL)
 if(!is.null(tt)){
   out$paired_t_p<-unname(tt$p.value);out$paired_t_t<-unname(tt$statistic)
   out$t_ci_lower<-unname(tt$conf.int[1]);out$t_ci_upper<-unname(tt$conf.int[2])
 }
 nz<-x[x!=0]
 if(length(nz)){
   wc<-tryCatch(suppressWarnings(stats::wilcox.test(nz,mu=0,alternative=alternative,exact=FALSE,correct=FALSE)),error=function(e)NULL)
   if(!is.null(wc))out$wilcoxon_signed_rank_p<-unname(wc$p.value)
   wplus<-sum(rank(abs(nz),ties.method='average')[nz>0]);wminus<-sum(rank(abs(nz),ties.method='average')[nz<0])
   if((wplus+wminus)>0)out$rank_biserial<-(wplus-wminus)/(wplus+wminus)
   out$sign_test_p<-stats::binom.test(sum(nz>0),length(nz),p=.5,alternative=alternative)$p.value
 }
 if(truth(o$permutation$enabled %||% TRUE)) {
   perm<-bart53_flip(x,alternative,seed+11L,
      replications=o$permutation$replications %||% 9999L,
      exact_max_n=o$permutation$exact_max_n %||% 16L)
   out$permutation_p<-perm$p;out$permutation_method<-perm$method;out$permutation_draws<-perm$reps;out$permutation_mc_se<-perm$mc_se
 }
 if(truth(o$bootstrap$enabled %||% TRUE)) {
   bo<-bart53_boot(x,conf,seed+29L,o$bootstrap$replications %||% 2000L)
   out$boot_ci_lower<-bo$lower;out$boot_ci_upper<-bo$upper
   out$boot_dz_lower<-bo$dz_lower;out$boot_dz_upper<-bo$dz_upper;out$boot_reps<-bo$reps
 }
 out$analysis_status<-if(bart53_provisional(cfg))'PROVISIONAL_TEST_SESSIONS'else'research_inference'
 out
}
# Between designs use Welch's t-test, rank-sum test, label permutation and independent bootstrap.
bart53_between_one<-function(x,y,alternative,cfg,seed){
 x<-bart53_numeric(x);y<-bart53_numeric(y);nx<-length(x);ny<-length(y)
 out<-list(n=nx+ny,mean=if(nx&&ny)mean(x)-mean(y)else NA_real_,
   median=if(nx&&ny)median(x)-median(y)else NA_real_,sd=NA_real_,cohens_dz=NA_real_,
   se=if(nx>1&&ny>1)sqrt(var(x)/nx+var(y)/ny)else NA_real_,
   n_negative=NA_integer_,n_zero=NA_integer_,n_positive=NA_integer_,
   shapiro_p=NA_real_,paired_t_p=NA_real_,paired_t_t=NA_real_,paired_t_df=NA_real_,
   wilcoxon_signed_rank_p=NA_real_,rank_biserial=NA_real_,sign_test_p=NA_real_,
   permutation_p=NA_real_,permutation_method='between_label_shuffle',permutation_draws=0L,permutation_mc_se=NA_real_,
   t_ci_lower=NA_real_,t_ci_upper=NA_real_,boot_ci_lower=NA_real_,boot_ci_upper=NA_real_,
   boot_dz_lower=NA_real_,boot_dz_upper=NA_real_,boot_reps=0L,
   median_difference=if(nx&&ny)median(x)-median(y)else NA_real_,trimmed_mean_20=if(nx&&ny)mean(x,trim=.2)-mean(y,trim=.2)else NA_real_,
   analysis_status='not_tested')
 if(nx<2||ny<2){out$analysis_status<-'insufficient_groups';return(out)}
 if(!bart53_inference_allowed(cfg)){out$analysis_status<-'descriptive_inference_disabled';return(out)}
 if(min(nx,ny)<max(2L,as.integer(cfg$analysis$minimum_n %||% 6L))) {out$analysis_status<-'below_minimum_per_group';return(out)}
 tt<-tryCatch(stats::t.test(x,y,paired=FALSE,alternative=alternative,conf.level=as.numeric(cfg$analysis$confidence_level %||% .95)),error=function(e)NULL)
 if(!is.null(tt)){
   out$paired_t_p<-unname(tt$p.value);out$paired_t_t<-unname(tt$statistic);out$paired_t_df<-unname(tt$parameter)
   out$t_ci_lower<-unname(tt$conf.int[1]);out$t_ci_upper<-unname(tt$conf.int[2])
 }
 wc<-tryCatch(suppressWarnings(stats::wilcox.test(x,y,alternative=alternative,exact=FALSE)),error=function(e)NULL)
 if(!is.null(wc))out$wilcoxon_signed_rank_p<-unname(wc$p.value)
 opt<-bart53_options(cfg); p<-opt$permutation %||% list()
 if(truth(p$enabled %||% TRUE)){
   reps<-max(1000L,as.integer(p$replications %||% 9999L));set.seed(seed+11L)
   pool<-c(x,y);obs<-mean(x)-mean(y)
   vals<-replicate(reps,{indices<-sample.int(length(pool),nx);mean(pool[indices])-mean(pool[-indices])})
   raw<-bart53_p_for_stat(vals,obs,alternative)
   out$permutation_p<-(1+round(raw*reps))/(reps+1)
   out$permutation_draws<-reps;out$permutation_mc_se<-sqrt(raw*(1-raw)/reps)
 }
 if(truth(opt$bootstrap$enabled %||% TRUE)){
   reps<-max(100L,as.integer(opt$bootstrap$replications %||% 2000L));set.seed(seed+29L)
   bs<-replicate(reps,mean(sample(x,nx,replace=TRUE))-mean(sample(y,ny,replace=TRUE)))
   ci<-unname(quantile(bs,c((1-as.numeric(cfg$analysis$confidence_level %||% .95))/2,
       (1+as.numeric(cfg$analysis$confidence_level %||% .95))/2)))
   out$boot_ci_lower<-ci[1];out$boot_ci_upper<-ci[2];out$boot_reps<-reps
 }
 out$analysis_status<-if(bart53_provisional(cfg))'PROVISIONAL_TEST_SESSIONS'else'research_inference'
 out
}
bart53_test_table <- function(a,cfg,score=NULL) {
 if(!is.data.frame(a)||!nrow(a))return(data.frame())
 opt<-bart53_options(cfg);setseed<-as.integer(opt$seed %||% 827165L)
 levels<-list(list(label='Overall',idx=seq_len(nrow(a))))
 if(truth(opt$by_starting_order %||% TRUE)&&'assigned_group'%in%names(a)){
  group<-as.character(a$assigned_group)
  for(g in unique(group[!is.na(group)&nzchar(group)]))levels[[length(levels)+1L]]<-list(label=paste0('Order: ',g),idx=which(group==g))
 }
 ans<-list();i<-0L
 for(gr in levels)for(ct in cfg$analysis$contrasts)for(o in cfg$analysis$outcomes){
   tr<-as.character(ct$treatment);co<-as.character(ct$control);meas<-as.character(o$name)
   col1<-paste0(tr,'_',meas);col0<-paste0(co,'_',meas);alt<-if(truth(o$primary))as.character(cfg$analysis$primary_alternative %||% 'less') else 'two.sided'
   if(!all(c(col1,col0)%in%names(a)))next
   z<-a[gr$idx,,drop=FALSE]
   x<-as_num(z[[col1]]);y<-as_num(z[[col0]])
   i<-i+1L
   if(identical(cfg$experiment$design$type,'between')){
     # For independent groups, each participant's score is in their assigned condition.
     # Only include rows with a nonmissing condition score; no artificial paired differences.
     sub1<-x[is.finite(x)];sub0<-y[is.finite(y)]
     res<-bart53_between_one(sub1,sub0,alt,cfg,setseed+i*101L)
   } else {
     keep<-is.finite(x)&is.finite(y)
     res<-bart53_within_one(x[keep]-y[keep],alt,cfg,setseed+i*101L)
   }
   ans[[i]]<-data.frame(stratum=gr$label,family=if(truth(o$primary))'Primary'else'Secondary',
       outcome=meas,contrast=as.character(ct$name),design=as.character(cfg$experiment$design$type),
       alternative=alt,n=res$n,condition_a=tr,condition_b=co,
       mean_a=if(any(is.finite(x)))mean(x[is.finite(x)])else NA_real_,
       mean_b=if(any(is.finite(y)))mean(y[is.finite(y)])else NA_real_,
       mean_difference=res$mean,sd_difference=res$sd,se_difference=res$se,
       cohen_dz=res$cohens_dz,median_difference=res$median_difference,
       trimmed_mean_difference=res$trimmed_mean_20,
       t_statistic=res$paired_t_t,t_df=res$paired_t_df,t_p=res$paired_t_p,
       t_ci_lower=res$t_ci_lower,t_ci_upper=res$t_ci_upper,
       wilcoxon_p=res$wilcoxon_signed_rank_p,rank_biserial=res$rank_biserial,
       sign_test_p=res$sign_test_p,permutation_p=res$permutation_p,
       permutation_method=res$permutation_method,permutation_draws=res$permutation_draws,
       permutation_mc_se=res$permutation_mc_se,
       bootstrap_ci_lower=res$boot_ci_lower,bootstrap_ci_upper=res$boot_ci_upper,
       bootstrap_dz_lower=res$boot_dz_lower,bootstrap_dz_upper=res$boot_dz_upper,
       bootstrap_reps=res$boot_reps,shapiro_p=res$shapiro_p,
       n_negative=res$n_negative,n_zero=res$n_zero,n_positive=res$n_positive,
       t_p_holm=NA_real_,t_p_bh=NA_real_,
       status=res$analysis_status,inference_label=bart53_mode(cfg),stringsAsFactors=FALSE)
 }
 if(!length(ans))return(data.frame())
 ret<-do.call(rbind,ans);rownames(ret)<-NULL
 # Correct only SECONDARY hypothesis families, within each independent stratum.
 for(g in unique(ret$stratum)){
   idx<-which(ret$stratum==g&ret$family=='Secondary'&is.finite(ret$t_p))
   if(length(idx)){
     ret$t_p_holm[idx]<-stats::p.adjust(ret$t_p[idx],method='holm')
     ret$t_p_bh[idx]<-stats::p.adjust(ret$t_p[idx],method='BH')
   }
 }
 ret
}
bart53_order_interaction <- function(a,cfg) {
 if(!is.data.frame(a)||!nrow(a)||!('assigned_group'%in%names(a))||
    !identical(cfg$experiment$design$type,'within'))return(data.frame())
 levels<-unique(as.character(a$assigned_group));levels<-levels[!is.na(levels)&nzchar(levels)]
 if(length(levels)!=2L)return(data.frame())
 rows<-list();k<-0L
 for(ct in cfg$analysis$contrasts)for(o in cfg$analysis$outcomes){
   m<-paste0(ct$name,'_',o$name)
   if(!m %in% names(a))next
   x<-bart53_numeric(a[[m]][as.character(a$assigned_group)==levels[1]])
   y<-bart53_numeric(a[[m]][as.character(a$assigned_group)==levels[2]])
   n1<-length(x);n2<-length(y);k<-k+1L
   ok<-n1>=max(2L,as.integer(cfg$analysis$advanced_methods$order_min_per_group %||% 3L))&&
      n2>=max(2L,as.integer(cfg$analysis$advanced_methods$order_min_per_group %||% 3L))
   tt<-if(ok&&bart53_inference_allowed(cfg))tryCatch(stats::t.test(x,y),error=function(e)NULL)else NULL
   rows[[k]]<-data.frame(outcome=o$name,contrast=ct$name,
      order_a=levels[1],n_a=n1,mean_difference_a=if(n1)mean(x)else NA_real_,
      order_b=levels[2],n_b=n2,mean_difference_b=if(n2)mean(y)else NA_real_,
      order_interaction_a_minus_b=if(n1&&n2)mean(x)-mean(y)else NA_real_,
      welch_t=if(!is.null(tt))unname(tt$statistic)else NA_real_,
      df=if(!is.null(tt))unname(tt$parameter)else NA_real_,
      p_value=if(!is.null(tt))unname(tt$p.value)else NA_real_,
      ci_lower=if(!is.null(tt))unname(tt$conf.int[1])else NA_real_,
      ci_upper=if(!is.null(tt))unname(tt$conf.int[2])else NA_real_,
      status=if(!ok)'insufficient_order_group_sizes'else if(!bart53_inference_allowed(cfg))'descriptive_only'else bart53_mode(cfg),stringsAsFactors=FALSE)
 }
 if(length(rows))do.call(rbind,rows)else data.frame()
}
bart53_learning <- function(score,cfg) {
 if(is.null(score$trials)||!nrow(score$trials))return(list(slopes=data.frame(),comparison=data.frame()))
 if(!truth(bart53_options(cfg)$trial_learning$enabled %||% TRUE))return(list(slopes=data.frame(),comparison=data.frame()))
 d<-score$trials
 if(!all(c('participant_number','condition','trial','response')%in%names(d)))return(list(slopes=data.frame(),comparison=data.frame()))
 groups<-split(d,interaction(d$participant_number,d$condition,drop=TRUE))
 rows<-lapply(groups,function(z){
    x<-as_num(z$trial);y<-as_num(z$response);good<-is.finite(x)&is.finite(y)
    data.frame(participant_number=as.character(z$participant_number[1]),condition=as.character(z$condition[1]),
      n_trials=sum(good),slope_pumps_per_trial=if(sum(good)>=3L&&stats::sd(x[good])>0)
        unname(coef(stats::lm(y[good]~x[good]))[2])else NA_real_,stringsAsFactors=FALSE)
 })
 slopes<-do.call(rbind,rows);rownames(slopes)<-NULL
 if(!identical(cfg$experiment$design$type,'within'))return(list(slopes=slopes,comparison=data.frame()))
 comparisons<-list()
 for(ct in cfg$analysis$contrasts){
    j<-slopes[slopes$condition==ct$treatment,c('participant_number','slope_pumps_per_trial'),drop=FALSE]
    k<-slopes[slopes$condition==ct$control,c('participant_number','slope_pumps_per_trial'),drop=FALSE]
    d2<-merge(j,k,by='participant_number',suffixes=c('_a','_b'))
    x<-as_num(d2$slope_pumps_per_trial_a)-as_num(d2$slope_pumps_per_trial_b)
    valid<-bart53_numeric(x);tt<-if(length(valid)>=max(3L,as.integer(cfg$analysis$minimum_n %||% 6L))&&
        bart53_inference_allowed(cfg))tryCatch(stats::t.test(valid),error=function(e)NULL)else NULL
    comparisons[[length(comparisons)+1L]]<-data.frame(contrast=ct$name,n=length(valid),
      slope_difference_mean=if(length(valid))mean(valid)else NA_real_,
      slope_difference_sd=if(length(valid)>1L)sd(valid)else NA_real_,
      t=if(!is.null(tt))unname(tt$statistic)else NA_real_,
      p_value=if(!is.null(tt))unname(tt$p.value)else NA_real_,
      status=if(!is.null(tt))bart53_mode(cfg)else'not_tested',stringsAsFactors=FALSE)
 }
 list(slopes=slopes,comparison=do.call(rbind,comparisons))
}
bart53_suite <- function(a,score,cfg) {
 list(Outcome_Tests=bart53_test_table(a,cfg,score),
      Order_Effect_Modification=bart53_order_interaction(a,cfg),
      Trial_Learning=bart53_learning(score,cfg))
}
bart53_formula_dictionary <- function()data.frame(
 method=c('Paired t','Cohen dz','Paired t CI','Wilcoxon signed rank','Sign test','Sign-flip permutation',
          'Bootstrap percentile CI','Shapiro-Wilk','Rank biserial','Order interaction','Participant slope','Holm','BH'),
 definition=c('t = mean(d)/(sd(d)/sqrt(N)); df = N-1; d = A - B.',
 'dz = mean(d)/sd(d); standardized mean of within-person contrasts.',
 't.test CI on mean paired difference, one-sided interval for a directional primary alternative.',
 'Signed-rank test on nonzero paired differences; asymptotic normal approximation with ties.',
 'Exact binomial test of positive vs negative nonzero participant differences.',
 'Under a symmetric-null assumption, swap A/B labels within participant and recompute mean(d).',
 'Participant-level bootstrap resampling with replacement; percentile interval of mean(d).',
 'Shapiro-Wilk normality test of participant differences (diagnostic, not assumption proof).',
 '(Sum positive absolute-difference ranks - sum negative ranks)/total rank mass.',
 'Welch comparison of participant paired differences across randomized presentation sequences.',
 'Per-participant OLS slope of BART target on trial index; compare slopes across conditions.',
 'Familywise p adjustment across configured secondary outcomes only, per stratum.',
 'Benjamini-Hochberg FDR adjustment across configured secondary outcomes only, per stratum.'),
 stringsAsFactors=FALSE)
