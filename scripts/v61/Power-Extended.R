# v62 prospective planning. Base R only. Never read participant data.
# n is independent participants (or participants per group for balanced ANOVA/two proportions).
b62_default <- function(x,y) if(is.null(x))y else x
b62_scalar <- function(x,label,lower=-Inf,upper=Inf,integer=FALSE,open=FALSE){
 if(!is.numeric(x)||length(x)!=1L||!is.finite(x)||x<lower||x>upper||(open&&(x==lower||x==upper))||(integer&&x!=floor(x)))stop('Invalid planning parameter: ',label)
 as.numeric(x)
}
b62_alpha <- function(s){a<-b62_scalar(b62_default(s$alpha,.05),'alpha',0,1,open=TRUE);k<-b62_scalar(b62_default(s$bonferroni_family,1),'bonferroni_family',1,100000,TRUE);a/k}
b62_tail <- function(z,se,crit,alt){
 if(alt=='greater')pnorm(crit,mean=z,sd=se,lower.tail=FALSE) else if(alt=='less')pnorm(-crit,mean=z,sd=se) else pnorm(-crit,mean=z,sd=se)+pnorm(crit,mean=z,sd=se,lower.tail=FALSE)
}
b62_power <- function(s,n){
 n<-b62_scalar(n,'n',2,1000000,TRUE);a<-b62_alpha(s);test<-s$test;alt<-b62_default(s$alternative,'two.sided');stopifnot(alt%in%c('two.sided','less','greater'))
 n2<-NA_real_;total<-n;df1<-df2<-ncp<-normal_shift<-critical<-lower<-upper<-actual_alpha<-NA_real_;diagnostic<-'';effect<-NA_real_;effect_type<-'';method<-'';units<-'total participants';p<-NA_real_
 if(test=='one_way_anova'){
  k<-b62_scalar(s$groups,'groups',2,1000,TRUE);effect<-b62_scalar(s$effect,'Cohen f',0,Inf);effect_type<-'Cohen f';stopifnot(alt=='two.sided')
  total<-k*n;df1<-k-1;df2<-total-k;ncp<-total*effect^2;critical<-qf(1-a,df1,df2);p<-pf(critical,df1,df2,ncp=ncp,lower.tail=FALSE);method<-'Noncentral F; balanced independent groups, common variance, fixed cell means';units<-'participants per group';actual_alpha<-a
 }else if(test=='chi_square'){
  df1<-b62_scalar(s$df,'chi-square df',1,10000,TRUE);effect<-b62_scalar(s$effect,'Cohen w',0,Inf);effect_type<-'Cohen w';stopifnot(alt=='two.sided')
  ncp<-n*effect^2;critical<-qchisq(1-a,df1);p<-pchisq(critical,df1,ncp=ncp,lower.tail=FALSE);method<-'Asymptotic noncentral chi-square; independent observations and adequate expected cells'
 }else if(test=='regression_f2'){
  q<-b62_scalar(s$tested_predictors,'tested_predictors',1,1000,TRUE);k<-b62_scalar(s$total_predictors,'total_predictors',q,1000,TRUE);if(n<=k+1)stop('Regression N must exceed total predictors plus intercept')
  effect<-b62_scalar(s$effect,'incremental Cohen f2',0,Inf);effect_type<-'Incremental Cohen f2';stopifnot(alt=='two.sided')
  df1<-q;df2<-n-k-1;ncp<-n*effect;critical<-qf(1-a,df1,df2);p<-pf(critical,df1,df2,ncp=ncp,lower.tail=FALSE);method<-'Conditional fixed-design F planning with assumed lambda=N*f2; random-predictor power is approximate';actual_alpha<-a
 }else if(test=='pearson_correlation'){
  if(n<=3)stop('Fisher-z correlation planning requires N > 3');effect<-b62_scalar(s$effect,'Pearson rho',-1,1,open=TRUE);effect_type<-'Population Pearson rho';normal_shift<-atanh(effect)*sqrt(n-3);critical<-qnorm(1-a/(if(alt=='two.sided')2 else 1));p<-b62_tail(normal_shift,1,critical,alt);method<-'Approximate Fisher-z normal power, null rho=0, independent bivariate-normal pairs'
 }else if(test=='one_proportion_exact'){
  p0<-b62_scalar(s$p0,'null proportion',0,1,open=TRUE);p1<-b62_scalar(s$p1,'alternative proportion',0,1);effect<-p1-p0;effect_type<-'Risk difference';tail<-a/(if(alt=='two.sided')2 else 1)
  # Equal-tail exact binomial rejection regions, not probability-ordering binom.test two-sided.
  lower<--1;upper<-n+1
  if(alt!='greater'){lower<-qbinom(tail,n,p0);if(pbinom(lower,n,p0)>tail)lower<-lower-1}
  if(alt!='less')upper<-qbinom(1-tail,n,p0)+1
  p<-pbinom(lower,n,p1)+pbinom(upper-1,n,p1,lower.tail=FALSE);actual_alpha<-pbinom(lower,n,p0)+pbinom(upper-1,n,p0,lower.tail=FALSE);method<-'Exact equal-tail binomial rejection regions; discrete power and attained null size'
 }else if(test=='two_proportion_z'){
  p1<-b62_scalar(s$p1,'treatment proportion',0,1,open=TRUE);p2<-b62_scalar(s$p2,'reference proportion',0,1,open=TRUE);ratio<-b62_scalar(b62_default(s$allocation_ratio,1),'allocation_ratio',0,1000,open=TRUE);n2<-max(2,ceiling(n*ratio));total<-n+n2;units<-'treatment participants';effect<-p1-p2;effect_type<-'Risk difference'
  pooled<-(n*p1+n2*p2)/total;se0<-sqrt(pooled*(1-pooled)*(1/n+1/n2));se1<-sqrt(p1*(1-p1)/n+p2*(1-p2)/n2);critical<-qnorm(1-a/(if(alt=='two.sided')2 else 1));normal_shift<-effect/se0;p<-b62_tail(normal_shift,se1/se0,critical,alt);method<-'Approximate pooled-score z planning; expected pooled null SE and alternative SE; no continuity correction';if(min(n*p1,n*(1-p1),n2*p2,n2*(1-p2),n*pooled,n*(1-pooled),n2*pooled,n2*(1-pooled))<5)diagnostic<-'Small expected counts: approximation may be poor'
 }else stop('Unsupported extended power test: ',test)
 if(!is.finite(p)||p< -1e-10||p>1+1e-10)stop('Invalid computed power: ',test)
 data.frame(test=test,n=n,n_reference=n2,total_n=total,n_units=units,effect=effect,effect_type=effect_type,alternative=alt,alpha_effective=a,attained_null_alpha=actual_alpha,df1=df1,df2=df2,noncentrality=ncp,approx_normal_shift=normal_shift,critical_upper=critical,reject_count_le=lower,reject_count_ge=upper,power=max(0,min(1,p)),beta=1-max(0,min(1,p)),method=method,diagnostic=diagnostic,stringsAsFactors=FALSE)
}
b62_min_n <- function(s){switch(s$test,pearson_correlation=4,regression_f2=b62_scalar(s$total_predictors,'total_predictors',1,1000,TRUE)+2,2)}
b62_targets <- function(x){x<-unlist(x,use.names=FALSE);if(!length(x)||any(!is.finite(x))||any(x<=0|x>=1)||anyDuplicated(x))stop('Invalid target_power');x}
b62_first_crossings <- function(s,targets,max_n){
 targets<-b62_targets(targets);max_n<-b62_scalar(max_n,'max_n',2,20000,TRUE);min_n<-b62_min_n(s);if(max_n<min_n)stop('max_n below feasible minimum');first<-rep(NA_real_,length(targets));achieved<-first;total<-first;nref<-first;recruit<-first;diagnostic<-rep('',length(targets))
 loss<-b62_scalar(b62_default(s$loss_fraction,0),'loss_fraction',0,1);if(loss==1)stop('loss_fraction must be below 1')
 # Exhaustive ascending integer search: binomial power can be nonmonotone.
 for(n in seq.int(min_n,max_n)){
  z<-b62_power(s,n);hit<-which(is.na(first)&z$power>=targets)
  if(length(hit)){first[hit]<-n;achieved[hit]<-z$power;total[hit]<-z$total_n;nref[hit]<-z$n_reference;diagnostic[hit]<-z$diagnostic;recruit[hit]<-if(s$test=='one_way_anova')s$groups*ceiling(n/(1-loss))else if(s$test=='two_proportion_z')ceiling(n/(1-loss))+ceiling(z$n_reference/(1-loss))else ceiling(n/(1-loss))}
  if(all(!is.na(first)))break
 }
 data.frame(test=s$test,n_units=b62_power(s,min_n)$n_units,target_power=targets,n=first,n_reference=nref,total_n=total,power=achieved,expected_recruitment_total=recruit,search_max_n=max_n,diagnostic=diagnostic,status=ifelse(is.na(first),'not_reached_within_search_limit','first_integer_crossing'),stringsAsFactors=FALSE)
}
# Plug-in planning half-width. This is not the exact expectation of a random CI width.
b62_precision <- function(s,n){
 n<-b62_scalar(n,'n',2,1000000,TRUE);level<-b62_scalar(b62_default(s$confidence,.95),'confidence',0,1,open=TRUE);sd1<-b62_scalar(s$sd,'assumed SD',0,Inf,open=TRUE);n2<-NA_real_;total<-n
 if(s$test=='independent_welch'){
  sd2<-b62_scalar(s$sd_reference,'reference SD',0,Inf,open=TRUE);ratio<-b62_scalar(b62_default(s$allocation_ratio,1),'allocation ratio',0,1000,open=TRUE);n2<-max(2,ceiling(n*ratio));total<-n+n2;v1<-sd1^2/n;v2<-sd2^2/n2;se<-sqrt(v1+v2);df<-(v1+v2)^2/(v1^2/(n-1)+v2^2/(n2-1));crit<-qt((1+level)/2,df)
 }else if(s$test%in%c('paired_t','one_sample_t','one_sample_z')){
  se<-sd1/sqrt(n);df<-if(s$test=='one_sample_z')Inf else n-1;crit<-if(is.infinite(df))qnorm((1+level)/2)else qt((1+level)/2,df)
 }else stop('Unsupported precision design: ',s$test)
 data.frame(test=s$test,n=n,n_reference=n2,total_n=total,assumed_sd=sd1,confidence=level,SE=se,df=df,critical=crit,half_width=crit*se,full_width=2*crit*se,method='Plug-in CI width at assumed population SD(s); not expected random width',stringsAsFactors=FALSE)
}
b62_precision_required <- function(s,max_n){
 target<-b62_scalar(s$target_half_width,'target_half_width',0,Inf,open=TRUE);max_n<-b62_scalar(max_n,'max_n',2,20000,TRUE);n<-seq.int(2,max_n);loss<-b62_scalar(b62_default(s$loss_fraction,0),'loss_fraction',0,1);if(loss==1)stop('loss_fraction must be below 1')
 for(i in n){z<-b62_precision(s,i);if(z$half_width<=target)return(data.frame(test=s$test,target_half_width=target,n=i,n_reference=z$n_reference,total_n=z$total_n,half_width=z$half_width,expected_recruitment_total=ceiling(i/(1-loss))+if(is.na(z$n_reference))0 else ceiling(z$n_reference/(1-loss)),status='first_integer_crossing'))}
 data.frame(test=s$test,target_half_width=target,n=NA_real_,n_reference=NA_real_,total_n=NA_real_,half_width=NA_real_,expected_recruitment_total=NA_real_,status='not_reached_within_search_limit')
}
b62_trials <- function(s,n,m){
 n<-b62_scalar(n,'participants',2,1000000,TRUE);m<-b62_scalar(m,'paired trial units',1,1000000,TRUE);between<-b62_scalar(s$between_difference_sd,'between_difference_sd',0,Inf);noise<-b62_scalar(s$trial_difference_noise_sd,'trial_difference_noise_sd',0,Inf);delta<-b62_scalar(s$raw_difference,'raw_difference');sd<-sqrt(between^2+noise^2/m);if(sd<=0)stop('Zero assumed difference variance')
 p<-b61_power('paired_t',n,delta/sd,b62_alpha(s),b62_default(s$alternative,'two.sided'));data.frame(n=n,paired_trial_units=m,assumed_mean_difference=delta,between_difference_sd=between,trial_difference_noise_sd=noise,assumed_difference_sd=sd,reliability_of_difference=between^2/sd^2,standardized_dz=delta/sd,noncentrality=p$ncp,power=p$power,alpha_effective=p$alpha,method='Independent paired-trial errors; covariance absorbed in difference variance; no autocorrelation or learning model')
}
b62_welch_sim <- function(s,n,delta){
 n<-b62_scalar(n,'n',2,1000000,TRUE);ratio<-b62_scalar(b62_default(s$allocation_ratio,1),'allocation ratio',0,1000,open=TRUE);n2<-max(2,ceiling(n*ratio));sd1<-b62_scalar(s$sd_treatment,'treatment SD',0,Inf,open=TRUE);sd2<-b62_scalar(s$sd_reference,'reference SD',0,Inf,open=TRUE);reps<-b62_scalar(s$replications,'replications',100,1000000,TRUE);seed<-b62_scalar(s$seed,'seed',0,2147483646,TRUE);delta<-b62_scalar(delta,'raw difference');alt<-b62_default(s$alternative,'two.sided');stopifnot(alt%in%c('less','greater','two.sided'));a<-b62_alpha(s)
 # For independent normal observations, sample means and variances are independent. Simulate sufficient statistics directly.
 old_exists<-exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE);if(old_exists)old_seed<-get('.Random.seed',envir=.GlobalEnv);old_kind<-RNGkind();on.exit({do.call(RNGkind,as.list(old_kind));if(old_exists)assign('.Random.seed',old_seed,envir=.GlobalEnv)else if(exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)},add=TRUE)
 RNGkind('Mersenne-Twister','Inversion','Rejection');set.seed(seed);diff<-rnorm(reps,delta,sqrt(sd1^2/n+sd2^2/n2));v1<-sd1^2*rchisq(reps,n-1)/(n-1)/n;v2<-sd2^2*rchisq(reps,n2-1)/(n2-1)/n2;df<-(v1+v2)^2/(v1^2/(n-1)+v2^2/(n2-1));t<-diff/sqrt(v1+v2);p<-if(alt=='less')pt(t,df)else if(alt=='greater')pt(t,df,lower.tail=FALSE)else 2*pt(-abs(t),df);if(any(!is.finite(p)))stop('Nonfinite simulation p-value')
 hits<-sum(p<=a);rate<-hits/reps;ci<-binom.test(hits,reps)$conf.int;data.frame(n=n,n_reference=n2,total_n=n+n2,raw_difference=delta,sd_treatment=sd1,sd_reference=sd2,alpha_effective=a,alternative=alt,replications=reps,seed=seed,rejections=hits,failed=0,estimated_rejection_rate=rate,MCSE=sqrt(rate*(1-rate)/reps),MC_CI_lower=ci[1],MC_CI_upper=ci[2],scenario=if(delta==0)'null calibration'else'power',method='Independent normal sample sufficient statistics; Welch t with sample-specific df; exact binomial MC CI')
}
# Optional config-controlled output; absent sections produce no files.
b62_plan_extension <- function(cfg,stage){
 e<-cfg$extended_planning;if(is.null(e)||identical(e$enabled,FALSE))return(invisible(NULL));if(!isTRUE(e$enabled))stop('extended_planning.enabled must be true or false')
 dest<-file.path(stage,'Extended_Planning');dir.create(dest);save<-function(x,n)write.csv(x,file.path(dest,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
 labeled<-function(s,x)data.frame(scenario_id=s$id,x,check.names=FALSE,stringsAsFactors=FALSE)
 grid_n<-function(x,min=2){x<-unlist(x,use.names=FALSE);if(!length(x)||any(!is.finite(x))||any(x<min|x!=floor(x))||anyDuplicated(x))stop('Invalid n_grid');sort(x)}
 all_s<-c(e$power,e$precision,e$trial_count,e$welch_simulation);ids<-vapply(all_s,function(s){if(!is.character(s$id)||length(s$id)!=1||!grepl('^[A-Za-z0-9][A-Za-z0-9_-]*$',s$id))stop('Invalid scenario id');s$id},character(1));if(anyDuplicated(ids))stop('Duplicate extended planning scenario ID')
 if(!length(all_s))stop('Extended planning enabled but no scenarios configured')
 max_n<-b62_default(e$max_n,2000);targets<-b62_targets(b62_default(e$target_power,c(.8,.9,.95)))
 if(length(e$power)){
  cat('EXTENDED PLAN: analytic and approximate power scenarios\n');g<-list();r<-list()
  for(s in e$power){cat('  ',s$id,'\n',sep='');ns<-grid_n(s$n_grid,b62_min_n(s));g[[s$id]]<-labeled(s,do.call(rbind,lapply(ns,function(n)b62_power(s,n))));r[[s$id]]<-labeled(s,b62_first_crossings(s,b62_default(s$target_power,targets),b62_default(s$max_n,max_n)))}
  g<-do.call(rbind,g);r<-do.call(rbind,r);save(g,'01_Power_Grid.csv');save(r,'02_Required_Sample_Size.csv')
  png(file.path(dest,'01_Power_Curves.png'),width=1400,height=max(650,ceiling(length(e$power)/2)*460),res=135);par(mfrow=c(ceiling(length(e$power)/2),2),mar=c(4,4,3,1));for(s in e$power){z<-g[g$scenario_id==s$id,];plot(z$total_n,z$power,type='b',ylim=c(0,1),xlab='Total independent participants',ylab='Power',main=gsub('_',' ',s$id),pch=16,col='#385f85');abline(h=b62_default(s$target_power,targets),lty=3,col='gray60')};dev.off()
 }
 if(length(e$precision)){
  cat('EXTENDED PLAN: precision targets\n');g<-list();r<-list();for(s in e$precision){cat('  ',s$id,'\n',sep='');g[[s$id]]<-labeled(s,do.call(rbind,lapply(grid_n(s$n_grid),function(n)b62_precision(s,n))));r[[s$id]]<-labeled(s,b62_precision_required(s,b62_default(s$max_n,max_n)))};save(do.call(rbind,g),'03_Precision_Grid.csv');save(do.call(rbind,r),'04_Required_N_for_Precision.csv')
 }
 if(length(e$trial_count)){
  cat('EXTENDED PLAN: participant versus trial count\n');g<-list();for(s in e$trial_count){ns<-grid_n(s$n_grid);ms<-grid_n(s$trial_grid,1);g[[s$id]]<-labeled(s,do.call(rbind,lapply(ms,function(m)do.call(rbind,lapply(ns,function(n)b62_trials(s,n,m))))))};save(do.call(rbind,g),'05_Trial_Count_Sensitivity.csv')
 }
 if(length(e$welch_simulation)){
  cat('EXTENDED PLAN: Welch simulation (null and alternative)\n');g<-list();for(s in e$welch_simulation){cat('  ',s$id,'\n',sep='');if(is.null(s$raw_difference)||s$raw_difference==0)stop('Welch scenario requires a nonzero alternative difference');g[[s$id]]<-labeled(s,do.call(rbind,lapply(grid_n(s$n_grid),function(n)rbind(b62_welch_sim(s,n,0),b62_welch_sim(s,n,s$raw_difference)))))};save(do.call(rbind,g),'06_Welch_Monte_Carlo.csv')
 }
 writeLines(c('PROSPECTIVE PLANNING ONLY. All inputs are hypothetical assumptions, not observed study effects.',
 'Power grid: n means per group for balanced ANOVA, treatment group for independent proportions, otherwise total independent participants. total_n is always total independent participants.',
 'ANOVA and regression use noncentral F; regression assumes conditional lambda = N*f2 and is not exact random-X power. Chi-square and Fisher-z correlation are approximations. F and chi-square reject only in the upper tail.',
 'One proportion uses equal-tail exact binomial rejection regions (not probability-ordered two-sided binom.test); attained_null_alpha may be smaller than nominal. Discrete power need not increase monotonically. Required N is the first integer crossing within the search limit, not a guarantee for every larger N.',
 'Two proportions uses an approximate pooled-score normal test, with pooled SE evaluated at alternative rates. Small expected counts or extreme rates require exact/simulation methods; no paired or clustered proportions.',
 'Precision uses plug-in population SDs and critical values, not the exact expected random CI width. Recruit N inflates expected losses; it is not a probability guarantee.',
 'Trial-count grid models paired-difference variance as between-person difference variance plus independent trial-difference noise variance / number of paired trial units. This does not model learning, thresholds, ceiling or autocorrelation; reliability is for individual differences, not construct validity.',
 'Welch simulation samples independent normal sufficient statistics, with exact sample-specific Satterthwaite df. Null and alternative runs use the same seed intentionally (common random numbers); Monte Carlo confidence intervals quantify simulation uncertainty only.',
 'No multiplicity method is selected from observed results. Bonferroni scenarios use nominal alpha/family size; no claim of joint power.',
 'Unsupported complex mixed models, correlated binomial outcomes and random-X exact power remain deferred.'),file.path(dest,'00_READ_ME.txt'))
 save(data.frame(scenario_id=ids,stringsAsFactors=FALSE),'00_Scenario_Index.csv');invisible(dest)
}
