# Independently computed numerical references: SciPy 1.17.0 distribution functions.
# This file is sourced by Test.R; no extra invocation or packages are required.
source(file.path(here,'Power-Extended.R'))
check62<-function(a,b,tol=2e-6)stopifnot(isTRUE(all.equal(as.numeric(a),as.numeric(b),tolerance=tol)))
reject62<-function(x)stopifnot(inherits(try(force(x),silent=TRUE),'try-error'))
ana<-list(test='one_way_anova',groups=3,effect=.25)
z<-b62_power(ana,20);check62(z$power,.3744310762563546);check62(z$noncentrality,3.75);stopifnot(z$total_n==60,z$df1==2,z$df2==57)
check62(z$power,power.anova.test(groups=3,n=20,between.var=.25^2*3/2,within.var=1)$power)
chi<-list(test='chi_square',df=2,effect=.3);check62(b62_power(chi,100)$power,.7706830777241324)
reg<-list(test='regression_f2',tested_predictors=2,total_predictors=4,effect=.15);check62(b62_power(reg,100)$power,.9369586528571932);reject62(b62_power(reg,5))
corr<-list(test='pearson_correlation',effect=.3);check62(b62_power(corr,100)$power,.8618021541896126);stopifnot(is.na(b62_power(corr,100)$noncentrality));reject62(b62_power(corr,3))
prop<-list(test='one_proportion_exact',p0=.5,p1=.65,alternative='greater');z<-b62_power(prop,20);check62(z$power,.2453957451484393);check62(z$attained_null_alpha,.020694732666015625);stopifnot(z$reject_count_ge==15,z$reject_count_le==-1)
# Enumerate all outcomes independently, including both tails and one-sided tests.
for(alt in c('two.sided','greater','less'))for(n in c(5,12,20,49)){
 s<-list(test='one_proportion_exact',p0=.31,p1=.48,alternative=alt);z<-b62_power(s,n);x<-0:n;tail<-if(alt=='two.sided').025 else .05
 low<-vapply(x,function(k)sum(dbinom(x[x<=k],n,.31)),numeric(1));high<-vapply(x,function(k)sum(dbinom(x[x>=k],n,.31)),numeric(1));region<-(alt!='greater'&low<=tail)|(alt!='less'&high<=tail)
 check62(z$power,sum(dbinom(x[region],n,.48)));stopifnot(z$attained_null_alpha<=.05+1e-12)
}
req<-b62_first_crossings(prop,c(.5,.8),500);stopifnot(all(req$power>=req$target_power));for(i in seq_len(nrow(req)))stopifnot(all(vapply(seq.int(2,req$n[i]-1),function(n)b62_power(prop,n)$power<req$target_power[i],logical(1))))
prop2<-list(test='two_proportion_z',p1=.65,p2=.5,allocation_ratio=1.5);z<-b62_power(prop2,40);check62(z$power,.3124639691464973);stopifnot(z$n_reference==60,z$total_n==100)
stopifnot(nzchar(b62_power(prop2,2)$diagnostic))
prec<-list(test='paired_t',sd=12,confidence=.95,target_half_width=3);z<-b62_precision(prec,28);check62(z$half_width,4.653114239194327);r<-b62_precision_required(prec,500);stopifnot(r$half_width<=3,b62_precision(prec,r$n-1)$half_width>3)
prec2<-list(test='independent_welch',sd=15,sd_reference=9,allocation_ratio=1.5,target_half_width=4);z<-b62_precision(prec2,40);check62(z$SE,sqrt(225/40+81/60));check62(z$df,(225/40+81/60)^2/((225/40)^2/39+(81/60)^2/59));stopifnot(z$total_n==100)
s<-list(raw_difference=-4,between_difference_sd=8,trial_difference_noise_sd=24,alternative='less');z<-b62_trials(s,28,30);check62(z$assumed_difference_sd,sqrt(64+576/30));stopifnot(b62_trials(s,28,60)$power>z$power,b62_trials(s,56,30)$power>z$power,z$n==28)
s<-list(sd_treatment=15,sd_reference=9,allocation_ratio=1.5,replications=10000,seed=62931);set.seed(123);seed_before<-.Random.seed
null<-b62_welch_sim(s,40,0);alt<-b62_welch_sim(s,40,5);stopifnot(identical(seed_before,.Random.seed),identical(null,b62_welch_sim(s,40,0)),abs(null$estimated_rejection_rate-.05)<.02,alt$estimated_rejection_rate>null$estimated_rejection_rate,alt$failed==0,alt$MC_CI_lower<=alt$estimated_rejection_rate,alt$MC_CI_upper>=alt$estimated_rejection_rate)
reject62(b62_power(list(test='one_way_anova',groups=3,effect=.25,alternative='less'),20));reject62(b62_precision(list(test='paired_t',sd=0),20));reject62(b62_power(list(test='one_proportion_exact',p0=0,p1=.6),20))
cat('V62 EXTENDED PLANNING REFERENCE TESTS PASS\n')
