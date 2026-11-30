# Reference checks, synthetic only. Must pass before a release is claimed.
args<-commandArgs(trailingOnly=TRUE);self<-sub('^--file=','',grep('^--file=',commandArgs(FALSE),value=TRUE)[1]);here<-dirname(normalizePath(self));source(file.path(here,'Statistics.R'));source(file.path(here,'Power.R'))
check<-function(a,b,tol=1e-7)stopifnot(isTRUE(all.equal(as.numeric(a),as.numeric(b),tolerance=tol)))
x<-c(2,4,5,9,10);y<-c(1,3,6,6,8);a<-b61_compare(x,y);t<-t.test(x,y,paired=TRUE)
check(a$mean_difference,mean(x-y));check(a$Cohen_dz,mean(x-y)/sd(x-y));check(a$Cohen_d_av,mean(x-y)/((sd(x)+sd(y))/2));check(a$p_two_sided,t$p.value);check(a$p_HSD,t$p.value,2e-5)
check(b61_J(4),sqrt(2/pi));check(a$Hedges_gz,a$Cohen_dz*b61_J(4));stopifnot(is.na(a$Cohen_d))
x<-c(1,2,4,9,20);y<-c(2,3,4,5,6,7,8);a<-b61_compare(x,y,FALSE);t<-t.test(x,y);check(a$df,t$parameter);check(a$p_two_sided,t$p.value);check(a$Cohen_d,(mean(x)-mean(y))/sqrt((4*var(x)+6*var(y))/10));stopifnot(is.na(a$p_HSD),is.na(a$Cohen_dz))
stopifnot(b61_compare(1:5,1:5)$status=='zero_or_undefined_SE',is.na(b61_compare(1:5,c(2,2,3,5,6),infer=FALSE)$p_two_sided))
r<-b61_adjust(data.frame(family=c('a','a','a','b'),p_two_sided=c(.01,.04,NA,.03)));check(r$p_bonferroni,c(.03,.12,NA,.03));check(r$family_planned,c(3,3,3,1))
a<-b61_contingency(matrix(c(12,6,4,10),2));check(a$Cramer_V,a$phi);check(a$odds_ratio,fisher.test(matrix(c(12,6,4,10),2))$estimate)
a<-b61_corr(1:6,c(1,3,2,4,6,5));check(a$pearson_r,cor(1:6,c(1,3,2,4,6,5)));stopifnot(is.na(b61_corr(1:6,rep(1,6))$pearson_r))
for(test in c('one_sample_t','paired_t','independent_t')){
 z<-b61_power(test,28,.5,n2=if(test=='independent_t')28 else NULL);ref<-power.t.test(n=28,delta=.5,sd=1,type=switch(test,one_sample_t='one.sample',paired_t='paired',independent_t='two.sample'),strict=TRUE)$power;check(z$power,ref,2e-5)
}
check(b61_power('one_sample_z',25,.4,alternative='greater')$power,pnorm(2-qnorm(.95)))
r<-b61_required('paired_t',-.5,.8,alternative='less');stopifnot(r$power>=.8,b61_power('paired_t',r$n1-1,-.5,alternative='less')$power<.8)
check(b61_power('paired_t',28,b61_mde('paired_t',28,target=.8))$power,.8)
# Factorial participant-level difference-of-differences; 3x3 planned contrast.
d<-expand.grid(participant_id=paste0('SYN-',1:8),cell=c('A0B0','A0B1','A1B0','A1B1'));d$value<-as.integer(sub('SYN-','',d$participant_id))+c(A0B0=0,A0B1=1,A1B0=2,A1B1=5)[d$cell];w<-c(A0B0=1,A0B1=-1,A1B0=-1,A1B1=1);check(b61_contrast(d,w),rep(2,8));stopifnot(length(b61_contrast(d[-1,],w))==7)
d<-expand.grid(participant_id=paste0('SYN-',1:10),cell=as.vector(outer(0:2,0:2,function(a,b)paste0('A',a,'B',b))));d$value<-as.integer(sub('SYN-','',d$participant_id))+as.numeric(substr(d$cell,2,2))*as.numeric(substr(d$cell,4,4));check(b61_contrast(d,c(A0B0=1,A0B2=-1,A2B0=-1,A2B2=1)),rep(4,10))
# No inference from duplicated subject/cell data.
stopifnot(inherits(try(b61_contrast(rbind(d,d[1,]),c(A0B0=-1,A2B2=1)),silent=TRUE),'try-error'))
d<-data.frame(y=c(1,2,4,3,6,5,9,8),x=1:8,z=c(1,0,1,0,0,1,0,1));f<-lm(y~x+z,d);r<-lm(y~x,d);check(b61_f2(f,r),(summary(f)$r.squared-summary(r)$r.squared)/(1-summary(f)$r.squared))
cat('V61 STATISTICAL REFERENCE TESTS PASS\n')

source(file.path(here,'Test-Planning.R'))

source(file.path(here,'Test-Quality.R'))

source(file.path(here,'Factorial.R'));source(file.path(here,'Test-Factorial.R'));b64_test()
