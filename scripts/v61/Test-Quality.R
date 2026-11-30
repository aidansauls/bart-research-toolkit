# Synthetic unit tests; no private data or output dependencies.
source(file.path(here,'Report-Quality.R'))
local({
 opt<-b63_options(list(quality_report=list(enabled=TRUE,bootstrap_reps=400,seed=123)))
 x<-c(2,4,6,8,10,12,14,16);y<-c(1,3,4,7,9,10,11,15)
 a<-b61_compare(x,y);e<-b63_effects(x,y,TRUE);stopifnot(all.equal(unname(e),unname(as.numeric(unlist(a[1,names(e)],use.names=FALSE))),tolerance=1e-12))
 set.seed(42);before<-.Random.seed;kind<-RNGkind();ci<-b63_effect_ci(x,y,TRUE,.95,5,TRUE,opt);stopifnot(identical(before,.Random.seed),identical(kind,RNGkind()),identical(ci,b63_effect_ci(x,y,TRUE,.95,5,TRUE,opt)))
 # Direct independent loop reference: same joint indices, no report helper.
 set.seed(123,kind='Mersenne-Twister',normal.kind='Inversion',sample.kind='Rejection');ref<-rep(NA_real_,400);for(i in seq_along(ref)){k<-sample.int(length(x),length(x),replace=TRUE);z<-x[k]-y[k];if(sd(z)>0)ref[i]<-mean(z)/sd(z)}
 stopifnot(ci$Cohen_dz_CI_status=='calculated',abs(ci$Cohen_dz_CI_lower-unname(quantile(ref,.025,na.rm=TRUE)))<1e-12,abs(ci$Cohen_dz_CI_upper-unname(quantile(ref,.975,na.rm=TRUE)))<1e-12)
 yy<-c(2,4,7,8,9,11);c2<-b63_effect_ci(x,yy,FALSE,.95,5,TRUE,opt);set.seed(123,kind='Mersenne-Twister',normal.kind='Inversion',sample.kind='Rejection');r2<-rep(NA_real_,400);for(i in seq_along(r2)){xx<-sample(x,length(x),replace=TRUE);ys<-sample(yy,length(yy),replace=TRUE);s<-sqrt(((length(xx)-1)*var(xx)+(length(ys)-1)*var(ys))/(length(xx)+length(ys)-2));if(s>0)r2[i]<-(mean(xx)-mean(ys))/s};stopifnot(c2$Cohen_d_CI_status=='calculated',abs(c2$Cohen_d_CI_lower-unname(quantile(r2,.025,na.rm=TRUE)))<1e-12)
 z<-b63_effect_ci(x,y,FALSE,.95,5,FALSE,opt);stopifnot(is.na(z$Cohen_d_CI_lower),z$Cohen_d_CI_status=='inference_disabled')
 z<-b63_effect_ci(1:8,1:8,TRUE,.95,5,TRUE,opt);stopifnot(z$Cohen_dz_CI_status=='undefined_point_estimate',is.na(z$Cohen_dz_CI_lower))
 z<-b63_effect_ci(x[1:2],y[1:2],TRUE,.95,5,TRUE,opt);stopifnot(z$Cohen_dz_CI_status=='insufficient_sample')
 q<-b63_pair_diagnostic(c(x,NA),c(y,2),TRUE);loo<-sapply(seq_along(x),function(i)mean((x-y)[-i]));stopifnot(q$complete_pairs==8,q$excluded_from_comparison==1,q$missing_treatment==1,abs(q$leave_one_out_mean_min-min(loo))<1e-12,abs(q$leave_one_out_mean_max-max(loo))<1e-12)
 d<-data.frame(a=c(2,4,NA),b=c(1,3,2),delta=c(1,99,NA),n1=c(30,30,30),n2=c(30,29,30),overall=c(1.5,3.5,NA));r<-list(list(label='difference',type='difference',fields=c('delta','a','b')),list(label='average',type='equal_count_mean',fields=c('overall','a','b','n1','n2')),list(label='absent',type='expected',fields='absent',value=30),list(label='expected',type='expected',fields='n1',value=30),list(label='range',type='range',fields='a',lower=0,upper=3));v<-b63_integrity(d,r);stopifnot(identical(v$status,c('mismatch','partial_match','not_available','match','mismatch')),identical(v$checked,c(2L,1L,0L,3L,2L)),v$mismatches[1]==1,v$mismatches[3]==0,v$not_checked[3]==3)
 stopifnot(is.null(b63_options(list())),is.null(b63_options(list(quality_report=list(enabled=FALSE)))))
 cat('V63 EFFECT INTERVAL, RNG, MISSINGNESS, AND SUMMARY INTEGRITY UNIT TESTS PASS\n')
})
