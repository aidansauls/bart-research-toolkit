# Prospective power: effect is signed standardized difference (one/paired: difference SD;
# independent: common population SD). Welch/unequal variances are NOT modeled by pooled t planning.
b61_power <- function(test,n1,effect,alpha=.05,alternative='two.sided',n2=NULL){
 stopifnot(test%in%c('one_sample_t','paired_t','independent_t','one_sample_z'),alternative%in%c('less','greater','two.sided'),length(effect)==1,is.finite(effect),alpha>0,alpha<1,n1>=2,n1==floor(n1))
 if(test=='independent_t'){stopifnot(!is.null(n2),n2>=2,n2==floor(n2));df<-n1+n2-2;ncp<-effect/sqrt(1/n1+1/n2)}else{df<-n1-1;ncp<-effect*sqrt(n1)}
 if(test=='one_sample_z'){df<-Inf;q<-function(p)qnorm(p);cdf<-function(x,lower.tail=TRUE)pnorm(x,mean=ncp,lower.tail=lower.tail)}else{q<-function(p)qt(p,df);cdf<-function(x,lower.tail=TRUE)pt(x,df,ncp=ncp,lower.tail=lower.tail)}
 crit<-q(1-alpha/(if(alternative=='two.sided')2 else 1))
 power<-if(alternative=='less')cdf(-crit)else if(alternative=='greater')cdf(crit,FALSE)else cdf(-crit)+cdf(crit,FALSE)
 data.frame(test=test,n1=n1,n2=if(test=='independent_t')n2 else NA_integer_,total_n=if(test=='independent_t')n1+n2 else n1,effect=effect,alpha=alpha,alternative=alternative,df=df,ncp=ncp,critical_abs=crit,power=power,beta=1-power)
}
b61_required <- function(test,effect,target=.8,alpha=.05,alternative='two.sided',ratio=1,max_n=100000L){
 stopifnot(target>alpha,target<1,ratio>0,max_n>=2)
 if(effect==0||(alternative=='less'&&effect>0)||(alternative=='greater'&&effect<0))return(NULL)
 at<-function(n)b61_power(test,n,effect,alpha,alternative,if(test=='independent_t')max(2L,ceiling(n*ratio))else NULL)
 hi<-2L;while(hi<max_n&&at(hi)$power<target)hi<-as.integer(min(max_n,2*hi));if(at(hi)$power<target)return(NULL)
 lo<-2L;while(lo<hi){m<-floor((lo+hi)/2);if(at(m)$power>=target)hi<-m else lo<-m+1L};at(lo)
}
b61_mde <- function(test,n1,alpha=.05,target=.8,alternative='two.sided',n2=NULL){
 sign<-if(alternative=='less')-1 else 1
 f<-function(d)b61_power(test,n1,sign*d,alpha,alternative,n2)$power-target
 if(f(0)>=0||f(10)<0)return(NA_real_);sign*uniroot(f,c(0,10),tol=1e-9)$root
}
