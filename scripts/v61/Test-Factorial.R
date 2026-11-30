# Factorial reference and CLI tests; synthetic-only and called from the existing smoke workflow.
b64_test <- function() {
 check<-function(a,b,tol=1e-8)stopifnot(isTRUE(all.equal(as.numeric(a),as.numeric(b),tolerance=tol)))
 mk<-function(a='within',b=NULL,levels=2L){f<-list(A=list(type=a,levels=paste0('a',seq_len(levels))));if(!is.null(b))f$B<-list(type=b,levels=paste0('b',seq_len(levels)));list(participant_id='id',outcome='value',factors=f,analysis=list(minimum_n=5,confidence=.95,adjustments=c('bonferroni','holm')))}
 # Paired and independent scalar references on identical participant data.
 for(kind in c('within','between')){
  cfg<-mk(kind);z<-b64_design(cfg);p<-b64_prepare(b64_demo(cfg),z);ct<-list(label='A',family='planned',weights=list(A=c(a1=-1,a2=1)))
  a<-b64_planned(p,ct,5,.95,TRUE);om<-b64_omnibus(p,'A',5,TRUE)
  if(kind=='within'){tt<-t.test(p$Y[,2],p$Y[,1],paired=TRUE);check(om$F,unname(tt$statistic)^2)}else{tt<-t.test(p$Y[p$g==2,1],p$Y[p$g==1,1]);check(om$F,unname(t.test(p$Y[p$g==2,1],p$Y[p$g==1,1],var.equal=TRUE)$statistic)^2)}
  check(a$t,tt$statistic);check(a$df,tt$parameter);check(a$p_two_sided,tt$p.value);check(c(a$CI_lower,a$CI_upper),tt$conf.int)
  stopifnot(is.na(b64_planned(p,ct,5,.95,FALSE)$p_two_sided),is.na(b64_omnibus(p,'A',5,FALSE)$F))
 }
 cfg<-mk('between','within');z<-b64_design(cfg);d<-b64_demo(cfg);p<-b64_prepare(d,z);s<-p$Y[,2]-p$Y[,1]
 ct<-list(label='interaction',family='planned',weights=list(A=c(a1=-1,a2=1),B=c(b1=-1,b2=1)))
 a<-b64_planned(p,ct,5,.95,TRUE);tt<-t.test(s[p$g==2],s[p$g==1]);check(a$estimate,diff(rev(unname(tt$estimate))));check(a$p_two_sided,tt$p.value)
 om<-b64_omnibus(p,c('A','B'),5,TRUE);check(om$F,unname(t.test(s[p$g==2],s[p$g==1],var.equal=TRUE)$statistic)^2)
 # Complete-case omission, unknown level, duplicate and conflicting between assignment.
 pp<-b64_prepare(d[-1,],z);stopifnot(sum(pp$complete)==sum(p$complete)-1L)
 stopifnot(inherits(try(b64_prepare(rbind(d,d[1,]),z),silent=TRUE),'try-error'))
 bad<-d;bad$A[1]<-'unknown';stopifnot(inherits(try(b64_prepare(bad,z),silent=TRUE),'try-error'))
 bad<-d;bad$A[1]<-'a2';stopifnot(inherits(try(b64_prepare(bad,z),silent=TRUE),'try-error'))
 pp<-b64_prepare(d[d$A=='a1',],z);stopifnot(is.na(b64_omnibus(pp,c('A','B'),5,TRUE)$F),is.na(b64_planned(pp,ct,5,.95,TRUE)$estimate))
 # Fully repeated 3-level A: exact Hotelling one-sample test for two within contrasts.
 cfg<-mk('within',levels=3L);z<-b64_design(cfg);p<-b64_prepare(b64_demo(cfg),z);X<-p$Y%*%contr.helmert(3);n<-nrow(X);k<-ncol(X);mu<-colMeans(X);T2<-n*drop(crossprod(mu,solve(cov(X),mu)));refF<-(n-k)/(k*(n-1))*T2;om<-b64_omnibus(p,'A',5,TRUE);check(om$F,refF);check(c(om$df1,om$df2),c(k,n-k))
 # Unbalanced 3x3 between: omnibus interaction is the nested full-vs-additive model F.
 cfg<-mk('between','between',3L);z<-b64_design(cfg);d<-b64_demo(cfg);p<-b64_prepare(d,z);om<-b64_omnibus(p,c('A','B'),5,TRUE);check(om$F,anova(lm(value~A+B,d),lm(value~A*B,d))$F[2]);check(om$df1,4)
 # Unbalanced 3x3 mixed: interaction is MANOVA on within contrast responses.
 cfg<-mk('between','within',3L);z<-b64_design(cfg);p<-b64_prepare(b64_demo(cfg),z);X<-p$Y%*%contr.helmert(3);g<-factor(p$g);ref<-summary(manova(X~g),test='Pillai')$stats[1,];om<-b64_omnibus(p,c('A','B'),5,TRUE);check(om$Pillai,ref['Pillai']);check(om$F,ref['approx F']);check(om$p_two_sided,ref['Pr(>F)'])
 # Zero residual variance and insufficient sample are reported, not treated as valid inference.
 d<-b64_demo(cfg);d$value<-30;p<-b64_prepare(d,z);stopifnot(is.na(b64_omnibus(p,'B',5,TRUE)$F))
 cat('V64 FACTORIAL REFERENCE TESTS PASS\n')
}
b64_test_cli <- function(dest,run_cli,conf) {
 files<-c('factorial_1x2_within.yml','factorial_1x2_between.yml','factorial_2x2_between.yml','factorial_2x2_within.yml','factorial_2x2_mixed.yml','factorial_3x3_between.yml','factorial_3x3_within.yml','factorial_3x3_mixed.yml')
 for(file in files){
  config<-file.path(conf,file);cfg<-yaml::read_yaml(config);dir<-file.path(dest,sub('[.]yml$','',file));run_cli(c('--mode=factorial',paste0('--config=',config),paste0('--output=',dir),'--demo=true'))
  cell<-read.csv(file.path(dir,'01_Cell_Summaries.csv'));om<-read.csv(file.path(dir,'02_Omnibus_Effects.csv'));a<-read.csv(file.path(dir,'03_Planned_Contrasts.csv'));audit<-read.csv(file.path(dir,'00_Complete_Case_Audit.csv'))
  stopifnot(nrow(cell)==prod(vapply(cfg$factors,function(f)length(f$levels),integer(1))),nrow(om)==2^length(cfg$factors)-1,nrow(a)==length(cfg$contrasts),all(om$status=='calculated'),all(a$status=='calculated'),all(om$inference_context=='synthetic_demo'),all(a$inference_context=='synthetic_demo'),all(audit$n_incomplete==0),all(is.finite(om$F)),all(is.finite(a$CI_lower)),file.info(file.path(dir,'Cell_Means.png'))$size>1000,all(om$family_planned==nrow(om)))
 }
 config<-file.path(conf,'factorial_2x2_mixed.yml');source_csv<-file.path(dest,'factorial_2x2_mixed','Synthetic_Input.csv');dir<-file.path(dest,'factorial_substitution_descriptive')
 run_cli(c('--mode=factorial',paste0('--config=',config),paste0('--input=',source_csv),paste0('--output=',dir)))
 a<-read.csv(file.path(dir,'03_Planned_Contrasts.csv'));om<-read.csv(file.path(dir,'02_Omnibus_Effects.csv'));stopifnot(all(is.na(a$p_two_sided)),all(is.na(om$F)),all(a$inference_context=='descriptive'))
 dir<-file.path(dest,'factorial_substitution_provisional');run_cli(c('--mode=factorial',paste0('--config=',config),paste0('--input=',source_csv),paste0('--output=',dir),'--status=provisional'))
 a<-read.csv(file.path(dir,'03_Planned_Contrasts.csv'));ref<-read.csv(file.path(dest,'factorial_2x2_mixed','03_Planned_Contrasts.csv'));stopifnot(all(a$inference_context=='provisional'),isTRUE(all.equal(a$estimate,ref$estimate)),isTRUE(all.equal(a$p_two_sided,ref$p_two_sided)))
 cat('V64 FACTORIAL CLI TESTS PASS: eight design profiles and two input-substitution workflows\n')
}
