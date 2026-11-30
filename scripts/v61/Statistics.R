# BART v61 shared statistical primitives. No I/O and no dependency on study names.
# Direction is treatment minus reference. All independent tests use Welch unless requested otherwise.
b61_num <- function(x) {
 if(!is.numeric(x)) { raw <- trimws(as.character(x)); y <- suppressWarnings(as.numeric(raw));
   if(any(!is.na(raw) & nzchar(raw) & !raw %in% c('NA','NaN') & is.na(y))) stop('Non-numeric value in a declared numeric outcome'); x<-y }
 x
}
b61_mean <- function(x) if(length(x)) mean(x) else NA_real_
b61_sd <- function(x) if(length(x)>1) sd(x) else NA_real_
b61_div <- function(x,y) if(is.finite(x)&&is.finite(y)&&y>0) x/y else NA_real_
b61_J <- function(df) if(is.finite(df)&&df>1) exp(lgamma(df/2)-log(df/2)/2-lgamma((df-1)/2)) else NA_real_
b61_compare <- function(x,y,paired=TRUE,alternative='two.sided',level=.95,min_n=3L,infer=TRUE,equal_var=FALSE) {
 stopifnot(alternative %in% c('two.sided','less','greater'),level>0,level<1,min_n>=2)
 x<-b61_num(x);y<-b61_num(y)
 if(paired){stopifnot(length(x)==length(y));k<-is.finite(x)&is.finite(y);x<-x[k];y<-y[k]}else{x<-x[is.finite(x)];y<-y[is.finite(y)]}
 nx<-length(x);ny<-length(y);sx<-b61_sd(x);sy<-b61_sd(y);delta<-b61_mean(x)-b61_mean(y)
 sd_diff<-if(paired)b61_sd(x-y)else NA_real_
 pooled<-if(!paired&&nx>1&&ny>1)sqrt(((nx-1)*sx^2+(ny-1)*sy^2)/(nx+ny-2))else NA_real_
 da<-if(paired)b61_div(delta,(sx+sy)/2)else NA_real_;dz<-if(paired)b61_div(delta,sd_diff)else NA_real_
 d<-if(!paired)b61_div(delta,pooled)else NA_real_
 se<-if(paired&&nx>1)sd_diff/sqrt(nx)else if(!paired&&nx>1&&ny>1)if(equal_var)pooled*sqrt(1/nx+1/ny)else sqrt(sx^2/nx+sy^2/ny)else NA_real_
 r<-data.frame(n_treatment=nx,n_reference=ny,n_pairs=if(paired)nx else NA_integer_,mean_treatment=b61_mean(x),sd_treatment=sx,mean_reference=b61_mean(y),sd_reference=sy,mean_difference=delta,SE=se,CI_lower=NA_real_,CI_upper=NA_real_,test=if(paired)'Paired t'else if(equal_var)'Student t'else'Welch t',t=NA_real_,df=NA_real_,p_one_sided=NA_real_,p_two_sided=NA_real_,p_LSD=NA_real_,p_HSD=NA_real_,Cohen_d=d,Cohen_d_av=da,Cohen_dz=dz,Hedges_g=d*b61_J(nx+ny-2),Hedges_gz=dz*b61_J(nx-1),Glass_delta=b61_div(delta,sy),status='calculated',notes=if(paired)'d_av uses arithmetic mean of condition SDs; dz uses paired differences. Glass delta is reference-SD standardized contrast.'else'Pooled-SD d and g are descriptive standardizations; Welch inference does not assume equal variance.',stringsAsFactors=FALSE)
 if(!infer){r$status<-'inference_disabled';return(r)}
 if(min(nx,ny)<min_n){r$status<-'insufficient_sample';return(r)}
 if(!is.finite(se)||se<=0){r$status<-'zero_or_undefined_SE';return(r)}
 tt<-tryCatch(t.test(x,y,paired=paired,var.equal=equal_var,alternative='two.sided',conf.level=level),error=function(e)e)
 if(inherits(tt,'error')){r$status<-'nonestimable';r$notes<-paste(r$notes,conditionMessage(tt));return(r)}
 r$t<-unname(tt$statistic);r$df<-unname(tt$parameter);r$p_two_sided<-tt$p.value;r$CI_lower<-tt$conf.int[1];r$CI_upper<-tt$conf.int[2]
 if(alternative!='two.sided')r$p_one_sided<-if(alternative=='less')pt(r$t,r$df)else pt(r$t,r$df,lower.tail=FALSE)
 # Single pair, same model, same df. Welch not a conventional pooled ANOVA error model.
 if(paired||equal_var){r$p_LSD<-r$p_two_sided;r$p_HSD<-ptukey(abs(r$t)*sqrt(2),nmeans=2,df=r$df,lower.tail=FALSE);r$notes<-paste(r$notes,'LSD/HSD equivalent only for this isolated two-level model; no across-outcome multiplicity control.')}
 else r$notes<-paste(r$notes,'LSD/HSD N/A: Welch unequal-variance error model.')
 r
}
b61_adjust <- function(d,p='p_two_sided',family='family',methods=c('bonferroni','holm','BH')) {
 if(!all(c(p,family)%in%names(d)))stop('Missing p or correction family')
 if(anyNA(d[[family]])||any(!nzchar(d[[family]])))stop('Every test requires a family')
 allowed<-c('bonferroni','holm','hochberg','hommel','BH','BY');if(any(!methods%in%allowed))stop('Unknown correction')
 d$family_planned<-d$family_estimable<-integer(nrow(d))
 for(m in methods)d[[paste0('p_',m)]]<-NA_real_
 for(f in unique(d[[family]])){
  i<-which(d[[family]]==f);ok<-i[is.finite(d[[p]][i])];d$family_planned[i]<-length(i);d$family_estimable[i]<-length(ok)
  for(m in methods)if(length(ok))d[[paste0('p_',m)]][ok]<-p.adjust(d[[p]][ok],method=m,n=length(i))
 }
 d
}
b61_corr <- function(x,y,infer=TRUE,level=.95,min_n=5L) {
 x<-b61_num(x);y<-b61_num(y);stopifnot(length(x)==length(y));k<-is.finite(x)&is.finite(y);x<-x[k];y<-y[k];n<-length(x)
 a<-data.frame(n=n,pearson_r=NA_real_,spearman_rho=NA_real_,CI_lower=NA_real_,CI_upper=NA_real_,p_two_sided=NA_real_,p_spearman=NA_real_,status='insufficient_n_or_variation')
 if(n<3||sd(x)==0||sd(y)==0)return(a)
 a$pearson_r<-cor(x,y);a$spearman_rho<-cor(x,y,method='spearman');a$status<-if(infer)'minimum_n_not_met'else'inference_disabled'
 if(infer&&n>=min_n){z<-cor.test(x,y,conf.level=level);a$p_two_sided<-z$p.value;if(length(z$conf.int))a[1,c('CI_lower','CI_upper')]<-as.list(z$conf.int);a$p_spearman<-suppressWarnings(cor.test(x,y,method='spearman',exact=FALSE)$p.value);a$status<-'calculated'}
 a
}
b61_contingency <- function(tab,infer=TRUE) {
 tab<-as.matrix(tab);stopifnot(is.numeric(tab),all(is.finite(tab)),all(tab>=0),all(tab==floor(tab)))
 if(min(dim(tab))<2||any(rowSums(tab)==0)||any(colSums(tab)==0))return(data.frame(status='empty_or_degenerate_table'))
 q<-suppressWarnings(chisq.test(tab,correct=FALSE));n<-sum(tab);two<-all(dim(tab)==2)
 # Ordinary phi is unsigned here, identical to V for a 2x2 table.
 a<-data.frame(n=n,chi_square=unname(q$statistic),df=unname(q$parameter),min_expected=min(q$expected),Cramer_V=sqrt(q$statistic/(n*min(dim(tab)-1))),phi=if(two)sqrt(q$statistic/n)else NA_real_,odds_ratio=NA_real_,OR_lower=NA_real_,OR_upper=NA_real_,p_chisq=NA_real_,p_fisher=NA_real_,status='descriptive')
 if(infer){if(min(q$expected)>=5)a$p_chisq<-q$p.value;if(two){z<-fisher.test(tab);a$p_fisher<-z$p.value;a$odds_ratio<-unname(z$estimate);a$OR_lower<-z$conf.int[1];a$OR_upper<-z$conf.int[2]};a$status<-if(min(q$expected)<5)'sparse: asymptotic p suppressed'else'calculated'}
 a
}
b61_f2 <- function(full,reduced){
 if(!inherits(full,'lm')||!inherits(reduced,'lm')||!identical(rownames(model.frame(full)),rownames(model.frame(reduced)))||!identical(model.response(model.frame(full)),model.response(model.frame(reduced))))stop('Models must be OLS on identical observations and response')
 if(!is.null(weights(full))||!is.null(weights(reduced))||!is.null(model.offset(model.frame(full)))||!is.null(model.offset(model.frame(reduced))))stop('Weighted/offset models unsupported')
 if(qr(cbind(model.matrix(full),model.matrix(reduced)))$rank!=full$rank||reduced$rank>=full$rank)stop('Reduced model must be nested with fewer parameters')
 r<-summary(full)$r.squared;s<-summary(reduced)$r.squared;b61_div(r-s,1-r)
}
# Explicit within-person factorial contrast. Input has one participant/cell value, no implicit aggregation.
# Weights must sum to zero. Missing cells drop that participant, reported in n_pairs.
b61_contrast <- function(data,weights,participant='participant_id',cell='cell',outcome='value'){
 if(is.null(names(weights))||anyDuplicated(names(weights))||any(!is.finite(weights))||abs(sum(weights))>1e-10||!any(weights>0))stop('Supply named zero-sum contrast weights')
 if(!all(c(participant,cell,outcome)%in%names(data)))stop('Missing contrast fields')
 id<-as.character(data[[participant]]);cl<-as.character(data[[cell]]);if(anyNA(id)||anyNA(cl)||any(!nzchar(id))||any(!nzchar(cl))||anyDuplicated(data.frame(id,cl)))stop('Invalid or duplicate participant/cell keys')
 needed<-names(weights)[weights!=0];weights<-weights[needed]
 val<-b61_num(data[[outcome]]);ids<-unique(id)
 m<-matrix(NA_real_,nrow=length(ids),ncol=length(needed),dimnames=list(ids,needed));k<-cl%in%needed;m[cbind(match(id[k],ids),match(cl[k],needed))]<-val[k]
 keep<-apply(m,1,function(x)all(is.finite(x)));setNames(as.vector(m[keep,,drop=FALSE]%*%weights),ids[keep])
}
# Optional Bayesian t-test; no fabricated result when package is unavailable.
b61_bayes <- function(x,y,paired=TRUE,rscale='medium'){
 if(!requireNamespace('BayesFactor',quietly=TRUE))return(data.frame(BF10=NA_real_,status='N/A: optional BayesFactor package unavailable'))
 x<-b61_num(x);y<-b61_num(y);if(paired){stopifnot(length(x)==length(y));k<-is.finite(x)&is.finite(y);x<-x[k];y<-y[k]}else{x<-x[is.finite(x)];y<-y[is.finite(y)]}
 if(min(length(x),length(y))<3)return(data.frame(BF10=NA_real_,status='N/A: insufficient observations'))
 tryCatch({b<-BayesFactor::ttestBF(x=x,y=y,paired=paired,rscale=rscale);data.frame(BF10=BayesFactor::extractBF(b)$bf[1],status='two-sided JZS Bayes factor')},error=function(e)data.frame(BF10=NA_real_,status=paste('N/A:',conditionMessage(e))))
}
