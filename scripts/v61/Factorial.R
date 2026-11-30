# v64: factorial analyses of verified participant-cell summaries (not raw trial scoring).
# Complete-cell multivariate general linear model; scalar contrasts use separate group variances.
b64_grid <- function(factors) {
 if(!length(factors))return(data.frame(row.names=1L))
 expand.grid(lapply(factors,function(f)f$levels),KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE)
}
b64_key <- function(d,fields) {
 if(!length(fields))return(rep('ALL',nrow(d)))
 do.call(paste,c(unname(as.list(d[,fields,drop=FALSE])),sep='\r'))
}
b64_design <- function(cfg) {
 f<-cfg$factors;nm<-names(f)
 if(!is.list(f)||length(f)<1L||length(f)>3L||is.null(nm)||anyDuplicated(nm)||any(!grepl('^[A-Za-z][A-Za-z0-9_]*$',nm)))stop('Declare one to three distinct named factors')
 for(i in seq_along(f)){
  a<-f[[i]];a$levels<-unlist(a$levels,use.names=FALSE)
  if(!is.character(a$levels)||length(a$levels)<2L||length(a$levels)>4L||anyNA(a$levels)||anyDuplicated(a$levels)||any(!nzchar(a$levels))||any(grepl('[\r\n]',a$levels))||length(a$type)!=1L||!a$type%in%c('within','between'))stop('Invalid factor: ',nm[i])
  f[[i]]<-a
 }
 fields<-c(cfg$participant_id,cfg$outcome,nm)
 if(length(fields)!=length(nm)+2L||!is.character(fields)||anyNA(fields)||anyDuplicated(fields)||any(!nzchar(fields)))stop('Distinct participant_id, outcome and factor columns required')
 if(prod(vapply(f,function(a)length(a$levels),integer(1)))>36L)stop('More than 36 factorial cells not supported by v64')
 bt<-f[vapply(f,function(a)a$type=='between',logical(1))];wi<-f[vapply(f,function(a)a$type=='within',logical(1))]
 list(f=f,bt=bt,wi=wi,bgrid=b64_grid(bt),wgrid=b64_grid(wi),id=cfg$participant_id,outcome=cfg$outcome)
}
b64_prepare <- function(d,design) {
 z<-design;fields<-c(z$id,z$outcome,names(z$f));if(!all(fields%in%names(d)))stop('Missing configured participant-cell columns: ',paste(setdiff(fields,names(d)),collapse=', '))
 id<-as.character(d[[z$id]]);if(!nrow(d)||anyNA(id)||any(!nzchar(trimws(id))))stop('Empty input or missing participant identifiers')
 for(n in names(z$f)){v<-as.character(d[[n]]);if(anyNA(v)||any(!v%in%z$f[[n]]$levels))stop('Missing or unknown factor level: ',n);d[[n]]<-v}
 x<-b61_num(d[[z$outcome]]);if(any(!is.na(x)&!is.finite(x)))stop('Nonfinite outcome')
 ids<-unique(id);ii<-match(id,ids);b<-match(b64_key(d,names(z$bt)),b64_key(z$bgrid,names(z$bt)));w<-match(b64_key(d,names(z$wi)),b64_key(z$wgrid,names(z$wi)))
 if(anyNA(b)||anyNA(w))stop('Internal factorial cell mapping failure')
 if(anyDuplicated(data.frame(ii=ii,w=w)))stop('Duplicate participant-within-cell records (or conflicting between assignment)')
 gr<-vapply(seq_along(ids),function(i){g<-unique(b[ii==i]);if(length(g)!=1L)stop('Participant assigned to multiple between-subject cells');g},integer(1))
 Y<-matrix(NA_real_,length(ids),nrow(z$wgrid));Y[cbind(ii,w)]<-x
 ok<-complete.cases(Y);g<-gr[ok];n<-tabulate(g,nbins=nrow(z$bgrid));raw_n<-tabulate(gr,nbins=nrow(z$bgrid));list(Y=Y[ok,,drop=FALSE],g=g,n=n,raw=Y,raw_g=gr,raw_n=raw_n,complete=ok,design=z)
}
# Tensor bases across factors; omitted factors use equal-cell averaging, not sample-size weighting.
b64_basis <- function(f,grid,active) {
 B<-matrix(1,nrow(grid),1L)
 for(k in names(f)){
  lv<-f[[k]]$levels;C<-if(k%in%active)stats::contr.helmert(length(lv)) else matrix(1/length(lv),length(lv),1L)
  C<-C[match(grid[[k]],lv),,drop=FALSE]
  B<-do.call(cbind,lapply(seq_len(ncol(B)),function(j)C*B[,j]))
 }
 B
}
b64_omnibus <- function(p,active,min_n,infer) {
 z<-p$design;L<-t(b64_basis(z$bt,z$bgrid,active));K<-b64_basis(z$wi,z$wgrid,active);q<-nrow(L);k<-ncol(K)
 a<-data.frame(effect=paste(active,collapse=' : '),family='factorial_omnibus',n_complete=nrow(p$Y),between_cells=length(p$n),within_cells=ncol(p$Y),hypothesis_rank=q,response_rank=k,method='Pillai trace (equal-cell marginal hypothesis; pooled covariance)',Pillai=NA_real_,F=NA_real_,df1=NA_real_,df2=NA_real_,p_two_sided=NA_real_,partial_eta2=NA_real_,status='calculated',stringsAsFactors=FALSE)
 if(!infer){a$status<-'inference_disabled';return(a)}
 if(any(p$n<min_n)){a$status<-'insufficient_complete_participants_in_one_or_more_between_cells';return(a)}
 T<-p$Y%*%K;M<-t(vapply(seq_along(p$n),function(j)colMeans(T[p$g==j,,drop=FALSE]),numeric(k)));if(k==1L)M<-matrix(M,ncol=1L)
 # vapply simplifies scalar responses differently; ensure one row per between cell.
 if(nrow(M)!=length(p$n))stop('Internal mean matrix dimension mismatch')
 E<-crossprod(T-M[p$g,,drop=FALSE]);dfE<-nrow(T)-length(p$n)
 if(dfE<k||qr(E,tol=1e-9)$rank<k){a$status<-'singular_or_insufficient_residual_covariance';return(a)}
 C<-L%*%diag(1/p$n,nrow=length(p$n))%*%t(L);A<-L%*%M
 H<-tryCatch(crossprod(A,solve(C,A)),error=function(e)NULL);if(is.null(H)){a$status<-'nonestimable_hypothesis';return(a)}
 V<-tryCatch(sum(diag(solve(E+H,H))),error=function(e)NA_real_);s<-min(k,q);m<-(abs(k-q)-1)/2;nn<-(dfE-k-1)/2
 d1<-s*(2*m+s+1);d2<-s*(2*nn+s+1)
 if(!is.finite(V)||V< -1e-8||V>=s||d2<=0){a$status<-'nonestimable_or_numerically_degenerate';return(a)}
 V<-max(0,V);Fv<-(d2/d1)*V/(s-V)
 a$Pillai<-V;a$F<-Fv;a$df1<-d1;a$df2<-d2;a$p_two_sided<-pf(Fv,d1,d2,lower.tail=FALSE)
 # Only a scalar response yields the usual univariate partial eta-squared.
 if(k==1L)a$partial_eta2<-V
 a
}
b64_weight <- function(f,grid,weights) {
 v<-rep(1,nrow(grid))
 for(n in names(f)){
  lv<-f[[n]]$levels;w<-weights[[n]]
  if(is.null(w))w<-rep(1/length(lv),length(lv))else{
   w<-unlist(w);if(!is.numeric(w)||any(!is.finite(w))||is.null(names(w))||anyDuplicated(names(w))||!setequal(names(w),lv))stop('Weights must name every level of factor: ',n)
   w<-w[lv];if(all(w==0)||min(abs(sum(w)),abs(sum(w)-1))>1e-10)stop('Weights must sum to zero (contrast) or one (averaging): ',n)
  }
  v<-v*w[match(grid[[n]],lv)]
 }
 v
}
b64_planned <- function(p,ct,min_n,level,infer) {
 z<-p$design;w<-ct$weights
 if(!is.list(w)||!length(w)||is.null(names(w))||anyDuplicated(names(w))||any(!names(w)%in%names(z$f)))stop('Invalid planned contrast factor names')
 if(!any(vapply(w,function(x){x<-unlist(x);is.numeric(x)&&all(is.finite(x))&&abs(sum(x))<1e-10},logical(1))))stop('At least one factor must define a zero-sum contrast')
 L<-b64_weight(z$bt,z$bgrid,w);K<-b64_weight(z$wi,z$wgrid,w);j<-which(abs(L)>1e-14);u<-drop(p$Y%*%K);n<-p$n[j]
 a<-data.frame(contrast=ct$label,family=ct$family,n_complete=sum(n),between_cells=length(j),estimate=NA_real_,SE=NA_real_,CI_lower=NA_real_,CI_upper=NA_real_,method='Participant contrast; separate between-cell variances (Welch-Satterthwaite)',t=NA_real_,df=NA_real_,p_two_sided=NA_real_,Cohen_dz=NA_real_,Cohen_d=NA_real_,Hedges_gz=NA_real_,Hedges_g=NA_real_,status='calculated',stringsAsFactors=FALSE)
 if(any(n==0)){a$status<-'empty_required_between_cell';return(a)}
 means<-vapply(j,function(i)mean(u[p$g==i]),numeric(1));a$estimate<-sum(L[j]*means)
 if(any(n<2L)){a$status<-'insufficient_complete_participants';return(a)}
 vars<-vapply(j,function(i)var(u[p$g==i]),numeric(1));terms<-L[j]^2*vars/n;a$SE<-sqrt(sum(terms))
 if(length(j)==1L&&abs(sum(K))<1e-10){a$Cohen_dz<-b61_div(a$estimate,abs(L[j])*sqrt(vars));a$Hedges_gz<-a$Cohen_dz*b61_J(n-1)}
 if(length(j)==2L&&isTRUE(all.equal(sort(L[j]),c(-1,1),check.attributes=FALSE))){
  pooled<-sqrt(sum((n-1)*vars)/(sum(n)-2));a$Cohen_d<-b61_div(a$estimate,pooled);a$Hedges_g<-a$Cohen_d*b61_J(sum(n)-2)
 }
 if(!infer){a$status<-'inference_disabled';return(a)}
 if(any(n<min_n)){a$status<-'insufficient_complete_participants';return(a)}
 if(!is.finite(a$SE)||a$SE<=0){a$status<-'zero_or_undefined_SE';return(a)}
 a$df<-sum(terms)^2/sum(terms^2/(n-1));a$t<-a$estimate/a$SE;a$p_two_sided<-2*pt(-abs(a$t),a$df);crit<-qt((1+level)/2,a$df);a$CI_lower<-a$estimate-crit*a$SE;a$CI_upper<-a$estimate+crit*a$SE;a
}
b64_demo <- function(cfg) {
 z<-b64_design(cfg);set.seed(64021);rows<-list();id<-0L
 for(b in seq_len(nrow(z$bgrid)))for(i in seq_len(18L+b%%3L)){
  id<-id+1L;d<-z$wgrid
  for(n in names(z$bt))d[[n]]<-rep(z$bgrid[[n]][b],nrow(d))
  d[[z$id]]<-sprintf('SYN-FACTORIAL-%04d',id)
  scores<-lapply(names(z$f),function(n)match(d[[n]],z$f[[n]]$levels)-1)
  mu<-30+2*Reduce('+',scores);if(length(scores)>1L)mu<-mu+1.5*scores[[1]]*scores[[2]]
  d[[z$outcome]]<-mu+rnorm(1,0,4)+rnorm(nrow(d),0,2);rows[[id]]<-d
 }
 do.call(rbind,rows)
}
b64_report <- function(d,cfg,stage,status) {
 z<-b64_design(cfg);p<-b64_prepare(d,z);o<-cfg$analysis;min_n<-o$minimum_n;level<-o$confidence;methods<-unlist(o$adjustments);infer<-status!='descriptive'
 if(length(min_n)!=1L||!is.numeric(min_n)||!is.finite(min_n)||min_n<2||min_n!=floor(min_n)||length(level)!=1L||!is.numeric(level)||!is.finite(level)||level<=0||level>=1)stop('Invalid analysis minimum_n or confidence')
 put<-function(x,n)write.csv(x,file.path(stage,n),row.names=FALSE,na='NA',fileEncoding='UTF-8')
 effects<-unlist(lapply(seq_along(z$f),function(k)combn(names(z$f),k,simplify=FALSE)),recursive=FALSE)
 om<-do.call(rbind,lapply(effects,function(e)b64_omnibus(p,e,min_n,infer)));om<-b61_adjust(om,methods=methods);om$inference_context<-status;put(om,'02_Omnibus_Effects.csv')
 if(length(cfg$contrasts)){
  for(ct in cfg$contrasts)if(length(ct$label)!=1L||length(ct$family)!=1L||!nzchar(ct$label)||!nzchar(ct$family))stop('Each contrast needs label and family')
  a<-do.call(rbind,lapply(cfg$contrasts,function(ct)b64_planned(p,ct,min_n,level,infer)));a<-b61_adjust(a,methods=methods);a$inference_context<-status;put(a,'03_Planned_Contrasts.csv')
 }
 cells<-list();for(b in seq_len(nrow(z$bgrid)))for(w in seq_len(nrow(z$wgrid))){
  x<-p$Y[p$g==b,w];raw<-p$raw[p$raw_g==b,w];n<-length(x);m<-b61_mean(x);sd<-b61_sd(x);half<-if(infer&&n>=min_n&&is.finite(sd))qt((1+level)/2,n-1)*sd/sqrt(n)else NA_real_
  cells[[length(cells)+1L]]<-cbind(z$bgrid[b,,drop=FALSE],z$wgrid[w,,drop=FALSE],data.frame(n_assigned=p$raw_n[b],n_observed=sum(is.finite(raw)),n_complete=n,mean=m,SD=sd,CI_lower=m-half,CI_upper=m+half))
 }
 cell<-do.call(rbind,cells);put(cell,'01_Cell_Summaries.csv');put(cbind(z$bgrid,data.frame(n_assigned=p$raw_n,n_complete=p$n,n_incomplete=p$raw_n-p$n)),'00_Complete_Case_Audit.csv')
 if(!identical(o$figures,FALSE)){
  labels<-apply(cell[,names(z$f),drop=FALSE],1,paste,collapse=' / ');png(file.path(stage,'Cell_Means.png'),width=max(1200,100*nrow(cell)),height=850,res=130);op<-par(mar=c(9,5,4,2));tryCatch({
   yr<-range(c(cell$mean,cell$CI_lower,cell$CI_upper),finite=TRUE);if(!all(is.finite(yr))){plot.new();text(.5,.5,'No complete participant cells')}else{if(diff(yr)==0)yr<-yr+c(-1,1);plot(seq_len(nrow(cell)),cell$mean,ylim=yr,type='p',pch=19,xaxt='n',xlab='',ylab=z$outcome,main='Complete-case factorial cell means');axis(1,at=seq_len(nrow(cell)),labels=labels,las=2,cex.axis=.8);ok<-is.finite(cell$CI_lower)&is.finite(cell$CI_upper);if(any(ok))arrows(which(ok),cell$CI_lower[ok],which(ok),cell$CI_upper[ok],angle=90,code=3,length=.045);mtext(if(infer)'Pointwise mean intervals; not contrast intervals'else'Descriptive only',side=3,line=.2,cex=.8)}
  },finally={par(op);dev.off()})
 }
 writeLines(c('FACTORIAL PARTICIPANT-CELL ANALYSIS',paste('Inference context:',status),paste('Participants:',nrow(p$raw),'| complete:',nrow(p$Y),'| incomplete:',sum(!p$complete)),paste('Factors:',paste(vapply(names(z$f),function(n)paste0(n,' (',z$f[[n]]$type,')'),character(1)),collapse=', ')),'Start with 00_Complete_Case_Audit.csv, 01_Cell_Summaries.csv, then 02_Omnibus_Effects.csv and 03_Planned_Contrasts.csv (if configured).','All effects average equally across other factor levels, not in proportion to sample size. All configured within cells must be observed for a participant to enter any model for this outcome. No missing values imputed.','Omnibus tests use a complete-case multivariate linear model: independent participants, pooled residual covariance across between cells, Pillai trace F approximation (univariate F exact under standard assumptions). No sphericity assumption. Rank/size failures are explicit. Not a mixed-effects model.','Planned scalar contrasts use a one-sample t for one stratum or separate group variances with Welch-Satterthwaite df. Omnibus and contrast error models need not agree. Pointwise intervals, two-sided contrast p values; omnibus p values are upper-tail F tests. Adjustments include all planned tests in their family.','Standardized dz is based on participant contrast scores; independent d uses pooled SD of the participant scores for a +1/-1 two-stratum comparison. Other standardized contrasts are not supplied.','Coverage and nonestimability do not establish measurement validity. Complete-case selection can bias results. No raw BART scoring or cohort approval in this mode. Synthetic examples are not research data.'),file.path(stage,'00_READ_FIRST.txt'))
 invisible(list(p=p,om=om,cell=cell))
}
