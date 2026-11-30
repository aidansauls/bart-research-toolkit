# Reporting-only layer: consumes already scored/approved data. No edits to input,
# review decisions, scoring, or registered test families.
bart18_capture_env <- new.env(parent=emptyenv())
bart18_path <- function(x) normalizePath(x,winslash="/",mustWork=FALSE)
bart18_capture <- function(dest,a,expanded) {
  assign(bart18_path(dest),list(data=a,membership=expanded),envir=bart18_capture_env)
  invisible(NULL)
}
bart18_defaults <- function() list(enabled=TRUE,styles=c("bar","paired_simple","paired_advanced"),
  combinations=TRUE,secondary_panels=TRUE,all_outcome_panels=TRUE,selected_panels=TRUE,
  selected_outcomes=c("exploded_count","actual_mean"), expanded_cohorts=TRUE,
  diagnostics=TRUE,exploratory=TRUE,shareable_candidate=TRUE,export_packages=TRUE,simulation=FALSE,
  legacy_figures=TRUE,holm=FALSE,dpi=320,base_size=12,
  colors=list(control="#4477AA",treatment="#CCBB44",trajectory="#777777",added="#228833",primary_mean="#242424",expanded_mean="#663399"),
  axis_steps=list(intended_mean=8,earned_dollars=2,actual_mean=8,exploded_count=3,intended_sd=4),
  outcome_labels=list(intended_mean="Mean intended pumps",earned_dollars="Earnings ($)",exploded_count="Explosions",actual_mean="Mean actual pumps",intended_sd="Intended-pump SD"))
bart18_policy <- function(profile) {
  p<-bart18_defaults()
  for(f in c("configs/publication.yml",file.path(profile,"publication.yml")))if(file.exists(f))p<-utils::modifyList(p,yaml::read_yaml(f))
  p$styles<-unique(as.character(unlist(p$styles)))
  if(!length(p$styles)||!all(p$styles%in%c("bar","paired_simple","paired_advanced")))stop("publication.styles must contain supported style names")
  if(!is.numeric(p$dpi)||length(p$dpi)!=1||p$dpi<72||p$dpi>600)stop("publication dpi must be 72–600")
  p
}
bart18_clean <- function(d) {
  if(!is.data.frame(d)||!nrow(d)||!ncol(d))return(NULL)
  keep<-vapply(d,function(x)any(!is.na(x)&nzchar(trimws(as.character(x)))),logical(1))
  d[,keep,drop=FALSE]
}
bart18_label <- function(x,p) {
  labels<-unlist(p$outcome_labels); x<-as.character(x)
  columns<-c(n="N",p_two_sided="Two-sided p",p_bonferroni="Bonferroni p",p_holm="Holm p",cohens_dz="Cohen's dz",hedges_gz="Hedges' gz",ci_95_low="95% CI lower",ci_95_high="95% CI upper",mean_difference="Mean difference",t_statistic="t",df="df",control_mean="Control mean",treatment_mean="Treatment mean",control_sd="Control SD",treatment_sd="Treatment SD",participant_number="Participant ID",assigned_group="Condition order",bonferroni_family_size="Bonferroni family size")
  z<-vapply(x,function(s){if(is.na(s))return(NA_character_); if(s%in%names(columns))return(unname(columns[s]));if(s%in%names(labels))return(unname(labels[s]));
    s<-gsub("red_minus_gray__|red_minus_gray_","Red - Gray: ",s);s<-sub("^red_","Red: ",s);s<-sub("^gray_","Gray: ",s);s<-gsub("__"," / ",s,fixed=TRUE)
    # Longest matches first; no lossy transformation of numeric values.
    for(k in names(labels)[order(nchar(names(labels)),decreasing=TRUE)])s<-gsub(k,labels[[k]],s,fixed=TRUE)
    s<-gsub("_"," ",s,fixed=TRUE);s<-gsub("\\bcohens dz\\b","Cohen's dz",s);s<-gsub("\\bhedges gz\\b","Hedges' gz",s);s
  },character(1),USE.NAMES=FALSE);z
}
bart18_write <- function(d,folder,stem,p,labels=TRUE) {
  d<-bart18_clean(d);if(is.null(d)||!ncol(d))return(invisible(NULL));dir.create(folder,recursive=TRUE,showWarnings=FALSE)
  if(labels){for(k in intersect(c("outcome","variable","variable_1","variable_2","metric","field"),names(d)))if(is.character(d[[k]]))d[[k]]<-bart18_label(d[[k]],p)
    names(d)<-make.unique(bart18_label(names(d),p),sep=" ")}
  utils::write.csv(d,file.path(folder,paste0(stem,".csv")),row.names=FALSE,na="",fileEncoding="UTF-8")
  writexl::write_xlsx(d,file.path(folder,paste0(stem,".xlsx")))
  invisible(d)
}
bart18_slug <- function(s) {z<-gsub("[^A-Za-z0-9_-]+","_",as.character(s));z[!nzchar(z)]<-"unnamed";z}
bart18_num <- function(x)suppressWarnings(as.numeric(as.character(x)))
bart18_ci <- function(x) {x<-x[is.finite(x)];n<-length(x);if(!n)return(c(NA_real_,NA_real_,NA_real_));m<-mean(x);if(n<2)return(c(m,NA_real_,NA_real_));e<-stats::qt(.975,n-1)*stats::sd(x)/sqrt(n);c(m,m-e,m+e)}
bart18_gz <- function(dz,df)if(is.finite(dz)&&df>1)dz*exp(lgamma(df/2)-.5*log(df/2)-lgamma((df-1)/2))else NA_real_
bart18_outcomes <- function(cfg) vapply(cfg$analysis$outcomes,function(x)as.character(x$name),character(1))
bart18_pairs <- function(a,contrast,outcome,primary_ids) {
  tc<-paste0(contrast$treatment,"_",outcome);cc<-paste0(contrast$control,"_",outcome)
  if(!all(c(tc,cc,"participant_number")%in%names(a)))return(data.frame(id=character(),control=numeric(),treatment=numeric(),order=character(),added=logical()))
  id<-as.character(a$participant_number);x<-bart18_num(a[[cc]]);y<-bart18_num(a[[tc]])
  if(anyNA(id)||anyDuplicated(id))stop("Publication: cohort IDs must remain unique")
  order<-if("assigned_group"%in%names(a))as.character(a$assigned_group)else rep("Unspecified",length(id));order[is.na(order)|!nzchar(order)]<-"Unspecified"
  d<-data.frame(id=id,control=x,treatment=y,order=order,added=!id%in%primary_ids,stringsAsFactors=FALSE)
  d[is.finite(x)&is.finite(y),,drop=FALSE]
}
bart18_stat <- function(d,cfg,outcome,contrast,cohort) {
  n<-nrow(d);v<-d$treatment-d$control;ci<-bart18_ci(v);sd<-if(n>1)stats::sd(v)else NA_real_;dz<-if(is.finite(sd)&&sd>0)ci[1]/sd else NA_real_
  gate<-bart53_inference_allowed(cfg)&&n>=max(2L,as.integer(cfg$analysis$minimum_n %||% 6))&&is.finite(sd)&&sd>0
  t<-if(gate)ci[1]/(sd/sqrt(n))else NA_real_;p<-if(gate)2*stats::pt(abs(t),n-1,lower.tail=FALSE)else NA_real_
  data.frame(cohort=cohort,outcome=outcome,contrast=contrast$name,n=n,control=contrast$control,treatment=contrast$treatment,
    control_mean=if(n)mean(d$control)else NA_real_,control_sd=if(n>1)stats::sd(d$control)else NA_real_,
    treatment_mean=if(n)mean(d$treatment)else NA_real_,treatment_sd=if(n>1)stats::sd(d$treatment)else NA_real_,
    mean_difference=ci[1],difference_sd=sd,ci_95_low=ci[2],ci_95_high=ci[3],cohens_dz=dz,hedges_gz=bart18_gz(dz,n-1),
    t_statistic=t,df=if(gate)n-1 else NA_real_,p_two_sided=p,status=if(gate)bart53_mode(cfg)else if(!bart53_inference_allowed(cfg))"Inference disabled"else"Insufficient N or zero difference variance",stringsAsFactors=FALSE)
}
bart18_family <- function(d,p) {
  if(!nrow(d))return(d); m<-nrow(d);d$bonferroni_family_size<-m;d$p_bonferroni<-pmin(1,d$p_two_sided*m)
  if(isTRUE(p$holm))d$p_holm<-stats::p.adjust(d$p_two_sided,method="holm",n=m)
  d
}
bart18_sets <- function(styles,combinations) {
  do.call(c,lapply(seq_len(if(isTRUE(combinations))length(styles)else 1L),function(k)utils::combn(styles,k,simplify=FALSE)))
}
bart18_theme <- function(p)ggplot2::theme_classic(base_size=p$base_size)+ggplot2::theme(panel.grid.major.y=ggplot2::element_line(color="#E3E3E3",linewidth=.35),axis.line=ggplot2::element_line(color="#333333"),legend.position="none",plot.margin=ggplot2::margin(8,10,8,10))
bart18_long <- function(d)rbind(data.frame(id=d$id,value=d$control,x=1,order=d$order,added=d$added),data.frame(id=d$id,value=d$treatment,x=2,order=d$order,added=d$added))
bart18_plot <- function(d,style,contrast,outcome,p,limits=NULL) {
  if(!nrow(d))return(NULL)
  long<-bart18_long(d); lab<-function(s)tools::toTitleCase(gsub("_"," ",s)); labs<-c(lab(contrast$control),lab(contrast$treatment));pal<-p$colors
  ylab<-bart18_label(outcome,p); step<-p$axis_steps[[outcome]]
  ticks<-if(!is.null(step)&&is.numeric(step)&&step>0&&!is.null(limits))seq(floor(min(limits)/step)*step,ceiling(max(limits)/step)*step,by=step)else ggplot2::waiver()
  g<-ggplot2::ggplot()+bart18_theme(p)+ggplot2::labs(x=NULL,y=ylab)+ggplot2::scale_x_continuous(breaks=c(1,2),labels=labs,limits=c(.55,2.45))
  if(style=="bar"){
    sm<-do.call(rbind,lapply(c(1,2),function(i){z<-bart18_ci(long$value[long$x==i]);data.frame(x=i,m=z[1],lo=z[2],hi=z[3],fill=c(pal$control,pal$treatment)[i])}))
    g<-g+ggplot2::geom_col(data=sm,ggplot2::aes(x=x,y=m,fill=fill),width=.56)+ggplot2::scale_fill_identity()+ggplot2::geom_errorbar(data=sm,ggplot2::aes(x=x,ymin=lo,ymax=hi),width=.13,linewidth=.6,na.rm=TRUE)
    if(any(d$added)){
      b<-long[!long$added,,drop=FALSE]; if(nrow(b)){m<-aggregate(value~x,b,mean);g<-g+ggplot2::geom_point(data=m,ggplot2::aes(x=x,y=value),shape=23,fill=pal$primary_mean,color="white",size=3,stroke=.5)}
    }
    # Bars include zero; both cohorts retain a common upper y range.
    r<-range(c(0,limits,sm$lo,sm$hi),finite=TRUE);if(diff(r)==0)r<-r+c(-1,1);g<-g+ggplot2::scale_y_continuous(breaks=if(is.numeric(step)&&length(step)==1&&step>0)seq(floor(r[1]/step)*step,ceiling(r[2]/step)*step,step)else ggplot2::waiver(),expand=ggplot2::expansion(mult=c(.02,.07)))+ggplot2::coord_cartesian(ylim=r)
    return(g)
  }
  if(style=="paired_advanced")for(i in c(1,2)){
    vals<-long$value[long$x==i];if(length(vals)<2||length(unique(vals))<2)next
    den<-stats::density(vals,from=min(vals),to=max(vals),n=128);sgn<-if(i==1)-1 else 1;poly<-data.frame(x=c(i,i+sgn*.34*den$y/max(den$y),i),y=c(den$x[1],den$x,tail(den$x,1)))
    g<-g+ggplot2::geom_polygon(data=poly,ggplot2::aes(x=x,y=y),fill=c(pal$control,pal$treatment)[i],alpha=.25,color=NA)
  }
  normal<-long[!long$added,,drop=FALSE];added<-long[long$added,,drop=FALSE]
  if(nrow(normal))g<-g+ggplot2::geom_line(data=normal,ggplot2::aes(x=x,y=value,group=id,linetype=order),color=pal$trajectory,alpha=.52,linewidth=.48)+ggplot2::geom_point(data=normal,ggplot2::aes(x=x,y=value),color=pal$trajectory,alpha=.65,size=1.6)
  if(nrow(normal)){lev<-p$order_levels %||% sort(unique(normal$order));pat<-rep(c("solid","dotted","dotdash","longdash","twodash"),length.out=length(lev));g<-g+ggplot2::scale_linetype_manual(values=setNames(pat,lev))}
  if(nrow(added))g<-g+ggplot2::geom_line(data=added,ggplot2::aes(x=x,y=value,group=id),color=pal$added,linetype="dashed",linewidth=.95,alpha=1)+ggplot2::geom_point(data=added,ggplot2::aes(x=x,y=value),color=pal$added,size=2.4)
  means<-function(z,col){if(!nrow(z))return(list());m<-aggregate(value~x,z,mean);list(ggplot2::geom_line(data=m,ggplot2::aes(x=x,y=value),color=col,linewidth=1.25),ggplot2::geom_point(data=m,ggplot2::aes(x=x,y=value),color=col,size=3.2))}
  if(nrow(normal))g<-g+means(normal,pal$primary_mean)
  if(nrow(added))g<-g+means(long,pal$expanded_mean)
  if(!is.null(limits)){r<-range(limits,finite=TRUE);if(diff(r)==0)r<-r+c(-1,1); if(length(step)==1&&is.numeric(step)&&step>0)r<-c(floor(r[1]/step)*step,ceiling(r[2]/step)*step);g<-g+ggplot2::scale_y_continuous(breaks=ticks)+ggplot2::coord_cartesian(ylim=r)}
  g
}
bart18_save <- function(g,path,p,w=4,h=3.5) {
  bart_png_deliver(path,function(tmp)
    ggplot2::ggsave(tmp,plot=g,width=w,height=h,dpi=p$dpi,units="in",bg="white",limitsize=FALSE))
}
bart18_figure_suite <- function(pairs,contrast,root,p,primary,limits) {
  sets<-bart18_sets(p$styles,p$combinations); plots<-list(); index<-list();seen<-character()
  for(o in names(pairs)){if(!nrow(pairs[[o]]))next;plots[[o]]<-setNames(lapply(p$styles,function(style)bart18_plot(pairs[[o]],style,contrast,o,p,limits[[o]])),p$styles)}
  emit<-function(outcomes,styles,folder){
    outcomes<-intersect(outcomes,names(plots));if(!length(outcomes))return(NULL)
    key<-paste(paste(outcomes,collapse="|"),paste(styles,collapse="|"),sep="::");if(key%in%seen)return(NULL);seen<<-c(seen,key)
    grobs<-do.call(c,lapply(outcomes,function(o)plots[[o]][styles]));if(!length(grobs))return(NULL)
    ncol<-if(length(styles)==1&&length(outcomes)>1)2L else length(styles);nrow<-ceiling(length(grobs)/ncol)
    name<-paste(unname(c(bar="Bar",paired_simple="Paired",paired_advanced="Violin")[styles]),collapse="+");dest<-file.path(root,folder,paste0(name,".png"))
    g<-if(length(grobs)==1)grobs[[1]]else gridExtra::arrangeGrob(grobs=grobs,ncol=ncol)
    bart18_save(g,dest,p,w=4.1*ncol,h=3.7*nrow)
    index[[length(index)+1L]]<<-data.frame(file=file.path(folder,paste0(name,".png")),outcomes=paste(bart18_label(outcomes,p),collapse="; "),styles=paste(styles,collapse="; "),stringsAsFactors=FALSE)
  }
  for(o in names(plots))for(s in sets)emit(o,s,file.path("Individual",bart18_slug(o)))
  for(s in sets){if(isTRUE(p$secondary_panels))emit(setdiff(names(plots),primary),s,"Secondary_Panels")
    if(isTRUE(p$all_outcome_panels))emit(names(plots),s,"All_Outcomes")
    sel<-intersect(as.character(unlist(p$selected_outcomes)),names(plots));if(isTRUE(p$selected_panels)&&length(sel)>1)emit(sel,s,"Selected_Outcomes")}
  if(length(index))do.call(rbind,index)else data.frame()
}
bart18_loo <- function(pairs,cfg,contrast,cohort,p) {
  # Each omission recomputes the full configured outcome family; a different
  # number of valid pairs is possible in each outcome, and is shown explicitly.
  ids<-unique(unlist(lapply(pairs,function(z)z$id),use.names=FALSE));res<-list()
  for(id in c(NA_character_,ids)){
    d<-do.call(rbind,lapply(names(pairs),function(o){z<-pairs[[o]];if(!is.na(id))z<-z[z$id!=id,,drop=FALSE];bart18_stat(z,cfg,o,contrast,cohort)}))
    d<-bart18_family(d,p);d$omitted_id<-if(is.na(id))"Full sample"else id
    res[[length(res)+1L]]<-d
  };do.call(rbind,res)
}
bart18_diagnostics <- function(pairs,loo,root,p,cfg,cohort) {
  rootf<-file.path(root,"Figures");roott<-file.path(root,"Tables");summary<-list()
  for(o in names(pairs)){
    d<-pairs[[o]];v<-d$treatment-d$control;if(!length(v))next;df<-data.frame(difference=v)
    plot1<-ggplot2::ggplot(df,ggplot2::aes(x=difference))+ggplot2::geom_histogram(bins=max(5,min(12,ceiling(sqrt(length(v))*1.5))),fill="#B2B2B2",color="white")+ggplot2::geom_vline(xintercept=0,linetype="dashed")+ggplot2::geom_vline(xintercept=mean(v),color=p$colors$expanded_mean)+bart18_theme(p)+ggplot2::labs(x=paste("Paired difference:",bart18_label(o,p)),y="Frequency")
    plot2<-ggplot2::ggplot(df,ggplot2::aes(sample=difference))+ggplot2::stat_qq(color=p$colors$trajectory)+ggplot2::stat_qq_line()+bart18_theme(p)+ggplot2::labs(x="Theoretical quantiles",y="Observed quantiles")
    bart18_save(gridExtra::arrangeGrob(plot1,plot2,ncol=2),file.path(rootf,"Distributions",paste0(bart18_slug(o),".png")),p,8.2,3.7)
    summary[[length(summary)+1L]]<-data.frame(outcome=o,n=length(v),difference_sd=stats::sd(v),median_difference=stats::median(v),paired_r=if(length(v)>2&&stats::sd(d$control)>0&&stats::sd(d$treatment)>0)stats::cor(d$control,d$treatment)else NA_real_,shapiro_p=if(bart53_inference_allowed(cfg)&&length(v)>=3&&length(v)<=5000&&stats::sd(v)>0)tryCatch(stats::shapiro.test(v)$p.value,error=function(e)NA_real_)else NA_real_)
  }
  if(length(summary))bart18_write(do.call(rbind,summary),roott,"Distribution_Checks",p)
  bart18_write(loo,roott,"Leave_One_Out_Full",p)
  if(nrow(loo)){
    # Never use original participant labels on plots. Full estimates are black;
    # each omission is a point. Blue points correspond to add-back omissions.
    loo$label<-factor(bart18_label(loo$outcome,p),levels=rev(unique(bart18_label(loo$outcome,p))))
    base<-loo[loo$omitted_id=="Full sample",,drop=FALSE];oth<-loo[loo$omitted_id!="Full sample",,drop=FALSE]
    added<-unique(unlist(lapply(pairs,function(x)x$id[x$added]),use.names=FALSE));oth$added<-oth$omitted_id%in%added
    if(any(is.finite(loo$cohens_dz))){g<-ggplot2::ggplot()+ggplot2::geom_vline(xintercept=0,color="#888888",linetype="dashed")+ggplot2::geom_point(data=oth,ggplot2::aes(x=cohens_dz,y=label,color=added),alpha=.65,size=1.9,na.rm=TRUE)+ggplot2::scale_color_manual(values=c(`FALSE`=p$colors$trajectory,`TRUE`=p$colors$added))+ggplot2::geom_point(data=base,ggplot2::aes(x=cohens_dz,y=label),size=3.2,shape=18,color=p$colors$primary_mean,na.rm=TRUE)+bart18_theme(p)+ggplot2::labs(x="Cohen's dz (absolute estimate)",y=NULL);bart18_save(g,file.path(rootf,"Leave_One_Out","Effect_Size.png"),p,7,4.3)}
    if(any(is.finite(loo$p_two_sided))){
      z<-rbind(transform(loo,p_display=p_two_sided,adjustment="Unadjusted"),transform(loo,p_display=p_bonferroni,adjustment="Bonferroni"));z<-z[is.finite(z$p_display),,drop=FALSE];z$p_display<-pmax(z$p_display,1e-12)
      rr<-do.call(rbind,lapply(split(z,interaction(z$label,z$adjustment,drop=TRUE)),function(x){f<-x[x$omitted_id=="Full sample",,drop=FALSE];v<-x$p_display[x$omitted_id!="Full sample"];if(!nrow(f)||!length(v))return(NULL);data.frame(label=f$label,adjustment=f$adjustment,full=f$p_display,low=min(v),high=max(v))}))
      if(!is.null(rr)&&nrow(rr)){g<-ggplot2::ggplot(rr,ggplot2::aes(y=label,x=full))+ggplot2::geom_vline(xintercept=.05,color="#A63E45",linetype="dashed")+ggplot2::geom_segment(ggplot2::aes(x=low,xend=high,yend=label),color=p$colors$trajectory,linewidth=1)+ggplot2::geom_point(size=2.8)+ggplot2::facet_wrap(~adjustment,ncol=2)+ggplot2::scale_x_log10(breaks=10^(-12:0),labels=function(x)format(x,scientific=FALSE,trim=TRUE))+bart18_theme(p)+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=45,hjust=1))+ggplot2::labs(x="p-value (log scale)",y=NULL);bart18_save(g,file.path(rootf,"Leave_One_Out","P_Value_Ranges.png"),p,9,4.3)}
    }
  }
}
bart18_copy <- function(from,to) {
  if(!file.exists(from))return(FALSE);dir.create(dirname(to),recursive=TRUE,showWarnings=FALSE)
  if(!file.copy(from,to,overwrite=FALSE))stop("Publication could not copy: ",basename(from));TRUE
}
bart18_table_collection <- function(parts,root,p) {
  for(n in names(parts))if(is.data.frame(parts[[n]]))bart18_write(parts[[n]],root,bart18_slug(n),p)
}
bart18_publish <- function(a,score,pre,cfg,dest,profile,p,planned,parts,methods,order_results,members=data.frame(),native_qc=data.frame()) {
  if(!isTRUE(p$enabled))return(invisible(NULL))
  # Use a new, staged view, never append stale plots; the old engine tree retains
  # exact paths required by approval replay. A failed publisher preserves it.
  root<-file.path(dirname(dest),"_reports",basename(dest));dir.create(dirname(root),recursive=TRUE,showWarnings=FALSE)
  stage<-tempfile(pattern=paste0(".",basename(dest),"_stage_"),tmpdir=dirname(root));dir.create(stage)
  on.exit(if(dir.exists(stage))unlink(stage,recursive=TRUE),add=TRUE)
  pub<-file.path(stage,"Private_Report");share<-file.path(stage,"Shareable_Candidate");dir.create(pub);if(isTRUE(p$shareable_candidate))dir.create(share)
  writeLines(c("PRIVATE: contains original or corrected IDs and potentially identifying demographics.","Open 00_Overview/INDEX.csv for all generated files.","Approval and original raw files remain in the engine output directory; do not edit those files.","One CSV/XLSX pair per logical table. Figure combinations are intentional alternatives.","Registered tests are preserved separately from the extra two-sided Bonferroni family.","All displayed CIs in the new library are unadjusted 95% intervals; bar intervals use participant-level condition means. P-values respect inference gating.","No p-value transformation or rounding is applied to the exported numbers."),file.path(pub,"START_HERE.txt"))
  dir.create(file.path(pub,"00_Overview"));dir.create(file.path(pub,"01_Verification"));
  for(n in c("00_Verification_Master","01_Identity_Changes","02_Cohort_and_Sensitivity","03_Demographic_Groupings")){
    bart18_copy(file.path(dest,"verification",paste0(n,".xlsx")),file.path(pub,"01_Verification",paste0(n,".xlsx")))
  }
  if(nrow(score$trials)) {
    tr<-bart5816_trial_data(a,score,cfg)
    bart18_write(tr$wide,file.path(pub,"02_Preprocessed"),"Participant_Trial_Responses",p)
    bart18_write(tr$long,file.path(pub,"02_Preprocessed"),"Balloon_Trials_Long",p)
  }
  if(nrow(members)){
    visible<-members[members$participant_id%in%as.character(a$participant_number),intersect(c("source_row","participant_id","field","category","review_status"),names(members)),drop=FALSE]
    bart18_write(visible,file.path(pub,"02_Preprocessed"),"Demographic_Category_Membership",p)
    if(nrow(visible)){counts<-aggregate(participant_id~field+category,unique(visible),function(z)length(unique(z)));names(counts)[3]<-"n_participants";counts$denominator<-nrow(a);counts$percent<-100*counts$n_participants/counts$denominator
    bart18_write(counts,file.path(pub,"04_Analysis","Demographics"),"Reviewed_Category_Counts",p)}
  }
  # Primary participant-level summary: decoded demographics + scored metrics,
  # no native export duplicates, original contact details or free-text overrides.
  summary_cols<-unique(c("participant_number","assigned_group",names(cfg$survey$fields),grep("_reporting$",names(a),value=TRUE),names(score$summary)))
  # Additional computed trial summary columns already validated by v58.16.
  summary_cols<-unique(c(summary_cols,grep("_(n_valid|median|sd|min|max)$",names(a),value=TRUE)))
  summary_cols<-summary_cols[!grepl("^native_",summary_cols)]
  bart18_write(a[,intersect(summary_cols,names(a)),drop=FALSE],file.path(pub,"03_Processed"),"Primary_Participant_Summaries",p)
  if(isTRUE(p$exploratory)){
    bart18_table_collection(parts,file.path(pub,"04_Analysis","Exploratory"),p)
    # Only model/aggregate results are used here; no duplicative wide 'overall one row' report.
    bart18_table_collection(order_results,file.path(pub,"04_Analysis","Condition_Order","Primary"),p)
  }
  if(isTRUE(p$exploratory)&&exists("bart5816_pairwise",mode="function")){
    categories<-bart_demo_categories(a,cfg);metrics<-bart_demo_metrics(a,cfg);policy<-bart5816_output_policy(profile)
    # Reviewed categories supersede the corresponding original reporting field,
    # but their original choices are still visible in verification.
    if(nrow(members))for(f in unique(members$field)){
      m<-unique(members[members$field==f,c("participant_id","category"),drop=FALSE]);m<-m[m$participant_id%in%a$participant_number,,drop=FALSE]
      field<-names(Filter(function(x)identical(as.character(x$column),f),cfg$survey$fields));if(!length(field))field<-f else field<-field[1L]
      if(anyDuplicated(m$participant_id)){
        categories[[field]]<-NULL
        desc<-list();for(label in unique(m$category))for(outcome in metrics){ix<-a$participant_number%in%m$participant_id[m$category==label];v<-bart18_num(a[[outcome]][ix]);v<-v[is.finite(v)];ci<-bart18_ci(v);desc[[length(desc)+1L]]<-data.frame(category=label,outcome=outcome,n_members=sum(ix),n_valid=length(v),mean=ci[1],sd=if(length(v)>1)stats::sd(v)else NA_real_,ci_low=ci[2],ci_high=ci[3])}
        if(length(desc))bart18_write(do.call(rbind,desc),file.path(pub,"04_Analysis","Demographics",bart18_slug(field)),"Overlapping_Category_Descriptives",p)
      }else categories[[field]]<-m$category[match(a$participant_number,m$participant_id)]
    }
    for(f in setdiff(names(categories),c("age","assigned_group"))){
      z<-lapply(metrics,function(y)bart5816_pairwise(a[[y]],categories[[f]],cfg,policy,f,y));if(!length(z))next
      cols<-unique(unlist(lapply(z,names)));z<-lapply(z,function(d){for(k in setdiff(cols,names(d)))d[[k]]<-rep(NA,nrow(d));d[,cols,drop=FALSE]});d<-do.call(rbind,z)
      if(!isTRUE(p$holm))d$p_holm<-NULL
      # With two groups, Tukey and unadjusted p coincide under the same error model.
      if("family_size"%in%names(d)&&all(d$family_size==1,na.rm=TRUE)){d$p_tukey<-NULL;d$p_fisher_lsd<-NULL}
      bart18_write(d,file.path(pub,"04_Analysis","Demographics",bart18_slug(f)),"Pairwise_Exploratory",p)
    }
  }
  bart18_write(planned,file.path(pub,"04_Analysis","Registered_Tests"),"Configured_Results",p)
  native_flags<-if(nrow(native_qc))sum(native_qc$status%in%c("different","native_non_numeric"))else 0L
  native_status<-if(!nrow(native_qc)) "No native summary comparisons available" else if(native_flags) "REVIEW REQUIRED: native summary discrepancies" else "No discrepancies among available numeric native summaries"
  native_note<-c(native_status,paste("Comparisons:",nrow(native_qc)),paste("Discrepant/non-numeric:",native_flags),
    paste("Missing native values:",if(nrow(native_qc))sum(native_qc$status=="native_missing")else 0L),
    "R-recomputed outcomes are retained. A discrepancy is not automatically a scoring error or an exclusion; inspect before reporting.")
  writeLines(native_note,file.path(pub,"00_Overview","DATA_QUALITY.txt"))
  if(nrow(native_qc)&&(isTRUE(p$diagnostics)||native_flags>0L)) {
    bart18_write(native_qc,file.path(pub,"06_Diagnostics","Tables"),"Native_Reconciliation",p)
    flagged<-native_qc[native_qc$status%in%c("different","native_non_numeric"),,drop=FALSE]
    bart18_write(flagged,file.path(pub,"06_Diagnostics","Tables"),"Native_Discrepancies_Only",p)
  }
  if(isTRUE(p$diagnostics)){
    checks<-methods$QA_Checks;bart18_write(checks,file.path(pub,"06_Diagnostics","Tables"),"Mechanical_Checks",p)
    bart18_write(pre$source_audit,file.path(pub,"06_Diagnostics","Tables"),"Trial_Source_Checks",p)
    bart18_write(methods$Randomization_Balance,file.path(pub,"06_Diagnostics","Tables"),"Sequence_Balance",p)
    bart18_write(methods$Formula_Reference,file.path(pub,"06_Diagnostics","Tables"),"Formula_Reference",p)
    if(nrow(score$trials)){tr<-score$trials; tab<-aggregate(trial~condition,tr,length);names(tab)[2]<-"scored_trial_rows";bart18_write(tab,file.path(pub,"06_Diagnostics","Tables"),"Trial_Counts",p)
      missing<-data.frame(field=names(tr),missing=vapply(tr,function(v)as.integer(sum(is.na(v)|!nzchar(trimws(as.character(v))))),integer(1)),total=nrow(tr));bart18_write(missing,file.path(pub,"06_Diagnostics","Tables"),"Trial_Field_Missingness",p)
    }
  }
  if(isTRUE(p$legacy_figures)){
    # Safe selected exploratory assets in private report only; no unknown
    # source image is admitted to the shareable tree.
    fs<-list.files(file.path(dest,"figures"),pattern="\\.png$",recursive=TRUE,full.names=TRUE)
    for(f in fs[!duplicated(basename(fs))]){nm<-basename(f);if(grepl("Individual_Balloon_Trajectories",nm,ignore.case=TRUE)){if(isTRUE(p$diagnostics))bart18_copy(f,file.path(pub,"06_Diagnostics","Figures","Trials",nm))}
      else if(grepl("Demograph|Age_|Learning|Across_Balloons|Correlation|Presentation_Order",nm,ignore.case=TRUE)) {if(isTRUE(p$exploratory))bart18_copy(f,file.path(pub,"05_Figures","Exploratory",nm))}}
  }
  if(isTRUE(p$simulation))bart18_table_collection(methods[intersect(names(methods),c("Null_And_Power_Simulation","Simulation_Assumptions"))],file.path(pub,"07_Optional_Simulation"),p)
  # Snapshot approved/validated cohorts captured inside the existing add-back scorer.
  primary_ids<-as.character(a$participant_number);cohorts<-list(Primary=a)
  if(isTRUE(p$expanded_cohorts)){
    captured<-ls(bart18_capture_env,all.names=TRUE);key<-bart18_path(dest); groups<-captured[startsWith(captured,paste0(key,"/analyzed/sensitivity/groups/"))]
    for(k in groups){v<-get(k,envir=bart18_capture_env);cohorts[[paste0("Sensitivity_",bart18_slug(basename(k)))]]<-v$data}
    if(exists(key,envir=bart18_capture_env,inherits=FALSE)){
      v<-get(key,envir=bart18_capture_env); ids<-as.character(v$data$participant_number)
      if(!any(vapply(cohorts[-1],function(z)setequal(as.character(z$participant_number),ids),logical(1))))cohorts$Sensitivity_Combined<-v$data
    }
  }
  order_values<-unlist(lapply(cohorts,function(z)as.character(z$assigned_group)),use.names=FALSE);order_values[is.na(order_values)|!nzchar(order_values)]<-"Unspecified";p$order_levels<-sort(unique(order_values));if(!length(p$order_levels))p$order_levels<-"Unspecified"
  outcomes<-bart18_outcomes(cfg);prim<-vapply(cfg$analysis$outcomes,function(x)isTRUE(x$primary),logical(1));primary_outcomes<-outcomes[prim]
  if(!length(primary_outcomes))primary_outcomes<-outcomes[1]
  # Explicitly validate that primary participant scores are unchanged in add-back.
  cols<-unique(unlist(lapply(cfg$analysis$contrasts,function(z)unlist(lapply(c(z$control,z$treatment),function(c)paste0(c,"_",outcomes))))))
  for(n in names(cohorts)[-1]){
    z<-cohorts[[n]];ids<-as.character(z$participant_number);if(anyNA(ids)||anyDuplicated(ids)||!all(primary_ids%in%ids))stop("Expanded cohort validation failed: ",n)
    for(k in intersect(cols,names(a))){if(!k%in%names(z)||!isTRUE(all.equal(bart18_num(a[[k]]),bart18_num(z[[k]][match(primary_ids,ids)]),tolerance=1e-10,check.attributes=FALSE)))stop("Expanded scorer differs from primary for ",k," in ",n,". No publication generated.")}
    bart18_write(z[,intersect(c("participant_number","assigned_group",cols),names(z)),drop=FALSE],file.path(pub,"03_Processed"),paste0(n,"_Participant_Summaries"),p)
  }
  # Coded release IDs have a private crosswalk only. No demographics, raw
  # text, researcher IDs, dates, source rows or logs are copied into the candidate.
  all_ids<-unique(unlist(lapply(cohorts,function(z)as.character(z$participant_number)),use.names=FALSE));if(anyNA(all_ids))stop("Missing release key")
  perm<-sample.int(length(all_ids));release<-setNames(sprintf("P%03d",seq_along(perm)),all_ids[perm]);
  if(isTRUE(p$shareable_candidate)){
    bart18_write(data.frame(participant_number=names(release),release_id=unname(release)),file.path(pub,"01_Verification"),"PRIVATE_Release_Crosswalk",p,labels=FALSE)
    writeLines(c("RELEASE CANDIDATE, NOT ANONYMOUS OR AUTOMATICALLY CLEARED FOR PUBLICATION.","Pseudonyms, outcome summaries and trajectories can still be identifying in a small sample. Obtain appropriate consent/approval before release.","No raw survey data, contact details, researcher IDs, exact ages, free-text fields, filenames, or private logs are intentionally included.","Do not publish this actual-study package to GitHub; use synthetic data.","Only numeric configured condition outcomes, cohort assignments and regenerated figures/tables are included."),file.path(share,"START_HERE.txt"))
    for(n in names(cohorts)){
      z<-cohorts[[n]];id<-as.character(z$participant_number);out<-data.frame(release_id=unname(release[id]),cohort_role=ifelse(id%in%primary_ids,"Primary","Added in sensitivity"),stringsAsFactors=FALSE)
      for(k in intersect(cols,names(z)))out[[k]]<-bart18_num(z[[k]])
      out<-out[order(out$release_id),,drop=FALSE];bart18_write(out,file.path(share,"Participant_Summaries"),n,p)
    }
    dir.create(file.path(share,"Logs"));writeLines(c("Regenerated minimal release log; no captured terminal text.",paste("Primary N:",nrow(a)),paste("Cohort sizes:",paste(vapply(cohorts,nrow,integer(1)),collapse=", ")),paste("Inference status:",bart53_mode(cfg)),"Bonferroni family: all configured outcomes within each contrast/cohort/stratum.","95% marginal mean CIs for bars; paired difference CIs in result tables.","Hedges gz uses exact gamma correction of dz with df = N - 1.","P-values below 0.000000000001 are clipped to that value for the log-axis plot only; tables retain the actual values."),file.path(share,"Logs","Run_Summary.txt"))
  }
  if(isTRUE(p$shareable_candidate))writeLines(native_note,file.path(share,"Logs","Data_Quality.txt"))
  if(identical(cfg$experiment$design$type,"within"))for(contrast in cfg$analysis$contrasts){
    slug<-bart18_slug(contrast$name); ps<-lapply(cohorts,function(z)setNames(lapply(outcomes,function(o)bart18_pairs(z,contrast,o,primary_ids)),outcomes))
    # Use identical paired axes in all cohort versions. The explicit common
    # range is data-derived, so no participant line can be clipped by a fixed range.
    limits<-setNames(lapply(outcomes,function(o){v<-unlist(lapply(ps,function(z)c(z[[o]]$control,z[[o]]$treatment)));if(length(v))range(v,finite=TRUE)else NULL}),outcomes)
    comp<-list();loo_parts<-list()
    for(n in names(ps)){
      pairs<-ps[[n]];stats<-bart18_family(do.call(rbind,lapply(outcomes,function(o)bart18_stat(pairs[[o]],cfg,o,contrast,n))),p);comp[[n]]<-stats
      folder<-file.path(pub,"04_Analysis",slug,n);bart18_write(stats,folder,"Outcome_Results",p)
      if(isTRUE(p$shareable_candidate))bart18_write(stats,file.path(share,"Analysis",slug,n),"Outcome_Results",p)
      ord<-unique(unlist(lapply(pairs,function(z)z$order),use.names=FALSE));by<-list()
      for(g in ord){t<-do.call(rbind,lapply(outcomes,function(o)bart18_stat(pairs[[o]][which(pairs[[o]]$order==g),,drop=FALSE],cfg,o,contrast,n)));t$order<-g;by[[g]]<-bart18_family(t,p)}
      if(length(by))bart18_write(do.call(rbind,by),folder,"By_Order_Exploratory",p)
      # Figure library generated once; the candidate is built ONLY from these
      # known no-ID figures, never from legacy outputs or private diagnostics.
      figroot<-file.path(pub,"05_Figures",slug,n);ix<-bart18_figure_suite(pairs,contrast,figroot,p,primary_outcomes,limits)
      if(nrow(ix)){
        lev<-p$order_levels;pattern_note<-paste(paste(lev,rep(c("solid","dotted","dotdash","longdash","twodash"),length.out=length(lev)),sep=": "),collapse="; ")
        ix$caption<-paste(if(n=="Primary")"Charcoal trajectories; black means; bars: 95% marginal mean CIs."else"Blue dashed: add-back sessions; black: primary means; dark blue: expanded means; bars: expanded means and 95% marginal mean CIs; diamond: primary mean.",pattern_note)
        bart18_write(ix,figroot,"Figure_Index",p,labels=FALSE)
        if(isTRUE(p$shareable_candidate)){
          for(f in ix$file)bart18_copy(file.path(figroot,f),file.path(share,"Figures",slug,n,f))
          safe_ix<-ix; safe_ix$caption<-if(n=="Primary")"Charcoal trajectories; black cohort means; bars: 95% marginal mean CIs."else"Blue dashed: added sessions; black: primary means; dark blue: expanded means; bars: expanded mean with 95% CI; diamond: primary mean."
          bart18_write(safe_ix,file.path(share,"Figures",slug,n),"Figure_Index",p,labels=FALSE)
        }
      }
      if(isTRUE(p$diagnostics)){
        loo<-bart18_loo(pairs,cfg,contrast,n,p);loo_parts[[n]]<-loo
        diagroot<-file.path(pub,"06_Diagnostics",slug,n);bart18_diagnostics(pairs,loo,diagroot,p,cfg,n)
        if(isTRUE(p$shareable_candidate)){
          sdroot<-file.path(share,"Diagnostics",slug,n);loo$omitted_id<-ifelse(loo$omitted_id=="Full sample","Full sample",unname(release[loo$omitted_id]))
          if(anyNA(loo$omitted_id))stop("Unknown release key in omission results")
          bart18_write(loo,file.path(sdroot,"Tables"),"Leave_One_Out_Full",p)
          for(f in c("Tables/Distribution_Checks.csv","Tables/Distribution_Checks.xlsx","Figures/Leave_One_Out/Effect_Size.png","Figures/Leave_One_Out/P_Value_Ranges.png",file.path("Figures","Distributions",paste0(bart18_slug(outcomes),".png"))))bart18_copy(file.path(diagroot,f),file.path(sdroot,f))
        }
      }
      if(isTRUE(p$exploratory))for(o in names(pairs)) {
        z<-pairs[[o]];if(!nrow(z)||length(unique(z$order))<2)next
        z$difference<-z$treatment-z$control;z$order<-factor(z$order);sm<-do.call(rbind,lapply(levels(z$order),function(g){m<-bart18_ci(z$difference[z$order==g]);data.frame(order=g,mean=m[1],low=m[2],high=m[3])}))
        g<-ggplot2::ggplot(z,ggplot2::aes(x=order,y=difference))+ggplot2::geom_hline(yintercept=0,linetype="dashed",color="#888888")+ggplot2::geom_point(ggplot2::aes(color=added),position=ggplot2::position_jitter(width=.09,height=0,seed=827179L),alpha=.75)+ggplot2::scale_color_manual(values=c(`FALSE`=p$colors$trajectory,`TRUE`=p$colors$added))+ggplot2::geom_errorbar(data=sm,ggplot2::aes(x=order,ymin=low,ymax=high),inherit.aes=FALSE,width=.12,na.rm=TRUE)+ggplot2::geom_point(data=sm,ggplot2::aes(x=order,y=mean),inherit.aes=FALSE,shape=18,size=3.5)+bart18_theme(p)+ggplot2::labs(x=NULL,y=paste("Paired difference:",bart18_label(o,p)))
        bart18_save(g,file.path(pub,"05_Figures",slug,n,"By_Order",paste0(bart18_slug(o),".png")),p,5,4)
      }
    }
    if(length(loo_parts)>1){
      d<-do.call(rbind,loo_parts);d$label<-factor(bart18_label(d$outcome,p),levels=rev(unique(bart18_label(d$outcome,p))));d$full<-d$omitted_id=="Full sample"
      if(any(is.finite(d$cohens_dz))){g<-ggplot2::ggplot(d,ggplot2::aes(x=cohens_dz,y=label,color=cohort))+ggplot2::geom_vline(xintercept=0,linetype="dashed",color="#888888")+ggplot2::geom_point(data=d[!d$full,,drop=FALSE],alpha=.48,size=1.6,na.rm=TRUE)+ggplot2::geom_point(data=d[d$full,,drop=FALSE],shape=18,size=3.5,na.rm=TRUE)+bart18_theme(p)+ggplot2::theme(legend.position="bottom")+ggplot2::labs(x="Cohen's dz",y=NULL,color="Cohort")
        if(length(loo_parts)==2)g<-g+ggplot2::scale_color_manual(values=setNames(c(p$colors$primary_mean,p$colors$added),names(loo_parts)))
        bart18_save(g,file.path(pub,"06_Diagnostics",slug,"Cohort_Influence_Overlay.png"),p,8,4.5)
      }
    }
    if(length(comp)>1){
      main<-comp[[1]];cmp<-do.call(rbind,lapply(names(comp)[-1],function(n){z<-comp[[n]];i<-match(main$outcome,z$outcome);data.frame(outcome=main$outcome,expanded_cohort=n,primary_n=main$n,expanded_n=z$n[i],primary_difference=main$mean_difference,expanded_difference=z$mean_difference[i],primary_dz=main$cohens_dz,expanded_dz=z$cohens_dz[i],primary_gz=main$hedges_gz,expanded_gz=z$hedges_gz[i],primary_p=main$p_two_sided,expanded_p=z$p_two_sided[i],primary_bonferroni_p=main$p_bonferroni,expanded_bonferroni_p=z$p_bonferroni[i],status=main$status)}))
      bart18_write(cmp,file.path(pub,"04_Analysis",slug),"Cohort_Comparison",p);if(isTRUE(p$shareable_candidate))bart18_write(cmp,file.path(share,"Analysis",slug),"Cohort_Comparison",p)
    }
  }else writeLines("The new paired figure library applies only to within-person contrasts. Registered between-person results are retained in the engine and Registered_Tests.",file.path(pub,"00_Overview","Design_Notice.txt"))
  if(isTRUE(p$shareable_candidate)){
    dir.create(file.path(share,"Configuration"));yaml::write_yaml(list(design_type=cfg$experiment$design$type,condition_names=cfg$experiment$design$condition_names,contrasts=lapply(cfg$analysis$contrasts,function(x)x[intersect(c("name","treatment","control"),names(x))]),outcomes=lapply(cfg$analysis$outcomes,function(x)x[intersect(c("name","primary"),names(x))]),minimum_n=cfg$analysis$minimum_n,paired_ci=.95,additional_adjustment="bonferroni_all_outcomes",inference_status=bart53_mode(cfg),figure_styles=p$styles),file.path(share,"Configuration","Analysis_Specification.yml"))
  }
  yaml::write_yaml(p,file.path(pub,"00_Overview","Publication_Configuration.yml"))
  if(isTRUE(p$export_packages))writeLines("Export folders and ZIPs requested.",file.path(stage,"EXPORT_REQUESTED.txt"))
  # Index stores relative paths only. The private report and candidate are
  # published atomically as a pair; failed rebuild leaves previous version intact.
  files<-list.files(pub,recursive=TRUE,full.names=FALSE);utils::write.csv(data.frame(file=files),file.path(pub,"00_Overview","INDEX.csv"),row.names=FALSE)
  writeLines(c("Complete publication build",paste("Primary N",nrow(a)),paste("Inference",bart53_mode(cfg)),paste("Generated",format(Sys.time(),"%Y-%m-%d %H:%M:%S"))),file.path(stage,"PUBLICATION_COMPLETE.txt"))
  old<-NULL;if(dir.exists(root)){old<-tempfile(pattern=paste0(".",basename(root),"_previous_"),tmpdir=dirname(root));if(!file.rename(root,old))stop("Could not move old report aside; close open files")}
  if(!file.rename(stage,root)){if(!is.null(old))file.rename(old,root);stop("Could not publish staged report")}
  if(!is.null(old))unlink(old,recursive=TRUE)
  message("PUBLICATION READY: ",root);invisible(root)
}
