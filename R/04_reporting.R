source("R/00_common.R")
# Publication ordering is determined by figures_tables.yml, NOT hard-coded names.
# Each named set creates a numbered folder; each asset gets a numbered filename.
bart_publication_location <- function(cfg,type,name,root) {
  settings <- cfg$figures_tables
  sets <- settings[[type]]$sets
  # Use filenames as external figure titles. Do not put those titles on the plot.
  labels <- settings[[type]]$file_labels %||% list()
  preferred <- labels[[name]] %||% name
  preferred <- as.character(preferred)[1]
  preferred <- gsub("[^A-Za-z0-9_-]+", "_", preferred)
  preferred <- gsub("_+", "_", preferred)
  preferred <- gsub("^_+|_+$", "", preferred)
  if(!nzchar(preferred)) preferred <- name
  if(truth(settings$organization$grouped %||% FALSE) && length(sets)) {
    memberships <- vapply(sets,function(z) name %in% as.character(unlist(z)),logical(1))
    if(sum(memberships)>1) stop("Asset configured in multiple publication sets: ",name)
    if(any(memberships)) {
      grp <- which(memberships)[1]
      loc <- match(name,as.character(unlist(sets[[grp]])))
      sect <- names(sets)[grp]
      dir <- file.path(root,type,sprintf("%02d_%s",grp,sect))
      return(list(dir=dir,stem=sprintf("%02d_%s",loc,preferred),section=sect,rank=loc))
    }
    return(list(dir=file.path(root,type,"99_Unsorted"),stem=preferred,section="unsorted",rank=NA_integer_))
  }
  list(dir=file.path(root,type),stem=preferred,section="flat",rank=NA_integer_)
}

save_table <- function(tab,name,folder,cfg) {
  if(!is.data.frame(tab)||!nrow(tab))return(invisible(NULL))
  s<-cfg$figures_tables
  if(!(name %in% as.character(unlist(s$tables$enabled))))return(invisible(NULL))
  loc<-bart_publication_location(cfg,"tables",name,folder);set_dir(loc$dir)
  out<-file.path(loc$dir,loc$stem)
  if(truth(s$tables$csv))write_csv(tab,paste0(out,".csv"))
  if(truth(s$tables$xlsx %||% TRUE))writexl::write_xlsx(list(Results=tab),paste0(out,".xlsx"))
  # Wide analytical tables are always available losslessly in CSV/XLSX.
  # Manuscript tables are intentionally compact for editable Word and PNG.
  if(ncol(tab)>16)return(invisible(NULL))
  top<-head(tab,as.integer(s$tables$max_rows %||% 80))
  if(truth(s$tables$docx)) {
    ft<-flextable::flextable(top)
    ft<-flextable::theme_booktabs(ft)
    ft<-flextable::fontsize(ft,size=s$tables$font_size %||% 9,part="all")
    ft<-flextable::autofit(ft)
    flextable::save_as_docx(ft,path=paste0(out,".docx"),pr_section=officer::prop_section(page_size=officer::page_size(orient="landscape")))
  }
  if(truth(s$tables$png)) {
    visual<-top;digits<-as.integer(s$tables$display_digits %||% 3L)
    for(j in names(visual))if(is.numeric(visual[[j]]))visual[[j]]<-ifelse(is.na(visual[[j]]),"",format(round(visual[[j]],digits),trim=TRUE))
    visual[]<-lapply(visual,function(z)substr(as.character(z),1,42))
    bart_png_deliver(paste0(out,".png"),function(tmp){
      grDevices::png(tmp,width=max(1300,225*ncol(visual)),height=max(550,75*nrow(visual)+180),res=150)
      tryCatch({grid::grid.newpage();grid::grid.draw(gridExtra::tableGrob(visual,rows=NULL))},finally=grDevices::dev.off())
    })
  }
  invisible(name)
}

save_fig <- function(plot,name,folder,cfg) {
  s <- cfg$figures_tables
  if(!(name %in% as.character(unlist(s$figures$enabled)))) return(invisible(NULL))
  loc <- bart_publication_location(cfg,"figures",name,folder)
  set_dir(loc$dir)
  # Default to manuscript-ready panels. No figure title, subtitle, caption,
  # panel tag, or test/validation watermark is rendered. Figure naming and
  # manuscript captions are separate from the image itself.
  manuscript <- truth(s$figures$manuscript_ready %||% TRUE)
  if(manuscript) {
    plot <- plot + ggplot2::labs(title=NULL,subtitle=NULL,caption=NULL,tag=NULL) +
      ggplot2::theme(plot.title=ggplot2::element_blank(),
        plot.subtitle=ggplot2::element_blank(),
        plot.caption=ggplot2::element_blank(),
        plot.tag=ggplot2::element_blank())
  } else {
    # Opting out of manuscript mode permits editorial headings explicitly.
    if(!truth(s$figures$show_title %||% FALSE)) plot<-plot+ggplot2::labs(title=NULL)
    if(!truth(s$figures$show_subtitle %||% FALSE)) plot<-plot+ggplot2::labs(subtitle=NULL)
    if(!truth(s$figures$show_caption %||% FALSE)) plot<-plot+ggplot2::labs(caption=NULL)
  }
  plot <- plot + ggplot2::theme(plot.margin=ggplot2::margin(12,16,10,12))
  if(truth(s$figures$png %||% TRUE))
    bart_png_deliver(file.path(loc$dir,paste0(loc$stem,".png")),function(tmp)
      ggplot2::ggsave(tmp,plot,
         width=s$figures$width %||% 8.5,
         height=s$figures$height %||% 5.5,
         dpi=s$figures$dpi %||% 300,bg="white"))
  invisible(name)
}

bart_publication_index <- function(cfg) {
  z <- list();i <- 1L
  for(type in c("tables","figures")) {
    sets <- cfg$figures_tables[[type]]$sets
    enabled <- as.character(unlist(cfg$figures_tables[[type]]$enabled))
    if(!length(sets)) next
    for(s in seq_along(sets)) for(nm in as.character(unlist(sets[[s]]))) {
      if(!nm %in% enabled)next
      location <- bart_publication_location(cfg,type,nm,".")
      z[[i]] <- data.frame(asset_type=type,section=names(sets)[s],
        rank=location$rank,asset=nm,
        relative_basename=file.path(type,basename(location$dir),location$stem),
        stringsAsFactors=FALSE)
      i <- i+1L
    }
  }
  if(length(z))do.call(rbind,z)else data.frame()
}

# For independent groups, unassigned condition cells in the participant-wide
# summary are structurally absent. Use observed exposure keys, not a blanket
# finite-value filter: missing outcomes among exposed participants remain NA
# and can still trigger normal plot diagnostics. Paired plots retain all rows.
bart_condition_plot_data <- function(score, analyzed, a, b, metric, cfg) {
  d <- rbind(data.frame(participant=analyzed$participant_number,condition=a,
                       value=as_num(analyzed[[paste0(a,"_",metric)]])),
             data.frame(participant=analyzed$participant_number,condition=b,
                       value=as_num(analyzed[[paste0(b,"_",metric)]])))
  if(identical(cfg$experiment$design$type,"between")) {
    exposure <- score$condition
    if(!is.data.frame(exposure) || !all(c("participant_number","condition") %in% names(exposure)))
      stop("Independent condition plots require scored participant-condition exposure keys")
    # Match separately within each condition; no delimiter-based compound IDs.
    exposed <- (d$condition==a & d$participant %in% exposure$participant_number[exposure$condition==a]) |
               (d$condition==b & d$participant %in% exposure$participant_number[exposure$condition==b])
    # A finite outcome in an unexposed condition is not structural missingness.
    if(any(!exposed & is.finite(d$value)))stop("Unexpected finite outcome for an unexposed condition: ",metric)
    d <- d[exposed,,drop=FALSE]
  }
  d
}

make_figures <- function(score,analyzed,trialstats,folder,cfg) {
 if(!nrow(analyzed))return(invisible(NULL))
 s<-cfg$figures_tables;cols<-s$colors
 theme<-ggplot2::theme_minimal(base_size=s$figures$base_font_size)+ggplot2::theme(plot.title=ggplot2::element_text(face="bold"))
 if(!length(cfg$analysis$contrasts))return(invisible(NULL))
 contrast<-cfg$analysis$contrasts[[1]];a<-contrast$treatment;b<-contrast$control
 primary_specs<-Filter(function(x) truth(x$primary), cfg$analysis$outcomes)
 primary<-if(length(primary_specs))as.character(primary_specs[[1]]$name) else as.character(cfg$analysis$outcomes[[1]]$name)
 metric_label<-gsub("_", " ", primary, fixed=TRUE)
 col1<-paste0(a,"_",primary);col2<-paste0(b,"_",primary)
 if(all(c(col1,col2)%in%names(analyzed))){
  d<-bart_condition_plot_data(score,analyzed,a,b,primary,cfg)
  palette<-setNames(c(cols$intervention,cols$control),c(a,b));d$condition<-factor(d$condition,levels=c(b,a))
  # Figure 1 style: direct within-person connections, individual data, group mean.
  p<-ggplot2::ggplot(d,ggplot2::aes(x=condition,y=value,group=participant))+
    {if(cfg$experiment$design$type=="within") ggplot2::geom_line(alpha=.22,color="gray50") else ggplot2::geom_blank()}+
    ggplot2::geom_point(ggplot2::aes(color=condition),position=ggplot2::position_jitter(width=.045,height=0),size=2.3,alpha=.7)+
    ggplot2::geom_point(data=stats::aggregate(value ~ condition,data=d,FUN=function(x)mean(x,na.rm=TRUE)),
                        mapping=ggplot2::aes(x=condition,y=value),inherit.aes=FALSE,
                        shape=95,size=10,color="black")+ggplot2::scale_color_manual(values=palette,guide="none")+
    ggplot2::labs(title=paste("Condition comparison:",metric_label),subtitle=if(cfg$experiment$design$type=="within")"Each line connects the same participant" else "Independent condition groups",x=NULL,y=metric_label)+theme
  save_fig(p,"paired_estimation",folder,cfg)
  # Standard bar graph: participant-level means with SE bars.
  p<-ggplot2::ggplot(d,ggplot2::aes(x=condition,y=value,fill=condition))+ggplot2::stat_summary(fun=mean,geom="col",width=.57,alpha=.85)+
    ggplot2::stat_summary(fun.data=ggplot2::mean_se,geom="errorbar",width=.18)+ggplot2::scale_fill_manual(values=palette,guide="none")+
    ggplot2::labs(title=paste("Mean",metric_label),subtitle="Error bars: standard error across participants",x=NULL,y=metric_label)+theme
  save_fig(p,"bar_mean_se",folder,cfg)

  # Alternative publication options; enabled individually in figures_tables.yml.
  p_violin <- ggplot2::ggplot(d,ggplot2::aes(x=condition,y=value,fill=condition))+
    ggplot2::geom_violin(alpha=.24,trim=FALSE,width=.75)+
    ggplot2::geom_boxplot(width=.16,alpha=.5,outlier.shape=NA)+
    ggplot2::geom_jitter(width=.08,height=0,size=1.8,alpha=.55)+
    ggplot2::scale_fill_manual(values=palette,guide="none")+
    ggplot2::labs(title=paste("Distribution of",metric_label),x=NULL,y=metric_label)+theme
  save_fig(p_violin,"condition_violin",folder,cfg)
  if(cfg$experiment$design$type=="within") {
    scat<-data.frame(control=as_num(analyzed[[col2]]),treatment=as_num(analyzed[[col1]]))
    p_scat<-ggplot2::ggplot(scat,ggplot2::aes(x=control,y=treatment))+
      ggplot2::geom_abline(intercept=0,slope=1,linetype="dashed",color="gray55")+
      ggplot2::geom_point(color=cols$intervention,alpha=.7,size=2.5)+
      ggplot2::coord_equal()+ggplot2::labs(title="Individual condition comparison",subtitle=paste("Below diagonal = lower",a,"than",b),x=paste(b,metric_label),y=paste(a,metric_label))+theme
    save_fig(p_scat,"condition_scatter",folder,cfg)
  }
  diff<-paste0(contrast$name,"_",primary)
  if(cfg$experiment$design$type=="within" && diff %in% names(analyzed)) {
   p<-ggplot2::ggplot(analyzed,ggplot2::aes(x=.data[[diff]]))+ggplot2::geom_histogram(bins=max(5,min(20,nrow(analyzed))),fill=cols$intervention,color="white")+
      ggplot2::geom_vline(xintercept=0,linetype="dashed")+ggplot2::labs(title="Within-person condition difference",x=paste(a,"minus",b,"(",metric_label,")"),y="Participants")+theme
   save_fig(p,"difference_histogram",folder,cfg)
  }
 }
 if(nrow(trialstats)){
  palette<-setNames(c(cols$intervention,cols$control),c(a,b))
  p<-ggplot2::ggplot(trialstats,ggplot2::aes(x=trial,y=mean,color=condition))+ggplot2::geom_line(linewidth=1)+ggplot2::geom_point(size=1.25)+
    ggplot2::scale_color_manual(values=palette)+ggplot2::labs(title="Trial-level trajectory",x="Trial within condition",y="Mean recorded response",color=NULL)+theme
  save_fig(p,"trial_trajectory",folder,cfg)
 }
 if(cfg$experiment$design$type=="within" && all(c("assigned_group",paste0(contrast$name,"_",primary))%in%names(analyzed))){
  nm<-paste0(contrast$name,"_",primary)
  p<-ggplot2::ggplot(analyzed,ggplot2::aes(x=assigned_group,y=.data[[nm]]))+ggplot2::geom_boxplot(outlier.shape=NA,fill=cols$soft)+
    ggplot2::geom_jitter(width=.06,height=0,size=2,color=cols$intervention)+ggplot2::geom_hline(yintercept=0,linetype="dashed")+
    ggplot2::labs(title=paste("Condition contrast by presentation order:",metric_label),x="Presentation order",y=metric_label)+theme
  save_fig(p,"starting_order",folder,cfg)
 }
 if(nrow(score$trials)) {
   longs<-score$trials
   spag<-ggplot2::ggplot(longs,ggplot2::aes(x=trial,y=response,group=interaction(participant_number,condition),color=condition))+
     ggplot2::geom_line(alpha=.16,linewidth=.35)+
     ggplot2::stat_summary(ggplot2::aes(group=condition),fun=mean,geom="line",linewidth=1.3)+
     ggplot2::scale_color_manual(values=setNames(c(cols$intervention,cols$control),c(a,b)))+
     ggplot2::labs(title="Individual trial trajectories",x="Trial within condition",y="Recorded pump response",color=NULL)+theme
   save_fig(spag,"individual_trajectories",folder,cfg)
 }
 for(metric in c("earned_dollars","exploded_count","actual_mean","intended_sd")){
  xcol<-paste0(a,"_",metric);ycol<-paste0(b,"_",metric);if(!all(c(xcol,ycol)%in%names(analyzed)))next
  # Actual-pump tasks do not observe intended targets or their variability.
  # Do not publish an empty intended-SD panel for an unavailable endpoint.
  if(metric=="intended_sd" && identical(cfg$experiment$mechanics$response_type,"actual")) {
    if(paste0("secondary_",metric) %in% as.character(unlist(s$figures$enabled)))
      message("Skipping secondary_intended_sd: intended targets not observed in actual-pump design.")
    next
  }
  df<-bart_condition_plot_data(score,analyzed,a,b,metric,cfg)
  palette<-setNames(c(cols$intervention,cols$control),c(a,b))
  p<-ggplot2::ggplot(df,ggplot2::aes(x=condition,y=value,fill=condition))+ggplot2::geom_boxplot(width=.46,alpha=.4,outlier.shape=NA)+
      ggplot2::geom_jitter(width=.07,height=0,alpha=.6,size=1.8)+ggplot2::scale_fill_manual(values=palette,guide="none")+
      ggplot2::labs(title=paste("Condition comparison:",metric),x=NULL,y=metric)+theme
  save_fig(p,paste0("secondary_",metric),folder,cfg)
 }
 invisible(TRUE)
}

# Demographic figures are descriptive, not inferential. Fully configurable.
make_demographic_figures <- function(analyzed,demographics,folder,cfg) {
 if(!nrow(analyzed) || !nrow(demographics$frequencies))return(invisible(NULL))
 s<-cfg$figures_tables
 theme<-ggplot2::theme_minimal(base_size=s$figures$base_font_size) + ggplot2::theme(plot.title=ggplot2::element_text(face="bold"))
 opts<-cfg$analysis$demographics %||% list()
 fields<-as.character(unlist(opts$plot_fields %||% c("gender","driving","education")))
 counts<-demographics$frequencies[demographics$frequencies$variable %in% fields,,drop=FALSE]
 if(nrow(counts)){
   p<-ggplot2::ggplot(counts,ggplot2::aes(x=category,y=n,fill=variable))+
     ggplot2::geom_col(width=.7,show.legend=FALSE)+ggplot2::facet_wrap(~variable,scales="free_y")+
     ggplot2::coord_flip()+ggplot2::labs(title="Demographic response counts",subtitle="Includes explicit refusal and missing responses",x=NULL,y="Participants")+theme
   save_fig(p,"demographic_counts",folder,cfg)
 }
 agecol<-as.character(opts$age_column %||% "age")
 if(agecol %in% names(analyzed)){
   age<-as_num(analyzed[[agecol]]);age<-age[is.finite(age)]
   if(length(age)){
     p<-ggplot2::ggplot(data.frame(age=age),ggplot2::aes(x=age))+
       ggplot2::geom_histogram(binwidth=5,boundary=0,fill=s$colors$intervention,color="white")+
       ggplot2::labs(title="Reported participant ages",subtitle=paste(length(age),"valid reported ages; refusals and missing entries omitted"),x="Age (years)",y="Participants")+theme
     save_fig(p,"age_distribution",folder,cfg)
   }
 }
 field<-as.character(opts$plot_outcome_field %||% "gender")
 metric<-as.character(opts$plot_outcome %||% bart_demo_metrics(analyzed,cfg)[1])
 if(length(metric) && !is.na(metric) && field %in% names(analyzed) && metric %in% names(analyzed)) {
   dd<-data.frame(category=as.character(analyzed[[field]]),outcome=as_num(analyzed[[metric]]))
   dd<-dd[is.finite(dd$outcome)&!is.na(dd$category),,drop=FALSE]
   if(nrow(dd)) {
     p<-ggplot2::ggplot(dd,ggplot2::aes(x=category,y=outcome))+
       ggplot2::geom_boxplot(outlier.shape=NA,fill=s$colors$soft)+
       ggplot2::geom_jitter(width=.12,height=0,color=s$colors$intervention,alpha=.7,size=2)+
       ggplot2::coord_flip()+ggplot2::labs(title=paste(gsub("_"," ",metric),"by",field),subtitle="Exploratory descriptive comparison; each dot is one participant",x=NULL,y=metric)+theme
     save_fig(p,"demographic_outcome",folder,cfg)
   }
 }
 invisible(TRUE)
}

# Difference-level visualization: participants are the observation unit. A
# testing-mode plot has no CI; a research-mode plot may show a t confidence interval.
make_cohort_figures <- function(analyzed,cohort,folder,cfg) {
  if(!nrow(cohort) || !nrow(analyzed))return(invisible(NULL))
  primary<-cohort[cohort$family=="Primary",,drop=FALSE]
  if(!nrow(primary))return(invisible(NULL))
  z<-primary[1,,drop=FALSE];difference<-paste0(z$contrast[1],"_",z$outcome[1])
  if(!difference %in% names(analyzed))return(invisible(NULL))
  v<-as_num(analyzed[[difference]]);v<-v[is.finite(v)]
  if(!length(v))return(invisible(NULL))
  d<-data.frame(category="Within-participant difference",difference=v)
  s<-cfg$figures_tables
  theme<-ggplot2::theme_minimal(base_size=s$figures$base_font_size)
  p<-ggplot2::ggplot(d,ggplot2::aes(x=category,y=difference))+
    ggplot2::geom_jitter(width=.12,height=0,color=s$colors$intervention,size=2.2,alpha=.75)+
    ggplot2::stat_summary(fun=mean,geom="point",shape=23,fill="black",color="black",size=3)+
    ggplot2::geom_hline(yintercept=0,linetype="dashed",color="gray50")+
    ggplot2::labs(title="Primary within-person contrast",subtitle=paste("N =",length(v),"participants; mean shown as diamond"),x=NULL,y=paste(z$treatment[1],"minus",z$control[1],z$outcome[1]))+theme
  save_fig(p,"primary_difference",folder,cfg)
  invisible(TRUE)
}
