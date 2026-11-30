# Optional publication figure: treatment/control means within one configured demographic.
# No participant IDs, quality text, test-data watermarks or p-values on the plot.
source("R/00_common.R")
bart48_demographic_profile_figure <- function(effects,dest,cfg) {
  enabled<-as.character(unlist(cfg$figures_tables$figures$enabled %||% character()))
  if(!"demographic_condition_profile" %in% enabled || !nrow(effects))return(invisible(NULL))
  settings<-cfg$figures_tables$figures
  field<-as.character(settings$demographic_profile_field %||% "gender")
  outcome<-as.character(settings$demographic_profile_outcome %||% "intended_mean")
  d<-effects[effects$demographic==field & effects$outcome==outcome,,drop=FALSE]
  d<-d[!d$category %in% c("Missing","Prefer not to answer"),,drop=FALSE]
  if(!nrow(d))return(invisible(NULL))
  # Multiple contrasts can be configured. Plot first explicitly configured contrast.
  wanted<-as.character(cfg$analysis$contrasts[[1]]$name)
  d<-d[d$contrast==wanted,,drop=FALSE]
  if(!nrow(d))return(invisible(NULL))
  long<-rbind(data.frame(category=d$category,n=d$n_treatment,condition=d$treatment,
        mean=d$treatment_mean,sd=d$treatment_sd),
    data.frame(category=d$category,n=d$n_control,condition=d$control,
        mean=d$control_mean,sd=d$control_sd))
  long$se<-ifelse(long$n>1,long$sd/sqrt(long$n),NA_real_)
  long$category<-factor(long$category,levels=unique(d$category))
  colors<-setNames(c(cfg$figures_tables$colors$intervention %||% "#B93D4D",
                     cfg$figures_tables$colors$control %||% "#788590"),c(d$treatment[1],d$control[1]))
  position<-ggplot2::position_dodge(width=.45)
  p<-ggplot2::ggplot(long,ggplot2::aes(x=category,y=mean,color=condition,group=condition))+
    ggplot2::geom_errorbar(ggplot2::aes(ymin=mean-se,ymax=mean+se),width=.11,position=position,na.rm=TRUE)+
    ggplot2::geom_point(position=position,size=3,na.rm=TRUE)+
    ggplot2::scale_color_manual(values=colors)+
    ggplot2::labs(title=paste(gsub("_"," ",outcome),"by",gsub("_"," ",field)),
      x=gsub("_"," ",field),y=gsub("_"," ",outcome),color=NULL)+
    ggplot2::theme_minimal(base_size=settings$base_font_size %||% 12)+
    ggplot2::theme(legend.position="top",axis.text.x=ggplot2::element_text(angle=25,hjust=1),
      plot.title=ggplot2::element_text(face="bold"))
  save_fig(p,"demographic_condition_profile",dest,cfg)
  invisible(TRUE)
}
