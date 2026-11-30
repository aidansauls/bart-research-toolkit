# Extra aggregate-first exploratory graphs, enabled/ordered by figures_tables.yml.
source("R/00_common.R")

bart47_additional_figures <- function(demographic, associations, root, cfg) {
  if(!truth(cfg$figures_tables$figures$png %||% TRUE) && !truth(cfg$figures_tables$figures$svg %||% TRUE))return(invisible(NULL))
  fs<-as.character(unlist(cfg$figures_tables$figures$enabled %||% character()))
  style<-ggplot2::theme_minimal(base_size=cfg$figures_tables$figures$base_font_size %||% 12)
  if("age_band_counts" %in% fs && nrow(demographic$age_bands)){
    d<-demographic$age_bands
    d$age_band<-factor(d$age_band,levels=as.character(d$age_band))
    p<-ggplot2::ggplot(d,ggplot2::aes(x=age_band,y=n))+ggplot2::geom_col(fill="#748493",width=.7)+
       ggplot2::geom_text(ggplot2::aes(label=paste0("n=",n)),vjust=-.35,size=3.3)+
       ggplot2::labs(title="Participant age bands",subtitle="Explicit refusals and missing ages are counted separately",x="Age band",y="Participants")+
       style+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=35,hjust=1))
    save_fig(p,"age_band_counts",root,cfg)
  }
  if("exploratory_subgroup_means" %in% fs && nrow(demographic$subgroup_outcomes)){
    d<-demographic$subgroup_outcomes
    target<-as.character(cfg$analysis$demographics$plot_outcome %||% d$outcome[1])
    d<-d[d$outcome==target & is.finite(as_num(d$mean)),,drop=FALSE]
    d<-d[!d$category %in% c("Missing","Prefer not to answer"),,drop=FALSE]
    if(nrow(d)){
      d$label<-paste(d$variable,d$category,sep=" / ")
      d<-d[order(d$mean),,drop=FALSE]
      d$label<-factor(d$label,levels=as.character(d$label))
      p<-ggplot2::ggplot(d,ggplot2::aes(x=label,y=mean))+ggplot2::geom_point(size=2.6,color="#638298")+
        ggplot2::geom_text(ggplot2::aes(label=paste0("n=",n_with_outcome)),hjust=-.1,size=3)+
        ggplot2::coord_flip()+ggplot2::labs(title="Exploratory subgroup outcomes",subtitle="Descriptive only; not causal comparisons",x=NULL,y=gsub("_"," ",target))+style
      save_fig(p,"exploratory_subgroup_means",root,cfg)
    }
  }
  if("outcome_correlation_map" %in% fs && nrow(associations)){
    d<-associations[is.finite(as_num(associations$pearson_r)),,drop=FALSE]
    if(nrow(d)){
      d$label<-sprintf("%.2f (n=%d)",as_num(d$pearson_r),as.integer(d$n))
      p<-ggplot2::ggplot(d,ggplot2::aes(x=variable_1,y=variable_2,fill=pearson_r))+
         ggplot2::geom_tile(color="white")+ggplot2::geom_text(ggplot2::aes(label=label),size=3)+
         ggplot2::scale_fill_gradient2(low="#547CA0",mid="white",high="#BC5C5C",midpoint=0,limits=c(-1,1),na.value="grey95")+
         ggplot2::labs(title="Exploratory outcome correlations",subtitle="Pearson r with pairwise sample size; no causal interpretation",x=NULL,y=NULL)+
         style+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=45,hjust=1))
      save_fig(p,"outcome_correlation_map",root,cfg)
    }
  }
  invisible(TRUE)
}
