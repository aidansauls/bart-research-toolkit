# v56: sequence/period sensitivity uses participant-level paired contrasts,
# not individual balloons as independent observations. It never changes the
# registered confirmatory estimate or inclusion decisions.
source("R/00_common.R")

bart56_order_diagnostics <- function(analyzed,cfg,flow=NULL) {
  type <- as.character(cfg$experiment$design$type %||% "")
  labels <- cfg$experiment$source$order_conditions %||% list()
  if(type!="within" || length(labels)!=2L || !"assigned_group" %in% names(analyzed))
    return(list(counts=data.frame(status="Not applicable: not a two-sequence within-subject design"),
                sensitivity=data.frame(status="Not applicable")))
  conditions <- as.character(unlist(cfg$experiment$design$condition_names))
  contrasts <- cfg$analysis$contrasts %||% list()
  if(!length(contrasts))return(list(counts=data.frame(),sensitivity=data.frame()))
  c1<-as.character(contrasts[[1]]$treatment);c0<-as.character(contrasts[[1]]$control)
  group_labels <- unlist(cfg$experiment$source$group_labels %||% list(),use.names=TRUE)
  order_codes <- names(labels)
  group_name <- function(k) as.character(group_labels[[k]] %||% k)
  first_color <- vapply(labels,function(x)as.character(unlist(x)[1]),character(1))
  tkey <- order_codes[first_color==c1];ckey <- order_codes[first_color==c0]
  if(length(tkey)!=1L || length(ckey)!=1L)return(list(
    counts=data.frame(status="Ambiguous sequence settings"),
    sensitivity=data.frame(status="Need exactly one sequence starting with each condition")))
  redfirst<-as.character(group_name(tkey));grayfirst<-as.character(group_name(ckey))
  sequence <- as.character(analyzed$assigned_group)
  n1<-sum(sequence==redfirst,na.rm=TRUE);n0<-sum(sequence==grayfirst,na.rm=TRUE)
  counts <- data.frame(sequence=c(redfirst,grayfirst),first_condition=c(c1,c0),
      included_sessions=c(n1,n0),share_of_included=if(n1+n0) c(n1,n0)/(n1+n0)else c(NA_real_,NA_real_),
      target_equal_share=c(.5,.5),stringsAsFactors=FALSE)
  out<-list()
  infer <- if(exists("bart53_inference_allowed",mode="function"))bart53_inference_allowed(cfg) else FALSE
  for(o in cfg$analysis$outcomes) {
    name<-as.character(o$name);a<-paste0(c1,"_",name);b<-paste0(c0,"_",name)
    if(!all(c(a,b)%in%names(analyzed)))next
    diff<-as_num(analyzed[[a]])-as_num(analyzed[[b]])
    x<-diff[sequence==redfirst & is.finite(diff)]
    y<-diff[sequence==grayfirst & is.finite(diff)]
    nx<-length(x);ny<-length(y)
    mx<-if(nx)mean(x)else NA_real_;my<-if(ny)mean(y)else NA_real_
    observed<-num_mean(c(x,y))
    adjusted<-if(nx&&ny)(mx+my)/2 else NA_real_
    period_proxy<-if(nx&&ny)(my-mx)/2 else NA_real_
    variance<-if(nx>=2 && ny>=2) stats::var(x)/(4*nx)+stats::var(y)/(4*ny) else NA_real_
    se<-if(is.finite(variance)&&variance>0)sqrt(variance)else NA_real_
    component_x<-if(nx>1)stats::var(x)/(4*nx)else NA_real_
    component_y<-if(ny>1)stats::var(y)/(4*ny)else NA_real_
    df<-if(is.finite(se)&&se>0 && is.finite(component_x)&&is.finite(component_y) && nx>1 && ny>1)
      (component_x+component_y)^2/(component_x^2/(nx-1)+component_y^2/(ny-1))else NA_real_
    conf<-as_num(cfg$analysis$confidence_level %||% .95)
    critical<-if(is.finite(df))stats::qt((1+conf)/2,df)else NA_real_
    alt<-if(truth(o$primary))as.character(cfg$analysis$primary_alternative %||% "less")else"two.sided"
    stat<-if(is.finite(se)&&se>0)adjusted/se else NA_real_
    p<-if(infer && is.finite(stat) && is.finite(df)){
      if(alt=="less")stats::pt(stat,df) else if(alt=="greater")stats::pt(stat,df,lower.tail=FALSE)
      else 2*stats::pt(-abs(stat),df)
    }else NA_real_
    out[[length(out)+1L]]<-data.frame(outcome=name,contrast=paste0(c1," minus ",c0),
        n_first_treatment=nx,n_first_control=ny,first_treatment_mean_difference=mx,
        first_control_mean_difference=my,observed_unadjusted_difference=observed,
        sequence_equal_weight_difference=adjusted,
        equal_weight_minus_observed=adjusted-observed,
        period2_minus_period1_proxy=period_proxy,
        equal_weight_se=se,welch_df=df,ci_two_sided_lower=adjusted-critical*se,
        ci_two_sided_upper=adjusted+critical*se,
        p_value=as.numeric(p),p_alternative=alt,
        status=if(!infer)"descriptive_only"else if(is.finite(p))"supplementary_sensitivity"else"insufficient_sequence_variance_or_n",
        interpretation="Assumes constant color effect, common additive period effect, no carryover; period proxy is not identified separately from sequence-specific effects",
        stringsAsFactors=FALSE)
  }
  list(counts=counts,sensitivity=if(length(out))do.call(rbind,out)else data.frame())
}

bart56_save_diagnostics <- function(analyzed,cfg,pre,dest) {
  result<-bart56_order_diagnostics(analyzed,cfg,pre$flow)
  report<-file.path(dest,"00_RESULTS");set_dir(report)
  for(nm in names(result)) if(is.data.frame(result[[nm]]))
    write_csv(result[[nm]],file.path(report,paste0("04_",nm,".csv")))
  sheets<-list(Sequence_Counts=result$counts,Sequence_Sensitivity=result$sensitivity)
  sheets<-lapply(sheets,function(x)if(!is.data.frame(x)||!ncol(x))data.frame(status="Not available")else x)
  writexl::write_xlsx(sheets,file.path(report,"04_Sequence_And_Period_Sensitivity.xlsx"))
  write_text(c("SEQUENCE / PERIOD SENSITIVITY - NOT THE REGISTERED PRIMARY TEST",
    "The observed contrast weights assignment sequences in proportion to their included sample sizes.",
    "The equal-weight contrast averages the two sequence-specific mean differences (50/50).",
    "The implied period contrast is HALF the difference between the two sequence-specific contrasts.",
    "It is only interpretable under an additive common period effect, no carryover, and no condition-by-period interaction.",
    "A 50/50 reweighting does NOT fix historical counterbalancing, missingness, or selection bias.",
    paste("Inferential label:",if(bart53_inference_allowed(cfg))bart53_mode(cfg)else"DESCRIPTIVE; p-values suppressed")),
    file.path(report,"04_READ_ME_Sequence.txt"))
  invisible(result)
}

# Manually flagged cases are retained in the primary cohort. A separate sensitivity
# table re-runs participant-level tests without those flagged source sessions.
bart56_manual_sensitivity <- function(analyzed,cfg,dest,score=NULL) {
  file<-bart5817_state_path(file.path(dest,"verification"),"APPROVED_DECISIONS.csv")
  if(!file.exists(file))return(invisible(NULL))
  app<-utils::read.csv(file,stringsAsFactors=FALSE,colClasses="character")
  need<-c("final_participant_id","final_include","sensitivity_holdout","sensitivity_reason")
  if(!all(need %in% names(app)))return(invisible(NULL))
  selected<-app[which(tolower(app$sensitivity_holdout)=="true" & tolower(app$final_include)=="true" & !is.na(app$sensitivity_reason) & grepl("^SENS_HOLDOUT:[a-z_]+\\b",app$sensitivity_reason,perl=TRUE)),,drop=FALSE]
  report<-file.path(dest,"00_RESULTS")
  if(!nrow(selected) || identical(cfg$experiment$design$type,"between")) {
    x<-data.frame(status=if(nrow(selected))"Sensitivity holdout model not supported for between-subject design" else
      "No included sessions flagged for manual sensitivity",stringsAsFactors=FALSE)
    write_csv(x,file.path(report,"05_Manual_Sensitivity.csv"))
    return(invisible(x))
  }
  subset<-analyzed[!as.character(analyzed$participant_number) %in% as.character(selected$final_participant_id),,drop=FALSE]
  if(!nrow(subset)) {
    x<-data.frame(status="No participants remain after sensitivity exclusions",stringsAsFactors=FALSE)
  } else {
    x<-run_tests(subset,cfg,score)
    x$analysis_label<-"SUPPLEMENTARY: omit manually flagged sessions, NOT registered primary test"
    x$omitted_session_n<-nrow(selected)
    x$omitted_ids<-paste(selected$final_participant_id,collapse=",")
  }
  write_csv(x,file.path(report,"05_Manual_Sensitivity.csv"))
  writexl::write_xlsx(list(Sensitivity_Tests=x,
    Flagged_Sessions=selected[,intersect(c("source_row","final_participant_id","sensitivity_reason"),names(selected)),drop=FALSE]),
    file.path(report,"05_Manual_Sensitivity.xlsx"))
  invisible(x)
}
