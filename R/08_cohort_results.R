# One row per contrast/outcome in the sample, with aggregate totals and inferential
# results alongside the descriptive metrics. Not participant-level data.
source("R/00_common.R")

bart_safe_sum <- function(x) {
  z<-as_num(x);if(!any(is.finite(z)))return(NA_real_)
  sum(z[is.finite(z)])
}
bart_safe_median <- function(x) {
  z<-as_num(x);if(!any(is.finite(z)))return(NA_real_)
  stats::median(z[is.finite(z)])
}

bart_cohort_results <- function(analyzed,tests,cfg,score=NULL) {
  if(!is.data.frame(analyzed) || !nrow(analyzed))return(data.frame())
  rows<-list()
  for(ct in cfg$analysis$contrasts)for(o in cfg$analysis$outcomes) {
    nm<-as.character(o$name)
    tr<-as.character(ct$treatment);co<-as.character(ct$control)
    a_col<-paste0(tr,"_",nm);b_col<-paste0(co,"_",nm)
    # Within-subject outputs can use paired participant columns. Independent-group
    # BART designs instead read the configured condition-level scored data.
    independent<-identical(cfg$experiment$design$type,"between")
    if(independent) {
      if(is.null(score) || is.null(score$condition) || !all(c("condition",nm)%in%names(score$condition)))next
      d<-score$condition
      if(all(c("participant_number")%in%names(d)) && "participant_number" %in% names(analyzed))
        d<-d[as.character(d$participant_number)%in%as.character(analyzed$participant_number),,drop=FALSE]
      x<-as_num(d[[nm]][as.character(d$condition)==tr]);
      y<-as_num(d[[nm]][as.character(d$condition)==co]);
    } else {
      if(!all(c(a_col,b_col)%in%names(analyzed)))next
      x<-as_num(analyzed[[a_col]]);y<-as_num(analyzed[[b_col]])
    }
    xv<-x[is.finite(x)];yv<-y[is.finite(y)]
    overall_col<-paste0("overall_",nm)
    ov<-if(overall_col %in% names(analyzed))as_num(analyzed[[overall_col]]) else if(independent)c(x,y) else rep(NA_real_,nrow(analyzed))
    additive<-nm %in% c("earned_cents","earned_dollars","exploded_count")
    p1_col<-paste0("period1_",nm);p2_col<-paste0("period2_",nm)
    p1<-if(p1_col %in% names(analyzed))as_num(analyzed[[p1_col]]) else numeric()
    p2<-if(p2_col %in% names(analyzed))as_num(analyzed[[p2_col]]) else numeric()
    diffcol<-paste0(ct$name,"_",nm)
    diffs<-if(independent)rep(NA_real_,nrow(analyzed)) else if(diffcol %in% names(analyzed))as_num(analyzed[[diffcol]]) else x-y
    selection<-which(tests$contrast==ct$name & tests$outcome==nm)
    test<-if(length(selection))tests[selection[1],,drop=FALSE] else NULL
    tfield<-function(nm2)if(!is.null(test) && nm2 %in% names(test))test[[nm2]][1] else NA_real_
    row<-data.frame(family=if(truth(o$primary))"Primary" else "Secondary",contrast=as.character(ct$name),outcome=nm,
      treatment=tr,control=co,
      treatment_n=length(xv),treatment_total=if(additive)bart_safe_sum(xv)else NA_real_,treatment_mean=num_mean(xv),treatment_sd=num_sd(xv),
      control_n=length(yv),control_total=if(additive)bart_safe_sum(yv)else NA_real_,control_mean=num_mean(yv),control_sd=num_sd(yv),
      overall_n=sum(is.finite(ov)),overall_total=if(additive)bart_safe_sum(ov)else NA_real_,overall_mean=num_mean(ov),overall_sd=num_sd(ov),
      period1_mean=num_mean(p1),period2_mean=num_mean(p2),
      period2_minus_period1_mean=if(length(p1)==length(p2) && length(p1))num_mean(p2-p1)else NA_real_,
      mean_difference=if(independent)tfield("mean_difference")else num_mean(diffs),
      median_difference=if(independent)NA_real_ else bart_safe_median(diffs),
      sd_difference=tfield("sd_difference"),se_difference=tfield("se_difference"),
      n_paired=tfield("n_paired"),t=tfield("t"),df=tfield("df"),p_value=tfield("p_value"),p_holm=tfield("p_holm"),
      effect_size=tfield("effect_size"),hedges_g=tfield("hedges_g"),
      effect_size_type=if(!is.null(test)&&"effect_size_type" %in% names(test))as.character(test$effect_size_type[1]) else if(cfg$experiment$design$type=="within")"Cohen dz" else "Cohen d (pooled SD)",
      ci_lower=tfield("ci_lower"),ci_upper=tfield("ci_upper"),
      test_status=if(!is.null(test))as.character(test$status[1])else"no_comparison_available",stringsAsFactors=FALSE)
    rows[[length(rows)+1L]]<-row
  }
  if(!length(rows))return(data.frame())
  result<-do.call(rbind,rows);rownames(result)<-NULL;result
}

bart_manuscript_results <- function(cohort,family) {
  if(!nrow(cohort))return(data.frame())
  k<-which(cohort$family==family)
  if(!length(k))return(data.frame())
  # Compact table suited to Word and figure legends; full aggregate data remain
  # in Cohort_Results and the CSV.
  z<-cohort[k,c("outcome","treatment_n","treatment_mean","treatment_sd",
    "control_n","control_mean","control_sd","mean_difference","sd_difference","se_difference","n_paired","t","df", "ci_lower","ci_upper",
    "effect_size","effect_size_type","p_value","p_holm","test_status"),drop=FALSE]
  names(z)<-c("outcome","n_treatment","mean_treatment","sd_treatment",
    "n_control","mean_control","sd_control","mean_difference","sd_difference","se_difference","n_paired","t","df","CI_low","CI_high",
    "effect_size","effect_type","p_value","p_Holm","status")
  z
}

bart_readme_sheets <- function(cfg,source_n,retained_n) {
  data.frame(topic=c("Source","Included participants","Participants sheet","Cohort_Results sheet","Primary_Results / Secondary_Results",
    "Numeric totals","P values and effect sizes","Test-data safety","Native comparisons","Rounding","Demographic analysis"),
    explanation=c(paste(source_n,"original source rows; source preserved in Original_*.csv/.xlsx"),
      paste(retained_n,"included participants; exclusions and reasons in audit and review"),
      "One row per participant; primary and secondary measures follow grouped demographics; computed values and optional native originals are adjacent",
      "One row per contrast and outcome; sample totals, condition means, period means, differences, CIs, effect sizes and tests appear together",
      "Compact publication-oriented result tables, separated by confirmatory family",
      "Totals are reported only for additive outcomes such as earnings and burst counts; means/SDs must NOT be summed",
      "Cohort statistics are NOT repeated on each participant row; this prevents pseudo-independent inference",
      "Testing mode suppresses inferential statistics regardless of calculated descriptive differences",
      "native_* fields contain original exported numeric values, including NA where a historical export lacked the field; separate reconciliation CSV tracks discrepancies",
      "Excel and participant CSV retain calculated doubles; table PNG/DOCX may use configured display precision only",
      "Demographic breakdowns and associations are exploratory; explicit refusals and missing responses are separate categories"),stringsAsFactors=FALSE)
}
