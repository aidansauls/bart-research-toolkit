# v57 — Alternative *presentations* of the same participant-level t statistic.
# This never changes the configured/registered test or the sample/inference gate.

bart57_p_settings <- function(profile) {
  f <- file.path(profile,"pvalue_display.yml")
  if(!file.exists(f))return(list(enabled=FALSE))
  yaml::read_yaml(f) %||% list(enabled=FALSE)
}

bart57_dual_pvalues <- function(main,options=list(enabled=TRUE)) {
  if(!is.data.frame(main) || !nrow(main) || !isTRUE(options$enabled))
    return(list(main=main,audit=data.frame()))
  required <- c("t","df","p value")
  if(!all(required %in% names(main)))return(list(main=main,audit=data.frame()))
  tt <- suppressWarnings(as.numeric(main[["t"]]))
  df <- suppressWarnings(as.numeric(main[["df"]]))
  registered <- suppressWarnings(as.numeric(main[["p value"]]))
  good <- is.finite(tt) & is.finite(df) & df>0 & is.finite(registered)
  p_two <- rep(NA_real_,nrow(main))
  p_less <- rep(NA_real_,nrow(main))
  p_greater <- rep(NA_real_,nrow(main))
  if(any(good)) {
    p_two[good] <- pmin(1,2*stats::pt(-abs(tt[good]),df[good]))
    p_less[good] <- stats::pt(tt[good],df[good])
    p_greater[good] <- stats::pt(tt[good],df[good],lower.tail=FALSE)
  }
  # The planned primary may be one-sided; the secondary outcomes stay two-sided.
  # Both other tails are supplementary views, not newly registered tests.
  one_less_name <- "p one-sided: condition 1 < 2"
  one_greater_name <- "p one-sided: condition 1 > 2"
  main[["p two-sided"]] <- p_two
  if(!identical(options$show_one_sided,FALSE))main[[one_less_name]] <- p_less
  if(isTRUE(options$show_both_directions))main[[one_greater_name]] <- p_greater
  front <- c("p two-sided","p value",one_less_name,if(isTRUE(options$show_both_directions))one_greater_name)
  front <- front[front %in% names(main)]
  if(!identical(options$two_sided_first,FALSE)) {
    old <- names(main)
    i <- match("p value",old)
    main <- main[,append(old[!old %in% front],front,after=i-1L),drop=FALSE]
  }
  audit <- data.frame(
    Measure=as.character(if("Measure" %in% names(main))main[["Measure"]] else seq_len(nrow(main))),
    Family=as.character(if("Hypothesis" %in% names(main))main[["Hypothesis"]] else "not specified"),
    Configured_direction=as.character(if("Test direction" %in% names(main))main[["Test direction"]] else "not specified"),
    p_configured=registered,p_two_sided=p_two,p_one_sided_condition1_less=p_less,
    p_one_sided_condition1_greater=p_greater,
    p_value_status=ifelse(good,"computed_under_configured_inference_gate","not_computed_or_suppressed"),
    stringsAsFactors=FALSE)
  list(main=main,audit=audit)
}
