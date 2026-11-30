source("R/00_common.R")
# Participant (not balloon) is the inferential unit.
run_tests <- function(a,cfg,score=NULL) {
  analyses <- cfg$analysis
  if(!nrow(a)) return(data.frame())
  sample_status <- tolower(as.character(analyses$sample_status %||% "testing"))
  if(!sample_status %in% c("testing", "research")) stop("analysis.sample_status must be testing or research")
  infer <- (identical(sample_status,"research") && truth(analyses$enable_inference %||% FALSE)) ||
     (identical(sample_status,"testing") && truth(analyses$allow_provisional_tests %||% FALSE))
  show_effect <- truth(analyses$descriptive_effect_sizes %||% TRUE)
  minimum <- as.integer(analyses$minimum_n %||% 6L)
  design <- as.character(cfg$experiment$design$type)
  rows <- list()
  for(ct in analyses$contrasts)for(o in analyses$outcomes) {
    xcol <- paste0(ct$treatment,"_",o$name)
    ycol <- paste0(ct$control,"_",o$name)
    if(design=="between") {
      if(is.null(score) || is.null(score$condition) || !o$name %in% names(score$condition))next
      x <- as_num(score$condition[[o$name]][score$condition$condition==ct$treatment]);x<-x[is.finite(x)]
      y <- as_num(score$condition[[o$name]][score$condition$condition==ct$control]);y<-y[is.finite(y)]
      n <- length(x)+length(y);n_paired<-NA_integer_
      dx <- if(length(x)&&length(y))mean(x)-mean(y) else NA_real_
      sd_diff <- NA_real_
      sx <- num_sd(x);sy <- num_sd(y)
      se <- if(length(x)>1L && length(y)>1L) sqrt(sx^2/length(x)+sy^2/length(y)) else NA_real_
      pooled <- if(length(x)>1L && length(y)>1L) sqrt(((length(x)-1)*sx^2+(length(y)-1)*sy^2)/(n-2)) else NA_real_
      eff <- if(show_effect && is.finite(pooled) && pooled>0) dx/pooled else NA_real_
      # Hedges g: bias-corrected standardized mean difference (descriptive).
      g <- if(is.finite(eff) && n>3) eff*(1-3/(4*(n-2)-1)) else NA_real_
      df <- if(is.finite(se) && se>0) (sx^2/length(x)+sy^2/length(y))^2 /
        ((sx^2/length(x))^2/(length(x)-1)+(sy^2/length(y))^2/(length(y)-1)) else NA_real_
      stat <- if(is.finite(se) && se>0)dx/se else NA_real_
      type<-"Cohen d (pooled SD)"
    } else {
      if(!all(c(xcol,ycol)%in%names(a)))next
      x<-as_num(a[[xcol]]);y<-as_num(a[[ycol]])
      valid<-is.finite(x)&is.finite(y);x<-x[valid];y<-y[valid];d<-x-y
      n<-length(d);n_paired<-n;dx<-num_mean(d);sd_diff<-num_sd(d)
      se<-if(is.finite(sd_diff) && n>1) sd_diff/sqrt(n) else NA_real_
      stat<-if(is.finite(se)&&se>0)dx/se else NA_real_
      df<-if(n>1)n-1 else NA_real_
      eff<-if(show_effect && is.finite(sd_diff) && sd_diff>0)dx/sd_diff else NA_real_
      g<-NA_real_;type<-"Cohen dz"
    }
    alternative<-if(truth(o$primary))as.character(analyses$primary_alternative)else"two.sided"
    row<-data.frame(contrast=ct$name,outcome=o$name,test=if(design=="between")"Welch independent t"else"paired t",
      alternative=alternative,family=if(truth(o$primary))"primary"else"secondary",
      n=n,n_treatment=length(x),n_control=length(y),n_paired=n_paired,
      mean_difference=dx,sd_difference=sd_diff,se_difference=se,t=stat,df=df,
      effect_size=eff,effect_size_type=type,hedges_g=g,
      p_value=NA_real_,ci_lower=NA_real_,ci_upper=NA_real_,wilcoxon_p=NA_real_,
      status="descriptive_only",stringsAsFactors=FALSE)
    # Test status is independent of descriptive effect computation.
    if(!infer)row$status<-"descriptive_testing_mode_p_suppressed"
    else if(n<minimum)row$status<-paste0("inferential_min_n_not_met_",minimum)
    else if(design=="between" && (length(x)<2 || length(y)<2))row$status<-"insufficient_group_sizes"
    else if(!is.finite(stat) || !is.finite(df))row$status<-"undefined_zero_variance_or_se"
    else {
      test<-tryCatch(stats::t.test(x,y,paired=design!="between",var.equal=FALSE,
          alternative=alternative,conf.level=as.numeric(analyses$confidence_level)),error=function(e)NULL)
      if(is.null(test))row$status<-"inferential_test_failed"
      else {
        row$t<-unname(test$statistic);row$df<-unname(test$parameter)
        row$p_value<-unname(test$p.value)
        row$ci_lower<-unname(test$conf.int[1]);row$ci_upper<-unname(test$conf.int[2])
        if(design!="between" && truth(analyses$wilcoxon_sensitivity %||% FALSE))
          row$wilcoxon_p<-tryCatch(suppressWarnings(stats::wilcox.test(x,y,paired=TRUE,
             alternative=alternative,exact=FALSE)$p.value),error=function(e)NA_real_)
        row$status<-if(identical(sample_status,"testing"))"provisional_test_data_only"else"inferential_tested"
      }
    }
    rows[[length(rows)+1L]]<-row
  }
  if(!length(rows))return(data.frame())
  result<-do.call(rbind,rows);rownames(result)<-NULL
  result$p_holm<-NA_real_
  ii<-which(result$family=="secondary" & is.finite(result$p_value))
  if(length(ii) && identical(as.character(analyses$secondary_adjustment),"holm"))
    result$p_holm[ii]<-stats::p.adjust(result$p_value[ii],method="holm")
  result
}

run_descriptives <- function(score,cfg) {
 d<-score$condition;if(!nrow(d))return(data.frame())
 outcomes<-unlist(lapply(cfg$analysis$outcomes,function(x)x$name))
 parts<-list()
 for(cond in unique(d$condition))for(o in outcomes){if(!o %in%names(d))next
  x<-as_num(d[[o]][d$condition==cond]);x<-x[is.finite(x)]
  parts[[length(parts)+1L]]<-data.frame(condition=cond,outcome=o,n=length(x),mean=num_mean(x),sd=num_sd(x),median=if(length(x))median(x)else NA_real_,minimum=if(length(x))min(x)else NA_real_,maximum=if(length(x))max(x)else NA_real_)
 }
 if(length(parts))do.call(rbind,parts)else data.frame()
}
run_trial_stats <- function(score) {
 d<-score$trials;if(!nrow(d))return(data.frame())
 do.call(rbind,lapply(split(d,interaction(d$condition,d$trial,drop=TRUE)),function(z)data.frame(condition=z$condition[1],trial=z$trial[1],n=length(z$response),mean=num_mean(z$response),sd=num_sd(z$response))))
}
run_postburst <- function(score) {
 d<-score$trials;if(!nrow(d))return(data.frame())
 result<-list()
 for(z in split(d,interaction(d$participant_number,d$condition,drop=TRUE))){z<-z[order(z$trial),,drop=FALSE];if(nrow(z)<2)next
  for(i in 2:nrow(z))result[[length(result)+1L]]<-data.frame(participant_number=z$participant_number[i],condition=z$condition[i],previous_burst=z$exploded[i-1],change_in_next_target=z$intended_pumps[i]-z$intended_pumps[i-1])
 }
 if(length(result))do.call(rbind,result)else data.frame()
}
run_survey_frequencies <- function(processed,cfg) {
 fields<-names(cfg$survey$fields);out<-list();for(k in intersect(fields,names(processed))){
  x<-as.character(processed[[k]]);x[is.na(x)|trimws(x)==""]<-"Missing"
  tab<-sort(table(x),decreasing=TRUE)
  out[[length(out)+1L]]<-data.frame(variable=k,rank=seq_along(tab),category=names(tab),n=as.integer(tab),percent=100*as.integer(tab)/sum(tab))
 }
 if(length(out))do.call(rbind,out)else data.frame()
}
run_correlations <- function(analyzed,cfg) {
 if(!truth(cfg$analysis$exploratory_correlations$enabled)||!nrow(analyzed))return(data.frame())
 var<-as.character(unlist(cfg$analysis$exploratory_correlations$variables))
 targets<-as.character(unlist(cfg$analysis$exploratory_correlations$outcomes))
 ret<-list()
 for(xn in var)for(yn in targets){if(!all(c(xn,yn)%in%names(analyzed)))next
  x<-as_num(analyzed[[xn]]);y<-as_num(analyzed[[yn]]);keep<-is.finite(x)&is.finite(y)
  n<-sum(keep)
  sufficient<-n>=3 && num_sd(x[keep])>0 && num_sd(y[keep])>0
  z<-data.frame(x=xn,y=yn,n=n,pearson_r=if(sufficient)stats::cor(x[keep],y[keep]) else NA_real_,
    spearman_rho=if(sufficient)stats::cor(x[keep],y[keep],method="spearman") else NA_real_,p=NA_real_,status=if(sufficient)"descriptive_no_inference" else "insufficient_n_or_variation")
  permitted <- (identical(tolower(as.character(cfg$analysis$sample_status %||% "testing")),"research") && truth(cfg$analysis$enable_inference %||% FALSE)) ||
      (identical(tolower(as.character(cfg$analysis$sample_status %||% "testing")),"testing") && truth(cfg$analysis$allow_provisional_tests %||% FALSE))
  if(permitted && sufficient && n>=max(6,as.integer(cfg$analysis$minimum_n))) {
   test<-stats::cor.test(x[keep],y[keep]);z$p<-test$p.value;z$status<-"exploratory_tested"
  }
  ret[[length(ret)+1L]]<-z
 }
 if(length(ret))do.call(rbind,ret)else data.frame()
}

# Transition-level data are retained in audit; manuscript table uses participant-level
# averages to avoid counting repeated balloon observations as independent people.
summarize_postburst <- function(transitions) {
 if (!nrow(transitions) || !all(c("participant_number", "condition", "previous_burst", "change_in_next_target") %in% names(transitions))) return(data.frame())
 x <- transitions[is.finite(as_num(transitions$previous_burst)) & is.finite(as_num(transitions$change_in_next_target)),,drop=FALSE]
 if (!nrow(x)) return(data.frame())
 x$previous_burst <- as.integer(as_num(x$previous_burst))
 x$change_in_next_target <- as_num(x$change_in_next_target)
 units <- split(x, interaction(x$participant_number, x$condition, x$previous_burst, drop=TRUE))
 by_subject <- do.call(rbind,lapply(units,function(y) data.frame(participant_number=y$participant_number[1],condition=y$condition[1],previous_burst=y$previous_burst[1],n_transitions=nrow(y),mean_change=mean(y$change_in_next_target))))
 keys <- split(by_subject,interaction(by_subject$condition,by_subject$previous_burst,drop=TRUE))
 result <- do.call(rbind,lapply(keys,function(y) data.frame(condition=y$condition[1],previous_balloon_burst=ifelse(y$previous_burst[1]==1,"Yes","No"),n_participants=nrow(y),n_transitions=sum(y$n_transitions),mean_participant_change=num_mean(y$mean_change),sd_participant_change=num_sd(y$mean_change))))
 rownames(result)<-NULL;result
}
