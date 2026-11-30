# Scoring reconstructs outcomes from raw responses and configured BART rules.
source("R/00_common.R")
score_balloons <- function(pre,cfg) {
 d<-pre$trials; m<-cfg$experiment$mechanics
 if(!nrow(d))return(list(trials=d,condition=data.frame(),summary=data.frame()))
 if(m$threshold_source=="fixed") {
   t <- m$fixed_thresholds
   if(is.null(t))stop("mechanics.fixed_thresholds required when threshold_source is fixed")
   if(is.list(t) && !is.null(names(t)) && any(nzchar(names(t)))) {
     # Independent fixed threshold arrays for each configured condition.
     d$threshold <- NA_real_
     for(cond in unique(d$condition)) {
       series <- t[[cond]]
       if(is.null(series))stop("Missing fixed thresholds for condition: ",cond)
       series <- as_num(unlist(series)); ii <- which(d$condition==cond)
       if(any(!is.finite(d$trial[ii])) || any(d$trial[ii]<1) || max(d$trial[ii])>length(series))
         stop("Invalid trial index or too few fixed thresholds for condition: ",cond)
       d$threshold[ii] <- series[as.integer(d$trial[ii])]
     }
   } else {
     series <- as_num(unlist(t))
     if(any(!is.finite(d$trial)) || any(d$trial<1) || max(d$trial)>length(series))
       stop("Invalid trial index or too few configured fixed thresholds")
     d$threshold <- series[as.integer(d$trial)]
   }
 }
 if(m$threshold_source=="column" && any(!is.finite(d$threshold))) stop("Threshold column missing data; cannot infer bursts or earnings")
 if(m$threshold_source=="none")d$threshold<-NA_real_
 if(m$threshold_source!="none" && any(!is.finite(d$threshold)|d$threshold<1))stop("Invalid threshold values")
 if(m$response_type=="intended") {
   d$intended_pumps<-d$response
   d$exploded<-ifelse(is.finite(d$reported_exploded),d$reported_exploded,
                        ifelse(is.finite(d$threshold) & truth(m$threshold_triggers_burst),as.integer(d$response>=d$threshold),NA_real_))
   d$actual_pumps<-ifelse(is.finite(d$threshold),pmin(d$response,d$threshold),NA_real_)
 } else if(m$response_type=="actual") {
   d$actual_pumps<-d$response
   # For manual BART, actual pumps alone cannot identify a burst at/above threshold
   # unless config explicitly declares deterministic thresholds that trigger a burst.
   d$exploded<-ifelse(is.finite(d$reported_exploded),d$reported_exploded,
      if(truth(m$threshold_triggers_burst))as.integer(d$response>=d$threshold) else NA_integer_)
   d$intended_pumps<-NA_real_
 } else stop("Unsupported response_type: ",m$response_type)
 if(!truth(m$include_burst_pump_in_actual))d$actual_pumps<-d$actual_pumps-d$exploded
 d$earned_cents<-ifelse(is.finite(d$reported_earned_cents),d$reported_earned_cents,
     ifelse(is.na(d$exploded),NA_real_,ifelse(d$exploded==1,as_num(m$burst_payout_cents),d$actual_pumps*as_num(m$cents_per_pump))))
 d$earned_dollars<-d$earned_cents/100
 # Running balances are in CHRONOLOGICAL exposure order, not red/gray side-by-side.
 d$overall_exposure <- ifelse(is.na(d$period),d$trial,(d$period-1)*cfg$experiment$design$trials_per_condition+d$trial)
 d <- d[order(d$participant_number,d$overall_exposure),,drop=FALSE]
 d$bank_after_cents <- ave(d$earned_cents,d$participant_number,FUN=function(x)cumsum(x))
 d$bank_after_dollars<-d$bank_after_cents/100
 split_c <- split(d,interaction(d$participant_number,d$condition,drop=TRUE))
 cond <- do.call(rbind,lapply(split_c,function(z) data.frame(participant_number=z$participant_number[1],condition=z$condition[1],n_balloons=nrow(z),
    intended_mean=num_mean(z$intended_pumps),intended_sd=num_sd(z$intended_pumps),intended_median=if(all(is.na(z$intended_pumps)))NA_real_ else median(z$intended_pumps,na.rm=TRUE),
    actual_mean=num_mean(z$actual_pumps),exploded_count=if(all(is.na(z$exploded)))NA_real_ else sum(z$exploded,na.rm=TRUE),
    explosion_rate=num_mean(z$exploded),earned_cents=sum(z$earned_cents),earned_dollars=sum(z$earned_cents)/100,
    adjusted_actual_mean=num_mean(z$actual_pumps[z$exploded==0]),decision_ms_mean=num_mean(z$decision_ms),stringsAsFactors=FALSE)))
 rownames(cond)<-NULL
 outcomes<-c("intended_mean","intended_sd","intended_median","actual_mean","exploded_count","explosion_rate","earned_cents","earned_dollars","adjusted_actual_mean","decision_ms_mean")
 subjects<-unique(d$participant_number)
 summary<-do.call(rbind,lapply(subjects,function(p){
    x<-d[d$participant_number==p,,drop=FALSE]
    a<-data.frame(participant_number=p,stringsAsFactors=FALSE)
    for(n in unlist(cfg$experiment$design$condition_names)){
      one<-cond[cond$participant_number==p&cond$condition==n,,drop=FALSE]
      for(o in outcomes)a[[paste0(n,"_",o)]]<-if(nrow(one))one[[o]][1] else NA_real_
    }
    for(per in sort(unique(x$period[is.finite(x$period)]))){
      y<-x[x$period==per,,drop=FALSE];q<-paste0("period",per,"_")
      a[[paste0(q,"intended_mean")]]<-num_mean(y$intended_pumps)
      a[[paste0(q,"intended_sd")]]<-num_sd(y$intended_pumps)
      a[[paste0(q,"actual_mean")]]<-num_mean(y$actual_pumps)
      a[[paste0(q,"exploded_count")]]<-sum(y$exploded)
      a[[paste0(q,"earned_dollars")]]<-sum(y$earned_dollars)
      a[[paste0(q,"earned_cents")]]<-sum(y$earned_cents)
    }
    for(o in outcomes){
      a[[paste0("overall_",o)]]<-switch(o,
        intended_mean=num_mean(x$intended_pumps), intended_sd=num_sd(x$intended_pumps),intended_median=if(all(is.na(x$intended_pumps)))NA_real_ else stats::median(x$intended_pumps,na.rm=TRUE),
        actual_mean=num_mean(x$actual_pumps),exploded_count=sum(x$exploded),explosion_rate=num_mean(x$exploded),earned_cents=sum(x$earned_cents),
        earned_dollars=sum(x$earned_dollars), adjusted_actual_mean=num_mean(x$actual_pumps[x$exploded==0]),decision_ms_mean=num_mean(x$decision_ms))
    }
    for(o in outcomes)for(pair in cfg$analysis$contrasts) {
      j<-paste0(pair$treatment,"_",o);k<-paste0(pair$control,"_",o)
      if(all(c(j,k) %in% names(a)))a[[paste0(pair$name,"_",o)]]<-a[[j]]-a[[k]]
    }
    if(all(c("period1_intended_mean","period2_intended_mean") %in% names(a)))for(o in c("intended_mean","intended_sd","actual_mean","exploded_count","earned_cents","earned_dollars")) {
       first_col<-paste0("period1_",o); second_col<-paste0("period2_",o)
       if(all(c(first_col,second_col) %in% names(a)))a[[paste0("period2_minus_period1_",o)]]<-a[[second_col]]-a[[first_col]]
    }
    a
 }))
 rownames(summary)<-NULL
 # Survey metadata and readable grouping first; exact derived data follow in analyzed.
 list(trials=d,condition=cond,summary=summary)
}
reconcile_native <- function(pre, scored,cfg) {
 src<-pre$raw; calculated<-scored$summary; pc<-cfg$processing$participant_number_column
 if(!nrow(calculated) || !pc %in% names(src))return(data.frame())
 expected<-intersect(names(src),setdiff(names(calculated),"participant_number"))
 if(!length(expected))return(data.frame())
 approved<-pre$flow[pre$flow$include,,drop=FALSE]
 source_rows<-approved$row_in_source[match(calculated$participant_number,approved$participant_number)]
 tolerance<-as.numeric(cfg$processing$native_comparison_tolerance %||% 1e-8)
 if(!is.finite(tolerance) || tolerance<0)stop("processing.native_comparison_tolerance must be nonnegative")
 out<-lapply(expected,function(field) {
  exported_text<-empty_to_na(src[[field]][source_rows]);exported<-as_num(exported_text)
  reconstructed<-as_num(calculated[[field]])
  present<-!is.na(exported_text)
  okay<-present & is.finite(exported) & is.finite(reconstructed) & abs(exported-reconstructed)<=tolerance
  status<-ifelse(!present,"native_missing",ifelse(!is.finite(exported),"native_non_numeric",ifelse(okay,"matched","different")))
  data.frame(participant_number=calculated$participant_number,field=field,exported=exported_text,reconstructed=reconstructed,status=status,match=ifelse(present,okay,NA),stringsAsFactors=FALSE)
 })
 do.call(rbind,out)
}
