# v47: explainable, configurable review categories and sustained-response checks.
# No new review reason silently changes research inclusion unless explicitly enabled.
source("R/00_common.R")

bart47_review_cfg <- function(cfg) cfg$processing$quality_review %||% list()
bart47_reasons <- function(flow,code) grepl(paste0("(^|;)",code,"($|;)"),as.character(flow$reason),perl=TRUE)

bart47_timing_review <- function(pre,cfg) {
 opt<-bart47_review_cfg(cfg)$timing %||% list()
 if(!truth(opt$enabled %||% TRUE))return(data.frame())
 have_logs<-is.data.frame(pre$logs) && nrow(pre$logs)>0 && "decision_ms" %in% names(pre$logs)
 have_trials<-is.data.frame(pre$trials) && nrow(pre$trials)>0 && "decision_ms" %in% names(pre$trials)
 if(!have_logs && !have_trials)return(data.frame())
 logs<-pre$logs
 uuids<-get_uuid(pre$flow$source_id)
 ms<-if(have_logs)as_num(logs$decision_ms)else numeric()
 ids<-if(have_logs)as.character(logs$uuid)else character()
 low<-as.numeric(opt$very_fast_ms %||% 400);high<-as.numeric(opt$very_slow_ms %||% 120000)
 min_trials<-as.integer(opt$min_valid_trials %||% 15L)
 fast_fraction<-as.numeric(opt$fast_fraction %||% 0.50)
 slow_fraction<-as.numeric(opt$slow_fraction %||% 0.30)
 if(!is.finite(low)||!is.finite(high)||low<0||high<=low||min_trials<1||fast_fraction<=0||fast_fraction>1||slow_fraction<=0||slow_fraction>1)
   stop("Invalid processing.quality_review.timing settings")
 rows<-list()
 for(i in seq_len(nrow(pre$flow))) {
  z<-if(have_logs)ms[!is.na(ids)&!is.na(uuids[i])&ids==uuids[i]] else numeric()
  if(!length(z) && have_trials) {
    d<-pre$trials
    z<-as_num(d$decision_ms[!is.na(d$participant_number)&d$participant_number==pre$flow$participant_number[i]])
  }
  z<-z[is.finite(z) & z>=0]; n<-length(z)
  nf<-sum(z<low);ns<-sum(z>high); f<-if(n)nf/n else NA_real_;s<-if(n)ns/n else NA_real_
  reason<-if(n<min_trials)"insufficient_timing_records" else paste(c(if(f>=fast_fraction)"sustained_very_fast",if(s>=slow_fraction)"sustained_very_slow"),collapse=";")
  if(!nzchar(reason))reason<-"not_flagged"
  rows[[length(rows)+1L]]<-data.frame(row_in_source=pre$flow$row_in_source[i],participant_number=pre$flow$participant_number[i],
    n_valid_decisions=n,median_decision_ms=if(n)stats::median(z)else NA_real_,mean_decision_ms=if(n)mean(z)else NA_real_,
    fast_count=nf,fast_fraction=f,slow_count=ns,slow_fraction=s,review_reason=reason,
    timing_measure="PsyToolkit decision time includes any help-screen visits",stringsAsFactors=FALSE)
 }
 do.call(rbind,rows)
}

bart47_behavior_review <- function(pre, cfg) {
 opt<-bart47_review_cfg(cfg)$behavior %||% list()
 if(!truth(opt$enabled %||% TRUE) || !nrow(pre$trials))return(data.frame())
 trials<-pre$trials; minimum<-as.integer(opt$min_valid_trials %||% 20L)
 threshold<-as.numeric(opt$constant_target_fraction %||% 0.95)
 if(minimum<1 || threshold<=0||threshold>1)stop("Invalid behavior review config")
 rows<-list()
 for(id in unique(as.character(trials$participant_number))){
   z<-as_num(trials$response[trials$participant_number==id]); z<-z[is.finite(z)]
   n<-length(z);dominant<-if(n)max(table(z))/n else NA_real_
   flag<-if(n<minimum)"insufficient_trials" else if(dominant>=threshold)"repeated_constant_target"else"not_flagged"
   rows[[length(rows)+1L]]<-data.frame(participant_number=id,n_targets=n,dominant_target_fraction=dominant,
     distinct_targets=length(unique(z)),review_reason=flag,stringsAsFactors=FALSE)
 }
 do.call(rbind,rows)
}

bart47_review_outputs <- function(pre,cfg,dest,base) {
 opt<-bart47_review_cfg(cfg)
 flow<-pre$flow
 # A failed color check is eligible for this folder ONLY when the balloon task
 # was completed and a nonempty color response exists; incompletes stay separate.
 complete<-!grepl("(^|;)(incomplete_trials|incomplete_or_invalid_trials)(;|$)",flow$reason)
 honesty_col<-cfg$survey$honesty$column
 honesty_answer<-if(!is.null(honesty_col) && honesty_col %in% names(pre$raw))empty_to_na(pre$raw[[honesty_col]]) else rep(NA_character_,nrow(flow))
 # Missing response indicates the questionnaire was abandoned, not a deliberate
 # statement that it was completed dishonestly.
 missing_honesty<-is.na(honesty_answer)
 complete<-complete & !missing_honesty
 color<-bart47_reasons(flow,"color_recall_review")
 color_col<-cfg$survey$color_recall$column
 response<-if(!is.null(color_col)&&color_col %in% names(pre$raw))empty_to_na(pre$raw[[color_col]])else rep(NA_character_,nrow(flow))
 color_cases<-color & complete & !is.na(response)
 categories<-list(
    incomplete=grepl("(^|;)(incomplete_trials|incomplete_or_invalid_trials|missing_participant_number|missing_or_unknown_group)(;|$)",flow$reason,perl=TRUE) | (bart47_reasons(flow,"honesty_flag") & missing_honesty),
    eligibility=grepl("(^|;)eligibility_[^;]+($|;)",flow$reason,perl=TRUE),
    honesty=bart47_reasons(flow,"honesty_flag") & !missing_honesty,
    color_recognition=color_cases,
    manual_exclusion=bart47_reasons(flow,"manual_exclusion"),
    duplicates=bart47_reasons(flow,"duplicate_completed_participant_number"),
    data_conflicts=grepl("(^|;)(native_log_disagreement|log_threshold_conflict)(;|$)",flow$reason,perl=TRUE))
 timing<-bart47_timing_review(pre,cfg)
 behavior<-bart47_behavior_review(pre,cfg)
 flagged_timing<-if(nrow(timing))grepl("sustained_very_(fast|slow)",timing$review_reason)else logical()
 timing_rows<-if(nrow(timing))timing[flagged_timing,,drop=FALSE]else data.frame()
 behavior_rows<-if(nrow(behavior))behavior[behavior$review_reason=="repeated_constant_target",,drop=FALSE]else data.frame()
  # Optionally exclude flagged timing/behavior records only when explicitly set;
  # default is review-only. This function is invoked after the cohort is fixed,
  # so automatic exclusion is deliberately not applied retroactively.
 if(truth(opt$timing$auto_exclude %||% FALSE) || truth(opt$behavior$auto_exclude %||% FALSE))
   stop("Automatic quality exclusions must be configured in preprocessing before scoring; v47 permits review-only flags to prevent posthoc selection")
 all<-list();name_map<-c(incomplete="01_Incomplete",eligibility="02_Screened_Out",honesty="03_Honesty",color_recognition="04_Color_Recognition",
   manual_exclusion="05_Manual_Exclusions",duplicates="06_Duplicate_IDs",data_conflicts="07_Data_Conflicts")
 for(key in names(categories)){
   idx<-which(categories[[key]])
   if(!length(idx))next
   folder<-file.path(dest,"review",name_map[[key]]);set_dir(folder)
   d<-pre$raw[idx,,drop=FALSE];d$participant_number_review<-flow$participant_number[idx];d$row_in_source<-flow$row_in_source[idx];d$reason<-flow$reason[idx]
   if(key=="color_recognition")d$color_response_for_review<-response[idx]
   write_csv(d,file.path(folder,paste0("Cases_",base,".csv")))
   writexl::write_xlsx(list(Cases=d),file.path(folder,paste0("Cases_",base,".xlsx")))
   all[[length(all)+1L]]<-data.frame(participant_number=flow$participant_number[idx],row_in_source=flow$row_in_source[idx],category=key,
      source_reason=flow$reason[idx],review_required=TRUE,excluded_from_analysis=!flow$include[idx],stringsAsFactors=FALSE)
 }
 if(nrow(timing_rows)){
   folder<-file.path(dest,"review","08_Response_Timing");set_dir(folder)
   write_csv(timing_rows,file.path(folder,paste0("Timing_Flags_",base,".csv")))
   writexl::write_xlsx(list(Cases=timing_rows),file.path(folder,paste0("Timing_Flags_",base,".xlsx")))
   all[[length(all)+1L]]<-data.frame(participant_number=timing_rows$participant_number,row_in_source=timing_rows$row_in_source,
     category="response_timing",source_reason=timing_rows$review_reason,review_required=TRUE,excluded_from_analysis=FALSE,stringsAsFactors=FALSE)
 }
 if(nrow(behavior_rows)){
   folder<-file.path(dest,"review","09_Repeated_Targets");set_dir(folder)
   write_csv(behavior_rows,file.path(folder,paste0("Target_Flags_",base,".csv")))
   all[[length(all)+1L]]<-data.frame(participant_number=behavior_rows$participant_number,row_in_source=NA_integer_,category="repeated_targets",
     source_reason=behavior_rows$review_reason,review_required=TRUE,excluded_from_analysis=FALSE,stringsAsFactors=FALSE)
 }
 manifest<-if(length(all))do.call(rbind,all) else data.frame(participant_number=character(),row_in_source=integer(),category=character(),source_reason=character(),review_required=logical(),excluded_from_analysis=logical())
 write_csv(manifest,file.path(dest,"review",paste0("REVIEW_INDEX_",base,".csv")))
 if(nrow(timing))write_csv(timing,file.path(dest,"audit",paste0("Timing_Screen_All_",base,".csv")))
 if(nrow(behavior))write_csv(behavior,file.path(dest,"audit",paste0("Behavior_Screen_All_",base,".csv")))
 write_text(c("Review categories and decision rules:",
   "01_Incomplete: incomplete/invalid trials, missing participant number/group, or abandoned honesty response.",
   "02_Screened_Out: ineligible or display-settings screening failures.",
   "03_Honesty: explicit dishonest response (blank response is INCOMPLETE instead).",
   "04_Color_Recognition: COMPLETED survey+task with nonempty color response failing configured regex.",
   "05_Manual_Exclusions: researcher-excluded IDs; list maintained in study_configs.",
   "06_Duplicate_IDs: independently eligible completed submissions with same participant number.",
   "07_Data_Conflicts: native versus log data/threshold conflicts.",
   "08_Response_Timing: sustained high fraction of extreme decision durations; review ONLY by default.",
   "09_Repeated_Targets: near-constant targets across whole task; review ONLY by default.",
   paste("Timing rule: <",opt$timing$very_fast_ms %||% 400,"ms or >",opt$timing$very_slow_ms %||% 120000,"ms; fractions >=",opt$timing$fast_fraction %||% 0.5,"or",opt$timing$slow_fraction %||% 0.3,"over at least",opt$timing$min_valid_trials %||% 15,"logged decisions."),
   "PsyToolkit decision durations include time visiting help screens. An extreme time is not proof of inattention.",
   "Multiple review categories may apply to the same row. Master REVIEW_INDEX records every relevant category.",
   "These flags should be handled blinded to outcomes when possible; do not silently change exclusions after looking at significance."),file.path(dest,"review","REVIEW_RULES.txt"))
 list(index=manifest,timing=timing,behavior=behavior)
}
