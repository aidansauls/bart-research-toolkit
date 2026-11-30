# Optional PsyToolkit event log adapter. Log files supplement native data.csv;
# they never silently supersede an existing numeric choice.
# All study-specific balloon/condition names remain configuration-driven.
source("R/00_common.R")
get_uuid <- function(x) {
 x <- as.character(x)
 pattern <- "[[:xdigit:]]{8}-[[:xdigit:]]{4}-[[:xdigit:]]{4}-[[:xdigit:]]{4}-[[:xdigit:]]{12}"
 m <- regexpr(pattern,x,perl=TRUE,ignore.case=TRUE)
 out <- rep(NA_character_,length(x)); good <- which(!is.na(m) & m > 0)
 if(length(good))out[good] <- tolower(substring(x[good],m[good],m[good]+attr(m,"match.length")[good]-1L));out
}

# Recent logs use 'field_name: value'; the earliest pilot used positional data.
parse_balloon_result <- function(line, uuid, filename, cfg=NULL) {
 tokens <- strsplit(trimws(line),"[[:space:]]+")[[1]]
 if(length(tokens)<3 || tokens[1]!="BALLOON_RESULT")return(NULL)
 v <- list(uuid=uuid,log_file=basename(filename))
 if(length(tokens)==13L && !any(grepl(":$",tokens[-1]))) {
  keys <- c("block_number","condition_exposure","overall_exposure","color_code",
            "threshold_pump","intended_pumps","decision_ms","actual_pumps",
            "burst_flag","earned_cents","total_bank_after_cents","completed_ms")
  for(j in seq_along(keys))v[[keys[j]]] <- tokens[j+1]
  v$log_format <- "positional_legacy"
 } else {
  for(j in seq.int(2L,length(tokens)-1L,by=2L)) {
   key <- sub(":$","",tokens[j]);if(!grepl(":$",tokens[j]))next
   v[[key]] <- gsub('^"|"$',"",tokens[j+1])
  }
  v$log_format <- "named_fields"
 }
 # Normalize historical aliases without erasing the original event fields.
 aliases <- c(threshold="threshold_pump",payout_cents="earned_cents",
              cumulative_bank_cents="total_bank_after_cents")
 for(old in names(aliases))if(!is.null(v[[old]]) && is.null(v[[aliases[[old]]]]))v[[aliases[[old]]]]<-v[[old]]
 # Determine condition from the log and/or explicitly configured color mapping.
 # The historical PsyToolkit 0=gray/1=red convention is only a fallback.
 condition_names <- if(!is.null(cfg))tolower(as.character(unlist(cfg$experiment$design$condition_names))) else c("gray","red")
 # Never use v$condition here. R list `$` performs partial matching, and
# `condition_exposure` would be mistaken for a missing `condition` field.
# This matters in generic BART logs where only color_name is provided.
label <- tolower(trimws(as.character(v[["condition", exact=TRUE]] %||%
                                         v[["color_name", exact=TRUE]] %||% "")))
 if(label %in% condition_names) {
   v$condition <- label
 } else {
   color_code <- as.character(v$color_code %||% "")
   configured <- if(!is.null(cfg))unlist(cfg$experiment$source$log_adapter$color_codes,use.names=TRUE) else character()
   if(length(configured) && color_code %in% names(configured)) {
     v$condition <- tolower(unname(configured[[color_code]]))
   } else if(!length(configured) && color_code %in% c("0","1") && all(c("gray","red") %in% condition_names)) {
     v$condition <- c("gray","red")[[as.integer(color_code)+1L]]
   } else {
     v$condition <- NA_character_
     patterns <- if(!is.null(cfg))cfg$experiment$source$log_adapter$balloon_id_patterns else NULL
     if(!is.null(patterns) && !is.null(v$balloon_id)) {
       for(nm in names(patterns))if(grepl(as.character(patterns[[nm]]),v$balloon_id,perl=TRUE,ignore.case=TRUE)) {
         v$condition <- tolower(nm);break
       }
     } else if(!is.null(v$balloon_id) && all(c("gray","red") %in% condition_names)) {
       if(grepl("^(RB|R)[0-9]",v$balloon_id))v$condition <- "red"
       if(grepl("^(GB|G)[0-9]",v$balloon_id))v$condition <- "gray"
     }
   }
 }
 if(!is.na(v$condition) && !v$condition %in% condition_names)v$condition <- NA_character_
 v$trial <- v$condition_exposure %||% NA_character_
 v
}
read_experiment_logs <- function(src,cfg=NULL) {
 if(is.null(src$zip))return(data.frame())
 entries<-utils::unzip(src$zip,list=TRUE)$Name
 paths<-entries[grepl("(^|/)experiment_data/[^/]+\\.txt$",entries,ignore.case=TRUE)]
 results<-list();idx<-0L
 for(path in paths) {
   con<-unz(src$zip,path,"r");lines<-readLines(con,warn=FALSE);close(con)
   uid<-get_uuid(path)
   if(is.na(uid))next
   for(line in grep("^BALLOON_RESULT[[:space:]]",lines,value=TRUE)) {
     v<-parse_balloon_result(line,uid,path,cfg)
     if(is.null(v))next
     idx<-idx+1L;results[[idx]]<-v
   }
 }
 if(!length(results))return(data.frame())
 columns<-unique(unlist(lapply(results,names),use.names=FALSE))
 out<-do.call(rbind,lapply(results,function(v) {
   for(k in setdiff(columns,names(v)))v[[k]]<-NA_character_
   as.data.frame(v[columns],stringsAsFactors=FALSE)
 }))
 rownames(out)<-NULL
 out$trial<-as_num(out$trial)
 out
}

# Reconstruct complete or partially empty PsyToolkit wide rows from matching event logs.
# The log must belong to the SAME survey UUID, color, and condition trial.
# Native choices win when populated; differences are recorded for review.
recover_trials_from_logs <- function(dlong, raw, logs, cfg) {
 if(!nrow(dlong))return(list(trials=dlong,audit=data.frame()))
 source_ids<-get_uuid(raw[[cfg$experiment$source$id_column]])
 all_audit<-list()
 dlong$trial_origin <- ifelse(is.finite(dlong$response),"native_csv","missing")
 if(!nrow(logs) || cfg$experiment$source$format!="wide")return(list(trials=dlong,audit=data.frame()))
 index <- paste(logs$uuid,logs$condition,logs$trial,sep="|")
 if(anyDuplicated(index))warning("Duplicate (UUID, condition, trial) events found. First event used; review logs.")
 reference<-paste(source_ids[dlong$source_row],dlong$condition,dlong$trial,sep="|")
 matches<-match(reference,index)
 found<-which(!is.na(matches))
 numerical <- list(response="intended_pumps",period="block_number",threshold="threshold_pump",
                   decision_ms="decision_ms",reported_exploded="burst_flag",reported_earned_cents="earned_cents")
 for(field in names(numerical)) {
   sourcefield<-numerical[[field]];if(!sourcefield %in% names(logs))next
   log_value<-rep(NA_real_,nrow(dlong));log_value[found]<-as_num(logs[[sourcefield]][matches[found]])
   native_value<-as_num(dlong[[field]])
   conflict<-which(is.finite(log_value)&is.finite(native_value)&abs(log_value-native_value)>1e-8)
   if(length(conflict)) {
     all_audit[[length(all_audit)+1L]]<-data.frame(
       source_row=dlong$source_row[conflict],condition=dlong$condition[conflict],trial=dlong$trial[conflict],
       field=field,native=native_value[conflict],logged=log_value[conflict],stringsAsFactors=FALSE)
   }
   missing<-which(!is.finite(native_value)&is.finite(log_value))
   if(length(missing)) {
     dlong[[field]][missing]<-log_value[missing]
     if(field=="response")dlong$trial_origin[missing]<-"experiment_log"
   }
 }
 audit<-if(length(all_audit))do.call(rbind,all_audit) else data.frame()
 list(trials=dlong,audit=audit)
}

# Backward-compatible helper for other code using log-derived decision times.
match_logs <- function(pre,src,cfg) {
 logs<-read_experiment_logs(src,cfg)
 repaired<-recover_trials_from_logs(pre$trials,pre$raw,logs,cfg)
 list(trials=repaired$trials,logs=logs)
}
check_log_consistency <- function(pre,score,logs) {
 if(!nrow(logs)||!nrow(score$trials))return(data.frame())
 d<-score$trials;uids<-get_uuid(pre$flow$source_id[d$source_row])
 key<-paste(uids,d$condition,d$trial,sep="|")
 index<-match(key,paste(logs$uuid,logs$condition,logs$trial,sep="|"))
 hit<-which(!is.na(index));if(!length(hit))return(data.frame())
 checks<-list()
 values<-list(intended_pumps=d$intended_pumps,actual_pumps=d$actual_pumps,
              burst_flag=d$exploded,earned_cents=d$earned_cents,
              total_bank_after_cents=d$bank_after_cents,threshold_pump=d$threshold)
 for(field in names(values)) {
  if(!field %in% names(logs))next
  recorded<-as_num(logs[[field]][index[hit]])
  inferred<-values[[field]][hit]
  checks[[length(checks)+1L]]<-data.frame(participant_number=d$participant_number[hit],
    condition=d$condition[hit],trial=d$trial[hit],field=field,logged=recorded,
    reconstructed=inferred,match=ifelse(is.na(recorded),NA,abs(recorded-inferred)<1e-8))
 }
 do.call(rbind,checks)
}
