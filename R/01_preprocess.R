# Preprocessing is non-destructive. No exclusion ever alters original data.
source("R/00_common.R")
recoded <- function(values,map) {
 x <- empty_to_na(values); codes <- unlist(map,use.names=TRUE)
 matched <- unname(codes[x]);use <- !is.na(matched); x[use] <- matched[use]; x
}
# Optional two-step age entry for surveys where a required radio response
# records deliberate non-disclosure (0, or historical 999) and a conditional numeric field holds age.
# Standard single-column numeric age data continue to work unchanged.
# An explicit refusal is a categorical value, NOT a numeric age or NA.
# Age normalization for direct one-step age responses (0 / 18..125),
# v37 two-step disclosure + separate numeric years, and earlier direct ages.
# Invalid ages are NA in analysis; refusals remain an explicit category.
resolve_conditional_response <- function(row, spec) {
 source_column <- spec$column
 if (is.null(source_column) || !(source_column %in% names(row)))
   return(rep(NA_character_, nrow(row)))
 original <- empty_to_na(row[[source_column]])
 n <- length(original)
 decoded <- original
 decline <- as.character(unlist(spec$decline_codes %||% character()))
 decline_label <- as.character(spec$decline_label %||% "Prefer not to answer")
 declined <- !is.na(original) & original %in% decline
 decoded[declined] <- decline_label
 # For mixed-version PsyToolkit exports, only v37 rows with the provided
 # flag (1) reference participant_age_years. v38 stores age directly.
 value_column <- spec$conditional_value_column
 if (!is.null(value_column)) {
   provided <- as.character(spec$provided_code %||% "1")
   provided_rows <- !is.na(original) & original == provided & !declined
   if (any(provided_rows)) {
     if (value_column %in% names(row)) {
       years <- empty_to_na(row[[value_column]])
       decoded[provided_rows] <- years[provided_rows]
     } else {
       # A legacy provided flag without its years cannot establish age.
       decoded[provided_rows] <- NA_character_
     }
   }
 }
 min_age <- as.numeric(spec$min_age %||% -Inf)
 max_age <- as.numeric(spec$max_age %||% Inf)
 validate <- !declined & !is.na(decoded)
 if (any(validate)) {
   age_n <- suppressWarnings(as.numeric(decoded[validate]))
   invalid <- is.na(age_n) | !is.finite(age_n) | age_n < min_age |
     age_n > max_age | age_n != floor(age_n)
   if (any(invalid)) decoded[which(validate)[invalid]] <- NA_character_
 }
 decoded
}

status_flags <- function(raw,cfg,cli_excludes="") {
 pc <- cfg$processing;sv <- cfg$survey
 id <- empty_to_na(raw[[cfg$experiment$source$id_column]])
 numbercol <- pc$participant_number_column
 numbers <- if(!is.null(numbercol)&&numbercol %in% names(raw))empty_to_na(raw[[numbercol]]) else id
 excl <- empty_to_na(c(cli_excludes,unlist(pc$manual_exclude_ids)))
 excl <- unique(unlist(strsplit(paste(stats::na.omit(excl),collapse=","),"[,;]")));excl <- trimws(excl);excl<-excl[nzchar(excl)]
 if(!is.null(pc$manual_exclusion_file) && file.exists(pc$manual_exclusion_file)) {
  lines <- trimws(readLines(pc$manual_exclusion_file,warn=FALSE))
  lines <- lines[nzchar(lines) & !grepl("^#",lines)]
  excl <- unique(c(excl,lines))
 }
 reasons <- rep("",nrow(raw)); flag<-function(which_bad,code){which_bad[is.na(which_bad)]<-FALSE;reasons[which_bad]<<-paste0(reasons[which_bad],code,";")}
 if(truth(pc$require_participant_number))flag(is.na(numbers),"missing_participant_number")
 # Duplicate IDs are resolved AFTER completeness/QC. An abandoned attempt must not invalidate a completed session.
 flag(!is.na(numbers)&numbers %in% excl,"manual_exclusion")
 if(truth(pc$require_eligible)) {
  for(f in names(sv$eligibility)) {
    if(!(f %in% names(raw))) stop("Configured eligibility column is absent: ",f)
    flag(!as.character(raw[[f]]) %in% as.character(unlist(sv$eligibility[[f]])),paste0("eligibility_",f))
  }
 }
 if (truth(pc$require_known_group) && !is.null(cfg$experiment$source$order_column)) {
   g <- cfg$experiment$source$order_column
   if(!(g %in% names(raw))) stop("Required group/order column is absent: ",g)
   allowed_codes <- names(cfg$experiment$source$order_conditions)
   flag(!as.character(raw[[g]]) %in% allowed_codes,"missing_or_unknown_group")
 }
 recallcol <- sv$color_recall$column
 if(truth(pc$require_color_recall) && !is.null(recallcol)) {
  if(!recallcol %in% names(raw))stop("Color recall column missing: ",recallcol)
  x <- tolower(trimws(as.character(raw[[recallcol]])))
  pattern <- sv$color_recall$regex %||% "\\bred\\b"
  good <- grepl(pattern,x,perl=TRUE,ignore.case=TRUE)
  allowed <- tolower(as.character(unlist(sv$color_recall$manually_approve_ids)))
  good <- good | (tolower(numbers) %in% allowed)
  flag(!good,"color_recall_review")
 }
 if(truth(pc$exclude_dishonest)) {
  c <- sv$honesty$column
  if(c %in% names(raw))flag(!as.character(raw[[c]]) %in% as.character(unlist(sv$honesty$approved_values)),"honesty_flag")
 }
 data.frame(row_in_source=seq_len(nrow(raw)),participant_number=numbers,source_id=id,reason=sub(";$","",reasons),include=reasons=="",stringsAsFactors=FALSE)
}
clean_survey <- function(row,cfg) {
 sv <- cfg$survey;pc <- cfg$processing
 idcol <- pc$participant_number_column
 if(is.null(idcol) || !(idcol %in% names(row))) idcol <- cfg$experiment$source$id_column
 out <- data.frame(participant_number=as.character(row[[idcol]]),stringsAsFactors=FALSE)
 group <- cfg$experiment$source$order_column
 if(!is.null(group)&&group %in% names(row))out$assigned_group <- format_group(row[[group]],cfg)
 for(field in names(sv$fields)) {
  spec <- sv$fields[[field]];col <- spec$column
  if(!is.null(col)&&col %in% names(row)) {
    value <- if(!is.null(spec$conditional_value_column)) {
      resolve_conditional_response(row, spec)
    } else if(!is.null(spec$codes)) {
      recoded(row[[col]], spec$codes)
    } else {
      empty_to_na(row[[col]])
    }
    out[[field]] <- value
  }
 }
 # Open-ended "other" fields remain in their original separate columns.
 for(field in names(sv$other_fields)) {
   col <- sv$other_fields[[field]];if(col %in% names(row))out[[field]] <- empty_to_na(row[[col]])
 }
 for(k in names(pc$keep_additional_fields)) {
   src<-pc$keep_additional_fields[[k]];if(src %in% names(row))out[[k]]<-empty_to_na(row[[src]])
 }
 out
}
run_preprocess <- function(src,cfg,cli_excludes="") {
 raw_source <- src$data;pc <- cfg$processing
 logs <- if(truth(pc$read_experiment_logs) && !is.null(src$zip))read_experiment_logs(src,cfg) else data.frame()
 if(cfg$experiment$source$format=="long") {
   dlong <- make_long(raw_source,cfg)
   raw <- raw_source[!duplicated(raw_source[[cfg$experiment$source$id_column]]),,drop=FALSE]
 } else {raw <- raw_source; dlong <- make_long(raw,cfg)}
 recovered <- recover_trials_from_logs(dlong,raw,logs,cfg)
 dlong <- recovered$trials
 flags <- status_flags(raw,cfg,cli_excludes)
 dn <- cfg$experiment$design
 valid <- is.finite(dlong$response)&dlong$response>=dn$min_target&dlong$response<=dn$max_target&(dlong$response==floor(dlong$response))
 if(truth(pc$require_complete)) {
   design_mode <- dn$type
   expect <- if(design_mode=="between") 1 else length(cfg$experiment$source$templates)
   # For long-form, derive expected conditions from explicit design config.
   if(design_mode=="between")expect<-1 else expect<-length(unlist(dn$condition_names))
   for(i in seq_len(nrow(raw))) {
    z <- dlong[dlong$source_row==i,,drop=FALSE]
    if(!nrow(z)) {flags$reason[i]<-paste0(flags$reason[i],";incomplete_trials");next}
    counts <- table(z$condition)
    actual <- length(counts)
    no_dupes <- !any(duplicated(z[,c("condition","trial")]))
    all_valid <- all(valid[dlong$source_row==i]); complete <- actual==expect && all(counts==as.integer(dn$trials_per_condition)) && no_dupes && all_valid
    if(!complete)flags$reason[i] <- paste0(flags$reason[i],";incomplete_or_invalid_trials")
   }
 }
 # Values already present in native data that disagree with the matching
 # event log require review, not an arbitrary choice of which one is correct.
 if(nrow(recovered$audit) && truth(pc$exclude_native_log_disagreements %||% TRUE)) {
   disagreeing <- unique(recovered$audit$source_row)
   flags$reason[disagreeing] <- paste0(flags$reason[disagreeing],";native_log_disagreement")
 }
 flags$reason <- gsub("^;+|;+$","",flags$reason)
 # Compare only eligible, completed attempts when identifying duplicate participant IDs.
 # Incomplete earlier test runs of the same ID remain excluded separately.
 if(truth(pc$exclude_duplicate_ids)) {
  numbers <- flags$participant_number
  eligible <- which(flags$reason=="" & !is.na(numbers) & nzchar(numbers))
  dupes <- unique(numbers[eligible][duplicated(numbers[eligible])])
  if(length(dupes)) {
   for(i in which(numbers %in% dupes & flags$reason==""))
     flags$reason[i] <- "duplicate_completed_participant_number"
  }
 }
 flags$include <- flags$reason==""
 source_log_ids <- get_uuid(raw[[cfg$experiment$source$id_column]])
 # For fixed-threshold protocols, check any explicitly reported log thresholds
 # against the preregistered/configured sequence. This does not apply to adaptive designs.
 mech <- cfg$experiment$mechanics
 if(truth(pc$exclude_threshold_conflicts %||% TRUE) && identical(mech$threshold_source,"fixed") && nrow(logs)) {
   tv <- as_num(unlist(mech$fixed_thresholds))
   ii <- which(is.finite(as_num(logs$trial)) & as_num(logs$trial)>=1 & as_num(logs$trial)<=length(tv))
   if(length(ii) && "threshold_pump" %in% names(logs)) {
     recorded <- as_num(logs$threshold_pump[ii]);expected <- tv[as.integer(logs$trial[ii])]
     bad_uuids <- unique(logs$uuid[ii][is.finite(recorded) & abs(recorded-expected)>1e-8])
     matching <- which(source_log_ids %in% bad_uuids)
     if(length(matching)) {
       flags$reason[matching] <- paste0(flags$reason[matching],";log_threshold_conflict")
       flags$reason <- gsub("^;+|;+$","",flags$reason)
       flags$include <- flags$reason==""
     }
   }
 }
 # Explain how each included participant's responses were recovered.
 audit <- data.frame(row_in_source=seq_len(nrow(raw)),participant_number=flags$participant_number,
   native_target_count=integer(nrow(raw)),log_target_count=integer(nrow(raw)),
   recovered_from_log=integer(nrow(raw)),stringsAsFactors=FALSE)
 if(nrow(dlong))for(i in seq_len(nrow(raw))) {
   z <- dlong[dlong$source_row==i,,drop=FALSE]
   audit$native_target_count[i] <- sum(z$trial_origin=="native_csv",na.rm=TRUE)
   audit$recovered_from_log[i] <- sum(z$trial_origin=="experiment_log",na.rm=TRUE)
 }
 if(nrow(logs) && "intended_pumps" %in% names(logs)) {
   log_counts <- table(logs$uuid[is.finite(as_num(logs$intended_pumps))])
   audit$log_target_count <- as.integer(log_counts[source_log_ids]);
   audit$log_target_count[is.na(audit$log_target_count)] <- 0L
 }
 audit$include <- flags$include
 kept <- which(flags$include)
 clean <- if(length(kept))clean_survey(raw[kept,,drop=FALSE],cfg) else data.frame(participant_number=character())
 native_mode <- as.character(pc$processed_summary_mode %||% if(truth(pc$keep_native_nontrial_summaries)) "native" else "omit")
 if(!native_mode %in% c("omit","native","recalculated"))stop("processing.processed_summary_mode must be omit, native or recalculated")
 if(identical(native_mode,"native") && length(kept)) {
  drop <- unique(c(unlist(pc$drop_columns),names(clean),unlist(cfg$experiment$source$templates)))
  native <- grep("^(red_|gray_|period[12]_|overall_)",names(raw),value=TRUE)
  if(!truth(pc$keep_native_rounded))native<-native[!grepl("_rounded$",native)]
  for(n in setdiff(native,drop))clean[[n]]<-as_num(raw[[n]][kept])
 }
 clong <- dlong[dlong$source_row %in% kept,,drop=FALSE]
 if(nrow(clong)) {
  lookup <- flags$participant_number[clong$source_row]
  clong$participant_number <- lookup
  clong <- clong[order(clong$participant_number,ifelse(is.na(clong$period),1,clong$period),clong$trial),,drop=FALSE]
 }
 # Include a dedicated review dataset containing excluded rows, including manual decisions.
 review <- raw[!flags$include,,drop=FALSE]
 if(nrow(review)) {review$review_reason <- flags$reason[!flags$include];review$row_in_source<-flags$row_in_source[!flags$include]}
 list(raw=raw,flow=flags,processed=clean,trials=clong,review=review,logs=logs,source_audit=audit,log_conflicts=recovered$audit)
}

# Generate readable, COMPLETE participant summary columns for mixed-version exports.
# Uses recorded trials and configured scoring, not possibly blank native v31/v35 cells.
# Does not alter original data; all values can be traced through Balloon_Math_Audit.
fill_processed_summaries <- function(processed, score, source_columns, cfg) {
 mode <- as.character(cfg$processing$processed_summary_mode %||% "native")
 if(mode!="recalculated" || !nrow(processed))return(processed)
 if(!nrow(score$summary))stop("Cannot reconstruct processed summaries without scored trials")
 hit <- match(processed$participant_number,score$summary$participant_number)
 if(anyNA(hit))stop("Processed participant ID could not be matched to scoring output")
 # Generic: only fields actually present in source AND scored output qualify.
 # Works for any configured condition names, not just red/gray.
 desired <- unique(source_columns[source_columns %in% names(score$summary)])
 for(n in desired) processed[[n]] <- score$summary[[n]][hit]
 processed
}
