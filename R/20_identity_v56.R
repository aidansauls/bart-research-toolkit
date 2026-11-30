# v56: optional external roster and explicitly reviewed session identity reconciliation.
# The raw imported source is immutable. Never infer an ID assignment from a roster row.
# Each user correction is anchored to a source row and the input/config fingerprints.
source("R/00_common.R")

bart56_options <- function(profile) {
  p <- file.path(profile,"identity.yml")
  if(file.exists(p)) yaml::read_yaml(p) %||% list() else list(enabled=FALSE)
}
bart56_empty_sensitivity <- function() data.frame(source_row=integer(),
  reason=character(),reviewed_at=character(),stringsAsFactors=FALSE)
bart56_empty_assignments <- function() data.frame(
  source_row=integer(),confirmed_participant_id=character(),confirmed_researcher_id=character(),
  justification=character(),reviewed_at=character(),stringsAsFactors=FALSE)

bart56_roster <- function(opt) {
  r <- opt$experimenter_roster %||% list()
  p <- as.character(r$path %||% "")
  if(!nzchar(p) || !truth(r$enabled %||% FALSE))return(data.frame())
  if(!file.exists(p)) {
    warning("Optional experimenter roster not found: ",p,". No external assignments will be used.")
    return(data.frame())
  }
  ext <- tolower(tools::file_ext(p))
  if(ext=="csv") d <- utils::read.csv(p,check.names=FALSE,colClasses="character",
                                       na.strings=character(),fileEncoding="UTF-8-BOM")
  else if(ext=="xlsx") d <- as.data.frame(readxl::read_excel(p,col_types="text"),check.names=FALSE)
  else stop("Optional roster must be .csv or .xlsx, not ",ext)
  fields <- r$columns %||% list()
  defaults <- c(participant_id="assigned_participant_id",researcher_id="assigned_experimenter_id",
                completion="completion_as_recorded",eligibility="eligibility_as_recorded",
                reason="reason_as_recorded")
  out <- data.frame(.row=seq_len(nrow(d)),stringsAsFactors=FALSE)
  for(k in names(defaults)) {
    field <- as.character(fields[[k]] %||% defaults[[k]])
    if(k=="participant_id" && !field %in% names(d))stop("Roster ID column missing: ",field)
    out[[k]] <- if(field %in% names(d))empty_to_na(d[[field]]) else rep(NA_character_,nrow(d))
  }
  out$.row <- NULL
  out$roster_row <- seq_len(nrow(out))
  nonmissing <- which(!is.na(out$participant_id))
  if(anyDuplicated(out$participant_id[nonmissing]))stop("Duplicate IDs in optional roster; must be fixed in source roster first")
  out
}

bart56_normalize_researcher <- function(x) {
  x <- gsub("[^A-Z]","",toupper(as.character(x)))
  x[!nzchar(x)] <- NA_character_
  x
}
bart56_reason_codes <- function(s) {
  a<-unlist(strsplit(as.character(s %||% ""),";",fixed=TRUE))
  unique(a[nzchar(a) & !is.na(a)])
}
bart56_join_codes <- function(x) paste(unique(x[nzchar(x)]),collapse=";")

bart56_context <- function(pre,profile,cfg) {
  opt <- bart56_options(profile)
  enabled <- truth(opt$enabled %||% FALSE)
  roster <- if(enabled)bart56_roster(opt) else data.frame()
  raw <- pre$raw
  n <- nrow(raw)
  idcolumn <- as.character(cfg$processing$participant_number_column %||% cfg$experiment$source$id_column)
  rescolumn <- as.character(opt$researcher_column %||% "researcher_initials")
  if(!idcolumn %in% names(raw))stop("Identity participant column absent: ",idcolumn)
  original_id <- empty_to_na(raw[[idcolumn]])
  researcher <- if(rescolumn %in% names(raw))empty_to_na(raw[[rescolumn]]) else rep(NA_character_,n)
  uuid <- get_uuid(pre$flow$source_id)
  roster_idx <- if(nrow(roster))match(original_id,roster$participant_id) else rep(NA_integer_,n)
  table <- data.frame(source_row=pre$flow$row_in_source,source_uuid=uuid,
       original_participant_id=original_id,original_researcher_id=researcher,
       original_inclusion=as.logical(pre$flow$include),original_reason=pre$flow$reason,
       stringsAsFactors=FALSE)
  for(k in c("researcher_id","completion","eligibility","reason")) {
    table[[paste0("roster_",k)]] <- if(nrow(roster))roster[[k]][roster_idx] else rep(NA_character_,n)
  }
  table$roster_match <- !is.na(roster_idx)
  regex <- as.character(opt$participant_id_regex %||% "^.+$")
  if(length(regex)!=1 || !nzchar(regex))stop("identity.participant_id_regex requires one regular expression")
  # Never reuse survey IDs as session keys. Source row is local to the byte-hashed input.
  table$session_key <- ifelse(!is.na(uuid),paste0("UUID:",uuid),paste0("SOURCE_ROW:",table$source_row))
  list(enabled=enabled,config=opt,roster=roster,table=table,idcolumn=idcolumn,
       researcher_column=rescolumn,regex=regex)
}

bart56_apply_assignments <- function(pre,ctx,assignments,cfg) {
  if(!isTRUE(ctx$enabled))return(pre)
  if(!nrow(assignments)) assignments<-bart56_empty_assignments()
  if(nrow(assignments) && (anyDuplicated(assignments$source_row) ||
    any(is.na(assignments$source_row)) || any(!assignments$source_row %in% pre$flow$row_in_source)))
    stop("Identity corrections contain duplicate or invalid source-row keys")
  flow<-pre$flow;raw<-pre$raw
  current_id<-empty_to_na(raw[[ctx$idcolumn]])
  rescol<-ctx$researcher_column
  current_researcher <- if(rescol %in% names(raw))empty_to_na(raw[[rescol]]) else rep(NA_character_,nrow(raw))
  if(nrow(assignments))for(j in seq_len(nrow(assignments))) {
    i<-match(as.integer(assignments$source_row[j]),flow$row_in_source)
    reason<-empty_to_na(assignments$justification[j])
    if(is.na(reason))stop("ID correction row ",i," requires a reason")
    cid<-empty_to_na(assignments$confirmed_participant_id[j])
    rid<-empty_to_na(assignments$confirmed_researcher_id[j])
    if(!is.na(cid))current_id[i]<-cid
    if(!is.na(rid))current_researcher[i]<-rid
  }
  # Remove only old identity-related flags. Keep task, eligibility, honesty and manual reasons.
  for(i in seq_len(nrow(flow))) {
    codes<-setdiff(bart56_reason_codes(flow$reason[i]),c("missing_participant_number",
      "duplicate_completed_participant_number","identity_missing","identity_invalid_format","identity_duplicate"))
    if(is.na(current_id[i]))codes<-c(codes,"identity_missing")
    else if(!grepl(ctx$regex,current_id[i],perl=TRUE))codes<-c(codes,"identity_invalid_format")
    flow$reason[i]<-bart56_join_codes(codes)
  }
  # A duplicate across otherwise usable complete attempts needs explicit resolution.
  eligible<-which(!is.na(current_id) & vapply(flow$reason,function(s) {
    x<-bart56_reason_codes(s);!length(setdiff(x,c("identity_invalid_format")))
  },logical(1)))
  duplicate_ids<-unique(current_id[eligible][duplicated(current_id[eligible])])
  for(i in which(current_id %in% duplicate_ids & !is.na(current_id))) {
    codes<-bart56_reason_codes(flow$reason[i]);flow$reason[i]<-bart56_join_codes(c(codes,"identity_duplicate"))
  }
  flow$participant_number<-current_id
  flow$include<-!nzchar(flow$reason)
  raw[[ctx$idcolumn]]<-current_id
  # Do not insert a researcher column into raw if study has none; it's optional.
  if(rescol %in% names(raw))raw[[rescol]]<-current_researcher
  pre$flow<-flow;pre$raw<-raw
  pre
}

bart56_identity_table <- function(ctx,pre,assignments= bart56_empty_assignments()) {
  d<-ctx$table
  d$confirmed_participant_id<-as.character(pre$flow$participant_number)
  d$confirmed_researcher_id<-if(ctx$researcher_column %in% names(pre$raw))
    empty_to_na(pre$raw[[ctx$researcher_column]]) else rep(NA_character_,nrow(d))
  j<-if(nrow(assignments))match(d$source_row,assignments$source_row)else rep(NA_integer_,nrow(d))
  d$correction_reason<-if(nrow(assignments))assignments$justification[j] else rep(NA_character_,nrow(d))
  d$correction_reviewed_at<-if(nrow(assignments))assignments$reviewed_at[j] else rep(NA_character_,nrow(d))
  if(nrow(ctx$roster)) {
    r<-match(d$confirmed_participant_id,ctx$roster$participant_id)
    d$roster_researcher_confirmed_id<-ctx$roster$researcher_id[r]
    d$roster_completion_confirmed_id<-ctx$roster$completion[r]
    d$roster_eligibility_confirmed_id<-ctx$roster$eligibility[r]
    d$roster_reason_confirmed_id<-ctx$roster$reason[r]
  }
  d$validation_status<-ifelse(is.na(d$confirmed_participant_id),"missing_id",
     ifelse(grepl(ctx$regex,d$confirmed_participant_id,perl=TRUE),"id_format_valid","invalid_id_format"))
  expected<-d$roster_researcher_confirmed_id %||% d$roster_researcher_id
  d$confirmed_researcher_matches_roster <- ifelse(is.na(expected)|is.na(d$confirmed_researcher_id),
    NA, bart56_normalize_researcher(expected)==bart56_normalize_researcher(d$confirmed_researcher_id))
  d
}

bart56_cases <- function(ctx,pre) {
  if(!isTRUE(ctx$enabled))return(bart55_empty_cases())
  d<-bart56_identity_table(ctx,pre)
  records<-list()
  append<-function(i,code,detail) {
    records[[length(records)+1L]] <<- data.frame(source_row=d$source_row[i],
     participant_number=as.character(d$original_participant_id[i]),source_uuid=as.character(d$source_uuid[i]),
     category=code,detail=detail,default_included=isTRUE(pre$flow$include[i]),stringsAsFactors=FALSE)
  }
  for(i in seq_len(nrow(d))) {
    if(d$validation_status[i]!="id_format_valid")append(i,"identity_format",paste("Entered ID:",d$original_participant_id[i]))
    if(isTRUE(d$confirmed_researcher_matches_roster[i]==FALSE))append(i,"researcher_roster_disagreement",
      paste("Entered researcher:",d$original_researcher_id[i],"; roster researcher:",d$roster_researcher_id[i]))
    if(isTRUE(d$roster_match[i]) && !is.na(d$roster_eligibility[i]) && nzchar(d$roster_eligibility[i]))
      append(i,"roster_eligibility_note",paste(d$roster_eligibility[i],d$roster_reason[i]))
    if(!isTRUE(d$roster_match[i]) && nrow(ctx$roster) && d$validation_status[i]=="id_format_valid")
      append(i,"not_found_in_roster","ID not present in optional roster; not an automatic exclusion")
    if(isTRUE(d$roster_match[i])) {
      recorded<-d$roster_completion[i]
      if(!is.na(recorded) && !tolower(recorded) %in% c("done","complete","completed"))
        append(i,"roster_completion_disagreement",paste("Roster:",recorded,"; task completion must be checked independently"))
      else if(is.na(recorded) && !grepl("incomplete",as.character(pre$flow$reason[i])))
        append(i,"roster_completion_unrecorded","Completed task appears in PsyToolkit but roster has no completion status")
    }
  }
  if(!length(records))return(bart55_empty_cases())
  unique(do.call(rbind,records))
}

bart56_roster_coverage <- function(ctx,pre) {
  if(!nrow(ctx$roster))return(data.frame())
  r<-ctx$roster
  r$matching_source_rows <- vapply(r$participant_id,function(id) {
    paste(pre$flow$row_in_source[which(as.character(pre$flow$participant_number)==id)],collapse=",")
  },character(1))
  r$present_in_survey_export <- nzchar(r$matching_source_rows)
  r
}
