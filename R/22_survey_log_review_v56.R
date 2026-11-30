# v56 supplementary verification of PsyToolkit survey question-level records.
# Pure evidence: differences are review flags, never silent replacements/exclusions.
source("R/00_common.R")

bart56_read_survey_log <- function(src) {
  if(is.null(src$zip))return(data.frame())
  entries<-utils::unzip(src$zip,list=TRUE)$Name
  paths<-entries[grepl("(^|/)survey_data/s\\.[[:xdigit:]-]+\\.txt$",entries,ignore.case=TRUE)]
  result<-list()
  for(path in paths) {
    uid<-get_uuid(path)
    if(is.na(uid))next
    con<-unz(src$zip,path,"r")
    lines<-tryCatch(readLines(con,warn=FALSE),finally=close(con))
    current<-NULL;response<-NA_character_;type<-NA_character_;duration<-NA_real_
    pending_duration<-NA_real_
    flush<-function() {
      if(is.null(current))return(NULL)
      result[[length(result)+1L]] <<- data.frame(uuid=uid,source_file=path,field=current,
        response=response,response_type=type,question_duration_ms=duration,stringsAsFactors=FALSE)
    }
    for(line in lines) {
      if(startsWith(line,"T: ")) {
        tval<-as_num(sub("^T: ","",line))
        if(!is.null(current) && is.na(response))duration<-tval
        else pending_duration<-tval
      }
      if(startsWith(line,"l: ")) {
        flush();current<-trimws(sub("^l: ","",line));response<-NA_character_;type<-NA_character_
        duration<-pending_duration;pending_duration<-NA_real_
      } else if(!is.null(current) && startsWith(line,"a: ")) {
        response<-sub("^a: ","",line)
      } else if(!is.null(current) && startsWith(line,"t: ")) {
        type<-sub("^t: ","",line)
      }
    }
    flush()
  }
  if(!length(result))return(data.frame())
  do.call(rbind,result)
}

bart56_survey_log_comparison <- function(src,pre) {
  logs<-bart56_read_survey_log(src)
  if(!nrow(logs))return(data.frame())
  raw<-pre$raw;uuids<-get_uuid(pre$flow$source_id)
  logs$source_row<-match(logs$uuid,uuids)
  comparable<-which(!is.na(logs$source_row) & logs$field %in% names(raw) & !is.na(logs$response))
  if(!length(comparable))return(data.frame())
  d<-logs[comparable,,drop=FALSE]
  d$survey_export_value<-vapply(seq_len(nrow(d)),function(j) {
    as.character(raw[[d$field[j]]][d$source_row[j]])
  },character(1))
  # Exact text values can differ in capitalization/punctuation, so keep both versions.
  d$exact_match <- trimws(as.character(d$response))==trimws(as.character(d$survey_export_value))
  d$exact_match[is.na(d$survey_export_value)]<-NA
  d
}
