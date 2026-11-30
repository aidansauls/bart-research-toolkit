# BART v57.3: supplemental age/identity review checks; independent of survey eligibility.
# Deliberate age refusal (0 or configured legacy code) is NOT a minor/invalid age.
# A reported 1..17 is a REVIEW discrepancy, NOT automatic evidence of ineligibility.

bart573_age_info <- function(raw, cfg, source_row) {
  spec <- cfg$survey$fields$age %||% list()
  col <- as.character(spec$column %||% "")
  if(!nzchar(col) || !col %in% names(raw))
    return(list(state="not_collected",label="Not collected",value=NA_real_))
  entered <- empty_to_na(raw[[col]][source_row])
  if(is.na(entered))return(list(state="missing",label="Missing",value=NA_real_))
  refusals <- as.character(unlist(spec$decline_codes %||% c("0","999")))
  if(entered %in% refusals)
    return(list(state="declined",label="Prefer not to answer (explicit refusal)",value=NA_real_))
  # Older two-step surveys stored a disclosure flag of 1 and years elsewhere.
  value_col <- as.character(spec$conditional_value_column %||% "")
  if(entered==as.character(spec$provided_code %||% "1") && nzchar(value_col) && value_col %in% names(raw)) {
    years <- empty_to_na(raw[[value_col]][source_row])
    if(is.na(years))return(list(state="missing_legacy_years",label="Legacy age field incomplete",value=NA_real_))
    entered<-years
  }
  number <- suppressWarnings(as.numeric(entered))
  if(length(number)!=1L || !is.finite(number) || number!=floor(number))
    return(list(state="invalid",label="Non-numeric or non-integer age",value=NA_real_))
  min_age <- as.numeric(spec$min_age %||% 18)
  max_age <- as.numeric(spec$max_age %||% 125)
  if(number>0 && number<min_age)
    return(list(state="under_minimum",label=paste0(number," years (below ",min_age,")"),value=number))
  if(number>max_age || number<=0)
    return(list(state="invalid",label="Age outside configured range",value=number))
  list(state="valid",label=paste0(number," years"),value=number)
}

bart573_contact_like_id <- function(x, min_digits=10L) {
  x<-as.character(x)
  vapply(x,function(one) {
    if(is.na(one) || !nzchar(trimws(one)))return(FALSE)
    digits<-gsub("[^0-9]","",one)
    # This is a conservative, configurable heuristic, not an identity detector.
    nchar(digits)>=min_digits && nchar(digits)<=15L || grepl("@",one,fixed=TRUE)
  },logical(1))
}

# Private review display only; preserve the entered ID exactly.
# Contact detection and clean-output safeguards are independent.
bart573_safe_id <- function(x) {
  vapply(as.character(x),function(value) {
    if(is.na(value)||!nzchar(trimws(value)))return("(missing)")
    value
  },character(1),USE.NAMES=FALSE)
}

bart573_review_cases <- function(pre,cfg) {
  raw<-pre$raw;flow<-pre$flow
  if(!nrow(raw))return(bart55_empty_cases())
  result<-list()
  add<-function(i,category,detail) {
    result[[length(result)+1L]] <<- data.frame(
      source_row=as.integer(flow$row_in_source[i]),
      participant_number=as.character(flow$participant_number[i]),
      source_uuid=as.character(get_uuid(flow$source_id[i])),
      category=category,detail=detail,default_included=isTRUE(flow$include[i]),
      stringsAsFactors=FALSE)
  }
  for(i in seq_len(nrow(raw))) {
    age<-bart573_age_info(raw,cfg,i)
    if(identical(age$state,"under_minimum"))
      add(i,"age_conflicts_with_18plus_screening",
          paste0("Reported age ",age$value," but 18+ screening may have been affirmed; verify, don't silently exclude"))
    else if(identical(age$state,"invalid") || identical(age$state,"missing_legacy_years"))
      add(i,"age_needs_clarification",age$label)
    if(bart573_contact_like_id(flow$participant_number[i]))
      add(i,"identity_possible_contact_detail",
          "Possible contact information entered instead of participant ID; correct before approval")
  }
  if(!length(result))return(bart55_empty_cases())
  do.call(rbind,result)
}

# Nonexclusive field-of-study summary: counted independently of highest degree.
# One person counts ONCE per unique field, even when the text repeats a field.
# This helper is optional and does not change the main demographic headcounts.
bart573_field_counts <- function(ids, fields, delimiter_regex="[;|]") {
  stopifnot(length(ids)==length(fields))
  group<-list()
  for(i in seq_along(ids)) {
    if(is.na(fields[i]) || !nzchar(trimws(fields[i])))next
    elements<-trimws(unlist(strsplit(as.character(fields[i]),delimiter_regex,perl=TRUE)))
    elements<-unique(elements[nzchar(elements)])
    if(!length(elements))next
    group[[length(group)+1L]]<-data.frame(person=as.character(ids[i]),field=elements,stringsAsFactors=FALSE)
  }
  if(!length(group))return(data.frame(field=character(),n_people=integer()))
  d<-unique(do.call(rbind,group))
  o<-as.data.frame(table(d$field),stringsAsFactors=FALSE)
  names(o)<-c("field","n_people")
  o$n_people<-as.integer(o$n_people)
  o[order(-o$n_people,tolower(o$field)),,drop=FALSE]
}
