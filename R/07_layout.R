# Participant-level layout: configured demographics, then primary, secondary,
# and exploratory outcomes. One row per participant; NEVER append cohort totals
# or p-values to individual records.
source("R/00_common.R")

bart_layout_options <- function(cfg) cfg$processing$column_layout %||% list()

bart_demographic_columns <- function(a,cfg) {
  opt <- bart_layout_options(cfg)
  explicit <- as.character(unlist(opt$demographics %||% character()))
  if(length(explicit))return(intersect(explicit,names(a)))
  # General fallback: pair an optional "other" value with its parent question.
  # names(NULL) is NULL, not a character vector accepted by startsWith().
  # Optional survey mappings may be omitted, null, or empty.
  fields <- as.character(names(cfg$survey$fields))
  others <- as.character(names(cfg$survey$other_fields))
  result <- c("participant_number","assigned_group")
  for(f in fields) {
    result <- c(result,f)
    mates <- others[startsWith(others,paste0(f,"_")) | others==paste0(f,"_other")]
    if(f=="education")mates<-unique(c(mates,others[grepl("^education_",others)]))
    result <- c(result,mates)
  }
  intersect(unique(c(result,others,as.character(names(cfg$processing$keep_additional_fields)))),names(a))
}

bart_metric_families <- function(cfg) {
  opts <- bart_layout_options(cfg)
  primary <- vapply(Filter(function(o)truth(o$primary),cfg$analysis$outcomes),function(o)as.character(o$name),character(1))
  secondary <- vapply(Filter(function(o)!truth(o$primary),cfg$analysis$outcomes),function(o)as.character(o$name),character(1))
  # Additional metrics can be configured, and are grouped after confirmatory outcomes.
  extra <- as.character(unlist(opts$exploratory_metrics %||% c("intended_median","adjusted_actual_mean","decision_ms_mean","explosion_rate")))
  c(primary,secondary,extra)
}

bart_order_analyzed <- function(a,cfg) {
  if(!is.data.frame(a) || !ncol(a))return(a)
  layout <- bart_layout_options(cfg)
  conds <- as.character(unlist(cfg$experiment$design$condition_names))
  ctr <- vapply(cfg$analysis$contrasts,function(z)as.character(z$name),character(1))
  prefixes <- as.character(unlist(layout$outcome_prefixes %||% c(conds,"period1","period2","overall",ctr,"period2_minus_period1")))
  prefixes <- unique(c(prefixes,conds,ctr,"overall","period1","period2","period2_minus_period1"))
  ordered <- bart_demographic_columns(a,cfg)
  metrics <- unique(bart_metric_families(cfg))
  for(metric in metrics) {
    companions <- as.character(unlist((layout$metric_companions %||% list())[[metric]] %||% character()))
    for(prefix in prefixes)for(m in unique(c(metric,companions))) {
      canonical <- paste0(prefix,"_",m)
      if(canonical %in% names(a)) {
        ordered <- c(ordered,canonical)
        native <- paste0("native_",canonical)
        if(native %in% names(a))ordered<-c(ordered,native)
      }
    }
  }
  # Any unconfigured outcome columns are preserved, not silently deleted.
  ordered <- unique(c(ordered,names(a)))
  a[,ordered,drop=FALSE]
}

# A native reference is the *actual raw exported cell*; it is never synthesized
# from R scores and must remain NA when an older PsyToolkit version did not save it.
# The canonical field name always contains the independently recomputed R value.
bart_attach_native_references <- function(a,raw,flow,cfg) {
  layout<-bart_layout_options(cfg)
  if(!truth(layout$show_native_next_to_calculated %||% FALSE) || !nrow(a))return(a)
  original_rows<-flow$row_in_source[flow$include]
  names_by_row<-flow$participant_number[flow$include]
  lookup<-match(a$participant_number,names_by_row)
  if(anyNA(lookup))stop("Native reference participant match failure")
  original_rows<-original_rows[lookup]
  target<-intersect(setdiff(names(a),c("participant_number","assigned_group")),names(raw))
  target<-target[grepl("^(?:[[:alnum:]]+_)?(?:intended|actual|exploded|explosion|earned)|^(?:period[12]|overall|period2_minus_period1|red_minus_gray)_",target,perl=TRUE)]
  target<-target[vapply(target,function(k)is.numeric(a[[k]]) || all(is.na(a[[k]])),logical(1))]
  # Only native numeric outcomes qualify; survey responses cannot be duplicated here.
  if(truth(layout$omit_fully_missing_native %||% TRUE))
    target<-target[vapply(target,function(k)any(!is.na(empty_to_na(raw[[k]][original_rows]))),logical(1))]
  for(k in target) {
    nk<-paste0("native_",k)
    if(!nk %in% names(a))a[[nk]]<-as_num(raw[[k]][original_rows])
  }
  a
}

bart_dictionary <- function(a,cfg) {
  if(!ncol(a))return(data.frame())
  demo<-bart_demographic_columns(a,cfg)
  explain<-function(x) {
    if(x=="participant_number")return("Study participant ID (not the PsyToolkit file UUID)")
    if(x=="assigned_group")return("Assigned order or between-participant experimental condition")
    if(startsWith(x,"native_"))return("ORIGINAL value in the native export; NA if absent; compare with adjacent R-calculated field")
    if(x %in% demo)return("Decoded survey response; explicit refusals are preserved")
    if(grepl("_earned_cents$",x))return("Simulated earnings in exact integer cents; additive across balloons")
    if(grepl("_earned_dollars$",x))return("Simulated earnings in dollars; additive across balloons")
    if(grepl("_exploded_count$",x))return("Total count of burst balloons in this participant's condition/period")
    if(grepl("_explosion_rate$",x))return("Fraction of this participant's balloons that burst")
    if(grepl("_intended_mean$",x))return("Arithmetic mean of intended targets in pumps per balloon")
    if(grepl("_actual_mean$",x))return("Arithmetic mean of completed pumps per balloon")
    if(grepl("_intended_sd$",x))return("Sample standard deviation of targets; n-1 denominator")
    if(grepl("_decision_ms_mean$",x))return("Mean logged decision time in milliseconds")
    "R-reconstructed participant-level outcome; see SCORING_FORMULAS.txt"
  }
  data.frame(column=names(a),section=ifelse(names(a)%in%demo,"Demographics / identifiers",ifelse(startsWith(names(a),"native_"),"Original native values","BART calculated outcomes")),meaning=vapply(names(a),explain,character(1)),stringsAsFactors=FALSE)
}
