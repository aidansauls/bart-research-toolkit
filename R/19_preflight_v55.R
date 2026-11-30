# v55 preflight: source-row-specific, resumable, blinded review BEFORE statistical analysis.
# No participant records or raw files are deleted or modified by this module.
source("R/00_common.R")
source("R/20_identity_v56.R")
source("R/22_survey_log_review_v56.R")
source("R/23_guided_review_v57.R")
source("R/26_review_age_contact_v57_3.R")
source("R/27_balloon_inspection_v57_4.R")
source("R/28_review_sensitivity_v57_5.R")
source("R/29_consolidated_v58_16.R")

bart55_review_options <- function(profile) {
  p <- file.path(profile,"preflight.yml")
  x <- if(file.exists(p)) yaml::read_yaml(p) else list()
  x %||% list()
}
bart55_text_options <- function(profile) {
  p <- file.path(profile,"free_text.yml")
  x <- if(file.exists(p)) yaml::read_yaml(p) else list()
  x %||% list()
}
bart55_signature <- function(profile) {
  f <- file.path(profile,paste0(c("experiment","survey","processing","preflight","free_text","identity","review_flow"),".yml"))
  f <- f[file.exists(f)]
  process_file <- file.path(profile,"processing.yml")
  if(file.exists(process_file)) {
    pc <- yaml::read_yaml(process_file)
    manual <- as.character(pc$manual_exclusion_file %||% "")
    if(length(manual)==1L && nzchar(manual) && file.exists(manual))f<-c(f,manual)
  }
  # Optional external roster is a review evidence source: changing it invalidates approval.
  opt <- bart56_options(profile)
  if(truth(opt$enabled %||% FALSE)) {
    rp <- as.character(opt$experimenter_roster$path %||% "")
    if(nzchar(rp) && file.exists(rp))f<-c(f,rp)
  }
  paste(paste(normalizePath(f,winslash="/",mustWork=TRUE),unname(tools::md5sum(f)),sep="="),collapse="|")
}
bart55_header <- function(d) { if(!is.data.frame(d))stop("Expected data frame"); d }
bart55_empty_cases <- function() data.frame(source_row=integer(),participant_number=character(),source_uuid=character(),
  category=character(),detail=character(),default_included=logical(),stringsAsFactors=FALSE)

bart55_build_cases <- function(pre,cfg,opts) {
  f <- pre$flow; raw <- pre$raw; n <- nrow(f); rows <- list()
  append_case <- function(i,category,detail) {
    rows[[length(rows)+1L]] <<- data.frame(source_row=f$row_in_source[i],
      participant_number=as.character(f$participant_number[i]),
      source_uuid=as.character(get_uuid(f$source_id[i])),category=category,
      detail=as.character(detail),default_included=isTRUE(f$include[i]),stringsAsFactors=FALSE)
  }
  for(i in seq_len(n)) {
    codes <- strsplit(as.character(f$reason[i]),";",fixed=TRUE)[[1]]
    codes <- codes[nzchar(codes)]
    for(k in codes)append_case(i,k,paste("Preprocessing rule:",k))
  }
  if(exists("bart47_timing_review",mode="function")) {
    t <- bart47_timing_review(pre,cfg)
    if(nrow(t)) for(j in seq_len(nrow(t))) {
      code <- as.character(t$review_reason[j]);
      if(!grepl("sustained_very_(fast|slow)",code))next
      i <- match(t$row_in_source[j],f$row_in_source)
      if(!is.na(i))append_case(i,"response_timing",paste(code,"median_ms",t$median_decision_ms[j],
        "valid_n",t$n_valid_decisions[j]))
    }
  }
  if(exists("bart47_behavior_review",mode="function")) {
    b <- bart47_behavior_review(pre,cfg)
    if(nrow(b)) for(j in seq_len(nrow(b))) {
      if(as.character(b$review_reason[j])!="repeated_constant_target")next
      i <- which(f$participant_number==as.character(b$participant_number[j]))
      for(q in i)append_case(q,"repeated_targets",paste("dominant_fraction",b$dominant_target_fraction[j]))
    }
  }
  # Optional age-entry QC: an explicitly supplied but invalid number is a review flag,
  # whereas a coded refusal or an unanswered optional field is not.
  age <- cfg$survey$fields$age
  if(!is.null(age) && !is.null(age$column) && age$column %in% names(raw)) {
    original <- empty_to_na(raw[[age$column]])
    decoded <- resolve_conditional_response(raw,age)
    refusal <- as.character(unlist(age$decline_codes %||% character()))
    bad <- which(!is.na(original) & !original %in% refusal & is.na(decoded))
    for(i in bad)append_case(i,"invalid_optional_age",paste("Age entry not interpretable:",original[i]))
  }
  if(!length(rows))return(bart55_empty_cases())
  unique(do.call(rbind,rows))
}

bart55_text_classify <- function(raw,flow,profile) {
  opt <- bart55_text_options(profile)
  specs <- opt$fields %||% list()
  ans <- list()
  if(!length(specs))return(data.frame(source_row=integer(),participant_number=character(),field=character(),
    raw_response=character(),suggested_category=character(),status=character(),reviewed_category=character(),stringsAsFactors=FALSE))
  for(field in names(specs)) {
    spec <- specs[[field]]; src <- as.character(spec$source_column %||% field)
    if(!src %in% names(raw))next
    original <- empty_to_na(raw[[src]])
    catmap <- spec$categories %||% list(); exact <- spec$exact_matches %||% list()
    for(i in which(!is.na(original))) {
      str <- tolower(trimws(original[i])); proposed <- character()
      for(category in names(exact)) if(str %in% tolower(as.character(unlist(exact[[category]])))) proposed<-c(proposed,category)
      matched_exact <- length(proposed)>0
      if(!matched_exact) for(category in names(catmap)) {
        pats <- as.character(unlist(catmap[[category]]))
        if(any(vapply(pats,function(p)grepl(p,str,ignore.case=TRUE,perl=TRUE),logical(1))))proposed<-c(proposed,category)
      }
      proposed<-unique(proposed)
      status<-if(length(proposed)==0)"unclassified" else if(length(proposed)>1)"ambiguous" else if(matched_exact)"exact" else "suggested"
      ans[[length(ans)+1L]]<-data.frame(source_row=flow$row_in_source[i],participant_number=flow$participant_number[i],
        field=field,raw_response=original[i],suggested_category=paste(proposed,collapse=" | "),
        status=status,reviewed_category=if(status=="exact")proposed[1] else "",stringsAsFactors=FALSE)
    }
  }
  if(length(ans))do.call(rbind,ans) else data.frame(source_row=integer(),participant_number=character(),field=character(),
    raw_response=character(),suggested_category=character(),status=character(),reviewed_category=character(),stringsAsFactors=FALSE)
}

bart55_compute_verification <- function(pre,cfg) {
  # This worksheet reconstructs ALL verifiable complete sessions, including excluded ones.
  # Unique temporary row keys prevent repeated participant numbers from being collapsed.
  raw <- pre$raw
  if(cfg$experiment$source$format=="long") {
    # Long-form source data require all trial rows, not the deduplicated survey table.
    # The accepted subset remains independently scored in the main pipeline.
    all_trials <- make_long(pre$all_original_data %||% pre$raw,cfg)
  } else {
    all_trials <- make_long(raw,cfg)
    all_trials <- recover_trials_from_logs(all_trials,raw,pre$logs,cfg)$trials
  }
  if(!nrow(all_trials))return(list(trials=data.frame(),comparisons=data.frame(),summary_checks=data.frame()))
  all_trials$source_row <- as.integer(all_trials$source_row)
  all_trials$participant_number <- paste0("__row_",all_trials$source_row)
  d <- cfg$experiment$design
  goodrows <- integer()
  expected <- as.integer(d$trials_per_condition)
  for(i in seq_len(nrow(raw))) {
    z<-all_trials[all_trials$source_row==i,,drop=FALSE]
    if(!nrow(z) || any(!is.finite(z$response)))next
    if(anyDuplicated(z[,c("condition","trial"),drop=FALSE]))next
    tab<-table(z$condition)
    if(length(tab)!=(if(d$type=="between") 1L else length(unlist(d$condition_names))))next
    if(any(as.integer(tab)!=expected))next
    if(any(z$response<d$min_target | z$response>d$max_target))next
    goodrows<-c(goodrows,i)
  }
  usable <- all_trials[all_trials$source_row %in% goodrows,,drop=FALSE]
  if(!nrow(usable))return(list(trials=all_trials,comparisons=data.frame(),summary_checks=data.frame()))
  m <- cfg$experiment$mechanics
  # For reconstructable intended-pump studies, regenerate the payouts and bursts
  # from thresholds and responses, independently of native/logged outcomes.
  if(identical(m$response_type,"intended") && !identical(m$threshold_source,"none") &&
     truth(m$threshold_triggers_burst)) {
    usable$reported_exploded <- NA_real_
    usable$reported_earned_cents <- NA_real_
  }
  scored_pack <- tryCatch(score_balloons(list(trials=usable),cfg),
                     error=function(e) { warning("Verification scoring could not run: ",conditionMessage(e));NULL })
  if(is.null(scored_pack) || !nrow(scored_pack$trials))return(list(trials=all_trials,comparisons=data.frame(),summary_checks=data.frame()))
  scored <- scored_pack$trials
  # Restore recorded values solely for independent cross-checks. Scoring itself
  # already ran without trusting these fields.
  ref_index <- match(paste(scored$source_row,scored$condition,scored$trial,sep="|"),
                     paste(all_trials$source_row,all_trials$condition,all_trials$trial,sep="|"))
  for(field in c("reported_exploded","reported_earned_cents"))
    if(field %in% names(all_trials))scored[[field]]<-all_trials[[field]][ref_index]
  scored$original_participant_number <- as.character(pre$flow$participant_number[scored$source_row])
  # Independent expected payouts: DO NOT compare reported earnings to score_balloons()
  # earned_cents, because that field intentionally prefers reported/native values.
  scored$expected_exploded <- ifelse(is.finite(scored$threshold) & truth(m$threshold_triggers_burst),
    as.integer(scored$response>=scored$threshold),scored$exploded)
  scored$expected_earned_cents <- ifelse(is.finite(scored$expected_exploded),
    ifelse(scored$expected_exploded==1,as_num(m$burst_payout_cents),
      scored$actual_pumps*as_num(m$cents_per_pump)),NA_real_)
  scored$expected_bank_after_cents <- ave(scored$expected_earned_cents,scored$source_row,
    FUN=function(x)cumsum(x))
  for(nm in c("reported_exploded","reported_earned_cents")) if(nm %in% names(scored)) {
    expected_col <- if(nm=="reported_exploded")"expected_exploded" else "expected_earned_cents"
    scored[[paste0("verify_",nm)]] <- ifelse(is.finite(scored[[nm]]) & is.finite(scored[[expected_col]]),
      abs(scored[[nm]]-scored[[expected_col]])<1e-8,NA)
  }
  # Independently compare logged bank / burst / actual pumps / thresholds as well.
  if(is.data.frame(pre$logs) && nrow(pre$logs)) {
    from_uuid <- get_uuid(pre$flow$source_id[scored$source_row])
    log_key <- paste(pre$logs$uuid,pre$logs$condition,pre$logs$trial,sep="|")
    scored_key <- paste(from_uuid,scored$condition,scored$trial,sep="|")
    mi <- match(scored_key,log_key)
    checks_log <- list(total_bank_after_cents="expected_bank_after_cents",
                       actual_pumps="actual_pumps",threshold_pump="threshold",
                       burst_flag="expected_exploded",earned_cents="expected_earned_cents")
    for(srcname in names(checks_log)) if(srcname %in% names(pre$logs)) {
       recorded <- as_num(pre$logs[[srcname]][mi])
       scored[[paste0("logged_",srcname)]] <- recorded
       scored[[paste0("verify_logged_",srcname)]] <- ifelse(is.finite(recorded),
           abs(recorded-scored[[checks_log[[srcname]]]])<=1e-8,NA)
    }
  }
  scored$participant_number <- scored$original_participant_number
  checks <- list()
  for(field in c("reported_exploded","reported_earned_cents")) {
    if(!field %in% names(scored))next
    guess <- if(field=="reported_exploded")"expected_exploded" else "expected_earned_cents"
    keep <- which(is.finite(scored[[field]]))
    if(length(keep))checks[[length(checks)+1L]] <- data.frame(source_row=scored$source_row[keep],
      participant_number=scored$participant_number[keep],condition=scored$condition[keep],trial=scored$trial[keep],
      field=field,recorded=scored[[field]][keep],calculated=scored[[guess]][keep],
      matches=abs(scored[[field]][keep]-scored[[guess]][keep])<1e-8,stringsAsFactors=FALSE)
  }
  if(is.data.frame(pre$logs) && nrow(pre$logs)) {
    map <- c(total_bank_after_cents="expected_bank_after_cents",actual_pumps="actual_pumps",
             threshold_pump="threshold",burst_flag="expected_exploded",earned_cents="expected_earned_cents")
    for(field in names(map)) {
      logged <- paste0("logged_",field)
      if(!logged %in% names(scored))next
      keep <- which(is.finite(scored[[logged]]))
      if(length(keep))checks[[length(checks)+1L]] <- data.frame(source_row=scored$source_row[keep],
        participant_number=scored$participant_number[keep],condition=scored$condition[keep],trial=scored$trial[keep],
        field=paste0("log_",field),recorded=scored[[logged]][keep],
        calculated=scored[[map[[field]]]][keep],
        matches=abs(scored[[logged]][keep]-scored[[map[[field]]]][keep])<=1e-8,stringsAsFactors=FALSE)
    }
  }
  native_checks <- list()
  sums <- scored_pack$summary
  if(nrow(sums))for(i in seq_len(nrow(sums))) {
    rownum <- as.integer(sub("^__row_","",as.character(sums$participant_number[i])))
    if(!is.finite(rownum)||rownum<1||rownum>nrow(raw))next
    for(field in intersect(names(sums),names(raw))) {
      if(field=="participant_number")next
      expected <- as_num(sums[[field]][i]);text <- empty_to_na(raw[[field]][rownum])
      actual <- as_num(text)
      status <- if(is.na(text))"native_missing" else if(!is.finite(actual))"native_nonnumeric" else
        if(is.finite(expected) && abs(actual-expected)<=1e-8)"matched" else "different"
      native_checks[[length(native_checks)+1L]] <- data.frame(source_row=rownum,participant_number=pre$flow$participant_number[rownum],
        field=field,native_value=as.character(text),recomputed_value=expected,status=status,stringsAsFactors=FALSE)
    }
  }
  list(trials=scored,comparisons=if(length(checks))do.call(rbind,checks) else data.frame(),
       summary_checks=if(length(native_checks))do.call(rbind,native_checks) else data.frame())
}

bart55_export_pair <- function(d,stem,folder) {
  if(!is.data.frame(d))return(invisible(NULL))
  if(ncol(d)==0L)d<-data.frame(status="No applicable rows",stringsAsFactors=FALSE)
  set_dir(folder);write_csv(d,file.path(folder,paste0(stem,".csv")))
  writexl::write_xlsx(setNames(list(d),substr(stem,1,31)),file.path(folder,paste0(stem,".xlsx")))
  invisible(TRUE)
}

bart55_select_rows <- function(answer,flow,permitted=seq_len(nrow(flow))) {
  s<-trimws(answer)
  if(!nzchar(s)||tolower(s)%in%c("none","back"))return(integer())
  if(tolower(s)=="all")return(as.integer(permitted))
  parts<-trimws(strsplit(s,",",fixed=TRUE)[[1]]);out<-integer()
  for(t in parts) {
    if(grepl("^[0-9]+-[0-9]+$",t)) {
      ab<-as.integer(strsplit(t,"-",fixed=TRUE)[[1]])
      if(ab[2]<ab[1] || ab[2]-ab[1]>nrow(flow))stop("Invalid row range: ",t)
      found<-seq.int(ab[1],ab[2])
    } else if(grepl("^[0-9]+$",t)) found<-as.integer(t)
    else {
      found<-which(tolower(flow$participant_number)==tolower(t))
      if(length(found)>1)stop("ID ",t," is duplicated; select specific source row numbers")
      if(!length(found))stop("Unknown participant ID: ",t)
    }
    if(any(!found %in% permitted))stop("Selection outside available source rows: ",t)
    out<-c(out,found)
  }
  unique(out)
}

bart55_hard_reasons <- function(reasons,opts) {
  hard <- as.character(unlist(opts$non_overridable_reasons %||% c(
    "incomplete_trials","incomplete_or_invalid_trials","missing_participant_number",
    "missing_or_unknown_group","native_log_disagreement","log_threshold_conflict",
    "independent_mechanics_disagreement","identity_missing","identity_invalid_format")))
  a <- strsplit(reasons,";",fixed=TRUE)[[1]]
  a[nzchar(a) & (a %in% c(hard,"identity_missing","identity_invalid_format") | grepl("^eligibility_",a))]
}

bart55_apply_decisions <- function(pre,cfg,decisions,opts,cli_exclude="") {
  if(!is.null(opts$identity_context) && isTRUE(opts$identity_context$enabled))
    pre<-bart56_apply_assignments(pre,opts$identity_context,
       opts$identity_assignments %||% bart56_empty_assignments(),cfg)
  flow<-pre$flow
  if(nrow(decisions)) for(j in seq_len(nrow(decisions))) {
    i<-as.integer(decisions$source_row[j]);if(is.na(i)||i<1||i>nrow(flow))stop("Invalid decision source row")
    act<-as.character(decisions$action[j])
    if(act=="exclude") {
      flow$include[i]<-FALSE
      flow$reason[i]<-paste(c(strsplit(flow$reason[i],";",fixed=TRUE)[[1]],"researcher_exclusion"),collapse=";")
    }
    if(act=="include") {
      h<-bart55_hard_reasons(flow$reason[i],opts)
      if(length(h))stop("Cannot include row ",i,". Hard QC failures: ",paste(h,collapse=","))
      cur<-strsplit(flow$reason[i],";",fixed=TRUE)[[1]]
      soft<-as.character(unlist(opts$override_allowed_reasons %||% c("color_recall_review","duplicate_completed_participant_number")))
      if(!is.null(opts$identity_context) && isTRUE(opts$identity_context$enabled))
        soft<-unique(c(soft,"identity_duplicate"))
      unsafe<-setdiff(cur[nzchar(cur)],c(soft,"manual_exclusion"))
      if(length(unsafe))stop("Row ",i," has non-overridable exclusion reasons: ",paste(unsafe,collapse=","))
      if(!nzchar(trimws(as.character(decisions$justification[j]))))stop("Include override requires a justification for row ",i)
      flow$include[i]<-TRUE;flow$reason[i]<-""
    }
  }
  # A person may not have two simultaneously included source rows.
  ids<-flow$participant_number[flow$include]
  if(anyNA(ids)||anyDuplicated(ids))stop("Approved cohort contains duplicate/missing participant numbers. Choose only one session per ID.")
  kept<-which(flow$include)
  raw<-pre$raw
  pre$flow<-flow
  pre$processed<-if(length(kept))clean_survey(raw[kept,,drop=FALSE],cfg) else data.frame(participant_number=character())
  if(length(kept)) {
    full <- make_long(if(cfg$experiment$source$format=="long")pre$all_original_data else raw,cfg)
    full <- recover_trials_from_logs(full,raw,pre$logs,cfg)$trials
    full<-full[full$source_row %in% kept,,drop=FALSE]
    full$participant_number<-as.character(flow$participant_number[full$source_row])
    full <- full[order(full$participant_number,ifelse(is.na(full$period),1,full$period),full$trial),,drop=FALSE]
    pre$trials<-full
  } else pre$trials<-pre$trials[FALSE,,drop=FALSE]
  pre$review<-raw[!flow$include,,drop=FALSE]
  if(nrow(pre$review)) {
    pre$review$review_reason<-flow$reason[!flow$include]
    pre$review$row_in_source<-flow$row_in_source[!flow$include]
  }
  if(is.data.frame(pre$source_audit) && nrow(pre$source_audit))pre$source_audit$include<-flow$include
  pre
}

# Rscript's stdin() refers to its script input, NOT process standard input.
# Read the literal "stdin" connection so interactive BAT/console input works.
# The same function also supports redirected input in regression/probe runs.
bart55_prompt <- function(message) {
  cat(message);flush(stdout())
  answer <- readLines(con="stdin",n=1L,warn=FALSE)
  if(!length(answer))stop("No terminal input available. Start this review from an interactive console (RunCurrentPreflight.bat / Preflight.bat); automatic approval is NOT assumed.",call.=FALSE)
  trimws(answer[1])
}

bart55_review_terminal <- function(flow,cases,codings,decisions,opts,save_draft) {
  identity_assignments <- opts$identity_assignments %||% bart56_empty_assignments()
  sensitivity_flags <- opts$sensitivity_flags %||% bart56_empty_sensitivity()
  cat("\n==== BART RESEARCH PREFLIGHT / BLINDED REVIEW ===\n")
  cat("Source rows:",nrow(flow),"| Proposed included:",sum(flow$include),"| Excluded:",sum(!flow$include),"\n")
  if(nrow(cases))print(as.data.frame(table(cases$category)),row.names=FALSE)
  cat("This step NEVER deletes source records. Changes are saved and can be resumed.\n")
  gr <- opts$cfg$experiment$source$order_column
  if(!is.null(gr) && gr %in% names(opts$source_raw)) {
    cat("Group/order codes:\n")
    print(table(as.character(opts$source_raw[[gr]]),useNA="ifany"))
  }
  col <- as.character(opts$color_response_column %||% "color_recognition")
  if(truth(opts$show_color_responses_at_start %||% TRUE) && col %in% names(opts$source_raw)) {
    r <- empty_to_na(opts$source_raw[[col]])
    cat("\nCOLOR RESPONSES (source row -> response; blank separately counted):\n")
    for(i in which(!is.na(r)))cat(sprintf("  %d (%s): %s\n",i,flow$participant_number[i],r[i]))
    cat("Missing color answers:",sum(is.na(r)),"\n")
  }
  repeat {
    cat("\n[1] Flagged cases  [2] Color responses  [3] Mark include/exclude rows\n")
    cat("[4] Free-text coding  [5] Proposed cohort  [6] Approve + continue\n")
    cat("[7] Reconcile IDs  [8] Inspect roster  [9] Sensitivity-only flag  [0] Exit\n")
    ans<-bart55_prompt("Selection: ")
    if(ans=="0") {save_draft(decisions,codings,identity_assignments,sensitivity_flags);stop("Preflight cancelled. No analysis was run.",call.=FALSE)}
    if(ans=="1") {
      if(!nrow(cases))cat("No flagged cases.\n") else print(cases[,c("source_row","participant_number","category","detail"),drop=FALSE],row.names=FALSE)
    } else if(ans=="2") {
      col <- opts$color_response_column %||% "color_recognition"
      if(col %in% names(opts$source_raw)) {
        subset<-data.frame(source_row=flow$row_in_source,participant_number=flow$participant_number,
                           response=empty_to_na(opts$source_raw[[col]]),stringsAsFactors=FALSE)
        print(subset[!is.na(subset$response),,drop=FALSE],row.names=FALSE)
      } else cat("No configured color-response field available.\n")
    } else if(ans=="3") {
      cat("Use source ROW numbers (e.g. 2,5-7), participant ID if unique, or 'all'.\n")
      selection<-bart55_prompt("Rows/IDs (blank to cancel): ")
      selected<-tryCatch(bart55_select_rows(selection,flow),error=function(e){cat("Invalid selection:",conditionMessage(e),"\n");integer()})
      if(!length(selected))next
      cat("Selected:",paste(selected,collapse=","),"\n")
      what<-tolower(bart55_prompt("Action: [E]xclude / [I]nclude / [D]efault / cancel: "))
      if(!what %in% c("e","i","d"))next
      justification<-if(what=="d")"" else bart55_prompt("Reason/comment (required for inclusion overrides): ")
      if(what=="i"&&!nzchar(justification)){cat("Inclusion override needs a reason.\n");next}
      for(i in selected) {
        if(what=="i"){
          hard<-bart55_hard_reasons(flow$reason[i],opts)
          if(length(hard)){cat("BLOCKED row",i,"hard rule:",paste(hard,collapse=","),"\n");next}
        }
        decisions<-decisions[decisions$source_row!=i,,drop=FALSE]
        if(what!="d") decisions<-rbind(decisions,data.frame(source_row=i,action=if(what=="i")"include" else "exclude",
          justification=justification,reviewed_at=format(Sys.time(),"%Y-%m-%d %H:%M:%S %z"),stringsAsFactors=FALSE))
      }
      save_draft(decisions,codings,identity_assignments,sensitivity_flags)
    } else if(ans=="4") {
      if(!nrow(codings)){cat("No configured free-text fields with entries.\n");next}
      print(codings[,c("source_row","participant_number","field","raw_response","suggested_category","status","reviewed_category"),drop=FALSE],row.names=FALSE)
      key<-bart55_prompt("Enter source row to recode, or blank to return: ")
      if(!nzchar(key))next
      idx<-which(codings$source_row==suppressWarnings(as.integer(key)))
      if(!length(idx)){cat("No free text on that source row.\n");next}
      for(j in idx) {
        cat("Field",codings$field[j],"original:",codings$raw_response[j],"\n")
        label<-bart55_prompt("Category (blank leaves unchanged; 'skip' clears): ")
        if(nzchar(label))codings$reviewed_category[j]<-if(tolower(label)=="skip")"" else label
      }
      save_draft(decisions,codings,identity_assignments,sensitivity_flags)
    } else if(ans=="5") {
      opts$identity_assignments<-identity_assignments
      proposal<-tryCatch(bart55_apply_decisions(opts$pre,opts$cfg,decisions,opts),error=function(e)e)
      if(inherits(proposal,"error"))cat("Approval check:",conditionMessage(proposal),"\n")
      else {
        cat("Proposed included:",sum(proposal$flow$include),"excluded:",sum(!proposal$flow$include),"\n")
        print(proposal$flow[,c("row_in_source","participant_number","include","reason"),drop=FALSE],row.names=FALSE)
      }
    } else if(ans=="6") {
      opts$identity_assignments<-identity_assignments
      proposed<-tryCatch(bart55_apply_decisions(opts$pre,opts$cfg,decisions,opts),error=function(e)e)
      if(inherits(proposed,"error")){cat("NOT APPROVED:",conditionMessage(proposed),"\n");next}
      cat("\nFINAL proposed cohort:",sum(proposed$flow$include),"included /",nrow(flow),"source rows.\n")
      cat("Unresolved hard-excluded rows remain excluded. Flags alone are not proof of invalid behavior.\n")
      confirmation<-bart55_prompt("Type APPROVE to certify these decisions (anything else returns): ")
      if(identical(confirmation,"APPROVE"))return(list(decisions=decisions,codings=codings,
        identity_assignments=identity_assignments,sensitivity_flags=sensitivity_flags,pre=proposed))
    } else if(ans=="7") {
      ctx<-opts$identity_context
      if(is.null(ctx) || !isTRUE(ctx$enabled)) {cat("Identity reconciliation not enabled for this profile.\n");next}
      current<-bart56_apply_assignments(opts$pre,ctx,identity_assignments,opts$cfg)
      display<-bart56_identity_table(ctx,current,identity_assignments)
      cols<-c("source_row","original_participant_id","confirmed_participant_id",
        "original_researcher_id","confirmed_researcher_id","roster_researcher_id","validation_status")
      print(display[,cols,drop=FALSE],row.names=FALSE)
      selection<-bart55_prompt("Source ROW to reconcile (blank returns): ")
      if(!nzchar(selection))next
      i<-suppressWarnings(as.integer(selection))
      if(is.na(i) || !i %in% current$flow$row_in_source) {cat("Unknown source row.\n");next}
      j<-match(i,current$flow$row_in_source)
      cat("Session:",display$session_key[j]," | Original:",display$original_participant_id[j],"\n")
      cat("Roster: ",display$roster_researcher_id[j]," | ",display$roster_completion[j],
        " | ",display$roster_eligibility[j],"\n",sep="")
      # Candidate numbers are evidence for reviewer, NEVER inferred assignments.
      if(nrow(ctx$roster) && !is.na(display$original_researcher_id[j])) {
        researcher_key<-bart56_normalize_researcher(display$original_researcher_id[j])
        candidate_rows<-which(!is.na(bart56_normalize_researcher(ctx$roster$researcher_id)) &
                              bart56_normalize_researcher(ctx$roster$researcher_id)==researcher_key)
        if(length(candidate_rows)) {
          possible<-ctx$roster[candidate_rows,c("participant_id","completion","eligibility","reason"),drop=FALSE]
          active_ids<-as.character(current$flow$participant_number)
          possible$already_claimed_by_row<-vapply(possible$participant_id,function(k)
            paste(current$flow$row_in_source[which(active_ids==k)],collapse=","),character(1))
          cat("Roster candidates for these researcher initials (NO automatic assignment):\n")
          print(possible,row.names=FALSE)
        }
      }
      new_id<-bart55_prompt("Confirmed participant ID (blank keeps current; RESET clears correction): ")
      if(toupper(new_id)=="RESET") {
        identity_assignments<-identity_assignments[identity_assignments$source_row!=i,,drop=FALSE]
        save_draft(decisions,codings,identity_assignments,sensitivity_flags);next
      }
      new_researcher<-bart55_prompt("Confirmed researcher ID (blank keeps current): ")
      if(!nzchar(new_id) && !nzchar(new_researcher)) {cat("No changes.\n");next}
      if(nzchar(new_id) && !grepl(ctx$regex,new_id,perl=TRUE)) {
        cat("ID does not match configured naming rule:",ctx$regex,"\n");next
      }
      why<-bart55_prompt("Evidence / reason (required): ")
      if(!nzchar(why)) {cat("No correction saved without a reason.\n");next}
      identity_assignments<-identity_assignments[identity_assignments$source_row!=i,,drop=FALSE]
      identity_assignments<-rbind(identity_assignments,data.frame(source_row=i,
        confirmed_participant_id=new_id,confirmed_researcher_id=new_researcher,
        justification=why,reviewed_at=format(Sys.time(),"%Y-%m-%d %H:%M:%S %z"),stringsAsFactors=FALSE))
      opts$identity_assignments<-identity_assignments
      flow<-bart56_apply_assignments(opts$pre,ctx,identity_assignments,opts$cfg)$flow
      cat("Saved correction for source row",i,"(original export unchanged).\n")
      save_draft(decisions,codings,identity_assignments,sensitivity_flags)
    } else if(ans=="8") {
      ctx<-opts$identity_context
      if(is.null(ctx) || !nrow(ctx$roster))cat("No optional experimenter roster configured/found.\n")
      else {
        current<-bart56_apply_assignments(opts$pre,ctx,identity_assignments,opts$cfg)
        print(bart56_roster_coverage(ctx,current),row.names=FALSE)
        cat("Roster completion/eligibility are observations, not automatic inclusion decisions.\n")
      }
    } else if(ans=="9") {
      cat("Sensitivity flags do NOT exclude sessions from the main cohort.\n")
      if(nrow(sensitivity_flags))print(sensitivity_flags,row.names=FALSE)
      selection<-bart55_prompt("Source rows to flag (2,4-5), blank returns: ")
      selected<-tryCatch(bart55_select_rows(selection,flow),error=function(e) {
        cat("Invalid selection:",conditionMessage(e),"\n");integer()
      })
      if(!length(selected))next
      action<-tolower(bart55_prompt("[F]lag for sensitivity / [C]lear flags: "))
      if(!action %in% c("f","c"))next
      why<-if(action=="f")bart55_prompt("Reason for sensitivity holdout (required): ")else""
      if(action=="f" && !nzchar(why)) {cat("No flag saved without reason.\n");next}
      sensitivity_flags<-sensitivity_flags[!sensitivity_flags$source_row %in% selected,,drop=FALSE]
      if(action=="f")for(i in selected)sensitivity_flags<-rbind(sensitivity_flags,
        data.frame(source_row=i,reason=why,reviewed_at=format(Sys.time(),"%Y-%m-%d %H:%M:%S %z"),
                   stringsAsFactors=FALSE))
      save_draft(decisions,codings,identity_assignments,sensitivity_flags)
    } else cat("Unknown option.\n")
  }
}

# v58.18.2: CSV/XLSX parity in older versions could recreate a machine-state
# CSV from a presentation workbook. Only archive duplicate/equivalent copies;
# fail closed on substantive differences. Never change the surviving state.
bart58182_state_names <- c("APPROVED_DECISIONS.csv","APPROVAL_CERTIFICATE.txt",
  "REVIEW_DECISIONS_DRAFT.csv","FREE_TEXT_REVIEWED.csv","IDENTITY_RECONCILIATION_DRAFT.csv",
  "SENSITIVITY_FLAGS_DRAFT.csv","05_Category_Review_Approved.rds",
  "05_Category_Review_Draft.rds","05_Category_Review_Draft.rds.previous")
bart58182_state_diff <- function(a,b,name) {
  if(identical(unname(tools::md5sum(a)),unname(tools::md5sum(b))))return(character())
  if(!grepl("\\.csv$",name))return("file contents")
  read<-function(p) utils::read.csv(p,check.names=FALSE,colClasses="character",na.strings="",fileEncoding="UTF-8-BOM")
  x<-read(a);y<-read(b)
  if(anyDuplicated(names(x))||anyDuplicated(names(y))||!setequal(names(x),names(y))||nrow(x)!=nrow(y))return("schema or row count")
  y<-y[,names(x),drop=FALSE]
  norm<-function(z) { z[is.na(z)]<-""; z }
  # Only automatically generated timestamps on DEFAULT approval rows may differ.
  # Explicit reviewer timestamps, comments, identifiers, decisions and signatures
  # must agree, not merely the selected cohort size.
  if(name=="APPROVED_DECISIONS.csv" && all(c("action","reviewed_at")%in%names(x))) {
    i<-which(x$action=="default" & y$action=="default")
    x$reviewed_at[i]<-y$reviewed_at[i]
  }
  names(x)[!vapply(names(x),function(k)identical(norm(x[[k]]),norm(y[[k]])),logical(1))]
}
# Draft decisions, identity changes and sensitivity flags are superseded by
# the approved record during certified replay; category drafts are likewise
# not authoritative. FREE_TEXT_REVIEWED is still consumed, so keep it strict.
bart58183_non_authoritative <- c("REVIEW_DECISIONS_DRAFT.csv",
  "IDENTITY_RECONCILIATION_DRAFT.csv","SENSITIVITY_FLAGS_DRAFT.csv",
  "05_Category_Review_Draft.rds","05_Category_Review_Draft.rds.previous")
bart58182_recover_state <- function(folder, mode="interactive", input_md5=NULL, signature=NULL) {
  nested<-file.path(folder,"_state")
  if(!dir.exists(nested))return(invisible(character()))
  duplicates<-bart58182_state_names[file.exists(file.path(folder,bart58182_state_names)) & file.exists(file.path(nested,bart58182_state_names))]
  if(!length(duplicates))return(invisible(character()))
  # Only a matching certified approval permits ignoring divergent drafts.
  approved_replay<-FALSE
  if(identical(mode,"approved") && !is.null(input_md5) && !is.null(signature)) {
    ap<-file.path(nested,"APPROVED_DECISIONS.csv")
    cert<-file.path(nested,"APPROVAL_CERTIFICATE.txt")
    if(!file.exists(ap))ap<-file.path(folder,"APPROVED_DECISIONS.csv")
    if(!file.exists(cert))cert<-file.path(folder,"APPROVAL_CERTIFICATE.txt")
    if(file.exists(ap)&&file.exists(cert)) {
      a<-utils::read.csv(ap,check.names=FALSE,colClasses="character",fileEncoding="UTF-8-BOM")
      approved_replay<-nrow(a)>0L && all(c("source_row","final_include","input_md5","config_signature")%in%names(a)) &&
        isTRUE(all(a$input_md5==input_md5 & a$config_signature==signature)) &&
        !anyNA(as.logical(a$final_include)) && !anyNA(a$source_row) && !anyDuplicated(a$source_row)
    }
  }
  # Check everything before moving anything. Never resolve certified-state
  # disagreements by choosing a file based on timestamps or directory alone.
  stale<-character()
  for(n in duplicates) {
    if(approved_replay && n%in%bart58183_non_authoritative) {
      if(!identical(unname(tools::md5sum(file.path(folder,n))),unname(tools::md5sum(file.path(nested,n)))))stale<-c(stale,n)
      next
    }
    d<-bart58182_state_diff(file.path(folder,n),file.path(nested,n),n)
    if(length(d))stop("Review state needs attention: ",n," differs in ",paste(d,collapse=", "),
      ". Both copies preserved. No approval selected or overwritten; inspect the private records before proceeding.",call.=FALSE)
  }
  history<-file.path(dirname(folder),"verification_history");set_dir(history)
  archive<-tempfile("state_copies_",tmpdir=history);set_dir(archive)
  # Preserve BOTH versions of divergent drafts in the history, as well as
  # retaining the canonical nested draft. Only the redundant root is removed.
  for(n in duplicates) {
    from<-file.path(folder,n);to<-file.path(archive,n)
    if(!file.copy(from,to,overwrite=FALSE)||!identical(unname(tools::md5sum(from)),unname(tools::md5sum(to))))
      stop("Could not safely archive redundant review-state copy: ",n,call.=FALSE)
    if(n%in%stale) {
      canonical<-file.path(archive,"nested_original");set_dir(canonical)
      src<-file.path(nested,n);dst<-file.path(canonical,n)
      if(!file.copy(src,dst,overwrite=FALSE)||!identical(unname(tools::md5sum(src)),unname(tools::md5sum(dst))))
        stop("Could not safely archive canonical draft: ",n,call.=FALSE)
    }
  }
  for(n in duplicates)if(unlink(file.path(folder,n))!=0L)stop("Could not clear archived duplicate: ",n,call.=FALSE)
  if(length(stale))message("Certified replay: preserved both versions of ",length(stale)," conflicting draft file(s) in private verification_history. Drafts are not used for approved inclusion, identity or sensitivity decisions.")
  if(length(setdiff(duplicates,stale)))message("Review-state maintenance: archived ",length(setdiff(duplicates,stale))," equivalent duplicate file(s); saved approval unchanged.")
  invisible(duplicates)
}

bart55_run_preflight <- function(src,cfg,profile,input,dest,cli_exclude="",mode="interactive") {
  options <- bart55_review_options(profile)
  options$guided_settings <- bart57_review_settings(profile)
  textopt <- bart55_text_options(profile)
  mode<-tolower(as.character(mode))
  if(!mode %in% c("interactive","approved","automatic"))stop("Review mode must be interactive, approved, or automatic")
  if(mode=="automatic" && !truth(options$allow_automatic))stop("Noninteractive automatic mode requires preflight.allow_automatic: true")
  rawmd5<-unname(tools::md5sum(input))
  signature<-bart55_signature(profile)
  folder<-file.path(dest,"verification")
  # A reused filename (e.g. TestData.zip) can contain changed participants.
  # Archive the former approved verification rather than overwriting its audit.
  bart58182_recover_state(folder,mode,rawmd5,signature)
  previous<-bart5817_state_path(folder,"APPROVED_DECISIONS.csv")
  if(file.exists(previous)) {
    prior<-tryCatch(utils::read.csv(previous,stringsAsFactors=FALSE),error=function(e)data.frame())
    still_same<-nrow(prior)>0 && all(c("input_md5","config_signature") %in% names(prior)) &&
      all(prior$input_md5==rawmd5 & prior$config_signature==signature)
    if(!still_same) {
      archivedir<-file.path(dest,"verification_history")
      set_dir(archivedir)
      suffix<-format(Sys.time(),"%Y%m%d_%H%M%S")
      archived<-file.path(archivedir,paste0("prior_review_",suffix))
      if(dir.exists(archived))stop("Cannot archive: timestamp collision in verification_history")
      if(!file.rename(folder,archived))stop("Cannot archive previous verification. No new review files were written.")
    }
  }
  set_dir(folder)
  prepared<-run_preprocess(src,cfg,cli_exclude)
  prepared$all_original_data <- src$data # Needed when long-format input has many rows per participant.
  options$identity_context<-bart56_context(prepared,profile,cfg)
  options$identity_assignments<-bart56_empty_assignments()
  options$sensitivity_flags<-bart56_empty_sensitivity()
  if(isTRUE(options$identity_context$enabled))
    prepared<-bart56_apply_assignments(prepared,options$identity_context,options$identity_assignments,cfg)
  verification<-bart55_compute_verification(prepared,cfg)
  # A real disagreement with a deterministic burst/payout/bank rule is NOT a
  # benign formatting issue. Hold that source row for correction and review.
  mismatched <- integer()
  if(nrow(verification$comparisons)) mismatched <- unique(as.integer(
     verification$comparisons$source_row[verification$comparisons$matches %in% FALSE]))
  if(length(mismatched) && truth(options$exclude_mechanical_mismatches %||% TRUE)) {
    for(i in mismatched) {
      if(i<1 || i>nrow(prepared$flow))next
      old_reason<-as.character(prepared$flow$reason[i])
      prepared$flow$reason[i]<-paste(c(old_reason[nzchar(old_reason)],"independent_mechanics_disagreement"),collapse=";")
      prepared$flow$include[i]<-FALSE
    }
    # Rebuild participant and trial rows according to the new exclusions.
    blank<-data.frame(source_row=integer(),action=character(),justification=character(),reviewed_at=character())
    prepared<-bart55_apply_decisions(prepared,cfg,blank,options)
  }
  cases<-bart55_build_cases(prepared,cfg,options)
  id_cases<-bart56_cases(options$identity_context,prepared)
  if(nrow(id_cases))cases<-rbind(cases,id_cases)
  age_contact_cases<-bart573_review_cases(prepared,cfg)
  if(nrow(age_contact_cases))cases<-rbind(cases,age_contact_cases)
  survey_log_checks<-bart56_survey_log_comparison(src,prepared)
  if(nrow(survey_log_checks))for(k in which(survey_log_checks$exact_match %in% FALSE)) {
    row<-survey_log_checks[k,,drop=FALSE]
    cases<-rbind(cases,data.frame(source_row=row$source_row,
      participant_number=as.character(prepared$flow$participant_number[row$source_row]),
      source_uuid=row$uuid,category="survey_log_disagreement",
      detail=paste("Question",row$field,"survey log:",row$response,"CSV:",row$survey_export_value),
      default_included=isTRUE(prepared$flow$include[row$source_row]),stringsAsFactors=FALSE))
  }
  coding<-bart55_text_classify(prepared$raw,prepared$flow,profile)
  # Source IDs are not assumed unique. Row number + raw hash + UUID anchor decisions.
  audit<-data.frame(row_in_source=prepared$flow$row_in_source,participant_number=prepared$flow$participant_number,
    source_id=as.character(prepared$flow$source_id),uuid=as.character(get_uuid(prepared$flow$source_id)),
    proposed_include=prepared$flow$include,proposed_exclusion_reason=prepared$flow$reason,stringsAsFactors=FALSE)
  audit$terminal_case_id<-ifelse(is.na(empty_to_na(audit$participant_number)),
     paste0("T",sprintf("%03d",audit$row_in_source)),audit$participant_number)
  if("researcher_initials" %in% names(prepared$raw))audit$researcher_initials<-prepared$raw$researcher_initials
  bart55_export_pair(audit,"01_Source_Rows",folder)
  identity_register<-bart56_identity_table(options$identity_context,prepared)
  bart55_export_pair(identity_register,"01_Identity_Reconciliation",folder)
  roster_coverage<-bart56_roster_coverage(options$identity_context,prepared)
  if(nrow(roster_coverage))bart55_export_pair(roster_coverage,"01_Experimenter_Roster_Coverage",folder)
  bart55_export_pair(cases,"02_Review_Cases",folder)
  if(nrow(survey_log_checks))bart55_export_pair(survey_log_checks,"02_Survey_Log_Checks",folder)
  inventory<-if(cfg$experiment$source$format=="wide") recover_trials_from_logs(
      make_long(prepared$raw,cfg),prepared$raw,prepared$logs,cfg)$trials else make_long(src$data,cfg)
  if(nrow(inventory)) {
    inventory$participant_number<-as.character(prepared$flow$participant_number[inventory$source_row])
    if("researcher_initials" %in% names(prepared$raw))inventory$researcher_initials<-as.character(prepared$raw$researcher_initials[inventory$source_row])
  }
  bart55_export_pair(inventory,"03_All_Trial_Inventory",folder)
  bart55_export_pair(verification$trials,"03_Balloon_Verification",folder)
  bart55_export_pair(verification$comparisons,"04_Mechanical_Comparisons",folder)
  bart55_export_pair(verification$summary_checks,"05_Native_Summary_Checks",folder)
  bart55_export_pair(coding,"06_Free_Text_Coding",folder)
  preflight_summary<-data.frame(
    measure=c("Source rows","Proposed included","Proposed excluded","Review flags",
              "Scorable complete balloon records","Mechanical disagreements"),
    value=c(nrow(prepared$flow),sum(prepared$flow$include),sum(!prepared$flow$include),
      nrow(cases),nrow(verification$trials),
      if(nrow(verification$comparisons))sum(verification$comparisons$matches %in% FALSE)else 0L),
    stringsAsFactors=FALSE)
  write_csv(preflight_summary,file.path(folder,"00_Preflight_Summary.csv"))
  workbook_safe<-function(x)if(is.data.frame(x)&&ncol(x))x else data.frame(status="No applicable records")
  writexl::write_xlsx(list(Preflight_Summary=preflight_summary,
    Source_Rows=workbook_safe(audit),Identity_Reconciliation=workbook_safe(identity_register),
    Roster_Coverage=workbook_safe(roster_coverage),Review_Cases=workbook_safe(cases),
    Survey_Log_Checks=workbook_safe(survey_log_checks),
    All_Trial_Inventory=workbook_safe(inventory),Verified_Balloons=workbook_safe(verification$trials),
    Mechanical_Checks=workbook_safe(verification$comparisons),Native_Summaries=workbook_safe(verification$summary_checks),
    Free_Text=workbook_safe(coding)),
    file.path(folder,"00_Verification_Master.xlsx"))
  dpath<-bart5817_state_path(folder,"REVIEW_DECISIONS_DRAFT.csv")
  approvedpath<-bart5817_state_path(folder,"APPROVED_DECISIONS.csv")
  certpath<-bart5817_state_path(folder,"APPROVAL_CERTIFICATE.txt")
  newdec<-function()data.frame(source_row=integer(),action=character(),justification=character(),reviewed_at=character(),stringsAsFactors=FALSE)
  decisions<-newdec()
  if(mode!="approved" && file.exists(dpath)) {
    old<-utils::read.csv(dpath,stringsAsFactors=FALSE)
    if(all(c("source_row","action","justification","reviewed_at","input_md5","config_signature") %in% names(old)) &&
       all(old$input_md5==rawmd5 & old$config_signature==signature))
      decisions<-old[,c("source_row","action","justification","reviewed_at"),drop=FALSE]
    else warning("Existing DRAFT decisions do not match current input/config. Starting a NEW draft.")
  }
  if(file.exists(bart5817_state_path(folder,"FREE_TEXT_REVIEWED.csv"))) {
    old<-utils::read.csv(bart5817_state_path(folder,"FREE_TEXT_REVIEWED.csv"),stringsAsFactors=FALSE)
    if(all(c("source_row","field","reviewed_category","input_md5","config_signature") %in% names(old))&&
       all(old$input_md5==rawmd5 & old$config_signature==signature) && nrow(coding)) {
      k<-match(paste(coding$source_row,coding$field),paste(old$source_row,old$field))
      good<-which(!is.na(k));coding$reviewed_category[good]<-old$reviewed_category[k[good]]
    }
  }
  iddraft<-bart5817_state_path(folder,"IDENTITY_RECONCILIATION_DRAFT.csv")
  if(mode!="approved" && file.exists(iddraft) && isTRUE(options$identity_context$enabled)) {
    oldid<-utils::read.csv(iddraft,stringsAsFactors=FALSE,colClasses="character")
    expected<-c(names(bart56_empty_assignments()),"input_md5","config_signature")
    if(all(expected %in% names(oldid)) && all(oldid$input_md5==rawmd5 & oldid$config_signature==signature)) {
      oldid$source_row<-as.integer(oldid$source_row)
      options$identity_assignments<-oldid[,names(bart56_empty_assignments()),drop=FALSE]
    } else warning("Identity draft input/config changed; old ID corrections not imported.")
  }
  sensdraft<-bart5817_state_path(folder,"SENSITIVITY_FLAGS_DRAFT.csv")
  if(mode!="approved" && file.exists(sensdraft)) {
    oldsens<-utils::read.csv(sensdraft,stringsAsFactors=FALSE,colClasses="character")
    if(all(c("source_row","reason","reviewed_at","input_md5","config_signature") %in% names(oldsens)) &&
       all(oldsens$input_md5==rawmd5 & oldsens$config_signature==signature)) {
      oldsens$source_row<-as.integer(oldsens$source_row)
      options$sensitivity_flags<-oldsens[,names(bart56_empty_sensitivity()),drop=FALSE]
    }
  }
  save_draft<-function(d,c,ids=options$identity_assignments,sensitivity=options$sensitivity_flags) {
    out<-d;out$input_md5<-rep(rawmd5,nrow(out));out$config_signature<-rep(signature,nrow(out))
    write_csv(out,dpath)
    q<-c;q$input_md5<-rep(rawmd5,nrow(q));q$config_signature<-rep(signature,nrow(q))
    write_csv(q,bart5817_state_path(folder,"FREE_TEXT_REVIEWED.csv"))
    if(isTRUE(options$identity_context$enabled)) {
      j<-ids;j$input_md5<-rep(rawmd5,nrow(j));j$config_signature<-rep(signature,nrow(j))
      write_csv(j,iddraft)
    }
    sens<-sensitivity;sens$input_md5<-rep(rawmd5,nrow(sens));sens$config_signature<-rep(signature,nrow(sens))
    write_csv(sens,sensdraft)
  }
  if(mode=="approved") {
    if(!file.exists(approvedpath))stop("No approved cohort exists for this input. Run Preflight.bat first.")
    old<-utils::read.csv(approvedpath,stringsAsFactors=FALSE,colClasses="character")
    if(!all(c("input_md5","config_signature") %in% names(old)) || nrow(old)!=nrow(prepared$flow) ||
       !all(old$input_md5==rawmd5 & old$config_signature==signature))
       stop("Existing approval is for a different input/configuration. Re-run preflight.")
    if(!all(c("final_include","source_row") %in% names(old)))stop("Saved approval lacks final inclusion decisions")
    if(!identical(as.integer(old$source_row),as.integer(prepared$flow$row_in_source)))
      stop("Source-row identity/order differs from the approved input")
    decisions<-old[old$action %in% c("include","exclude","retain"),c("source_row","action","justification","reviewed_at"),drop=FALSE]
    # The original interactive terminal may have received one-off CLI exclusions.
    # Replaying must reproduce the exact FINAL cohort even without CLI args.
    old_include<-as.logical(old$final_include)
    if(anyNA(old_include))stop("Approval includes invalid final_include values")
    for(i in which(!old_include & prepared$flow$include)) {
      if(i %in% decisions$source_row)next
      decisions<-rbind(decisions,data.frame(source_row=i,action="exclude",
        justification="Replay of approved exclusion (including prior CLI exclusion)",
        reviewed_at=as.character(old$reviewed_at[i]),stringsAsFactors=FALSE))
    }
    if(all(c("sensitivity_holdout","sensitivity_reason") %in% names(old))) {
      keep<-which(tolower(as.character(old$sensitivity_holdout))=="true")
      options$sensitivity_flags<-if(length(keep))data.frame(source_row=as.integer(old$source_row[keep]),
        reason=as.character(old$sensitivity_reason[keep]),reviewed_at=as.character((old$sensitivity_reviewed_at %||% old$reviewed_at)[keep]),
        stringsAsFactors=FALSE)else bart56_empty_sensitivity()
    }
    if(isTRUE(options$identity_context$enabled)) {
      required_id<-c("final_participant_id","final_researcher_id")
      if(!all(required_id %in% names(old)))stop("Prior approval predates identity reconciliation; rerun interactive preflight")
      base_id<-empty_to_na(options$identity_context$table$original_participant_id)
      base_res<-empty_to_na(options$identity_context$table$original_researcher_id)
      final_id<-empty_to_na(old$final_participant_id)
      final_res<-empty_to_na(old$final_researcher_id)
      differing<-which((!is.na(final_id) & (is.na(base_id) | final_id!=base_id)) |
                       (!is.na(final_res) & (is.na(base_res) | final_res!=base_res)))
      keep<-old[differing,,drop=FALSE]
      options$identity_assignments<-if(nrow(keep))data.frame(source_row=as.integer(keep$source_row),
        confirmed_participant_id=ifelse(!is.na(final_id[differing]) &
          (is.na(base_id[differing])|final_id[differing]!=base_id[differing]),
          as.character(final_id[differing]),""),
        confirmed_researcher_id=ifelse(!is.na(final_res[differing]) &
          (is.na(base_res[differing])|final_res[differing]!=base_res[differing]),
          as.character(final_res[differing]),""),
        justification=as.character(keep$identity_justification),reviewed_at=as.character(keep$identity_reviewed_at %||% keep$reviewed_at),
        stringsAsFactors=FALSE) else bart56_empty_assignments()
      if(nrow(options$identity_assignments) && any(!nzchar(options$identity_assignments$justification)))
        stop("Saved identity correction missing explanation; reapprove cohort")
    }
    result<-bart55_apply_decisions(prepared,cfg,decisions,options)
    if(isTRUE(options$identity_context$enabled) &&
       !identical(empty_to_na(result$flow$participant_number),empty_to_na(old$final_participant_id)))
      stop("Approved participant IDs cannot be reproduced")
    if(!identical(as.logical(result$flow$include),old_include))
      stop("Approved cohort cannot be reproduced; rerun interactive preflight")
  } else if(mode=="automatic") {
    options$identity_assignments<-bart56_empty_assignments()
    options$sensitivity_flags<-bart56_empty_sensitivity()
    result<-bart55_apply_decisions(prepared,cfg,decisions=newdec(),opts=options)
  } else {
    options$source_raw<-prepared$raw;options$pre<-prepared;options$cfg<-cfg
    options$profile_dir<-profile;options$verification_folder<-folder
    options$trial_inventory<-inventory
    # Actual balloon logs are matched by UUID; the old trial inventory includes
    # expected empty slots and is NOT evidence that a person completed 60 balloons.
    options$inspection_logs<-if(exists("read_experiment_logs",mode="function"))
      tryCatch(read_experiment_logs(src),error=function(e){
        warning("Optional balloon logs unavailable: ",conditionMessage(e));data.frame()
      }) else data.frame()
    if(truth(options$guided_settings$enabled %||% FALSE))
      reviewed<-bart57_guided_review_terminal(prepared$flow,cases,coding,decisions,options,save_draft)
    else reviewed<-bart55_review_terminal(prepared$flow,cases,coding,decisions,options,save_draft)
    decisions<-reviewed$decisions;coding<-reviewed$codings;
    options$identity_assignments<-reviewed$identity_assignments
    options$sensitivity_flags<-reviewed$sensitivity_flags
    result<-reviewed$pre
  }
  # Category coding is run-bound and certified only after explicit cohort approval.
  category_ledger<-bart5816_category_snapshot(prepared$raw,folder,profile,mode,rawmd5,signature)
  if(mode!="approved")save_draft(decisions,coding,options$identity_assignments,options$sensitivity_flags)
  approval<-data.frame(source_row=result$flow$row_in_source,
     participant_number=result$flow$participant_number,source_id=as.character(result$flow$source_id),
     action=rep("default",nrow(result$flow)),justification=rep("",nrow(result$flow)),
     reviewed_at=rep(format(Sys.time(),"%Y-%m-%d %H:%M:%S %z"),nrow(result$flow)),
     final_include=result$flow$include,final_reason=result$flow$reason,
     final_participant_id=as.character(result$flow$participant_number),
     final_researcher_id=if(options$identity_context$researcher_column %in% names(result$raw))
       as.character(result$raw[[options$identity_context$researcher_column]]) else rep(NA_character_,nrow(result$flow)),
     identity_justification=rep("",nrow(result$flow)),
     identity_reviewed_at=rep("",nrow(result$flow)),
     sensitivity_holdout=rep(FALSE,nrow(result$flow)),
     sensitivity_reason=rep("",nrow(result$flow)),
     sensitivity_reviewed_at=rep("",nrow(result$flow)),
     input_md5=rep(rawmd5,nrow(result$flow)),config_signature=rep(signature,nrow(result$flow)),stringsAsFactors=FALSE)
  for(j in seq_len(nrow(decisions))) {
    i<-as.integer(decisions$source_row[j]);approval$action[i]<-decisions$action[j]
    approval$justification[i]<-as.character(decisions$justification[j]);approval$reviewed_at[i]<-as.character(decisions$reviewed_at[j])
  }
  if(nrow(options$identity_assignments))for(j in seq_len(nrow(options$identity_assignments))) {
    i<-match(options$identity_assignments$source_row[j],approval$source_row)
    approval$identity_justification[i]<-options$identity_assignments$justification[j]
    approval$identity_reviewed_at[i]<-options$identity_assignments$reviewed_at[j]
  }
  if(nrow(options$sensitivity_flags))for(j in seq_len(nrow(options$sensitivity_flags))) {
    i<-match(options$sensitivity_flags$source_row[j],approval$source_row)
    if(is.na(i))stop("Unknown source row in sensitivity register")
    approval$sensitivity_holdout[i]<-TRUE
    approval$sensitivity_reason[i]<-options$sensitivity_flags$reason[j]
    approval$sensitivity_reviewed_at[i]<-options$sensitivity_flags$reviewed_at[j]
  }
  if(mode=="approved") {
    # Replay never regenerates the certified record or changes review timestamps.
    approval$reviewed_at<-as.character(old$reviewed_at)
  } else write_csv(approval,approvedpath)
  bart55_export_pair(approval,"06_Final_Inclusion_Decisions",folder)
  # Refresh the full original/confirmed ledger even if no identity edits were made in this review.
  options$pre<-prepared;options$cfg<-cfg;options$profile_dir<-profile;options$verification_folder<-folder
  identity_register<-bart575_identity_audit(options,options$identity_assignments,decisions,options$sensitivity_flags,cases)
  identity_register$final_include<-approval$final_include[match(identity_register$source_row,approval$source_row)]
  identity_register$final_reason<-approval$final_reason[match(identity_register$source_row,approval$source_row)]
  bart575_write_identity_audit(options,options$identity_assignments,decisions,options$sensitivity_flags,cases)
  bart589_write_group_registry(options,options$identity_assignments,decisions,options$sensitivity_flags,cases)
  bart55_export_pair(identity_register,"01_Identity_Reconciliation",folder)
  roster_coverage<-bart56_roster_coverage(options$identity_context,result)
  if(nrow(roster_coverage))bart55_export_pair(roster_coverage,"01_Experimenter_Roster_Coverage",folder)
  group_register<-bart589_group_registry(options,options$identity_assignments,decisions,options$sensitivity_flags,cases)
  verified_rows<-which(result$flow$include)
  verified_members<-bart5816_category_members(prepared$raw,verified_rows,as.character(result$flow$participant_number[verified_rows]),category_ledger,profile)
  bart5817_focus_verification(folder,identity_register,roster_coverage,approval,group_register,category_ledger,verified_members)
  writexl::write_xlsx(list(Preflight_Summary=data.frame(
      measure=c("Source rows","Final included","Final excluded","Reviewer overrides",
                "Scored balloon records","Mechanical disagreements"),
      value=c(nrow(result$flow),sum(result$flow$include),sum(!result$flow$include),
        nrow(decisions),nrow(verification$trials),
        if(nrow(verification$comparisons))sum(verification$comparisons$matches %in% FALSE)else 0L)),
    Source_Rows=workbook_safe(audit),Identity_Reconciliation=workbook_safe(identity_register),
    Roster_Coverage=workbook_safe(roster_coverage),Review_Cases=workbook_safe(cases),
    Survey_Log_Checks=workbook_safe(survey_log_checks),
    All_Trial_Inventory=workbook_safe(inventory),Verified_Balloons=workbook_safe(verification$trials),
    Mechanical_Checks=workbook_safe(verification$comparisons),Native_Summaries=workbook_safe(verification$summary_checks),
    Free_Text=workbook_safe(coding),
    Certified_Category_Coding=workbook_safe(category_ledger),
    Category_Membership=workbook_safe(verified_members),
    Sensitivity_Groups=workbook_safe(group_register),
    Final_Decisions=approval),file.path(folder,"00_Verification_Master.xlsx"))
  # Researcher-approved free-text categories become supplementary processed columns.
  if(nrow(coding) && nrow(result$processed)) {
    for(field in unique(coding$field)) {
      z<-coding[coding$field==field,,drop=FALSE]
      values<-z$reviewed_category
      if(truth(textopt$accept_unreviewed_suggestions %||% FALSE)){
        i<-which(!nzchar(values) & z$status=="suggested"); values[i]<-z$suggested_category[i]
      }
      # Source row survives ID corrections; original participant strings do not.
      source_row_for_processed<-result$flow$row_in_source[result$flow$include][match(result$processed$participant_number,result$flow$participant_number[result$flow$include])]
      matchrow<-match(source_row_for_processed,z$source_row)
      picked<-rep(NA_character_,nrow(result$processed))
      found<-which(!is.na(matchrow))
      if(length(found)) { zval<-values[matchrow[found]];picked[found]<-ifelse(!is.na(zval)&nzchar(zval),zval,NA_character_) }
      result$processed[[paste0(field,"_category")]]<-picked
    }
  }
  if(mode!="approved")write_text(c("BART PREFLIGHT / REVIEW CERTIFICATE v55",paste("Review mode:",mode),
    paste("Input:",normalizePath(input)),paste("Input MD5:",rawmd5),paste("Config fingerprint:",signature),
    paste("Source rows:",nrow(result$flow)),paste("Included:",sum(result$flow$include)),
    paste("Excluded:",sum(!result$flow$include)),paste("Flagged case entries:",nrow(cases)),
    paste("Approved manual decisions:",nrow(decisions)),
    "No source data was modified. Inclusion is by source row, not by participant ID alone.",
    "Mechanics/eligibility failures cannot be overridden without changing the configured eligibility/design rules.",
    "This certificate establishes traceable cohort decisions, not independent truth of participant responses.",
    "Statistical tests must use the approved Processed dataset and retained trial rows."),certpath)
  rows<-which(result$flow$include)
  members<-bart5816_category_members(prepared$raw,rows,as.character(result$flow$participant_number[rows]),category_ledger,profile)
  result$processed<-bart5816_reporting_fields(result$processed,members,cfg)
  list(pre=result,cases=cases,approval=approval,verification=verification,coding=coding,category_members=members,category_ledger=category_ledger)
}
