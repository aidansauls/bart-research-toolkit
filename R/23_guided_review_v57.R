# v57 — Guided, sequential participant review. A presentation/control layer only.
# The v55/v56 approval, identity, raw-data and exclusion validation are unchanged.
# This file is loaded after v55/v56 functions by R/19_preflight_v55.R.

bart57_review_settings <- function(profile) {
  path <- file.path(profile, "review_flow.yml")
  x <- if (file.exists(path)) yaml::read_yaml(path) else list()
  x %||% list()
}

bart57_sorted_rows <- function(flow, only=seq_len(nrow(flow))) {
  if (!length(only)) return(integer())
  # Numeric IDs first, other entered IDs next, missing/blank IDs last.
  # Never use punctuation such as "~~~~" as a missing-ID sentinel: its
  # collation order relative to letters varies with the system locale.
  entered <- as.character(flow$participant_number[only])
  ids <- trimws(ifelse(is.na(entered), "", entered))
  missing <- !nzchar(ids)
  numeric <- !missing & grepl("^[0-9]+$", ids)
  id_class <- ifelse(missing, 2L, ifelse(numeric, 0L, 1L))
  numeric_id <- rep(Inf, length(ids))
  numeric_id[numeric] <- suppressWarnings(as.numeric(ids[numeric]))
  # A nonnumeric ID sorts alphabetically. Ties (including 2 versus 02)
  # retain source-row order, so review remains deterministic.
  text_id <- ifelse(id_class == 1L, tolower(ids), "")
  source_row <- as.integer(flow$row_in_source[only])
  only[order(id_class, numeric_id, text_id, source_row,
             method="radix", na.last=TRUE)]
}

bart57_current_flow <- function(opts, assignments) {
  ctx <- opts$identity_context
  if (!is.null(ctx) && isTRUE(ctx$enabled))
    bart56_apply_assignments(opts$pre, ctx, assignments, opts$cfg)$flow
  else opts$pre$flow
}

bart57_current_inclusion <- function(flow, decisions) {
  keep <- as.logical(flow$include)
  if (nrow(decisions)) for (j in seq_len(nrow(decisions))) {
    i <- match(as.integer(decisions$source_row[j]), flow$row_in_source)
    if (is.na(i)) next
    action <- as.character(decisions$action[j])
    if (action == "include") keep[i] <- TRUE
    if (action == "exclude") keep[i] <- FALSE
  }
  keep
}

bart57_reason_label <- function(code) {
  labels <- c(
    color_recall_review="Color answer needs review",
    age_conflicts_with_18plus_screening="Reported age below 18 (review discrepancy)",
    age_needs_clarification="Reported age cannot be validated",
    identity_possible_contact_detail="Entered participant ID may contain contact information",
    honesty_flag="Completion/honesty response needs checking",
    incomplete_trials="Required balloon trials are absent",
    incomplete_or_invalid_trials="Required balloon trials incomplete or invalid",
    identity_missing="No usable participant ID",
    identity_invalid_format="Participant ID doesn't follow this study's format",
    identity_duplicate="Participant ID used by another session",
    duplicate_completed_participant_number="Duplicate participant ID",
    roster_eligibility_note="Experimenter roster has an eligibility note",
    roster_completion_unrecorded="Roster does not mark the completed task as done",
    researcher_roster_disagreement="Researcher ID differs from roster",
    survey_log_disagreement="Individual survey log differs from survey export",
    identity_format="Entered participant ID format is unusual",
    independent_mechanics_disagreement="Calculated balloon outcome disagrees with recorded outcome")
  if (code %in% names(labels)) return(unname(labels[[code]]))
  if (grepl("^eligibility_", code)) return(paste("Eligibility check:", sub("^eligibility_", "", code)))
  gsub("_", " ", code, fixed=TRUE)
}

bart57_row_trial_count <- function(opts, row) {
  inv <- opts$trial_inventory
  if (is.data.frame(inv) && nrow(inv) && "source_row" %in% names(inv)) {
    z <- inv[as.integer(inv$source_row) == as.integer(row),,drop=FALSE]
    if (nrow(z)) {
      if (all(c("condition", "trial") %in% names(z)))
        return(nrow(unique(z[,c("condition", "trial"),drop=FALSE])))
      return(nrow(z))
    }
  }
  a <- opts$pre$source_audit
  if (is.data.frame(a) && nrow(a) && row %in% a$row_in_source) {
    j <- match(row, a$row_in_source)
    if ("log_target_count" %in% names(a) && is.finite(as.numeric(a$log_target_count[j])))
      return(as.integer(a$log_target_count[j]))
  }
  0L
}

bart57_expected_trials <- function(cfg) {
  d <- cfg$experiment$design
  n <- suppressWarnings(as.integer(d$trials_per_condition %||% NA_integer_))
  if (!is.finite(n)) return(NA_integer_)
  groups <- if (identical(d$type,"between")) 1L else length(unlist(d$condition_names))
  as.integer(n * groups)
}

bart57_val <- function(x) {
  z <- as.character(x)
  if (!length(z) || is.na(z[1]) || !nzchar(trimws(z[1]))) "(missing)" else z[1]
}

bart57_show_overview <- function(opts, flow, cases, decisions) {
  keep <- bart57_current_inclusion(flow,decisions)
  rows <- bart57_sorted_rows(flow)
  color_col <- as.character(opts$color_response_column %||% "color_recognition")
  color <- if (color_col %in% names(opts$source_raw))
    empty_to_na(opts$source_raw[[color_col]]) else rep(NA_character_,nrow(flow))
  flags <- tabulate(match(cases$source_row,flow$row_in_source),nbins=nrow(flow))
  flags <- flags[rows]
  item <- data.frame(
    PID=bart5816_safe_id(flow$participant_number[rows]),
    Row=as.integer(flow$row_in_source[rows]),
    Proposed=ifelse(keep[rows],"INCLUDE","EXCLUDE"),
    Balloon_trials=vapply(flow$row_in_source[rows],function(i)bart57_row_trial_count(opts,i),integer(1)),
    Color=ifelse(is.na(color[rows]),"(missing)",color[rows]),
    Flags=flags,stringsAsFactors=FALSE,row.names=NULL)
  cat("\n==== WHOLE COHORT (numeric participant-ID order) ====\n")
  print(item,row.names=FALSE,right=FALSE)
  cat("\nRows identify sessions in THIS source file. A bad ID is not proof of invalid task data.\n")
  cat("Proposed:",sum(keep),"included /",sum(!keep),"excluded. Not approved yet.\n")
  invisible(item)
}

bart57_show_case <- function(row, opts, flow, cases, decisions, assignments) {
  i <- match(as.integer(row), flow$row_in_source)
  if (is.na(i)) stop("Unknown source row")
  keep <- bart57_current_inclusion(flow,decisions)
  raw <- opts$source_raw
  cr <- as.character(opts$color_response_column %||% "color_recognition")
  oc <- as.character(opts$cfg$experiment$source$order_column %||% "")
  rc <- as.character(opts$identity_context$researcher_column %||% "researcher_initials")
  id <- bart573_safe_id(flow$participant_number[i])
  observed <- bart57_row_trial_count(opts,row)
  expected <- bart57_expected_trials(opts$cfg)
  cat("\n------------------------------------------------------------\n")
  cat("PARTICIPANT",id," | SOURCE ROW",row," | PROPOSED",if(keep[i]) "INCLUDE" else "EXCLUDE","\n")
  cat("Original ID:",bart573_safe_id(opts$identity_context$table$original_participant_id[i]),
      "| Entered researcher:",if(rc %in% names(raw)) bart57_val(raw[[rc]][i]) else "(not collected)","\n")
  if(nzchar(oc) && oc %in% names(raw))cat("Assigned order/group:",bart57_val(raw[[oc]][i]),"\n")
  cat("Color response:",if(cr %in% names(raw)) bart57_val(raw[[cr]][i]) else "(not collected)","\n")
  bart574_show_task_evidence(opts,row)
  bart575_show_identity_summary(opts,row,assignments)
  if (is.finite(expected) && observed < expected)
    cat("  Task data NOT verified complete; missing responses are NOT proof that the task never started.\n")
  cat("Reported age:",bart573_age_info(opts$source_raw,opts$cfg,i)$label,"\n")
  crs <- cases[cases$source_row == row,,drop=FALSE]
  if (nrow(crs)) {
    cat("\nWHY FLAGGED:\n")
    for (k in seq_len(nrow(crs))) {
      label <- bart57_reason_label(as.character(crs$category[k]))
      detail <- as.character(crs$detail[k])
      if (grepl("^Preprocessing rule:",detail)) detail <- ""
      cat(" - ",label,if(nzchar(detail))paste0(" (",detail,")") else "","\n",sep="")
    }
  } else cat("\nNo special review flags.\n")
  ctx <- opts$identity_context
  if (!is.null(ctx) && nrow(ctx$table)) {
    r <- ctx$table[match(row,ctx$table$source_row),,drop=FALSE]
    if(nrow(r) && isTRUE(r$roster_match)) {
      cat("Roster: researcher",bart57_val(r$roster_researcher_id),
        "| completion",bart57_val(r$roster_completion),
        "| eligibility",bart57_val(r$roster_eligibility),"\n")
    }
  }
  d <- decisions[decisions$source_row==row,,drop=FALSE]
  if(nrow(d))cat("Saved review:",as.character(tail(d$action,1)),"-",as.character(tail(d$justification,1)),"\n")
  invisible(NULL)
}

bart57_save_decision <- function(decisions,row,action,reason) {
  decisions <- decisions[decisions$source_row!=row,,drop=FALSE]
  rbind(decisions,data.frame(source_row=as.integer(row),action=action,
    justification=as.character(reason),reviewed_at=format(Sys.time(),"%Y-%m-%d %H:%M:%S %z"),
    stringsAsFactors=FALSE))
}

bart57_include_allowed <- function(flow,row,opts) {
  i <- match(row,flow$row_in_source)
  hard <- bart55_hard_reasons(as.character(flow$reason[i]),opts)
  if(length(hard))return(paste("Hard QC / eligibility rule:",paste(hard,collapse=", ")))
  codes <- bart56_reason_codes(flow$reason[i])
  soft <- unique(c(as.character(unlist(opts$override_allowed_reasons %||% c("color_recall_review"))),
    if(isTRUE(opts$identity_context$enabled))"identity_duplicate" else character()))
  unknown <- setdiff(codes,c(soft,"manual_exclusion"))
  if(length(unknown))return(paste("Other unreviewable reasons:",paste(unknown,collapse=", ")))
  NULL
}

bart57_reconcile_one <- function(row, opts, assignments) {
  ctx <- opts$identity_context
  if(is.null(ctx) || !isTRUE(ctx$enabled)) {cat("Identity review not enabled.\n");return(assignments)}
  current <- bart56_apply_assignments(opts$pre,ctx,assignments,opts$cfg)
  d <- bart56_identity_table(ctx,current,assignments)
  i <- match(row,d$source_row)
  if(is.na(i))return(assignments)
  old_id <- bart5814_text(d$confirmed_participant_id[i]);old_res <- bart5814_text(d$confirmed_researcher_id[i])
  cat("\nFIX IDs | source row ",row,"\n",sep="")
  cat("  Entered: ",bart5816_safe_id(d$original_researcher_id[i]),", ",bart5816_safe_id(d$original_participant_id[i])," (researcher, PID)\n",sep="")
  if(!identical(old_id,bart5814_text(d$original_participant_id[i]))||!identical(old_res,bart5814_text(d$original_researcher_id[i])))
    cat("  Current: ",bart5816_safe_id(old_res),", ",bart5816_safe_id(old_id),"\n",sep="")
  bart58166_candidates(ctx,d,row,old_id)
  cat("  Enter a listed PID alone or a researcher,PID pair. L=full crosswalk; B=back; RESET=undo.\n")
  repeat {
    input <- trimws(bart55_prompt("Correct participant ID or researcher,PID: "))
    cmd <- toupper(input)
    if(cmd=="B")return(assignments)
    if(cmd=="RESET")return(assignments[assignments$source_row!=row,,drop=FALSE])
    if(cmd=="L") {bart5816_roster(opts,row,assignments,full=TRUE);next}
    parsed <- bart58166_pair_input(input,old_id,ctx$regex)
    if(!isTRUE(parsed$ok)) {cat("Invalid entry. Use PID alone (e.g. 20) or researcher,PID (e.g. TF,20).\n");next}
    new_id <- parsed$id
    clashes <- bart5816_clashes(current$flow,row,new_id)
    if(length(clashes)) {cat("ID already claimed by source row(s): ",paste(clashes,collapse=", "),". Choose another.\n",sep="");next}
    ri <- if(nrow(ctx$roster))match(new_id,as.character(ctx$roster$participant_id))else NA_integer_
    expected <- if(!is.na(ri))bart5814_text(ctx$roster$researcher_id[ri])else ""
    if(nzchar(parsed$researcher)) {
      new_res <- parsed$researcher
      if(nzchar(expected)) {
        if(isTRUE(bart56_normalize_researcher(new_res)==bart56_normalize_researcher(expected)))new_res<-expected
        else {
          cat("Roster assigns ",expected,", ",new_id,"; you entered ",new_res,", ",new_id,".\n",sep="")
          if(toupper(bart55_prompt("Keep this mismatch intentionally? Y=override, Enter=try again: "))!="Y")next
        }
      }
    } else if(nzchar(expected)) new_res <- expected
    else {
      input_res <- bart55_prompt(paste0("Researcher (Enter=",bart5816_safe_id(old_res),"; B=back): "))
      if(toupper(input_res)=="B")return(assignments)
      new_res <- if(nzchar(input_res))input_res else old_res
    }
    if(isTRUE(bart573_contact_like_id(new_res))){cat("Researcher ID may contain contact information. Try again.\n");next}
    if(identical(new_id,old_id)&&identical(new_res,old_res)){cat("Nothing changed.\n");return(assignments)}
    if(!is.na(ri)&&!identical(new_id,old_id)) {
      completion<-bart5814_text(ctx$roster$completion[ri])
      if(!tolower(completion)%in%c("done","completed","complete")) {
        cat("Roster completion is not confirmed: ",if(nzchar(completion))completion else "not recorded",".\n",sep="")
        if(toupper(bart55_prompt("Use this assignment anyway? Y=confirm, Enter=try again: "))!="Y")next
      }
    }
    cat("  Correction: ",bart5816_safe_id(old_res),", ",bart5816_safe_id(old_id)," -> ",bart5816_safe_id(new_res),", ",bart5816_safe_id(new_id),"\n",sep="")
    why <- bart5816_id_reason(opts,new_id,expected)
    if(!nzchar(why)){cat("Correction cancelled.\n");return(assignments)}
    assignments <- assignments[assignments$source_row!=row,,drop=FALSE]
    result <- rbind(assignments,data.frame(source_row=as.integer(row),confirmed_participant_id=new_id,
      confirmed_researcher_id=new_res,justification=why,
      reviewed_at=format(Sys.time(),"%Y-%m-%d %H:%M:%S %z"),stringsAsFactors=FALSE))
    cat("Saved: ",bart5816_safe_id(new_res),", ",bart5816_safe_id(new_id)," | ",why,"\n",sep="")
    return(result)
  }
}

bart57_review_text <- function(codings,save_fn) {
  if(!nrow(codings)) {cat("\nNo configured free-text responses.\n");return(codings)}
  idx <- seq_len(nrow(codings))
  idx <- idx[order(suppressWarnings(as.numeric(codings$participant_number)),
                   as.character(codings$participant_number),codings$source_row,na.last=TRUE)]
  cursor <- 1L
  while(cursor<=length(idx)) {
    j <- idx[cursor]
    cat("\nFREE TEXT",cursor,"/",length(idx),"PID",bart57_val(codings$participant_number[j]),
        "field:",codings$field[j],"\n")
    cat("Original:",codings$raw_response[j],"\nSuggested:",bart57_val(codings$suggested_category[j]),
        "| Status:",codings$status[j],"\n")
    cat("Approved category:",bart57_val(codings$reviewed_category[j]),"\n")
    choice <- toupper(bart55_prompt("[A]ccept suggestion [C]ustom [N]ext [B]ack [M]enu: "))
    if(choice=="M") {attr(codings,"requested_menu")<-TRUE;return(codings)}
    if(choice=="B") {cursor<-max(1L,cursor-1L);next}
    if(choice=="A") {
      if(grepl("\\|",codings$suggested_category[j]))cat("Ambiguous suggestion. Choose custom instead.\n")
      else if(!is.na(codings$suggested_category[j]) && nzchar(codings$suggested_category[j])) {
        codings$reviewed_category[j]<-codings$suggested_category[j];save_fn(codings)
      }
    } else if(choice=="C") {
      val<-bart55_prompt("Category (CLEAR to remove, blank cancels): ")
      if(nzchar(val)) {codings$reviewed_category[j]<-if(toupper(val)=="CLEAR")"" else val;save_fn(codings)}
    } else if(choice!="N") {cat("Unknown choice.\n");next}
    cursor<-cursor+1L
  }
  codings
}

bart57_guided_review_terminal <- function(flow,cases,codings,decisions,opts,save_draft) {
  assignments <- opts$identity_assignments %||% bart56_empty_assignments()
  sensitivity <- opts$sensitivity_flags %||% bart56_empty_sensitivity()
  setup <- opts$guided_settings %||% list()
  reviewed_exclusions_required <- !identical(setup$require_exclusion_review,FALSE)
  store <- function() {
    save_draft(decisions,codings,assignments,sensitivity)
    bart575_write_identity_audit(opts,assignments,decisions,sensitivity,cases)
    bart589_write_group_registry(opts,assignments,decisions,sensitivity,cases)
  }
  state <- function() {
    current <- bart57_current_flow(opts,assignments)
    list(flow=current,keep=bart57_current_inclusion(current,decisions))
  }
  cat("\n==== GUIDED BART PREFLIGHT — SOURCE DATA UNCHANGED ====\n")
  s <- state();bart57_show_overview(opts,s$flow,cases,decisions)
  cat("\nReview starts with missing color answers, then flagged sessions. Temporary exclusions can require ID repair.\n")
  cat("Each case shows the whole session context, then only its specific flags.\n")
  cat("M = jump menu; Q = save and exit. Approval is a separate final step.\n")
  section <- 1L;cursor <- 1L;seen <- integer(); history <- integer(); forced <- NA_integer_; revisit <- FALSE;sections <- c("Missing-color / incomplete sessions",
    "Flagged sessions: repair / exclude / sensitivity","Flagged proposed inclusions","Free-text classification","Final approval")
  repeat {
    s<-state();flow<-s$flow;keep<-s$keep
    cr <- as.character(opts$color_response_column %||% "color_recognition")
    color <- if(cr %in% names(opts$source_raw))empty_to_na(opts$source_raw[[cr]]) else rep(NA_character_,nrow(flow))
    has_flags <- flow$row_in_source %in% cases$source_row
    missing_color <- is.na(color)
    pool <- if(section==1L)which(!keep & missing_color) else
      if(section==2L)which(!keep & !missing_color) else
      if(section==3L)which(keep & has_flags) else integer()
    pool <- bart57_sorted_rows(flow,pool)
    if(section>=1L && section<=3L) {
      pool_rows <- as.integer(flow$row_in_source[pool])
      pending <- bart5816_pending(pool_rows,seen,flow,cases,opts,assignments,decisions,sensitivity,revisit)
      if(!is.na(forced)) {row<-forced;forced<-NA_integer_}
      else if(length(pending))row<-pending[1L]
      else {section<-section+1L;cursor<-1L;revisit<-FALSE;next}
      pos <- match(row,pool_rows)
      cat("\nSTEP",section,"/ 5 -",sections[section],"| source row",row,"| pending",length(pending),"\n")
      advance <- function() {seen <<- unique(c(seen,row));history <<- c(history,row)}
      idx <- match(row,flow$row_in_source)
      rec5815<-bart5815_show_case(row,opts,flow,cases,decisions,assignments,sensitivity)
      choice<-toupper(trimws(bart55_prompt("Choice: ")))
      if(!nzchar(choice)) {
        action5815<-bart5815_accept(rec5815,row,flow,decisions,sensitivity)
        decisions<-action5815$decisions;sensitivity<-action5815$flags
        if(action5815$action=="save_advance") {store();advance();next}
        if(action5815$action=="advance") {advance();next}
        if(action5815$action=="check") {cat("Review this discrepancy using I/E, or N to skip.\n");forced<-row;next}
        choice<-action5815$action
      }
      if(choice=="V") {
        bart57_show_case(row,opts,flow,cases,decisions,assignments)
        bart5811_review_status(row,flow,decisions,sensitivity)
        invisible(bart55_prompt("Enter to return to compact review: "));forced<-row;next
      }
      if(choice=="L") {bart5816_roster(opts,row,assignments,full=TRUE);forced<-row;next}
      if(choice=="T") {bart5814_review_other(opts,flow,decisions);forced<-row;next}
      if(choice=="Q") {store();cat("REVIEW DRAFT SAVED — NOT APPROVED. No analysis was run.\n");quit(save="no",status=0,runLast=FALSE)}
      if(choice=="M") {section<-0L;next}
      if(choice=="B") {if(length(history)){forced<-tail(history,1L);history<-head(history,-1L);seen<-setdiff(seen,forced)}else {cat("No previous reviewed case in this session. M = menu.\n");forced<-row};next}
      if(choice=="N") {advance();next}
      if(choice=="D") {
        bart574_browse_balloon_details(opts,row)
        forced<-row;next
      }
      if(choice=="R") {
        before<-assignments
        assignments<-bart57_reconcile_one(row,opts,assignments)
        if(!identical(before,assignments)) {
          # Re-evaluate this exact session, never restart the numeric queue.
          store()
        }
        forced<-row;next
      }
      if(choice=="S") {
        sensitivity<-bart575_prompt_sensitivity(row,flow,cases,opts,sensitivity,keep[idx])
        outcome5815<-attr(sensitivity,"bart5815_outcome");attr(sensitivity,"bart5815_outcome")<-NULL
        if(identical(outcome5815,"enrolled")&&!keep[idx]&&!nzchar(bart5815_last(decisions,row,"action"))) {
          decisions<-bart57_save_decision(decisions,row,"exclude",paste(rec5815$reasons,collapse="; "))
        }
        if(!is.null(outcome5815)) {store();advance();next}
        forced<-row;next
      }
      if(choice=="E") {
        why<-bart5816_decision_reason(rec5815,"exclude")
        if(!nzchar(why)){forced<-row;next}
        decisions<-bart57_save_decision(decisions,row,"exclude",why)
        store();advance();next
      }
      if(choice=="K") {
        # A review confirmation is recorded even when the pipeline's default is unchanged.
        action<-if(keep[idx])"retain" else "exclude"
        decisions<-bart57_save_decision(decisions,row,action,
             paste("Reviewed:",paste(rec5815$reasons,collapse="; ")))
        store();advance();next
      }
      if(choice=="I") {
        whyblocked<-bart57_include_allowed(flow,row,opts)
        if(!is.null(whyblocked)) {cat("CANNOT INCLUDE:",whyblocked,"\nReconcile the ID or fix underlying data/config first; do not override mechanics.\n");forced<-row;next}
        why<-bart5816_decision_reason(rec5815,"include")
        if(!nzchar(why)) {cat("No inclusion saved without justification.\n");forced<-row;next}
        decisions<-bart57_save_decision(decisions,row,"include",why)
        store();advance();next
      }
      cat("Unknown choice.\n")
      forced<-row;next
    }
    if(section==4L) {
      cat("\nSTEP 4 / 5 — Optional free-text classification\n")
      bart5814_review_other(opts,flow,decisions)
      store();section<-5L;next
    }
    if(section==5L) {
      s<-state();flow<-s$flow;keep<-s$keep
      cat("\nSTEP 5 / 5 — Final cohort certification\n")
      bart57_show_overview(opts,flow,cases,decisions)
      unreviewed <- flow$row_in_source[!keep & !flow$row_in_source %in% decisions$source_row]
      if(length(unreviewed)) {
        cat("Still unreviewed proposed exclusions, by source row:",paste(unreviewed,collapse=","),"\n")
        if(reviewed_exclusions_required) {
          cat("Approval blocked until each exclusion is confirmed (E/K), or resolved (R/I).\n")
          section<-0L;next
        }
      }
      opts$identity_assignments<-assignments
      contact_rows<-flow$row_in_source[keep & bart573_contact_like_id(flow$participant_number)]
      if(length(contact_rows)) {
        cat("APPROVAL BLOCKED: possible contact details entered as participant IDs on source rows:",paste(contact_rows,collapse=","),"\n")
        cat("Reconcile these IDs using R, or explicitly exclude those sessions. The original data stay private.\n")
        section<-0L;next
      }
      proposal<-tryCatch(bart55_apply_decisions(opts$pre,opts$cfg,decisions,opts),error=function(e)e)
      if(inherits(proposal,"error")) {
        cat("APPROVAL BLOCKED:",conditionMessage(proposal),"\n")
        section<-0L;next
      }
      cat("Final:",sum(proposal$flow$include),"included /",sum(!proposal$flow$include),"excluded\n")
      answer<-bart55_prompt("Type APPROVE to certify final cohort, or M to return to menu: ")
      if(identical(answer,"APPROVE")) return(list(decisions=decisions,codings=codings,
         identity_assignments=assignments,sensitivity_flags=sensitivity,pre=proposal))
      section<-0L;next
    }
    # M = jump menu; no wall of raw flags, just the sections.
    cat("\n==== REVIEW MENU (M) ====\n")
    for(k in seq_along(sections))cat(sprintf("[%d] %s\n",k,sections[k]))
    cat("[6] Show whole cohort   [7] Correct a particular ID\n")
    cat("[8] Optional roster summary   [9] View/manage sensitivity GROUPS\n")
    cat("[11] Code other/text responses   [12] Legacy free-text coding\n")
    cat("[0] Save and exit without approval\n")
    choice<-toupper(bart55_prompt("Jump to: "))
    if(choice %in% as.character(seq_len(5L))) {
      section<-as.integer(choice);cursor<-1L;forced<-NA_integer_
      if(section<=3L) {revisit<-TRUE;seen<-integer();history<-integer()}
      next
    }
    if(choice=="6")bart57_show_overview(opts,flow,cases,decisions)
    else if(choice=="7") {
      ids<-bart57_sorted_rows(flow)
      cat("\nPID / SOURCE ROW (choose row number; repeated PIDs are different sessions)\n")
      print(data.frame(PID=bart5816_safe_id(flow$participant_number[ids]),Row=flow$row_in_source[ids],row.names=NULL),row.names=FALSE)
      selection<-bart55_prompt("Source row to reconcile (blank=menu): ")
      i<-suppressWarnings(as.integer(selection))
      if(length(i)==1L && is.finite(i) && i %in% flow$row_in_source) {
        assignments<-bart57_reconcile_one(i,opts,assignments);store()
      }
    } else if(choice=="8") {
      ctx<-opts$identity_context
      if(is.null(ctx) || !nrow(ctx$roster))cat("No optional roster configured.\n")
      else {
        current<-bart56_apply_assignments(opts$pre,ctx,assignments,opts$cfg)
        coverage<-bart56_roster_coverage(ctx,current)
        cat("Roster records:",nrow(coverage),"| with matched survey row:",sum(coverage$present_in_survey_export),"\n")
        cat("Roster status is evidence, not authoritative exclusion.\n")
      }
    } else if(choice=="9") {
      bart589_show_groups(sensitivity,flow)
      selection<-bart55_prompt("Source row to add/remove (Enter = return): ")
      i<-suppressWarnings(as.integer(selection))
      if(length(i)==1L && is.finite(i) && i %in% flow$row_in_source) {
        current_status<-bart57_current_inclusion(flow,decisions)[match(i,flow$row_in_source)]
        prior<-sensitivity[sensitivity$source_row==i,,drop=FALSE]
        sensitivity<-bart575_prompt_sensitivity(i,flow,cases,opts,sensitivity,current_status)
        attr(sensitivity,"bart5815_outcome")<-NULL
        flagged<-sensitivity[sensitivity$source_row==i,,drop=FALSE]
        newly_added<-nrow(flagged) && bart589_is_addback(flagged$reason[nrow(flagged)]) &&
          (!nrow(prior) || !bart589_is_addback(prior$reason[nrow(prior)]))
        if(!current_status && newly_added)
          decisions<-bart57_save_decision(decisions,i,"exclude",
            paste("Primary exclusion confirmed; supplementary group:",flagged$reason[nrow(flagged)]))
        store()
      }
    } else if(choice=="11") {
      bart5814_review_other(opts,flow,decisions)
    } else if(choice=="12") {
      codings<-bart57_review_text(codings,function(new){codings<<-new;store()});store()
    } else if(choice=="0" || choice=="Q") {
      store();cat("REVIEW DRAFT SAVED — NOT APPROVED. No analysis was run.\n");quit(save="no",status=0,runLast=FALSE)
    } else cat("Unknown menu choice.\n")
  }
}
# BART v57.3 AGE / CONTACT / CLEAN EXIT
# BART v57.4 RECORDED BALLOON INSPECTION
# BART v58.9 NAMED SENSITIVITY GROUPS
# BART v58.14 COMPACT REVIEW
# BART v58.15 RECOMMENDATION DRIVEN REVIEW

