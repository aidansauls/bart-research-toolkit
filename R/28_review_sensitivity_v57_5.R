# v57.5: explicit ADD-BACK sensitivity cohort and original-vs-corrected ID audit.
# This module does not modify the registered primary cohort, original files, or scoring.

bart575_sensitivity_config <- function(profile) {
  if (is.null(profile) || !length(profile) || !nzchar(profile[[1]])) return(list(enabled=FALSE, allow_exclusion_reasons=character()))
  path <- file.path(profile, "sensitivity_review.yml")
  if (!file.exists(path)) return(list(enabled=TRUE, allow_exclusion_reasons=c("color_recall_review")))
  yaml::read_yaml(path) %||% list(enabled=TRUE, allow_exclusion_reasons=c("color_recall_review"))
}

bart575_codes <- function(x) {
  a <- trimws(unlist(strsplit(ifelse(is.na(x),"",as.character(x)),";",fixed=TRUE)))
  unique(a[nzchar(a)])
}

bart575_theme <- function(cases, row, flow=NULL) {
  vals <- as.character(cases$category[cases$source_row==row])
  if (!is.null(flow) && row %in% flow$row_in_source) {
    i <- match(row,flow$row_in_source)
    vals <- c(vals,bart575_codes(flow$reason[i]))
  }
  if (any(grepl("color_recall_review|roster_eligibility_note", vals))) {
    if (any(grepl("color_recall_review", vals)))return("color_recognition")
  }
  if (any(grepl("identity|researcher_roster_disagreement|survey_log_disagreement",vals)))return("identity_reconciliation")
  if (any(grepl("age_conflicts|age_needs",vals)))return("age_discrepancy")
  if (any(grepl("timing",vals)))return("timing_review")
  if (any(grepl("honesty",vals)))return("honesty_review")
  if (any(grepl("complete|invalid_trials",vals)))return("incomplete_task")
  "other_review"
}

bart575_can_addback <- function(row, flow, opts, cases) {
  i<-match(as.integer(row),flow$row_in_source)
  if(is.na(i))return("Unknown source row")
  if(isTRUE(flow$include[i]))return("Already included in the primary cohort; use an omission sensitivity flag instead")
  cfg<-bart575_sensitivity_config(opts$profile_dir %||% "")
  if(!isTRUE(cfg$enabled))return("Sensitivity add-back disabled by config")
  allowed<-as.character(unlist(cfg$allow_exclusion_reasons %||% "color_recall_review"))
  codes<-bart575_codes(flow$reason[i])
  # Some reviewed exclusions receive an administrative note. It cannot authorize
  # a participant; hard exclusions, failed screening and task problems remain blocked.
  extras<-c("manual_exclusion","reviewer_exclusion","manually_excluded")
  invalid<-setdiff(codes,c(allowed,extras))
  if(length(invalid))return(paste("Blocked by additional exclusion reasons:",paste(invalid,collapse=", ")))
  if(!length(intersect(codes,allowed)))return("No configured review reason eligible for sensitivity inclusion")
  pid<-as.character(flow$participant_number[i]);idregex<-as.character(opts$identity_context$regex %||% "^.+$")
  if(is.na(pid)||!nzchar(pid)||!grepl(idregex,pid,perl=TRUE))return("Resolve participant ID first")
  if(exists("bart573_contact_like_id",mode="function") && isTRUE(bart573_contact_like_id(pid)))
    return("Possible contact information in participant ID; reconcile before sensitivity inclusion")
  if(sum(as.character(flow$participant_number)==pid,na.rm=TRUE)>1L)
    return("Duplicate participant ID; reconcile before sensitivity inclusion")
  if(!exists("bart574_evidence",mode="function"))return("Balloon evidence module unavailable")
  e<-bart574_evidence(opts,row)
  if(!is.finite(e$planned) || e$planned<1L || e$survey_valid!=e$planned)
    return(paste("Incomplete/invalid survey targets:",e$survey_valid,"of",e$planned))
  NULL
}

# Reuse the existing draft/approval sensitivity flag register to avoid a schema
# migration. Under final_include=FALSE the flag means ADD-BACK, not holdout.
# Under final_include=TRUE the exact same flag still means omit-for-sensitivity.
# Explicit membership markers are mandatory. Older free-text sensitivity notes
# are preserved as notes but never grant permission to add an excluded case.
bart589_is_addback <- function(reason) {
  !is.na(reason) & grepl("^SENS_ADD_BACK:[a-z_]+\\b", as.character(reason), perl=TRUE)
}
bart589_is_holdout <- function(reason) {
  !is.na(reason) & grepl("^SENS_HOLDOUT:[a-z_]+\\b", as.character(reason), perl=TRUE)
}
bart589_group_key <- function(reason) {
  if(length(reason)!=1L || is.na(reason))return("legacy_note")
  if(grepl("^SENS_REMOVED:[a-z_]+",reason))return(sub("^SENS_REMOVED:([a-z_]+).*", "\\1", reason, perl=TRUE))
  if(!isTRUE(bart589_is_addback(reason)) && !isTRUE(bart589_is_holdout(reason)))return("legacy_note")
  sub("^SENS_(ADD_BACK|HOLDOUT):([a-z_]+).*", "\\2", reason, perl=TRUE)
}
bart589_group_label <- function(key) {
  labels<-c(color_recognition="Color recognition",identity_reconciliation="Identity reconciliation",
    age_discrepancy="Age discrepancy",timing_review="Timing review",honesty_review="Honesty review",
    incomplete_task="Incomplete task",other_review="Other review",legacy_note="Legacy note (NOT enrolled)")
  if(length(key)!=1L||is.na(key))return("Unknown")
  val<-unname(labels[key]);if(length(val)&&!is.na(val))val else gsub("_"," ",key,fixed=TRUE)
}
bart589_show_groups <- function(flags,flow) {
  cat("\n=== SENSITIVITY GROUPS (not the primary cohort) ===\n")
  active<-flags[!is.na(flags$reason) & (bart589_is_addback(flags$reason) | bart589_is_holdout(flags$reason)),,drop=FALSE]
  if(!nrow(active)){cat("No participants explicitly enrolled yet. Old free-text notes do not count.\n");return(invisible(active))}
  group<-vapply(active$reason,bart589_group_key,character(1))
  for(g in unique(group)) {
    subset<-active[group==g,,drop=FALSE]
    cat("  ",bart589_group_label(g)," (",nrow(subset),")\n",sep="")
    for(j in seq_len(nrow(subset))) {
      row<-suppressWarnings(as.integer(subset$source_row[j])); ix<-match(row,flow$row_in_source)
      id<-if(!is.na(ix))as.character(flow$participant_number[ix]) else "(not found)"
      if(exists("bart573_safe_id",mode="function"))id<-as.character(bart573_safe_id(id))
      cat("    row ",row," | PID ",id," | ",
        if(isTRUE(bart589_is_addback(subset$reason[j])))"ADD-BACK ONLY" else "HOLDOUT ONLY", "\n",sep="")
    }
  }
  cat("Primary inclusion is unchanged. Final group results require cohort approval and eligibility verification.\n")
  invisible(active)
}

bart575_prompt_sensitivity <- function(row, flow, cases, opts, flags, keep_current) {
  theme <- bart575_theme(cases,row,flow)
  if(theme=="color_recognition")theme<-bart5815_policy(opts)$group
  ix <- which(as.integer(flags$source_row)==as.integer(row))
  old <- if(length(ix)) as.character(tail(flags$reason[ix],1L)) else ""
  if(is.na(old)) old <- ""
  active <- isTRUE(bart589_is_addback(old)) || isTRUE(bart589_is_holdout(old))
  if(active) theme <- bart589_group_key(old)
  repeat {
    cat("\nSensitivity only | primary:",if(keep_current) "INCLUDE" else "EXCLUDE","\n")
    cat("Current:",if(active) bart589_group_label(theme) else "none","\n")
    cat("A) Add to",bart589_group_label(theme)," | G) Choose another group | V) View groups | R) Remove | B) Back\n")
    cmd <- toupper(trimws(bart55_prompt("Choice: ")))
    if(cmd %in% c("B","Q","")) return(flags)
    if(cmd=="V") {bart589_show_groups(flags,flow);next}
    if(cmd=="R") {
      if(!active) {cat("No membership.\n");next}
      reason <- paste0("SENS_REMOVED:",theme," | ",old)
    } else if(cmd %in% c("A","G")) {
      if(!keep_current) {
        block <- bart575_can_addback(row,flow,opts,cases)
        if(!is.null(block)) {cat("Blocked:",block,"\n");next}
      }
      if(cmd=="G") {
        keys <- unique(c(theme,"color_recognition","identity_reconciliation","age_discrepancy","timing_review","honesty_review","other_review",vapply(flags$reason,bart589_group_key,character(1))))
        keys <- setdiff(keys,"legacy_note")
        for(k in seq_along(keys)) cat(k,") ",bart589_group_label(keys[k]),"\n",sep="")
        cat("N) New group | B) Back\n")
        g <- trimws(bart55_prompt("Group: "))
        if(toupper(g)=="N") {
          label <- trimws(bart55_prompt("Group name (letters and spaces; B cancels): "))
          if(toupper(label)=="B") next
          if(!grepl("^[A-Za-z]+( [A-Za-z]+)*$",label)) {cat("Invalid name.\n");next}
          theme <- gsub(" ","_",tolower(label),fixed=TRUE)
          if(theme=="legacy_note") {cat("Reserved name.\n");next}
        } else {
          n <- suppressWarnings(as.integer(g))
          if(is.na(n)||n<1L||n>length(keys)) next
          theme <- keys[n]
        }
      }
      why<-paste(bart5815_reason(row,flow,cases,opts),collapse="; ")
      if(!nzchar(why))why<-"Reviewer selected sensitivity group"
      flags<-bart5815_set_flag(flags,row,theme,keep_current,why)
      attr(flags,"bart5815_outcome")<-"enrolled"
      cat("Saved: ",bart589_group_label(theme)," (sensitivity only).\n",sep="")
      return(flags)
    } else {cat("Choose A, G, V, R or B.\n");next}
    flags <- flags[which(as.integer(flags$source_row)!=as.integer(row)),,drop=FALSE]
    flags <- rbind(flags,data.frame(source_row=as.integer(row),reason=reason,reviewed_at=format(Sys.time(),"%Y-%m-%d %H:%M:%S %z"),stringsAsFactors=FALSE))
    attr(flags,"bart5815_outcome")<-"removed"
    cat("Removed.\n")
    return(flags)
  }
}

bart589_group_registry <- function(opts,assignments,decisions,flags,cases) {
  flow<-opts$pre$flow
  if(!is.null(opts$identity_context) && isTRUE(opts$identity_context$enabled)) {
    corrected<-bart56_apply_assignments(opts$pre,opts$identity_context,assignments,opts$cfg)
    if(is.list(corrected) && is.data.frame(corrected$flow))flow<-corrected$flow
  }
  if(!nrow(flags))return(data.frame(source_row=integer(),participant_number=character(),
    primary_proposed_include=logical(),sensitivity_group=character(),membership=character(),
    reason=character(),reviewed_at=character(),stringsAsFactors=FALSE))
  rows<-as.integer(flags$source_row)
  ix<-match(rows,as.integer(flow$row_in_source))
  text<-as.character(flags$reason)
  data.frame(source_row=rows,participant_number=as.character(flow$participant_number[ix]),
    primary_proposed_include=as.logical(bart57_current_inclusion(flow,decisions)[ix]),
    sensitivity_group=vapply(text,bart589_group_key,character(1),USE.NAMES=FALSE),
    membership=ifelse(bart589_is_addback(text),"ADD_BACK_SENSITIVITY_ONLY",
      ifelse(bart589_is_holdout(text),"HOLDOUT_SENSITIVITY_ONLY",
        ifelse(grepl("^SENS_REMOVED:",text),"REMOVED","LEGACY_NOTE_NOT_ENROLLED"))),
    reason=text,reviewed_at=as.character(flags$reviewed_at),stringsAsFactors=FALSE,row.names=NULL)
}
bart589_write_group_registry <- function(opts,assignments,decisions,flags,cases) {
  folder<-opts$verification_folder %||% ""
  if(!nzchar(folder))return(invisible(FALSE))
  dir.create(folder,recursive=TRUE,showWarnings=FALSE)
  reg<-bart589_group_registry(opts,assignments,decisions,flags,cases)
  write_csv(reg,file.path(folder,"04_Sensitivity_Group_Register.csv"))
  active<-reg[reg$membership %in% c("ADD_BACK_SENSITIVITY_ONLY","HOLDOUT_SENSITIVITY_ONLY"),,drop=FALSE]
  if(nrow(active)) {
    summary<-as.data.frame(table(group=active$sensitivity_group,action=active$membership),stringsAsFactors=FALSE)
    summary<-summary[summary$Freq>0,,drop=FALSE]
  } else summary<-data.frame(group=character(),action=character(),Freq=integer())
  writexl::write_xlsx(list(Membership=reg,Groups=summary),
    file.path(folder,"04_Sensitivity_Groups.xlsx"))
  invisible(TRUE)
}

bart575_identity_audit <- function(opts,assignments,decisions,sensitivity,cases) {
  ctx<-opts$identity_context
  if(is.null(ctx))return(data.frame())
  current<-bart56_apply_assignments(opts$pre,ctx,assignments,opts$cfg)
  d<-bart56_identity_table(ctx,current,assignments)
  flow<-current$flow
  j<-match(d$source_row,assignments$source_row)
  d$correction_reviewed_at<-as.character(assignments$reviewed_at[j])
  d$primary_reviewed_at<-as.character(decisions$reviewed_at[match(d$source_row,decisions$source_row)])
  d$sensitivity_reviewed_at<-as.character(sensitivity$reviewed_at[match(d$source_row,sensitivity$source_row)])
  d$primary_proposed_include<-bart57_current_inclusion(flow,decisions)
  d$review_decision<-vapply(d$source_row,function(id) {
    q<-decisions[as.integer(decisions$source_row)==as.integer(id),,drop=FALSE]
    if(nrow(q))as.character(q$action[nrow(q)])else"unreviewed"
  },character(1))
  d$review_explanation<-vapply(d$source_row,function(id) {
    q<-decisions[as.integer(decisions$source_row)==as.integer(id),,drop=FALSE]
    if(nrow(q))as.character(q$justification[nrow(q)])else""
  },character(1))
  d$sensitivity_note<-vapply(d$source_row,function(id) {
    q<-sensitivity[as.integer(sensitivity$source_row)==as.integer(id),,drop=FALSE]
    if(nrow(q))as.character(q$reason[nrow(q)])else""
  },character(1))
  d$sensitivity_action<-ifelse(bart589_is_addback(d$sensitivity_note),"include_in_sensitivity_only",
    ifelse(bart589_is_holdout(d$sensitivity_note),"omit_in_sensitivity",
      ifelse(nzchar(d$sensitivity_note),"legacy_note_not_enrolled","none")))
  d$all_review_flags<-vapply(d$source_row,function(id)paste(unique(as.character(
    cases$category[as.integer(cases$source_row)==as.integer(id)])),collapse="; "),character(1))
  # The context roster was matched using ORIGINAL entered IDs. Re-match against
  # the CONFIRMED ID here so reviewer corrections are reflected explicitly.
  if(is.data.frame(ctx$roster) && nrow(ctx$roster)) {
    ix<-match(d$confirmed_participant_id,as.character(ctx$roster$participant_id))
    d$roster_researcher_after_correction<-as.character(ctx$roster$researcher_id[ix])
    d$roster_completion_after_correction<-as.character(ctx$roster$completion[ix])
    d$roster_eligibility_after_correction<-as.character(ctx$roster$eligibility[ix])
    d$roster_notes_after_correction<-as.character(ctx$roster$reason[ix])
    d$roster_found_after_correction<-!is.na(ix)
  }
  leading<-c("source_row","session_key","source_uuid","original_participant_id",
   "confirmed_participant_id","original_researcher_id","confirmed_researcher_id",
   "correction_reason","correction_reviewed_at","roster_researcher_after_correction","roster_completion_after_correction",
   "roster_eligibility_after_correction","roster_notes_after_correction","all_review_flags",
   "primary_proposed_include","review_decision","review_explanation","primary_reviewed_at","sensitivity_action","sensitivity_note","sensitivity_reviewed_at")
  d[,c(intersect(leading,names(d)),setdiff(names(d),leading)),drop=FALSE]
}

bart575_write_identity_audit <- function(opts,assignments,decisions,sensitivity,cases) {
  folder<-opts$verification_folder %||% ""
  if(!nzchar(folder))return(invisible(FALSE))
  if(!dir.exists(folder))dir.create(folder,recursive=TRUE,showWarnings=FALSE)
  d<-bart575_identity_audit(opts,assignments,decisions,sensitivity,cases)
  if(!nrow(d))return(invisible(FALSE))
  path<-file.path(folder,"03_Original_vs_Confirmed_Identities.csv")
  write_csv(d,path)
  writexl::write_xlsx(list(Identity_Review=d,
    Roster_As_Configured=if(nrow(opts$identity_context$roster))opts$identity_context$roster else data.frame(note="No roster loaded")),
    file.path(folder,"03_Identity_And_Experimenter_Roster.xlsx"))
  invisible(TRUE)
}

# Safe add-back eligibility for the approved dataset. Eligible reasons are
# additionally constrained by the original survey source AND actual trial values.
bart575_addback_from_approved <- function(pre,cfg,approval,settings) {
  req<-c("source_row","final_include","sensitivity_holdout","sensitivity_reason")
  if(!all(req %in% names(approval)))return(list(eligible=integer(),rejected=data.frame()))
  flagged<-approval[tolower(as.character(approval$sensitivity_holdout))=="true" &
                     tolower(as.character(approval$final_include))=="false" &
                     bart589_is_addback(approval$sensitivity_reason),,drop=FALSE]
  if(!nrow(flagged))return(list(eligible=integer(),rejected=data.frame()))
  allow<-as.character(unlist(settings$allow_exclusion_reasons %||% "color_recall_review"))
  rejected<-list();accepted<-integer()
  raw<-pre$raw;flow<-pre$flow
  src<-cfg$experiment$source
  color_spec<-cfg$survey$color_recall
  recall<-as.character(color_spec$column %||% "color_recognition")
  ordercol<-as.character(src$order_column %||% "")
  idrx<-as.character(settings$participant_id_regex %||% "^[1-9][0-9]*$")
  for(j in seq_len(nrow(flagged))) {
    row<-as.integer(flagged$source_row[j]);i<-match(row,flow$row_in_source)
    errors<-character()
    if(is.na(i)){errors<-c(errors,"source row no longer exists")}else{
      pid<-as.character(flow$participant_number[i])
      if(is.na(pid)||!grepl(idrx,pid,perl=TRUE))errors<-c(errors,"missing or invalid confirmed participant ID")
      if(!is.na(pid)&&sum(as.character(flow$participant_number)==pid,na.rm=TRUE)>1L)
        errors<-c(errors,"confirmed participant ID duplicates another survey session")
      # Sensitivity inclusion is currently restricted to color-recognition
      # exclusions. No bypass of other eligibility, identity or mechanics flags.
      codes <- bart575_codes(flow$reason[i])
      extra_review_annotations <- c("manual_exclusion", "reviewer_exclusion", "researcher_exclusion", "manually_excluded")
      disallowed <- setdiff(codes,c(allow,extra_review_annotations))
      if(length(disallowed))errors<-c(errors,paste("additional exclusion flags",paste(disallowed,collapse=",")))
      if(!"color_recall_review" %in% codes)errors<-c(errors,"color issue not recorded for this session")
      if(!"color_recall_review" %in% allow)errors<-c(errors,"profile disallows color add-back")
      if(!recall %in% names(raw)||is.na(empty_to_na(raw[[recall]])[i]))errors<-c(errors,"missing color recall: not a recorded mismatch")
      if(nzchar(ordercol)&&ordercol %in% names(raw) &&
         !as.character(raw[[ordercol]][i]) %in% names(src$order_conditions))errors<-c(errors,"unknown experimental sequence")
      for(f in names(cfg$survey$eligibility)) {
        if(f %in% names(raw) && !as.character(raw[[f]][i]) %in% as.character(unlist(cfg$survey$eligibility[[f]])))
          errors<-c(errors,paste("eligibility failed",f))
      }
      h<-cfg$survey$honesty
      if(!is.null(h$column) && h$column %in% names(raw) &&
         !as.character(raw[[h$column]][i]) %in% as.character(unlist(h$approved_values)))
        errors<-c(errors,"honesty response not approved")
    }
    if(!length(errors))accepted<-c(accepted,row)
    else rejected[[length(rejected)+1L]]<-data.frame(source_row=row,
      sensitivity_reason=as.character(flagged$sensitivity_reason[j]),blockers=paste(errors,collapse="; "),stringsAsFactors=FALSE)
  }
  list(eligible=accepted,rejected=if(length(rejected))do.call(rbind,rejected)else data.frame())
}

bart5813_export_addback_one <- function(pre,cfg,dest,profile_folder, app_override=NULL) {
  ver<-file.path(dest,"verification");approved<-bart5817_state_path(ver,"APPROVED_DECISIONS.csv")
  if(is.null(app_override)&&!file.exists(approved))return(invisible(NULL))
  settings<-bart575_sensitivity_config(profile_folder)
  if(!isTRUE(settings$enabled))return(invisible(NULL))
  app<-if(is.null(app_override)) utils::read.csv(approved,check.names=FALSE,stringsAsFactors=FALSE,colClasses="character") else app_override
  examined<-bart575_addback_from_approved(pre,cfg,app,settings)
  source_rows<-as.integer(examined$eligible)
  report<-file.path(dest,"00_RESULTS")
  if(!dir.exists(report))dir.create(report,recursive=TRUE,showWarnings=FALSE)
  if(!length(source_rows)) {
    if(nrow(examined$rejected))write_csv(examined$rejected,file.path(report,"06_Sensitivity_Addback_Blocked.csv"))
    return(invisible(NULL))
  }
  if(cfg$experiment$source$format!="wide") {
    write_csv(data.frame(status="Add-back scoring is validated for wide exports only; no new analysis performed"),
        file.path(report,"06_Sensitivity_Addback_Blocked.csv"))
    return(invisible(NULL))
  }
  # New sample = originally approved participants PLUS explicitly marked excluded
  # completed sessions. Do not edit the primary 'pre' object or its processed data.
  base_rows<-as.integer(pre$flow$row_in_source[pre$flow$include])
  rows<-unique(c(base_rows,source_rows))
  d<-recover_trials_from_logs(make_long(pre$raw,cfg),pre$raw,pre$logs,cfg)$trials
  d<-d[d$source_row %in% rows,,drop=FALSE]
  valid<-is.finite(d$response) & d$response==floor(d$response) &
    d$response>=as.numeric(cfg$experiment$design$min_target) &
    d$response<=as.numeric(cfg$experiment$design$max_target)
  condition_count<-if(cfg$experiment$design$type=="between")1L else
    length(unlist(cfg$experiment$design$condition_names))
  expected<-as.integer(cfg$experiment$design$trials_per_condition)*condition_count
  confirmed<-integer()
  for(row in source_rows) {
    z<-d[d$source_row==row,,drop=FALSE]
    if(nrow(z)!=expected || any(duplicated(z[,c("condition","trial"),drop=FALSE])) ||
       !all(valid[d$source_row==row] %in% TRUE)) {
      examined$rejected<-rbind(examined$rejected,data.frame(source_row=row,
       sensitivity_reason="Add-back request",blockers="Incomplete, duplicated or invalid balloon responses",stringsAsFactors=FALSE))
    } else confirmed<-c(confirmed,row)
  }
  if(nrow(examined$rejected))write_csv(examined$rejected,file.path(report,"06_Sensitivity_Addback_Blocked.csv"))
  if(!length(confirmed))return(invisible(NULL))
  rows<-unique(c(base_rows,confirmed))
  d<-d[d$source_row %in% rows,,drop=FALSE]
  d$participant_number<-as.character(pre$flow$participant_number[match(d$source_row,pre$flow$row_in_source)])
  if(any(is.na(d$participant_number)))stop("Sensitivity add-back contains missing ID")
  if(anyDuplicated(as.character(pre$flow$participant_number[match(rows,pre$flow$row_in_source)])))
    stop("Sensitivity add-back would duplicate a confirmed participant ID")
  extra<-pre;extra$trials<-d
  scored<-score_balloons(extra,cfg)
  meta<-clean_survey(pre$raw[rows,,drop=FALSE],cfg)
  # PsyToolkit exports native summary columns. Keep them but do not let a merge
  # silently create red_intended_mean.x/.y and break the analysis.
  duplicates<-intersect(setdiff(names(meta),"participant_number"),names(scored$summary))
  if(length(duplicates))names(meta)[match(duplicates,names(meta))]<-paste0("native_",duplicates)
  a<-merge(meta,scored$summary,by="participant_number",all.y=TRUE,sort=FALSE)
  a<-a[match(as.character(pre$flow$participant_number[match(rows,pre$flow$row_in_source)]),a$participant_number),,drop=FALSE]
  if(cfg$experiment$design$type!="within") {
    write_csv(data.frame(status="Supplementary add-back comparison currently requires within-subject scores"),
      file.path(report,"06_Sensitivity_Addback_Blocked.csv"))
    return(invisible(NULL))
  }
  tests<-run_tests(a,cfg,scored)
  primary_ids<-as.character(pre$flow$participant_number[pre$flow$include])
  primary_a<-a[as.character(a$participant_number) %in% primary_ids,,drop=FALSE]
  primary_scored<-scored
  primary_scored$condition<-scored$condition[scored$condition$participant_number%in%primary_ids,,drop=FALSE]
  primary_scored$trials<-scored$trials[scored$trials$participant_number%in%primary_ids,,drop=FALSE]
  tests_primary<-run_tests(primary_a,cfg,primary_scored)
  if(!is.data.frame(tests)||!nrow(tests))return(invisible(NULL))
  # This is a secondary sensitivity analysis. Never allow testing-mode output to
  # create inferential claims. Use the same gate as the registered pipeline.
  gate<-if(exists("bart53_inference_allowed",mode="function"))isTRUE(bart53_inference_allowed(cfg))else FALSE
  if(!gate) {
    for(x in c("tests","tests_primary")) {
      value<-get(x)
      pnames<-grep("(^p_|_p$|^p_value$|_p_value$|^wilcoxon_p$)",names(value),value=TRUE)
      for(k in pnames)value[[k]]<-NA_real_
      value$status<-"descriptive_only_inference_disabled"
      assign(x,value)
    }
  }
  tests$analysis_label<-"SUPPLEMENTARY ADD-BACK SENSITIVITY ONLY; NOT REGISTERED PRIMARY COHORT"
  tests$added_n<-length(confirmed)
  cfgfile<-file.path(profile_folder,"sensitivity_review.yml")
  if(file.exists(cfgfile))tests$sensitivity_config_md5<-unname(tools::md5sum(cfgfile))
  tests_primary$analysis_label<-"REGISTERED PRIMARY COHORT (comparison only)"
  tests_primary$added_n<-0L
  if("sensitivity_config_md5" %in% names(tests))tests_primary$sensitivity_config_md5<-tests$sensitivity_config_md5[1]
  comparison<-rbind(tests_primary,tests)
  # Avoid printing private original IDs in report titles. ID ledger is in verification.
  expanded<-data.frame(source_row=rows,participant_number=as.character(pre$flow$participant_number[
    match(rows,pre$flow$row_in_source)]),cohort=ifelse(rows %in% confirmed,
       "sensitivity_only_addback","registered_primary"),stringsAsFactors=FALSE)
  if(exists("bart18_capture",mode="function"))bart18_capture(dest,a,expanded)
 write_csv(expanded,file.path(report,"06_Sensitivity_Expanded_Cohort.csv"))
  write_csv(comparison,file.path(report,"06_Sensitivity_Cohort_Comparison.csv"))
  write_csv(tests,file.path(report,"06_Sensitivity_Addback_Results.csv"))
  writexl::write_xlsx(list(Primary_Vs_Sensitivity=comparison,
    Expanded_Cohort=expanded,
    Source_Of_Additions=app[match(confirmed,as.integer(app$source_row)),
      intersect(c("source_row","final_participant_id","final_include","sensitivity_reason"),names(app)),drop=FALSE]),
    file.path(report,"06_Sensitivity_Added_Excluded_Sessions.xlsx"))
  # Additional readable view. The canonical outputs in 00_RESULTS remain intact.
  view<-file.path(dest,"analyzed","sensitivity")
  dir.create(view,recursive=TRUE,showWarnings=FALSE)
  for(name in c("06_Sensitivity_Expanded_Cohort.csv",
    "06_Sensitivity_Cohort_Comparison.csv","06_Sensitivity_Addback_Results.csv",
    "06_Sensitivity_Added_Excluded_Sessions.xlsx")) {
    file.copy(file.path(report,name),file.path(view,name),overwrite=TRUE)
  }
  invisible(tests)
}


bart575_show_identity_summary <- function(opts,row,assignments) {
  ctx<-opts$identity_context
  if(is.null(ctx) || !isTRUE(ctx$enabled))return(invisible(NULL))
  current<-bart56_apply_assignments(opts$pre,ctx,assignments,opts$cfg)
  # The live identity display needs only the source and corrected identity table.
  # Do NOT use nonexistent bart55_empty_* placeholder constructors here.
  # The complete review/decision/sensitivity audit is written separately by store().
  d<-bart56_identity_table(ctx,current,assignments)
  if(!is.data.frame(d) || !nrow(d))return(invisible(NULL))
  # Re-match the roster against the CORRECTED participant ID, never the entered ID.
  if(is.data.frame(ctx$roster) && nrow(ctx$roster) &&
     "participant_id" %in% names(ctx$roster)) {
    ix<-match(as.character(d$confirmed_participant_id),
              as.character(ctx$roster$participant_id))
    for(pair in list(c("roster_researcher_after_correction","researcher_id"),
                     c("roster_completion_after_correction","completion"),
                     c("roster_notes_after_correction","reason"))) {
      d[[pair[[1L]]]]<-if(pair[[2L]] %in% names(ctx$roster))
        as.character(ctx$roster[[pair[[2L]]]][ix]) else rep(NA_character_,nrow(d))
    }
  }
  i<-match(as.integer(row),as.integer(d$source_row))
  if(is.na(i))return(invisible(NULL))
  safe<-function(x){
    if(exists("bart573_safe_id",mode="function"))bart573_safe_id(x)else bart57_val(x)
  }
  cat("ID RECONCILIATION:\n")
  cat("  Participant: entered",safe(d$original_participant_id[i]),
      "| confirmed",safe(d$confirmed_participant_id[i]),"\n")
  cat("  Researcher: entered",bart57_val(d$original_researcher_id[i]),
      "| confirmed",bart57_val(d$confirmed_researcher_id[i]),"\n")
  if("roster_researcher_after_correction" %in% names(d)) {
    cat("  Experimenter log: expected researcher",bart57_val(d$roster_researcher_after_correction[i]),
      "| completion",bart57_val(d$roster_completion_after_correction[i]),"\n")
    cat("  Experimenter notes:",bart5814_note(d$roster_notes_after_correction[i],78L),"\n")
  }
  if(!is.na(d$correction_reason[i]) && nzchar(d$correction_reason[i]))
    cat("  ID correction evidence:",d$correction_reason[i],"\n")
  invisible(d[i,,drop=FALSE])
}

# v58.11: display only; do not change review/approval decisions.
bart5811_review_status <- function(row, flow, decisions, sensitivity) {
  ix <- match(as.integer(row), as.integer(flow$row_in_source))
  if (is.na(ix)) return(invisible(NULL))
  keep <- bart57_current_inclusion(flow, decisions)
  proposed <- if (isTRUE(flow$include[ix])) "INCLUDE" else if (identical(as.logical(flow$include[ix]), FALSE)) "EXCLUDE" else "UNKNOWN"
  current <- if (isTRUE(keep[ix])) "INCLUDE" else if (identical(as.logical(keep[ix]), FALSE)) "EXCLUDE" else "UNKNOWN"
  d <- decisions[which(as.integer(decisions$source_row) == as.integer(row)), , drop=FALSE]
  action <- if(nrow(d) && "action" %in% names(d)) as.character(tail(d$action,1L)) else ""
  s <- sensitivity[which(as.integer(sensitivity$source_row) == as.integer(row)), , drop=FALSE]
  reason <- if(nrow(s)) as.character(tail(s$reason,1L)) else ""
  cat("\nYOUR REVIEW STATUS (not final cohort approval):\n")
  cat("  Automatic recommendation:", proposed, "\n")
  if(nrow(d)) cat("  Primary:", current, "| SAVED decision:", action, "\n")
  else cat("  Primary:", current, "| NOT YET REVIEWED (automatic suggestion)\n")
  if(isTRUE(bart589_is_addback(reason))) {
    cat("  Sensitivity:", bart589_group_label(bart589_group_key(reason)), "| ADD-BACK REQUESTED", if(isTRUE(keep[ix])) "(conflicts with current primary inclusion)" else "(primary excluded; eligibility still checked)", "\n")
  } else if(isTRUE(bart589_is_holdout(reason))) {
    cat("  Sensitivity:", bart589_group_label(bart589_group_key(reason)), "| HOLDOUT REQUESTED", if(!isTRUE(keep[ix])) "(conflicts with current primary exclusion)" else "(primary included)", "\n")
  } else cat("  Sensitivity: NONE", if(!is.na(reason) && nzchar(reason)) "(note/removal is not membership)" else "", "\n")
  invisible(NULL)
}

# v58.13: roster context for manual corrections, not automatic assignments.
bart5813_roster_context <- function(opts,row,assignments) {
  ctx <- opts$identity_context
  if(is.null(ctx)||!isTRUE(ctx$enabled)||!is.data.frame(ctx$roster)||!nrow(ctx$roster)) return(invisible(NULL))
  r <- ctx$roster
  if(!all(c("participant_id","researcher_id") %in% names(r))) return(invisible(NULL))
  current <- bart56_apply_assignments(opts$pre,ctx,assignments,opts$cfg)
  d <- bart56_identity_table(ctx,current,assignments)
  if(!is.data.frame(d)||!nrow(d)) return(invisible(NULL))
  i <- match(as.integer(row),as.integer(d$source_row));if(is.na(i)) return(invisible(NULL))
  canon <- function(x) sub("^([0-9]+)\\.0+$","\\1",trimws(as.character(x)))
  ids <- canon(r$participant_id); claims <- canon(d$confirmed_participant_id)
  pid <- claims[i]; researcher <- toupper(trimws(as.character(d$confirmed_researcher_id[i])))
  ri <- match(pid,ids)
  matched <- !is.na(ri)&&sum(claims==pid,na.rm=TRUE)==1L&&!is.na(researcher)&&identical(researcher,toupper(trimws(as.character(r$researcher_id[ri]))))
  getcol <- function(n) if(n %in% names(r)) as.character(r[[n]]) else rep("",nrow(r))
  occupied <- vapply(ids,function(id) {
    if(is.na(id)||!nzchar(id)) return("unknown")
    hits <- d$source_row[which(!is.na(claims)&claims==id&as.integer(d$source_row)!=as.integer(row))]
    if(length(hits)) paste0("used: row ",paste(hits,collapse=",")) else "unclaimed"
  },character(1))
  t <- data.frame(ID=ids,Researcher=getcol("researcher_id"),Completion=getcol("completion"),Eligibility=getcol("eligibility"),Status=occupied,Notes=getcol("reason"),stringsAsFactors=FALSE)
  # Show all roster assignments, including occupied ones; sort unclaimed first.
  t <- t[order(t$Status!="unclaimed",toupper(t$Researcher),suppressWarnings(as.numeric(t$ID)),t$ID,na.last=TRUE),,drop=FALSE]
  cat("\nEXPERIMENTER LOG - assigned IDs (unclaimed first)\n")
  attr(t,"matched") <- matched
  print(t,row.names=FALSE,right=FALSE,na.print="-")
  cat("Unclaimed means no other session currently has that confirmed ID; it does NOT establish identity. Enter corrected participant/researcher using R.\n")
  invisible(t)
}
bart5813_previous_identity <- bart575_show_identity_summary
bart575_show_identity_summary <- function(opts,row,assignments) {
  result <- bart5813_previous_identity(opts,row,assignments)
  bart5813_roster_context(opts,row,assignments)
  invisible(result)
}

bart575_export_addback <- function(pre,cfg,dest,profile_folder) {
  result <- bart5813_export_addback_one(pre,cfg,dest,profile_folder)
  f <- bart5817_state_path(file.path(dest,"verification"),"APPROVED_DECISIONS.csv")
  if(!file.exists(f)) return(invisible(result))
  app <- utils::read.csv(f,check.names=FALSE,stringsAsFactors=FALSE,colClasses="character")
  if(!all(c("sensitivity_reason","final_include") %in% names(app))) return(invisible(result))
  flagged <- bart589_is_addback(app$sensitivity_reason) & tolower(app$final_include)=="false"
  keys <- vapply(app$sensitivity_reason,bart589_group_key,character(1))
  for(g in unique(keys[which(flagged)])) {
    # Never edit the approved file. Only restrict a temporary approval view.
    a <- app
    a$sensitivity_holdout[which(flagged & keys!=g)] <- "FALSE"
    folder <- file.path(dest,"analyzed","sensitivity","groups",g)
    dir.create(folder,recursive=TRUE,showWarnings=FALSE)
    bart5813_export_addback_one(pre,cfg,folder,profile_folder,a)
  }
  invisible(result)
}
# v58.14: compact identity view and independent, run-bound demographic coding.
bart5814_text <- function(x) {
  x <- as.character(x); x[is.na(x)] <- ""; trimws(x)
}
bart5814_note <- function(x, width=58L) {
  x <- gsub("[[:space:]]+", " ", bart5814_text(x))
  x <- sub("^\\|[ ]*notes:[ ]*", "", x, ignore.case=TRUE)
  x <- ifelse(nzchar(x),x,"-")
  ifelse(nchar(x)>width,paste0(substr(x,1L,width-3L),"..."),x)
}
# Keep the existing v58.13 occupancy computation, suppress its wrapping print.
bart5814_roster_table <- bart5813_roster_context
bart5813_roster_context <- function(opts,row,assignments,full=FALSE) {
  t <- NULL
  invisible(capture.output(t <- bart5814_roster_table(opts,row,assignments)))
  if(isTRUE(full) && is.null(t)) {
    # Normal matches don't need the old candidate list. The full log remains
    # available in the already-written identity workbook.
    cat("Current ID matches roster; full roster: verification/03_Identity_And_Experimenter_Roster.xlsx\n")
    return(invisible(NULL))
  }
  if(is.null(t)||!nrow(t))return(invisible(NULL))
  if(!full && isTRUE(attr(t,"matched")))return(invisible(t))
  if(!full && exists("bart574_evidence",mode="function")) {
    e <- tryCatch(bart574_evidence(opts,row),error=function(e)NULL)
    if(!is.null(e) && isTRUE(e$survey_valid==0L)) return(invisible(t))
  }
  use <- if(full) seq_len(nrow(t)) else which(t$Status=="unclaimed" &
    tolower(bart5814_text(t$Completion)) %in% c("done","completed","complete"))
  cat("\nROSTER | ",if(full) "all assignments" else "unclaimed completed assignments", "\n",sep="")
  if(!length(use))cat("  No unclaimed completed assignments. L = full roster.\n")
  for(i in use) {
    note <- if(full) gsub("[[:space:]]+"," ",bart5814_text(t$Notes[i])) else bart5814_note(t$Notes[i])
    cat(sprintf("  %s | %s | %s | %s%s%s\n",t$ID[i],bart5814_text(t$Researcher[i]),
      bart5814_text(t$Completion[i]),t$Status[i],
      if(nzchar(bart5814_text(t$Eligibility[i])))paste0(" | ",t$Eligibility[i])else "",
      if(nzchar(note)&&note!="-")paste0(" | ",note)else ""))
  }
  if(!full)cat("  L = full roster/notes | R = correct IDs. Unclaimed is not proof of identity.\n")
  invisible(t)
}

# Source fields are discovered, never rewritten. Explicit per-profile mappings
# may be supplied in category_review.yml: fields: {field: {labels: {code: label}}}.
bart5814_fields <- function(raw,profile="") {
  other <- grep("_other$",names(raw),value=TRUE)
  base <- sub("_other$","",other); ok <- base %in% names(raw)
  out <- setNames(as.list(other[ok]),base[ok])
  if("education_field" %in% names(raw))out[["education_field"]] <- "education_field"
  p <- file.path(profile,"category_review.yml")
  if(nzchar(profile)&&file.exists(p)) {
    cfg <- yaml::read_yaml(p)$fields
    for(f in names(cfg)) {
      col <- cfg[[f]]$text_column
      if(!is.null(col)&&f %in% names(raw)&&col %in% names(raw))out[[f]]<-col
    }
  }
  out
}
bart5814_labels <- function(raw,field,profile="") {
  vals <- unique(bart5814_text(raw[[field]])); vals <- vals[nzchar(vals)]
  labels <- setNames(vals,vals)
  if(field!="education_field") {
    labels <- setNames(ifelse(grepl("^[0-9]+$",vals),paste("Code",vals),vals),vals)
  }
  survey_file<-file.path(profile,"survey.yml")
  if(nzchar(profile)&&file.exists(survey_file)) {
    specs<-yaml::read_yaml(survey_file)$fields
    for(spec in specs) {
      if(!is.list(spec)||!identical(as.character(spec$column),field))next
      for(k in c("labels","code_labels","codes","mapping","map")) {
        candidate<-unlist(spec[[k]],use.names=TRUE)
        if(length(candidate)&&!is.null(names(candidate))&&all(grepl("^[0-9]+$",names(candidate)))&&is.character(candidate))labels[names(candidate)]<-candidate
      }
    }
  }
  p <- file.path(profile,"category_review.yml")
  if(nzchar(profile)&&file.exists(p)) {
    custom <- unlist(yaml::read_yaml(p)$fields[[field]]$labels,use.names=TRUE)
    if(length(custom)) labels[names(custom)] <- as.character(custom)
  }
  labels
}
bart5814_raw_label <- function(code,labels) {
  if(!nzchar(code))return("Missing")
  val <- unname(labels[code]); if(length(val)&&!is.na(val))val else code
}
bart5814_queue <- function(raw,profile="") {
  fields <- bart5814_fields(raw,profile)
  if(!"participant" %in% names(raw))return(data.frame()) # stable PsyToolkit session key required
  result <- lapply(names(fields),function(f) {
    text <- bart5814_text(raw[[fields[[f]]]])
    i <- which(nzchar(text)&nzchar(bart5814_text(raw$participant)))
    data.frame(source_row=i,session=bart5814_text(raw$participant[i]),field=rep(f,length(i)),
      raw_code=bart5814_text(raw[[f]][i]),raw_text=text[i],stringsAsFactors=FALSE)
  })
  if(length(result))do.call(rbind,result) else data.frame()
}
bart5814_empty <- function()data.frame(source_row=integer(),session=character(),field=character(),raw_code=character(),raw_text=character(),category=character(),action=character(),reviewed_at=character(),stringsAsFactors=FALSE)
bart5814_read <- function(folder,q) {
  p <- bart5817_state_path(folder,"05_Category_Review_Draft.rds")
  if(!file.exists(p))return(bart5814_empty())
  d <- readRDS(p)
  if(!is.data.frame(d)||!identical(names(d),names(bart5814_empty())))stop("Invalid category review ledger")
  if(nrow(d))for(i in seq_len(nrow(d))) {
    hit <- which(q$source_row==d$source_row[i]&q$session==d$session[i]&q$field==d$field[i]&q$raw_code==d$raw_code[i]&q$raw_text==d$raw_text[i])
    if(length(hit)!=1L)stop("Category review ledger no longer matches saved source; no coding applied")
  }
  d
}
bart5814_save <- function(folder,d) {
  dir.create(folder,recursive=TRUE,showWarnings=FALSE)
  p<-bart5817_state_path(folder,"05_Category_Review_Draft.rds");tmp<-tempfile(tmpdir=folder);backup<-paste0(p,".previous")
  saveRDS(d,tmp)
  if(file.exists(p)&&!file.copy(p,backup,overwrite=TRUE))stop("Could not back up category review")
  if(!file.copy(tmp,p,overwrite=TRUE)) {if(file.exists(backup))file.copy(backup,p,overwrite=TRUE);unlink(tmp);stop("Could not save category review")}
  unlink(tmp)
  utils::write.csv(d,file.path(folder,"05_Category_Review_Draft.csv"),row.names=FALSE,na="")
  invisible(d)
}
bart5814_review_other_manual <- function(opts,flow=NULL,decisions=NULL,initial=NULL) {
  raw<-opts$source_raw;folder<-opts$verification_folder; profile<-opts$profile_dir
  if(is.null(profile))profile<-""
  if(!is.data.frame(raw)||is.null(folder)||!nzchar(folder)){cat("Category review unavailable for this input.\n");return(invisible(NULL))}
  q<-bart5814_queue(raw,profile); if(!nrow(q)){cat("No text responses to code.\n");return(invisible(NULL))}
  d<-bart5814_read(folder,q); key<-function(x)paste(x$source_row,x$field,sep="::")
  skipped<-integer()
  repeat {
    pending<-setdiff(which(!key(q)%in%key(d)),skipped)
    cat("\nRESPONSE CODING | ",sum(key(q)%in%key(d)),"/",nrow(q)," reviewed\n",sep="")
    if(length(pending))cat("Enter = next unreviewed | V = list all | B = back\n")else cat("V = review/edit existing | Enter/B = back\n")
    cmd<-if(!is.null(initial))as.character(initial)else toupper(trimws(bart55_prompt("Choice: ")))
    if(cmd %in% c("B","Q") || (!nzchar(cmd)&&!length(pending)))return(invisible(d))
    if(cmd=="V") {
      for(j in seq_len(nrow(q)))cat(sprintf("%d) row %d | %s | %s%s\n",j,q$source_row[j],q$field[j],bart5814_note(q$raw_text[j],48),if(key(q)[j]%in%key(d))" [coded]"else""))
      cmd<-trimws(bart55_prompt("Response number (Enter = back): "))
      if(!nzchar(cmd)||toupper(cmd)%in%c("B","Q"))next
      j<-suppressWarnings(as.integer(cmd))
    } else if(!nzchar(cmd))j<-pending[1L] else j<-suppressWarnings(as.integer(cmd))
    if(is.na(j)||j<1L||j>nrow(q))next
    x<-q[j,,drop=FALSE];f<-x$field;labels<-bart5814_labels(raw,f,profile)
    original<-bart5814_raw_label(x$raw_code,labels)
    existing<-unique(c(unname(labels),d$category[d$field==f],bart5817_config_labels(profile,f)))
    existing<-existing[nzchar(existing)&!is.na(existing)]
    suggested<-bart5817_suggest(x,raw,profile)$categories
    cat("\nRow ",x$source_row," | ",f," | Original: ",original,"\nText: ",x$raw_text,"\n",sep="")
    old<-d$category[key(d)==key(x)];if(length(old))cat("Saved: ",paste(old,collapse="; "),"\n",sep="")
    for(k in seq_along(existing))cat(k,") ",existing[k],"\n",sep="")
    cat("Enter = ",if(length(old))paste(old,collapse="; ")else paste(suggested,collapse="; ")," | numbers separated by commas = one/multiple existing categories\n",sep="")
    cat("N = enter new/existing category labels separated by semicolons | K = keep original | S = skip | B = back\n")
    a<-trimws(bart55_prompt("Code: "));u<-toupper(a)
    if(u %in% c("B","Q"))return(invisible(d))
    if(u=="S"){if(!is.null(initial))return(invisible(d));skipped<-unique(c(skipped,j));next}
    if(!nzchar(a))chosen<-if(length(old))old else suggested
    else if(u=="K")chosen<-original
    else if(u=="N") {
      a<-trimws(bart55_prompt("Category labels (semicolon separates categories; Enter cancels): "))
      if(!nzchar(a)||toupper(a)%in%c("B","Q"))next
      chosen<-trimws(strsplit(a,";",fixed=TRUE)[[1L]])
    } else {
      k<-suppressWarnings(as.integer(trimws(strsplit(a,",",fixed=TRUE)[[1L]])))
      if(!length(k)||anyNA(k)||any(k<1L|k>length(existing))){cat("Invalid category choice.\n");next}
      chosen<-existing[k]
    }
    chosen<-chosen[nzchar(chosen)&nchar(chosen)<=100L]; if(!length(chosen))next
    for(k in seq_along(chosen)) {m<-match(tolower(chosen[k]),tolower(existing));if(!is.na(m))chosen[k]<-existing[m]}
    chosen<-chosen[!duplicated(tolower(chosen))]
    if(f=="education_completed"&&length(chosen)>1L) {cat("Note: this reporting view is multi-label; original attainment remains separate.\n")}
    d<-d[key(d)!=key(x),,drop=FALSE]
    add<-x[rep(1L,length(chosen)),,drop=FALSE];add$category<-chosen;add$action<-if(identical(chosen,original))"keep_original"else"explicit_recode";add$reviewed_at<-format(Sys.time(),"%Y-%m-%d %H:%M:%S %z")
    d<-rbind(d,add);bart5814_save(folder,d)
    cat("Saved: ",paste(chosen,collapse="; "),"\n",sep="")
    if(!is.null(initial))return(invisible(d))
  }
}
# Supplementary, descriptive recoded demographic view only. No effect on cohort,
# eligibility, native demographic/primary tests, or sensitivity inclusion.
bart5814_category_tables <- function(raw,rows,ids,d,profile="") {
  fields<-bart5814_fields(raw,profile); members<-list()
  for(f in names(fields)) {
    labels<-bart5814_labels(raw,f,profile)
    for(j in seq_along(rows)) {
      i<-rows[j]; code<-bart5814_text(raw[[f]][i]); orig<-bart5814_raw_label(code,labels)
      a<-d[d$source_row==i&d$field==f,,drop=FALSE];cats<-if(nrow(a))unique(a$category) else orig
      members[[length(members)+1L]]<-data.frame(source_row=i,participant_id=ids[j],field=f,original_code=code,original_label=orig,category=cats,review_status=if(nrow(a))"reviewed"else if(nzchar(bart5814_text(raw[[fields[[f]]]][i])))"unreviewed_original"else"original",stringsAsFactors=FALSE)
    }
  }
  if(!length(members))return(list(members=data.frame(),counts=data.frame()))
  m<-do.call(rbind,members); m<-m[!duplicated(m[,c("source_row","field","category")]),,drop=FALSE]
  n<-aggregate(source_row~field+category,m,length);names(n)[3]<-"n_participants";n$denominator<-length(rows);n$percent<-100*n$n_participants/n$denominator
  n$counting<-"Nonexclusive across categories; unique participants within category"
  list(members=m,counts=n)
}
bart5814_export_categories <- function(pre,dest,profile_folder) {
  folder<-file.path(dest,"verification");ap<-bart5817_state_path(folder,"APPROVED_DECISIONS.csv")
  if(!file.exists(ap)||!file.exists(bart5817_state_path(folder,"05_Category_Review_Draft.rds")))return(invisible(NULL))
  a<-utils::read.csv(ap,stringsAsFactors=FALSE,colClasses="character",check.names=FALSE)
  rows<-as.integer(a$source_row[tolower(a$final_include)=="true"])
  if(anyNA(rows)||anyDuplicated(rows)||!setequal(rows,as.integer(pre$flow$row_in_source[pre$flow$include])))stop("Category reporting: approved cohort and final flow differ")
  if(any(rows<1L|rows>nrow(pre$raw)))stop("Category reporting: source rows out of range")
  ids<-as.character(pre$flow$participant_number[match(rows,pre$flow$row_in_source)])
  if(anyNA(ids)||anyDuplicated(ids))stop("Category reporting: approved IDs not unique")
  q<-bart5814_queue(pre$raw,profile_folder);d<-bart5814_read(folder,q)
  z<-bart5814_category_tables(pre$raw,rows,ids,d,profile_folder)
  if(!nrow(z$members))return(invisible(NULL))
  out<-file.path(dest,"analyzed","demographics","recoded_categories");dir.create(out,recursive=TRUE,showWarnings=FALSE)
  utils::write.csv(z$counts,file.path(out,"Recoded_Category_Counts.csv"),row.names=FALSE)
  utils::write.csv(z$members,file.path(out,"Recoded_Category_Membership.csv"),row.names=FALSE)
  writexl::write_xlsx(list(Counts=z$counts,Membership=z$members,Review_Ledger=d),file.path(out,"Recoded_Demographics.xlsx"))
  writeLines(c("SUPPLEMENTARY DESCRIPTIVE DEMOGRAPHICS: explicit coding applied to approved primary cohort only.","Original survey and native demographic reports unchanged. Multiple labels may overlap; percentages need not sum to 100%.","Education reporting categories are not an ordinal attainment scale. Original attainment is retained in Membership.","Unreviewed text retains original category; see review_status. The ledger is run-bound and checked against source session and values."),file.path(out,"README.txt"))
  unlink(file.path(out,"CATEGORY_REPORT_FAILED.txt"))
  invisible(z)
}
bart5814_previous_export <- bart575_export_addback
bart575_export_addback <- function(pre,cfg,dest,profile_folder) {
  result<-bart5814_previous_export(pre,cfg,dest,profile_folder)
  # Category exports now come from the certified ledger in the structured pipeline.
  # Do not replay an editable draft here.
  invisible(result)
}

# v58.15: recommendation policy and compact case view. No changes to the primary
# preprocessing/eligibility engine or final approval gate.
bart5815_policy <- function(opts) {
  p <- file.path(opts$profile_dir %||% "", "review_recommendations.yml")
  cfg <- if(nzchar(opts$profile_dir %||% "") && file.exists(p)) yaml::read_yaml(p) else list()
  if(is.null(cfg))cfg<-list()
  if(!is.list(cfg))stop("review_recommendations.yml must contain a mapping")
  s<-cfg$color_addback %||% list()
  k<-as.character(s$group %||% "color_recognition")
  if(length(k)!=1L||is.na(k)||!grepl("^[a-z_]+$",k)||k=="legacy_note")stop("Invalid configured sensitivity group key")
  expected<-bart5814_text(s$expected_answer %||% "")
  if(length(expected)!=1L)stop("expected_answer must be a single display label")
  if(!nzchar(expected)) {
    q<-opts$cfg$survey$color_recall
    if(is.list(q))for(n in c("accepted_values","correct_values","expected_values","valid_values","accepted_answers","correct_answer","expected_answer","correct","expected","answer","accepted")) {
      value<-bart5814_text(unlist(q[[n]]))
      if(length(value)==1L && nzchar(value)) {expected<-value;break}
    }
  }
  list(color_enabled=isTRUE(s$enabled %||% TRUE),group=k,expected=expected,
       repair_identity=isTRUE(cfg$repair_identity %||% TRUE))
}
bart5815_codes <- function(row,flow,cases) {
  i<-match(as.integer(row),as.integer(flow$row_in_source))
  a<-if(!is.na(i))bart575_codes(flow$reason[i])else character()
  b<-as.character(cases$category[which(as.integer(cases$source_row)==as.integer(row))])
  unique(c(a,b)[!is.na(c(a,b)) & nzchar(c(a,b))])
}
bart5815_color <- function(row,opts,flow) {
  i<-match(as.integer(row),as.integer(flow$row_in_source))
  col<-as.character(opts$cfg$survey$color_recall$column %||% opts$color_response_column %||% "color_recognition")
  if(length(col)!=1L||is.na(i)||!is.data.frame(opts$source_raw)||!col %in% names(opts$source_raw))return("")
  bart5814_text(opts$source_raw[[col]][i])
}
bart5815_last <- function(tab,row,col) {
  if(!is.data.frame(tab)||!all(c("source_row",col)%in%names(tab)))return("")
  x<-which(as.integer(tab$source_row)==as.integer(row));if(!length(x))return("")
  bart5814_text(tail(tab[[col]][x],1L))
}
bart5815_reason <- function(row,flow,cases,opts,e=NULL,policy=NULL) {
  if(is.null(policy))policy<-bart5815_policy(opts)
  codes<-bart5815_codes(row,flow,cases)
  color<-bart5815_color(row,opts,flow)
  x<-character()
  if("color_recall_review"%in%codes) x<-c(x,if(!nzchar(color))"Color answer missing" else paste0("Color answer '",bart5814_note(color,35L),"' did not pass recall check",if(nzchar(policy$expected))paste0(" (expected ",policy$expected,")")else""))
  if("incomplete_or_invalid_trials"%in%codes) x<-c(x,if(!is.null(e)&&e$planned>0L)paste0("Invalid/incomplete balloon responses: ",e$survey_valid,"/",e$planned," valid")else"Invalid/incomplete balloon responses")
  id<-grepl("^identity_|^researcher_roster_disagreement$",codes)
  if(any(id))x<-c(x,"Participant/researcher ID needs reconciliation")
  for(code in codes[!id & !codes%in%c("color_recall_review","incomplete_or_invalid_trials","roster_eligibility_note")]) {
    label<-if(exists("bart57_reason_label",mode="function"))tryCatch(bart57_reason_label(code),error=function(e)code)else code
    if(length(label)!=1L||is.na(label)||!nzchar(label))label<-code
    x<-c(x,gsub("_"," ",label,fixed=TRUE))
  }
  if("roster_eligibility_note"%in%codes && !"color_recall_review"%in%codes)x<-c(x,"Experimenter log has an eligibility note")
  unique(x)
}
bart5815_identity <- function(opts,assignments,flow,row) {
  ctx<-opts$identity_context;i<-match(as.integer(row),as.integer(flow$row_in_source))
  pid<-bart5814_text(flow$participant_number[i]);r<-"";original<-pid;orig_r<-"";note<-"";status<-"";expected<-"";eligibility<-"";found<-FALSE;corrected<-FALSE
  if(!is.null(ctx)&&isTRUE(ctx$enabled)) {
    d<-bart56_identity_table(ctx,bart56_apply_assignments(opts$pre,ctx,assignments,opts$cfg),assignments)
    j<-match(as.integer(row),as.integer(d$source_row))
    if(!is.na(j)) {
      pid<-bart5814_text(d$confirmed_participant_id[j]);r<-bart5814_text(d$confirmed_researcher_id[j])
      original<-bart5814_text(d$original_participant_id[j]);orig_r<-bart5814_text(d$original_researcher_id[j])
      corrected<-!identical(pid,original)||!identical(toupper(r),toupper(orig_r))
      if(is.data.frame(ctx$roster)&&nrow(ctx$roster)) {
        k<-match(pid,sub("^([0-9]+)\\.0+$","\\1",bart5814_text(ctx$roster$participant_id)))
        if(!is.na(k)) {
          value<-function(n)if(n%in%names(ctx$roster))bart5814_text(ctx$roster[[n]][k])else""
          found<-TRUE;expected<-value("researcher_id");status<-value("completion");eligibility<-value("eligibility");note<-value("reason")
        }
      }
    }
  }
  rx<-as.character(ctx$regex %||% "^.+$")
  bad<-!nzchar(pid)||!grepl(rx,pid,perl=TRUE)||sum(as.character(flow$participant_number)==pid,na.rm=TRUE)>1L
  if(exists("bart573_contact_like_id",mode="function"))bad<-bad||isTRUE(bart573_contact_like_id(pid))
  mismatch<-found&&nzchar(expected)&&(!nzchar(r)||toupper(r)!=toupper(expected))
  list(pid=pid,researcher=r,original=original,original_researcher=orig_r,corrected=corrected,bad=bad,mismatch=mismatch,found=found,expected=expected,completion=status,eligibility=eligibility,note=note)
}
bart5815_recommend <- function(row,flow,cases,opts,assignments,e=NULL,id=NULL) {
  i<-match(as.integer(row),as.integer(flow$row_in_source));stopifnot(!is.na(i))
  policy<-bart5815_policy(opts); codes<-bart5815_codes(row,flow,cases)
  if(is.null(e))e<-bart574_evidence(opts,row)
  if(is.null(id))id<-bart5815_identity(opts,assignments,flow,row)
  color<-bart5815_color(row,opts,flow)
  reasons<-bart5815_reason(row,flow,cases,opts,e,policy)
  base<-isTRUE(flow$include[i]);basecodes<-bart575_codes(flow$reason[i])
  color_issue<-"color_recall_review"%in%codes
  hard<-any(grepl("^eligibility_|^honesty_flag$|^incomplete_trials$|^incomplete_or_invalid_trials$|^native_log_disagreement$|^log_threshold_conflict$|^independent_mechanics_disagreement$|^missing_or_unknown_group$",codes)) || (color_issue&&!nzchar(color))
  # Zero recorded responses are concrete evidence of incomplete task data in the mapped wide design.
  if(e$planned>0L && e$survey_valid==0L && e$log_unique==0L)hard<-TRUE
  # Survey-log differences concerning fields other than identity do not justify an ID assignment.
  idlog<-cases[which(as.integer(cases$source_row)==as.integer(row)&as.character(cases$category)=="survey_log_disagreement"),,drop=FALSE]
  identity_log<-nrow(idlog)>0L&&"detail"%in%names(idlog)&&any(grepl("researcher|participant_number|participant_id",idlog$detail,ignore.case=TRUE),na.rm=TRUE)
  idflag<-any(grepl("^identity_|^researcher_roster_disagreement$",codes))||identity_log
  need_id<-id$bad||id$mismatch||(idflag&&!id$corrected)
  # A known hard exclusion takes priority over repair. Identity-only defects
  # must be resolved using the existing R workflow; they are never auto-included.
  kind<-if(hard)"exclude"else if(policy$repair_identity&&need_id)"repair"else if(base)"include"else"exclude"
  if(kind=="include"&&any(grepl("^age_conflicts|^age_needs",codes)))kind<-"check"
  if(kind=="exclude"&&!hard&&idflag&&id$corrected&&!need_id&&!color_issue&&length(basecodes)&&all(grepl("^identity_|^researcher_roster_disagreement$",basecodes)))kind<-"check"
  if(kind=="exclude"&&!hard&&color_issue&&nzchar(color)&&policy$color_enabled&&!need_id&&!any(grepl("^age_conflicts|^age_needs",codes))) {
    blocked<-bart575_can_addback(row,flow,opts,cases)
    if(is.null(blocked))kind<-"addback" else reasons<-c(reasons,paste("Sensitivity not recommended:",blocked))
  }
  if(id$corrected&&!need_id)reasons<-setdiff(reasons,"Participant/researcher ID needs reconciliation")
  if(kind=="repair")reasons<-unique(c("Resolve identity before cohort decision",reasons))
  if(kind=="exclude"&&hard&&!length(reasons))reasons<-"No valid recorded task data or required eligibility check failed"
  if(!length(reasons))reasons<-if(base)"No exclusion flags"else"Existing engine recommends exclusion; inspect full evidence"
  list(kind=kind,group=policy$group,reasons=reasons,base=base,codes=codes,evidence=e,identity=id)
}
bart5815_set_flag <- function(flags,row,key,keep,reason) {
  old<-bart5815_last(flags,row,"reason")
  active<-if(keep)isTRUE(bart589_is_holdout(old))else isTRUE(bart589_is_addback(old))
  if(active&&identical(bart589_group_key(old),key))return(flags)
  marker<-paste0(if(keep)"SENS_HOLDOUT:"else"SENS_ADD_BACK:",key," | ",reason)
  if(nzchar(old))marker<-paste0(marker," | prior record: ",old)
  flags<-flags[which(as.integer(flags$source_row)!=as.integer(row)),,drop=FALSE]
  rbind(flags,data.frame(source_row=as.integer(row),reason=marker,reviewed_at=format(Sys.time(),"%Y-%m-%d %H:%M:%S %z"),stringsAsFactors=FALSE))
}
bart5815_default <- function(rec,row,flow,decisions,flags) {
  saved<-bart5815_last(decisions,row,"action")
  old<-bart5815_last(flags,row,"reason")
  keep<-isTRUE(bart57_current_inclusion(flow,decisions)[match(row,flow$row_in_source)])
  active<-isTRUE(bart589_is_addback(old))||isTRUE(bart589_is_holdout(old))
  # Explicit removals and earlier selections are not overwritten on Enter.
  if(rec$kind=="repair"&&(!nzchar(saved)||keep))return("R")
  if(nzchar(saved)&&!(rec$kind=="addback"&&!keep&&!active&&!startsWith(old,"SENS_REMOVED:")))return("advance")
  if(rec$kind=="repair")return("R")
  if(rec$kind=="check")return("check")
  if(rec$kind=="addback"&&!active&&!startsWith(old,"SENS_REMOVED:")&&!keep)return("addback")
  if(rec$kind%in%c("exclude","addback"))return("exclude")
  "K"
}
bart5815_accept <- function(rec,row,flow,decisions,flags) {
  what<-bart5815_default(rec,row,flow,decisions,flags)
  if(what%in%c("addback","exclude")) {
    if(!nzchar(bart5815_last(decisions,row,"action")))
      decisions<-bart57_save_decision(decisions,row,"exclude",paste(rec$reasons,collapse="; "))
    if(what=="addback")flags<-bart5815_set_flag(flags,row,rec$group,FALSE,paste(rec$reasons,collapse="; "))
    what<-"save_advance"
  }
  list(action=what,decisions=decisions,flags=flags)
}
bart5815_show_case <- function(row,opts,flow,cases,decisions,assignments,flags) {
  rec<-bart5815_recommend(row,flow,cases,opts,assignments);e<-rec$evidence;id<-rec$identity
  safe<-bart5816_safe_id
  i<-match(row,flow$row_in_source)
  color<-bart5815_color(row,opts,flow)
  age<-if(exists("bart573_age_info",mode="function"))bart573_age_info(opts$source_raw,opts$cfg,i)$label else "not displayed"
  cat("\nResearcher ",safe(id$researcher)," | PID ",safe(id$pid)," | row ",row," | age ",age," | color ",if(nzchar(color))bart5814_note(color,30L)else"missing","\n",sep="")
  if(id$corrected)cat("  Entered researcher, PID: ",safe(id$original_researcher),", ",safe(id$original)," -> confirmed ",safe(id$researcher),", ",safe(id$pid),"\n",sep="")
  if(nrow(e$survey)) {
    counts<-vapply(unique(e$survey$condition),function(s){z<-e$survey[e$survey$condition==s,,drop=FALSE];paste0(s," ",sum(z$valid),"/",nrow(z))},character(1))
    cat("  Valid balloons: ",paste(counts,collapse=" | ")," | log pairs ",e$log_unique,"\n",sep="")
  }else cat("  Recorded log pairs: ",e$log_unique," (no mapped survey targets)\n",sep="")
  if(id$found)cat("  Roster: ",id$expected," / ",if(nzchar(id$completion))id$completion else"-",if(nzchar(id$eligibility))paste0(" / ",id$eligibility)else"",if(nzchar(id$note))paste0(" | ",bart5814_note(id$note,60L))else"","\n",sep="")
  label<-switch(rec$kind,repair="FIX ID (not a final exclusion)",addback=paste0("EXCLUDE primary + ",bart589_group_label(rec$group)," sensitivity"),exclude="EXCLUDE",include="INCLUDE",check="REVIEW discrepancy")
  cat("  Recommended: ",label,"\n",sep="")
  cat(paste(strwrap(paste(rec$reasons,collapse="; "),width=100L,initial="  Why: ",prefix="       "),collapse="\n"),"\n",sep="")
  saved<-bart5815_last(decisions,row,"action");old<-bart5815_last(flags,row,"reason")
  keep<-isTRUE(bart57_current_inclusion(flow,decisions)[i])
  primary<-if(nzchar(saved))paste0(if(keep)"included"else"excluded"," (saved)")else"pending"
  group<-if(isTRUE(bart589_is_addback(old)))paste0(bart589_group_label(bart589_group_key(old))," (add-back requested)")else if(isTRUE(bart589_is_holdout(old)))paste0(bart589_group_label(bart589_group_key(old))," (holdout)")else"none"
  cat("  Saved: ",primary," | sensitivity: ",group,"\n",sep="")
  default<-bart5815_default(rec,row,flow,decisions,flags)
  if(rec$kind=="repair")cat("  Enter/R opens the available roster assignments. L = full crosswalk.\n")
  enter<-switch(default,R="fix IDs",addback="exclude + add to sensitivity",exclude="exclude",advance="keep saved / next",check="review required (choose I/E)",K="accept include")
  cat("  Enter: ",enter," | E exclude | I include if eligible | R fix ID | S sensitivity\n",sep="")
  cat("  V full details | D balloons | L roster | T text coding | N skip | B back | M menu | Q save/quit\n")
  invisible(rec)
}
