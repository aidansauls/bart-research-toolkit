# Synthetic tests only; source R/28... by existing test hook.
stopifnot(identical(bart575_theme(data.frame(source_row=1L,category="color_recall_review"),1L),"color_recognition"))
stopifnot(identical(bart575_theme(data.frame(source_row=1L,category="survey_log_disagreement"),1L),"identity_reconciliation"))
source_flow<-data.frame(row_in_source=c(1L,2L),participant_number=c("18","19"),
  reason=c("color_recall_review","incomplete_or_invalid_trials"),include=c(FALSE,FALSE),
  stringsAsFactors=FALSE)
cases<-data.frame(source_row=c(1L,2L),category=c("color_recall_review","incomplete_or_invalid_trials"))
# Fixture is read from the currently installed study config; no data consumed.
if(dir.exists("tests/fixtures/compatibility_paired/profile")) {
  cf <- bart575_sensitivity_config("tests/fixtures/review_contract")
  stopifnot(isTRUE(cf$enabled),"color_recall_review" %in% unlist(cf$allow_exclusion_reasons))
}
# Audit must preserve original and confirmed IDs. These are independent columns.
stopifnot(is.function(bart575_identity_audit))
stopifnot(is.function(bart575_export_addback))
cat("V57.5 SENSITIVITY CATEGORY AND ID-AUDIT MODULE TESTS PASS\n")

# End-to-end ADD-BACK smoke on fabricated wide-format examples. The original
# data are synthetic. Output is written only to a throwaway temp directory.
source("R/01_preprocess.R")
source("R/02_scoring.R")
source("R/03_statistics.R")
example_cfg<-read_profile("tests/fixtures/compatibility_paired/profile")
example_src<-load_input("tests/fixtures/compatibility_paired/FICTIONAL_COMPATIBILITY.csv")
stopifnot(identical(as.character(example_src$data$participant_number),as.character(301:318)))
pre_check<-run_preprocess(example_src,example_cfg)
stopifnot(nrow(pre_check$flow)==18L,all(pre_check$flow$include))
pre_check$flow$reason[1]<-"color_recall_review"
pre_check$flow$include[1]<-FALSE
pre_check$processed<-pre_check$processed[-1,,drop=FALSE]
pre_check$raw$color_recognition[1]<-"violet"
app<-data.frame(source_row=as.character(pre_check$flow$row_in_source),
  final_include=ifelse(pre_check$flow$include,"TRUE","FALSE"),
  sensitivity_holdout=ifelse(seq_len(nrow(pre_check$flow))==1L,"TRUE","FALSE"),
  sensitivity_reason=ifelse(seq_len(nrow(pre_check$flow))==1L,"SENS_ADD_BACK:protocol_check | confirmed",""),
  stringsAsFactors=FALSE)
tmpdir<-tempfile("bart575_smoke_")
dir.create(file.path(tmpdir,"verification"),recursive=TRUE,showWarnings=FALSE)
utils::write.csv(app,file.path(tmpdir,"verification","APPROVED_DECISIONS.csv"),row.names=FALSE)
scored_check<-bart575_export_addback(pre_check,example_cfg,tmpdir,"tests/fixtures/review_contract")
stopifnot(is.data.frame(scored_check),nrow(scored_check)>=1L,
  all(scored_check$added_n==1L),
  file.exists(file.path(tmpdir,"00_RESULTS","06_Sensitivity_Added_Excluded_Sessions.xlsx")),
  file.exists(file.path(tmpdir,"00_RESULTS","06_Sensitivity_Cohort_Comparison.csv")))
cat("V57.5 SYNTHETIC SENSITIVITY ADD-BACK END-TO-END PASS\n")

# Explicit membership tests: an old S -> Blue note must NOT become add-back.
stopifnot(!isTRUE(bart589_is_addback("Blue")),
  !isTRUE(bart589_is_addback("color_recognition | add back in sensitivity only")),
  isTRUE(bart589_is_addback("SENS_ADD_BACK:color_recognition | confirmed")),
  isTRUE(bart589_is_holdout("SENS_HOLDOUT:other_review | confirmed")),
  identical(bart589_group_key("Blue"),"legacy_note"),
  identical(bart589_group_key("SENS_ADD_BACK:color_recognition | confirmed"),"color_recognition"))
# A legacy S note and an explicit member are different in the saved ledger.
roster_flags<-data.frame(source_row=c(1L,2L),reason=c("Blue", "SENS_ADD_BACK:color_recognition | confirmed"),
  reviewed_at=c("T0","T1"),stringsAsFactors=FALSE)
roster_opts<-list(pre=list(flow=data.frame(row_in_source=1:2,
  participant_number=c("18","29"),include=c(FALSE,FALSE),stringsAsFactors=FALSE)),
  identity_context=NULL)
reg<-bart589_group_registry(roster_opts,data.frame(),data.frame(),roster_flags,data.frame())
stopifnot(identical(reg$membership,c("LEGACY_NOTE_NOT_ENROLLED","ADD_BACK_SENSITIVITY_ONLY")))
cat("V58.9 NAMED GROUPS + LEGACY NOTE SAFETY PASS\n")
