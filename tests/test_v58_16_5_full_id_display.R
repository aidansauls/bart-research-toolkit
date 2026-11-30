# Self-contained synthetic regression, run against staged source (NOT study data).
options(stringsAsFactors=FALSE)
for(f in c("00_common","01_preprocess","02_scoring","03_statistics","05_logs","06_demographics","07_layout","08_cohort_results","09_aggregate_v47","10_quality_v47","17_advanced_methods_v53","19_preflight_v55","21_design_diagnostics_v56"))source(file.path("R",paste0(f,".R")))
stopifnot(identical(bart56_normalize_researcher(c("nx","Z.M.")),c("NX","ZM")))
flow<-data.frame(row_in_source=1:4,participant_number=c("1",NA,"BAD","2"),include=c(TRUE,FALSE,FALSE,TRUE),reason=c("","incomplete_trials","identity_invalid_format",""))
stopifnot(identical(bart5816_clashes(flow,3L,"2"),4L),length(bart5816_clashes(flow,3L,"19"))==0L)
stopifnot(identical(bart5816_safe_id("2025550147"),"2025550147"),
  identical(bart5816_safe_id("(202) 555-0147"),"(202) 555-0147"),
  isTRUE(bart573_contact_like_id("2025550147")))
# Stable queue: saved rows and rows already handled during the session are skipped,
# despite a repair changing participant sort order/eligibility.
orig_rec<-bart5815_recommend
bart5815_recommend<-function(row,flow,cases,opts,assignments,...)list(kind=if(row==3L)"repair"else"include")
dec<-data.frame(source_row=1L,action="retain",justification="checked",reviewed_at="test")
stopifnot(identical(bart5816_pending(c(1L,3L,4L),4L,flow,data.frame(),list(),bart56_empty_assignments(),dec,bart56_empty_sensitivity()),3L))
stopifnot(identical(bart5816_pending(c(1L,3L,4L),4L,flow,data.frame(),list(),bart56_empty_assignments(),dec,bart56_empty_sensitivity(),TRUE),c(1L,3L)))
bart5815_recommend<-orig_rec
cat("STABLE QUEUE / MISSING-ID COLLISION / FULL ID DISPLAY PASS\n")

# Regression for v58.16 Windows error: vapply defaults to naming output from
# character input, including NA and private phone-like IDs. Never use these
# names as data.frame row names. The entered ID is displayed as a value.
fixture_ids<-c("1",NA_character_,"BAD","2","BAD","", "2025550147")
stopifnot(is.null(names(bart573_safe_id(fixture_ids))),is.null(names(bart5816_safe_id(fixture_ids))))
# The actual overview calls the actual balloon inspector; its inputs must
# have the same shape as options in bart55_run_preflight. A display-only
# fixture with pre=list() has no source mapping and correctly fails.
fixture_n<-length(fixture_ids)
fixture_flow<-data.frame(row_in_source=seq_along(fixture_ids),participant_number=fixture_ids,
  source_id=sprintf("s.00000000-0000-4000-8000-%012d.txt",seq_len(fixture_n)),
  include=c(TRUE,FALSE,FALSE,TRUE,FALSE,FALSE,FALSE),reason=rep("",fixture_n))
fixture_cfg<-read_profile("tests/fixtures/compatibility_paired/profile")
fixture_raw<-data.frame(participant=fixture_flow$source_id,participant_number=fixture_ids,
  color_recognition=rep("amber",fixture_n),stringsAsFactors=FALSE)
# Include one session with zero data and another with only one real target.
# Expected trial slots alone must never count as observed balloons.
for(j in seq_len(17L)) {
  fixture_raw[[sprintf("R%02d_intended_pumps",j)]]<-c(10,NA_real_,15,20,25,30,35)
  fixture_raw[[sprintf("G%02d_intended_pumps",j)]]<-c(12,NA_real_,17,22,27,32,37)
}
for(j in seq_len(17L)) {
  if(j!=1L)fixture_raw[[sprintf("R%02d_intended_pumps",j)]][6L]<-NA_real_
  fixture_raw[[sprintf("G%02d_intended_pumps",j)]][6L]<-NA_real_
}
fixture_opts<-list(source_raw=fixture_raw,pre=list(flow=fixture_flow,raw=fixture_raw,
  trials=data.frame()),cfg=fixture_cfg,inspection_logs=data.frame())
stopifnot(identical(vapply(fixture_flow$row_in_source,function(row)bart57_row_trial_count(fixture_opts,row),integer(1)),c(34L,0L,34L,34L,34L,1L,34L)))
fixture_cases<-bart55_empty_cases()
fixture_decisions<-data.frame(source_row=integer(),action=character(),justification=character(),reviewed_at=character())
fixture_trace<-capture.output(overview<-bart57_show_overview(fixture_opts,fixture_flow,fixture_cases,fixture_decisions))
stopifnot(nrow(overview)==length(fixture_ids),identical(row.names(overview),as.character(seq_along(fixture_ids))),
  setequal(overview$Row,fixture_flow$row_in_source),
  identical(overview$Balloon_trials[match(seq_len(fixture_n),overview$Row)],c(34L,0L,34L,34L,34L,1L,34L)),
  sum(overview$PID=="(missing)")==2L,
  sum(overview$PID=="BAD")==2L,identical(overview$PID[overview$Row==7L],"2025550147"),
  any(grepl("2025550147",fixture_trace,fixed=TRUE)))
cat("COHORT OVERVIEW MISSING / DUPLICATE / CONTACT-LIKE ID / ACTUAL TRIAL COUNTS PASS\n")


cat("FULL ENTERED ID / OVERVIEW REGRESSION PASS\n")
