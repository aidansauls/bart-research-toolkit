# Optional private-data integration check, without modifying or publishing data.
source("R/00_common.R")
source("R/01_preprocess.R")
source("R/02_scoring.R")
source("R/05_logs.R")
stopifnot(nzchar(Sys.getenv("BART_LEGACY_TEST_PROFILE")), nzchar(Sys.getenv("BART_LEGACY_TEST_INPUT")))
cfg <- read_profile(Sys.getenv("BART_LEGACY_TEST_PROFILE"))
src <- load_input(Sys.getenv("BART_LEGACY_TEST_INPUT"))
pre <- run_preprocess(src,cfg)
stopifnot(nrow(pre$logs)>=0)
stopifnot(!anyDuplicated(pre$processed$participant_number))
stopifnot(all(table(interaction(pre$trials$source_row,pre$trials$condition,drop=TRUE)) ==
              cfg$experiment$design$trials_per_condition))
stopifnot(all(is.finite(pre$trials$response)))
stopifnot(all(pre$trials$response>=cfg$experiment$design$min_target &
              pre$trials$response<=cfg$experiment$design$max_target))
scored <- score_balloons(pre,cfg)
stopifnot(nrow(scored$summary)==nrow(pre$processed))
if(nrow(pre$log_conflicts))stop("Native and log values conflict; investigate")
log_checks <- check_log_consistency(pre,scored,pre$logs)
if(nrow(log_checks))stopifnot(!any(log_checks$match %in% FALSE))
cat("MIXED-VERSION RECOVERY PASS:",nrow(pre$processed),"participants;",
    nrow(pre$trials),"valid balloon trials\n")
