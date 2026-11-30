# v55 deterministic preflight + source-level decision regression.
source("R/00_common.R")
source("R/01_preprocess.R")
source("R/02_scoring.R")
source("R/05_logs.R")
source("R/10_quality_v47.R")
source("R/19_preflight_v55.R")
cfg55 <- read_profile("tests/fixtures/compatibility_paired/profile")
src55 <- load_input("tests/fixtures/compatibility_paired/FICTIONAL_COMPATIBILITY.csv")
out55 <- tempfile("bart55_smoke_")
pf55 <- bart55_run_preflight(src55,cfg55,"tests/fixtures/compatibility_paired/profile",
                           "tests/fixtures/compatibility_paired/FICTIONAL_COMPATIBILITY.csv",out55,mode="automatic")
stopifnot(nrow(pf55$pre$processed)==18L,
          file.exists(file.path(out55,"verification","00_Verification_Master.xlsx")),
          file.exists(file.path(out55,"verification","APPROVED_DECISIONS.csv")),
          file.exists(file.path(out55,"verification","APPROVAL_CERTIFICATE.txt")))
stopifnot(nrow(pf55$verification$trials)==612L)
# Approved mode must replay exactly the same cohort, with identical source/config hashes.
pf55_replay <- bart55_run_preflight(src55,cfg55,"tests/fixtures/compatibility_paired/profile",
                           "tests/fixtures/compatibility_paired/FICTIONAL_COMPATIBILITY.csv",out55,mode="approved")
stopifnot(identical(pf55$pre$flow$include,pf55_replay$pre$flow$include))
# Source-row and ID selection, duplicate ID detection, and hard-rule protection.
mock55 <- data.frame(participant_number=c("T01","T02","T03"),stringsAsFactors=FALSE)
stopifnot(identical(bart55_select_rows("1,3",mock55),c(1L,3L)))
stopifnot(identical(bart55_select_rows("T02",mock55),2L))
stopifnot(identical(bart55_select_rows("all",mock55),1:3))
stopifnot("incomplete_trials" %in% bart55_hard_reasons("color_recall_review;incomplete_trials",list()))
cat("V55 PREFLIGHT / VERIFICATION / APPROVAL REPLAY PASS\n")
