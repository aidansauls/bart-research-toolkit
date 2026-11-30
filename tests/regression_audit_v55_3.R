# v55.3: Run regression tests individually and report all failures.
# This does not modify scientific data or participant inclusion decisions.
options(warn = 1)
source("R/00_common.R")

regression_files <- c(
  "tests/test_age_refusal.R",
  "tests/test_generic_adapter.R",
  "tests/test_v55_1_smoke_fixes.R",
  "tests/test_v44_safety.R",
  "tests/test_v45_demographics.R",
  "tests/test_v46_layout.R",
  "tests/test_v47_aggregate.R",
  "tests/test_v48_demographic_reporting.R",
  "tests/test_v49_manuscript_outputs.R",
  "tests/test_v50_effects_formats.R",
  "tests/test_v51_methods.R",
  "tests/test_v53_advanced.R",
  "tests/test_v54_reporting.R",
  "tests/test_v55_preflight.R",
  "tests/test_v56_identity.R",
  "tests/test_v57_guided.R"
)

# Private archive recovery is intentionally separate and opt-in.
is_private <- function(path) FALSE
private_ready <- FALSE
input_ready <- FALSE

results <- vector("list", length(regression_files))
cat("\nBART REGRESSION AUDIT — source-level tests\n")
cat("Runs separately from the end-to-end synthetic smoke pipeline.\n\n")
for (i in seq_along(regression_files)) {
  path <- regression_files[[i]]
  cat(sprintf("[%02d/%02d] %s\n", i, length(regression_files), path))
  status <- "PASS"
  detail <- ""
  if (!file.exists(path)) {
    status <- "FAIL"
    detail <- "Regression test file not found"
  } else if (is_private(path) && (!private_ready ||
             (identical(path, "tests/test_legacy_recovery.R") && !input_ready))) {
    status <- "SKIP"
    detail <- "Private fixture/profile not present"
  } else {
    # Keep each test's local variables separate. Shared R modules remain available
    # through the global environment as in the original smoke suite.
    sandbox <- new.env(parent=.GlobalEnv)
    tryCatch(
      source(path, local=sandbox, echo=FALSE),
      error=function(err) {
        status <<- "FAIL"
        detail <<- conditionMessage(err)
      }
    )
  }
  cat(sprintf("    %s%s\n", status, if(nzchar(detail)) paste0(": ",detail) else ""))
  results[[i]] <- data.frame(test=path,status=status,detail=detail,
                             stringsAsFactors=FALSE)
}
report <- do.call(rbind,results)
report_dir <- file.path("outputs", "_regression_audit")
dir.create(report_dir,recursive=TRUE,showWarnings=FALSE)
report_path <- file.path(report_dir,"Regression_Audit.csv")
utils::write.csv(report,report_path,row.names=FALSE,na="")

cat("\nREGRESSION AUDIT SUMMARY\n")
cat(sprintf("PASS: %d  FAIL: %d  SKIP: %d\n",
  sum(report$status=="PASS"),sum(report$status=="FAIL"),sum(report$status=="SKIP")))
cat("Detailed CSV: ",report_path,"\n",sep="")
if(any(report$status=="FAIL")) {
  cat("\nAll detected failures:\n")
  for(j in which(report$status=="FAIL"))
    cat("- ",report$test[j],": ",report$detail[j],"\n",sep="")
  quit(save="no",status=1L)
}
cat("ALL REGRESSION AUDIT TESTS PASSED (or explicitly skipped).\n")
