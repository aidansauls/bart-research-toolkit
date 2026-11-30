# This test uses ONLY GitHub-safe synthetic data.
args <- c("--profile=tests/fixtures/compatibility_paired/profile","--input=tests/fixtures/compatibility_paired/FICTIONAL_COMPATIBILITY.csv","--mode=all","--review=automatic")
r_exe <- Sys.getenv("BART_RSCRIPT",unset="Rscript")
status <- system2(r_exe,c("run_pipeline.R",args))
if(status != 0)stop("Synthetic end-to-end pipeline failed")
folder <- "outputs/FICTIONAL_COMPATIBILITY/data"
stopifnot(file.exists(file.path(folder,"Original_FICTIONAL_COMPATIBILITY.xlsx")))
stopifnot(file.exists(file.path(folder,"Processed_FICTIONAL_COMPATIBILITY.xlsx")))
stopifnot(file.exists(file.path(folder,"Analyzed_FICTIONAL_COMPATIBILITY.xlsx")))
processed <- readxl::read_excel(file.path(folder,"Processed_FICTIONAL_COMPATIBILITY.xlsx"))
analyzed <- readxl::read_excel(file.path(folder,"Analyzed_FICTIONAL_COMPATIBILITY.xlsx"),sheet="Experiment_Overall")
stopifnot(nrow(processed)==18L,nrow(analyzed)>0L)
stopifnot(!"participant" %in% names(processed),!"R01_intended_pumps" %in% names(processed))
stopifnot(all(c("contrast","outcome","mean_difference","p_value") %in% names(analyzed)))
stopifnot(file.exists(file.path(folder,"Analyzed_Experiment_FICTIONAL_COMPATIBILITY.xlsx")),
          file.exists(file.path(folder,"Analyzed_Demographics_FICTIONAL_COMPATIBILITY.xlsx")))
stopifnot(any(processed$driving=="Prefer not to answer"))
cat("SYNTHETIC PIPELINE CHECK PASS. Continuing regression tests.\n")

# Focused v36 age response test: historical/new/no-response in same source.
source("R/00_common.R")
source("R/01_preprocess.R")
profile <- read_profile("tests/fixtures/compatibility_paired/profile")
age_spec <- profile$survey$fields$age
age_rows <- data.frame(participant_age=c("25", "1", "999", "", "1", "34"),
                       participant_age_years=c("", "21", "", "", "", ""),
                       stringsAsFactors=FALSE)
decoded_age <- resolve_conditional_response(age_rows, age_spec)
stopifnot(identical(decoded_age[1:3], c("25", "21", "Prefer not to answer")))
stopifnot(is.na(decoded_age[4]), is.na(decoded_age[5]), decoded_age[6]=="34")
stopifnot(is.na(as_num(decoded_age[3])))
cat("AGE CODING COMPATIBILITY PASS.\n")

# Regression check with different condition names and per-condition fixed thresholds.
source("tests/test_generic_adapter.R")
source("tests/test_v55_1_smoke_fixes.R")

source("tests/test_v44_safety.R")

# v45: demographic descriptive summaries, output ordering, raw-CSV retention.
source("tests/test_v45_demographics.R")
stopifnot(file.exists("outputs/FICTIONAL_COMPATIBILITY/data/Original_FICTIONAL_COMPATIBILITY.csv"))
sheets <- readxl::excel_sheets("outputs/FICTIONAL_COMPATIBILITY/data/Analyzed_FICTIONAL_COMPATIBILITY.xlsx")
stopifnot(all(c("Experiment_Summary","Overall_One_Row","Experiment_Overall","Experiment_By_Order","Demographic_Counts") %in% sheets))
stopifnot(identical(sheets[1],"Experiment_Summary"),!"Read_Me" %in% sheets)
stopifnot(!"Participants" %in% sheets)
cat("v45 OUTPUT WORKBOOK + ORIGINAL CSV PASS.\n")

# v46 participant layout and configured manuscript asset ordering.
source("tests/test_v46_layout.R")

# v47: aggregate reporting, review classification, and test-mode inference gate.
source("tests/test_v47_aggregate.R")

# v48: subgroup paired comparisons, age associations, settings and inference gate.
source("tests/test_v48_demographic_reporting.R")

# v49: source-independent manuscript plot and data-only worksheet regression.
source("tests/test_v49_manuscript_outputs.R")

# v50: effect sizes in testing mode and paired spreadsheet outputs.
source("tests/test_v50_effects_formats.R")

# v51: mechanics/simulation tests. v54+: check the CURRENT canonical reports.
# The old 00_OPEN_RESULTS workbooks were replaced by 00_RESULTS in v54.
# Do not recreate obsolete reports just to satisfy a historical smoke assertion.
source("tests/test_v51_methods.R")
report_root <- file.path("outputs", "FICTIONAL_COMPATIBILITY", "00_RESULTS")
report_files <- c("01_Study_Findings.xlsx", "02_Demographics_Exploration.xlsx",
                  "03_Methods_Validation.xlsx")
stopifnot(all(file.exists(file.path(report_root, report_files))))
required_sheets <- c("01_Color_Effect", "01_Sample_Composition", "01_Scoring_Checks")
for (i in seq_along(report_files)) {
  sheets <- readxl::excel_sheets(file.path(report_root, report_files[i]))
  stopifnot(required_sheets[i] %in% sheets)
  csv <- file.path(report_root, "Tables", paste0(
    tools::file_path_sans_ext(report_files[i]), "__", required_sheets[i], ".csv"))
  stopifnot(file.exists(csv))
}
main <- readxl::read_excel(file.path(report_root, report_files[1]),
                           sheet = required_sheets[1])
stopifnot(nrow(main) == 5L, all(c("Measure", "p value", "Cohen dz / d") %in% names(main)))
cat("v51 methods + v54 canonical report delivery PASS.\n")

# v53 advanced statistics, independent design, permutation and provisional QA gating.
source("tests/test_v53_advanced.R")

# v54: one canonical outcome sheet plus cohort/QA separation.
source('tests/test_v54_reporting.R')

# v55 preflight: Rscript STDIN-safe terminal / deterministic automatic synthetic cohort.
source("tests/test_v55_preflight.R")
source("tests/test_v56_identity.R")
source("tests/test_v57_guided.R")
cat("ALL SMOKE + REGRESSION TESTS PASS.\n")
