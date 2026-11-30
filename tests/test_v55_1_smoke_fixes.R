# v55.1: No-result analysis tabs must not generate headerless CSV files.
source("R/00_common.R")
source("R/16_readable_results_v52.R")

out <- tempfile("bart551_noresults_")
sourcebook <- list("01_Overall"=data.frame(outcome="primary",n=3L),
                   "04_Regression_Status"=data.frame())
bart52_write_group(out,"01_Study_Findings",sourcebook)
regfile <- file.path(out,"CSV_Tables",
                     "01_Study_Findings__04_Regression_Status.csv")
stopifnot(file.exists(regfile))
r <- utils::read.csv(regfile,stringsAsFactors=FALSE)
stopifnot(nrow(r)==1L,identical(names(r),"Status"),
          grepl("No estimable results",r$Status[1]))
wb <- file.path(out,"01_Study_Findings.xlsx")
stopifnot(file.exists(wb),
          "04_Regression_Status" %in% readxl::excel_sheets(wb))
w <- readxl::read_excel(wb,sheet="04_Regression_Status")
stopifnot(nrow(w)==1L,grepl("No estimable results",w$Status[1]))
# Format pairing should ignore archived prior-generation empty CSVs.
source("R/14_output_parity.R")
oldarchive <- file.path(out,"audit","Superseded_v52_report_tables_20261111")
dir.create(oldarchive,recursive=TRUE)
writeLines(character(),file.path(oldarchive,"04_Regression_Status.csv"))
bart50_pair_tabular_outputs(out,list(processing=list(paired_formats=list(enabled=TRUE))))
stopifnot(!file.exists(file.path(oldarchive,"04_Regression_Status.xlsx")))
cat("v55.1 EMPTY-RESULT CSV/XLSX EXPORT + ARCHIVE FILTER PASS\n")
