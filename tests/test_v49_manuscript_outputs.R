# v49 regression test — no live participant data required.
source("R/04_reporting.R")
source("R/09_aggregate_v47.R")
cfg <- read_profile("tests/fixtures/compatibility_paired/profile")
stopifnot(truth(cfg$figures_tables$figures$manuscript_ready),
          !truth(cfg$figures_tables$figures$show_title),
          !truth(cfg$figures_tables$figures$svg))
# A configured, publication-friendly filename is kept separate from plot text.
cfg$figures_tables$figures$file_labels <- list(paired_estimation="Participant Condition Contrast")
loc <- bart_publication_location(cfg,"figures","paired_estimation","output")
stopifnot(grepl("Participant_Condition_Contrast",loc$stem,fixed=TRUE))
# Fully synthetic, non-legacy data to verify workbook behavior.
tmp <- tempfile("bart_v49_");dir.create(tmp)
dir.create(file.path(tmp,"data"));dir.create(file.path(tmp,"audit"))
row <- data.frame(family="Primary",outcome="intended_mean",participants_in_stratum=12L,
                  treatment="blue",control="yellow",treatment_n=12L,control_n=12L,
                  treatment_mean=12.5,control_mean=14.2,overall_mean=13.35,
                  mean_difference=-1.7,median_difference=-1.5,
                  effect_size=NA_real_,effect_size_type="Cohen dz",
                  ci_lower=NA_real_,ci_upper=NA_real_,p_value=NA_real_,p_holm=NA_real_,
                  test_status="suppressed_testing_or_inference_disabled",stringsAsFactors=FALSE)
rd <- data.frame(topic="Unit of analysis",explanation="synthetic demonstration",stringsAsFactors=FALSE)
cfg$processing$save_analyzed <- TRUE;cfg$processing$save_csv <- TRUE
sample <- list(readme=rd,overall=row,order=row,wide_overall=data.frame(stratum="all",n=12L),
               wide_order=data.frame(stratum="blue first",n=6L),
               demo=list(frequencies=data.frame(variable="group",category="A",n=12L),
                         subgroup_outcomes=data.frame(variable="group",category="A",n=12L)),
               correlations=data.frame(variable_1="x",variable_2="y",n=12L),
               regressions=data.frame(model="M1",status="insufficient_n"),
               math=list(dictionary=data.frame(metric="m",calculation="x")))
output <- bart47_write_workbooks(tmp,"DEMO",sample,cfg)
stopifnot(names(output)[1]=="Experiment_Summary", !"Read_Me" %in% names(output),
          file.exists(file.path(tmp,"data","Analyzed_DEMO.xlsx")),
          file.exists(file.path(tmp,"audit","WORKBOOK_FIELD_GUIDE_DEMO.txt")),
          !file.exists(file.path(tmp,"data","Analyzed_Read_Me_DEMO.csv")))
# XLSX workbook tab order can be checked using package-free zip XML.
xml <- paste(readLines(unz(file.path(tmp,"data","Analyzed_DEMO.xlsx"),"xl/workbook.xml"),warn=FALSE),collapse="")
stopifnot(grepl('name="Experiment_Summary"',xml,fixed=TRUE),
          !grepl('name="Read_Me"',xml,fixed=TRUE))
cat("v49 manuscript figure settings, workbook ordering, and separated documentation PASS\n")
