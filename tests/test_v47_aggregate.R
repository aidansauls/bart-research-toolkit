# v47 regression check: generic numerical outcomes, not legacy-specific columns.
source("R/00_common.R")
source("R/03_statistics.R")
source("R/06_demographics.R")
source("R/08_cohort_results.R")
source("R/09_aggregate_v47.R")
source("R/10_quality_v47.R")
config <- read_profile("tests/fixtures/compatibility_paired/profile")
config$analysis$sample_status <- "testing"
config$analysis$enable_inference <- FALSE
# This regression specifically checks the descriptive-only gate. Provisional
# QA p-values are separately tested by test_v44_safety and test_v53_advanced.
config$analysis$allow_provisional_tests <- FALSE
sample <- data.frame(participant_number=paste0("S",seq_len(12)),
  assigned_group=rep(c("Gray then Red","Red then Gray"),each=6),
  age=rep(c("20","30","40","Prefer not to answer"),3),gender=rep(c("Woman","Man","Prefer not to answer"),4),
  driving=rep(c("Yes","No"),each=6),education=rep("Some college",12),race_ethnicity=rep("White",12),
  red_intended_mean=10+1:12,gray_intended_mean=14+1:12,
  red_minus_gray_intended_mean=rep(-4,12),red_earned_dollars=seq_len(12),gray_earned_dollars=seq_len(12)+1,
  red_minus_gray_earned_dollars=rep(-1,12),red_exploded_count=seq_len(12),gray_exploded_count=rep(2,12),
  red_minus_gray_exploded_count=seq_len(12)-2,red_actual_mean=seq_len(12),gray_actual_mean=seq_len(12)+1,
  red_minus_gray_actual_mean=rep(-1,12),red_intended_sd=seq_len(12)/2,gray_intended_sd=seq_len(12)/3,
  red_minus_gray_intended_sd=seq_len(12)/6,stringsAsFactors=FALSE)
score <- list(condition=data.frame(),trials=data.frame())
strata <- bart47_strata(sample,score,config)
stopifnot(nrow(strata$overall)>0,nrow(strata$order)>0,identical(sort(unique(strata$order$stratum)),sort(unique(sample$assigned_group))))
wide <- bart47_wide_overview(strata$overall)
order_wide <- bart47_wide_overview(strata$order,TRUE)
stopifnot(nrow(wide)==1,nrow(order_wide)==2,all(is.na(strata$overall$p_value)))
correl <- bart47_correlations(sample,config)
stopifnot(nrow(correl)>0,all(is.na(correl$p_value)))
config$analysis$regressions$enabled <- TRUE # explicit test setting, not a public default
reg <- bart47_regressions(sample,config)
stopifnot(nrow(reg)>0,all(is.na(reg$p_value)))
demo <- bart_demographic_analysis(sample,config)
pack <- bart47_demographic_results(sample,config,demo)
stopifnot(nrow(pack$frequencies)>0,nrow(pack$age_bands)>0,nrow(pack$age_exact)>0)
stopifnot(any(pack$frequencies$category=="Prefer not to answer"))
stopifnot(sum(pack$age_exact$n)==9,any(pack$age_bands$age_band=="Prefer not to answer"))
math <- bart47_test_math(sample,config,strata)
stopifnot(nrow(math)>0,all(is.na(math$p_value)))
cat("v47 AGGREGATE REPORTS, AGE BANDS, RESEARCH GATE AND GENERIC CORRELATIONS PASS.\n")
