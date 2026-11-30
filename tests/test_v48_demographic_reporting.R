# v48 regression checks: participant-level demographic strata, correct paired differences,
# independent inferential gate, and no fixed red/gray assumptions.
source("R/06_demographics.R")
source("R/09_aggregate_v47.R")
source("R/12_v48_demographic_sensitivity.R")
config <- read_profile("tests/fixtures/compatibility_paired/profile")
config$analysis$sample_status <- "testing"
config$analysis$enable_inference <- FALSE
# Do not inherit provisional-testing mode from an example profile; the
# assertions below explicitly test the suppressed-inference behavior.
config$analysis$allow_provisional_tests <- FALSE
config$analysis$demographic_exploration$fields <- c("gender","age_group","assigned_group")
config$analysis$demographic_exploration$outcomes <- c("intended_mean")
config$analysis$demographic_exploration$continuous_predictors$outcomes <- c("red_intended_mean","gray_intended_mean")
participants <- data.frame(participant_number=paste0("TEST",1:12),assigned_group=rep(c("Gray then Red","Red then Gray"),each=6),
  age=rep(c(22,34,45),4),gender=rep(c("Woman","Man","Prefer not to answer"),4),
  red_intended_mean=c(10,12,14,16,18,20,22,24,26,28,30,32),
  gray_intended_mean=c(13,15,16,19,21,23,24,27,29,31,32,35),stringsAsFactors=FALSE)
participants$red_minus_gray_intended_mean <- participants$red_intended_mean-participants$gray_intended_mean
z <- bart48_demographic_effects(participants,config)
stopifnot(nrow(z)>0,all(c("treatment_mean","control_mean","mean_paired_difference","n_paired","cohen_dz","p_value")%in%names(z)))
stopifnot(all(is.na(z$p_value)),all(z$n_category >= z$n_paired))
selected <- z[z$demographic=="gender" & z$category=="Woman",,drop=FALSE]
stopifnot(nrow(selected)==1,selected$n_category==4,selected$n_paired==4,
  isTRUE(all.equal(selected$mean_paired_difference,mean(participants$red_minus_gray_intended_mean[participants$gender=="Woman"]))))
mod <- bart48_demographic_models(participants,config)
stopifnot(is.data.frame(mod),all(is.na(mod$p_value)))
disclosure <- bart48_disclosure_sensitivity(participants,config)
stopifnot(nrow(disclosure)>0,all(disclosure$n_disclosed_and_complete <= disclosure$n_complete_outcome))
# Independently assigned groups must not be falsely labeled paired.
between <- participants
between$red_intended_mean[seq(2,12,2)] <- NA_real_
between$gray_intended_mean[seq(1,12,2)] <- NA_real_
config$experiment$design$type <- "between"
ind <- bart48_demographic_effects(between,config)
stopifnot(nrow(ind)>0,all(ind$design=="between_independent"),all(is.na(ind$n_paired)),
  any(ind$n_treatment>0 & ind$n_control>0), all(is.na(ind$p_value)))
config$experiment$design$type <- "within"
ages <- bart48_age_associations(participants,config)
stopifnot(nrow(ages)==2,all(is.na(ages$p_value)))
fig <- read_profile("tests/fixtures/compatibility_paired/profile")$figures_tables
stopifnot(!truth(fig$figures$svg),truth(fig$tables$xlsx),
  !truth(fig$figures$show_caption),length(fig$tables$sets$supplementary)>0)
cat("v48 DEMOGRAPHIC SENSITIVITY + PUBLICATION CONFIG PASS.\\n")
