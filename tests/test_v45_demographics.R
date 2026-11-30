# Minimal synthetic regression for v45 demographic outputs.
# Run from repository root after Setup.bat; no private legacy data required.
source("R/00_common.R")
source("R/06_demographics.R")
cfg <- read_profile("tests/fixtures/compatibility_paired/profile")
cfg$analysis$demographics <- list(fields=c("age","gender","driving"),include_assigned_group=TRUE,
  include_age_groups=TRUE,age_column="age",age_breaks=c(18,25,35,45,55,65,126),
  outcomes=c("red_minus_gray_intended_mean"),small_cell_below_n=3)
example <- data.frame(participant_number=paste0("S",1:6),assigned_group=rep(c("Red then Gray","Gray then Red"),3),
  age=c("20","25","Prefer not to answer","", "45","22"),
  gender=c("Woman","Man","Prefer not to answer","Woman","Man",""),
  driving=c("Yes","No","Yes","Prefer not to answer","No","Yes"),
  red_minus_gray_intended_mean=c(-1,2,-3,4,1,0),red_intended_mean=c(12,13,11,10,12,14),
  gray_intended_mean=c(13,11,14,6,11,14),stringsAsFactors=FALSE)
x <- bart_demographic_analysis(example,cfg)
stopifnot(nrow(x$frequencies)>0,nrow(x$by_group)>0,nrow(x$outcomes)>0,nrow(x$missingness)>0)
stopifnot(x$frequencies$n[x$frequencies$variable=="gender"&x$frequencies$category=="Prefer not to answer"]==1)
stopifnot(x$missingness$n_declined[x$missingness$variable=="age"]==1)
stopifnot(x$missingness$n_missing[x$missingness$variable=="age"]==1)
stopifnot(nrow(x$age_associations)==1,is.finite(x$age_associations$pearson_r),is.na(x$age_associations$p_value))
stopifnot(all(x$outcomes$interpretation %in% c("small_cell_descriptive_only","descriptive_only")))
reordered <- bart_order_analyzed(example,cfg)
stopifnot(identical(names(reordered)[1:5],c("participant_number","assigned_group","age","driving","gender")))
stopifnot(!anyDuplicated(names(reordered)))
cat("v45 DEMOGRAPHICS PASS; refusals retained; columns reordered; no test-mode p-values.\n")
