# v50 synthetic checks: descriptive effect-size calculation must not depend on p-value gate.
source("R/00_common.R")
source("R/03_statistics.R")
source("R/08_cohort_results.R")
source("R/14_output_parity.R")
cfg<-list(analysis=list(sample_status="testing",enable_inference=FALSE,descriptive_effect_sizes=TRUE,
  minimum_n=6L,confidence_level=.95,primary_alternative="less",secondary_adjustment="holm",
  outcomes=list(list(name="intended_mean",primary=TRUE)),
  contrasts=list(list(name="blue_minus_yellow",treatment="blue",control="yellow"))),
  experiment=list(design=list(type="within")))
a<-data.frame(participant_number=c("001","002","003","004"),blue_intended_mean=c(10,13,14,20),
              yellow_intended_mean=c(12,12,17,16))
a$blue_minus_yellow_intended_mean<-a$blue_intended_mean-a$yellow_intended_mean
z<-run_tests(a,cfg)
d<-a$blue_minus_yellow_intended_mean
stopifnot(nrow(z)==1L,isTRUE(all.equal(z$effect_size,mean(d)/stats::sd(d))),
  isTRUE(all.equal(z$se_difference,stats::sd(d)/sqrt(4))),is.na(z$p_value),
  is.finite(z$t),identical(z$effect_size_type,"Cohen dz"))
co<-bart_cohort_results(a,z,cfg)
stopifnot(nrow(co)==1L,isTRUE(all.equal(co$effect_size,z$effect_size)))
cfg$experiment$design$type<-"between"
scores<-list(condition=data.frame(condition=c("blue","blue","blue","yellow","yellow","yellow"),
  intended_mean=c(12,14,16,8,11,15)))
z2<-run_tests(a,cfg,scores)
stopifnot(nrow(z2)==1L,is.finite(z2$effect_size),is.finite(z2$hedges_g),is.na(z2$p_value))
co2<-bart_cohort_results(a,z2,cfg,scores)
stopifnot(nrow(co2)==1L,isTRUE(all.equal(co2$effect_size,z2$effect_size)),
  isTRUE(all.equal(co2$mean_difference,z2$mean_difference)),co2$treatment_n==3L,co2$control_n==3L)
# Conversion handles a ZIP-free direct CSV case; preserves identifier formatting.
tmp<-tempfile("bart50_");dir.create(tmp);dir.create(file.path(tmp,"audit"))
utils::write.csv(data.frame(participant_number=c("001","002"),score=c(1.2,3.4)),file.path(tmp,"audit","Numeric_Audit.csv"),row.names=FALSE)
created<-bart50_pair_tabular_outputs(tmp,list(processing=list(paired_formats=list(enabled=TRUE))))
stopifnot(file.exists(file.path(tmp,"audit","Numeric_Audit.xlsx")))
r<-readxl::read_excel(file.path(tmp,"audit","Numeric_Audit.xlsx"))
stopifnot(identical(as.character(r$participant_number),c("001","002")),is.numeric(r$score))
cat("v50 DESCRIPTIVE EFFECT SIZES AND CSV/XLSX PAIRING PASS\n")
