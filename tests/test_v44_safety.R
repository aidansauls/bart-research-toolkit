source("R/00_common.R")
source("R/01_preprocess.R")
source("R/05_logs.R")
source("R/02_scoring.R")
source("R/03_statistics.R")
cfg<-read_profile("tests/fixtures/compatibility_paired/profile")
cfg$analysis$sample_status <- "testing"
cfg$analysis$enable_inference <- FALSE
cfg$analysis$allow_provisional_tests <- FALSE
cfg$processing$processed_summary_mode <- "recalculated"
stopifnot(cfg$analysis$sample_status=="testing", !truth(cfg$analysis$enable_inference))
stopifnot(cfg$processing$processed_summary_mode=="recalculated")
src<-load_input("tests/fixtures/compatibility_paired/FICTIONAL_COMPATIBILITY.csv")
# This raw fixture intentionally has no exported summary columns. Exercise
# recalculation using a temporary in-memory mixed-version export, not by
# changing the public CSV or the production source-column contract.
fields <- c("red_intended_mean","gray_intended_sd","overall_earned_cents")
stopifnot(!any(fields %in% names(src$data)))
red <- as.matrix(src$data[,sprintf("R%02d_intended_pumps",1:17),drop=FALSE])
gray <- as.matrix(src$data[,sprintf("G%02d_intended_pumps",1:17),drop=FALSE])
storage.mode(red) <- "double"
storage.mode(gray) <- "double"
thresholds <- as.numeric(unlist(cfg$experiment$mechanics$fixed_thresholds))
stopifnot(length(thresholds)==ncol(red),ncol(red)==ncol(gray),
          all(is.finite(red)),all(is.finite(gray)))
# Independent arithmetic for the configured fixed-threshold intended task.
stopifnot(cfg$experiment$mechanics$response_type=="intended",
          truth(cfg$experiment$mechanics$threshold_triggers_burst),
          truth(cfg$experiment$mechanics$include_burst_pump_in_actual),
          cfg$experiment$mechanics$burst_payout_cents==0)
reference <- data.frame(participant_number=src$data$participant_number,
 red_intended_mean=rowMeans(red),gray_intended_sd=apply(gray,1,stats::sd),
 overall_earned_cents=(rowSums(red * (red < rep(thresholds,each=nrow(red)))) +
                       rowSums(gray * (gray < rep(thresholds,each=nrow(gray))))) *
                       cfg$experiment$mechanics$cents_per_pump)
for(k in fields) src$data[[k]] <- rep("",nrow(src$data))
src$data$red_intended_mean[1] <- as.character(reference$red_intended_mean[1])
src$data$gray_intended_sd[2] <- "-999" # deliberately stale, never an actual observation
source_before <- src$data
pre<-run_preprocess(src,cfg);score<-score_balloons(pre,cfg)
stopifnot(nrow(pre$processed)==18L,nrow(score$trials)==612L)
clean<-fill_processed_summaries(pre$processed,score,names(pre$raw),cfg)
hit <- match(clean$participant_number,reference$participant_number)
stopifnot(!anyNA(hit),identical(src$data,source_before),identical(pre$raw,source_before),
          setequal(setdiff(names(clean),names(pre$processed)),fields),
          !"red_actual_mean" %in% names(clean))
for(k in fields) {
 stopifnot(k %in% names(clean),all(is.finite(clean[[k]])),
           isTRUE(all.equal(unname(clean[[k]]),unname(reference[[k]][hit]),tolerance=1e-10)))
}
# The original fixture had no summary columns; verify that case independently.
no_native <- fill_processed_summaries(pre$processed,score,setdiff(names(pre$raw),fields),cfg)
stopifnot(identical(no_native,pre$processed))
a<-clean
for(k in setdiff(names(score$summary),"participant_number"))a[[k]]<-score$summary[[k]][match(a$participant_number,score$summary$participant_number)]
# The study may allow QA-only provisional tests, even while sample_status is
# "testing". This regression must verify BOTH gates instead of assuming that
# testing status always suppresses all p-values.
configured_tests <- run_tests(a, cfg, score)
stopifnot(nrow(configured_tests) == 5L)

cfg_suppressed <- cfg
cfg_suppressed$analysis$allow_provisional_tests <- FALSE
suppressed <- run_tests(a, cfg_suppressed, score)
stopifnot(nrow(suppressed) == 5L,
          all(grepl("suppressed", suppressed$status, fixed = TRUE)),
          all(is.na(suppressed$p_value)),
          all(is.finite(suppressed$mean_difference)),
          all(is.finite(suppressed$effect_size)))

cfg_provisional <- cfg
cfg_provisional$analysis$allow_provisional_tests <- TRUE
provisional <- run_tests(a, cfg_provisional, score)
# The fictional fixture has 18 paired complete cases and nonzero difference SDs.
# Its configured minimum_n is 7, so all five contrasts are testable.
stopifnot(nrow(provisional) == 5L,
          all(provisional$status == "provisional_test_data_only"),
          all(is.finite(provisional$p_value)),
          all(provisional$p_value >= 0 & provisional$p_value <= 1),
          all(is.finite(provisional$effect_size)))

# Verify the configured inference setting is being honored.
if(truth(cfg$analysis$allow_provisional_tests %||% FALSE)) {
  stopifnot(identical(configured_tests$status, provisional$status),
            isTRUE(all.equal(configured_tests$p_value, provisional$p_value)))
} else {
  stopifnot(identical(configured_tests$status, suppressed$status),
            all(is.na(configured_tests$p_value)))
}

# Independently check the primary paired configured p-value against base R.
primary <- which(provisional$family == "primary")
stopifnot(length(primary) == 1L)
paired_difference <- a$red_intended_mean - a$gray_intended_mean
expected <- stats::t.test(paired_difference,
                          alternative = cfg$analysis$primary_alternative,
                          conf.level = as.numeric(cfg$analysis$confidence_level))
stopifnot(isTRUE(all.equal(unname(provisional$p_value[primary]),
                           unname(expected$p.value), tolerance = 1e-12)))
cat("v44 inference gate PASS: suppressed and provisional settings checked independently.\n")
after<-run_postburst(score);summary<-summarize_postburst(after)
stopifnot(nrow(after)==18*2*16,nrow(summary)<=4)
# Test all three reconciliation states without changing the raw input.
qc<-reconcile_native(pre,score,cfg)
stopifnot(nrow(qc)==18L*length(fields),
          sum(qc$status=="matched")==1L,
          sum(qc$status=="different")==1L,
          sum(qc$status=="native_missing")==52L,
          identical(pre$raw,source_before))
stopifnot(qc$status[qc$participant_number==reference$participant_number[1] & qc$field=="red_intended_mean"]=="matched",
          qc$status[qc$participant_number==reference$participant_number[2] & qc$field=="gray_intended_sd"]=="different")
cat("v44 safety/complete scoring audit passed\n")
