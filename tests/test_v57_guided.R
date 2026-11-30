# Independent, synthetic-only structural tests. No real participant data used.
source("R/00_common.R")
source("R/23_guided_review_v57.R")
source("R/24_pvalue_views_v57.R")

f <- data.frame(row_in_source=1:6,
  participant_number=c("20",NA_character_,"2","R3","1","10"),
  include=c(TRUE,FALSE,TRUE,FALSE,TRUE,TRUE),reason=c("","incomplete_trials","","identity_invalid_format","",""),
  stringsAsFactors=FALSE)
stopifnot(identical(bart57_sorted_rows(f),as.integer(c(5,3,6,1,4,2))))

# Verify order explicitly, independent of Windows locale punctuation sorting.
# Numeric aliases (2 and 02) are grouped, followed by text IDs, then blanks.
g <- data.frame(row_in_source=1:9,
  participant_number=c("20", NA_character_, "2", "R3", "1", "10", "", "02", " A9 "),
  stringsAsFactors=FALSE)
stopifnot(identical(bart57_sorted_rows(g), as.integer(c(5,3,8,6,1,9,4,2,7))))
stopifnot(identical(bart57_sorted_rows(g,c(2L,4L,7L,3L)), as.integer(c(3,4,2,7))))
stopifnot(identical(bart57_sorted_rows(g,integer()), integer()))

# A no-op acknowledgement of an excluded row must not silently include it.
d <- data.frame(source_row=2L,action="exclude",justification="reviewed missing trial",
  reviewed_at="test",stringsAsFactors=FALSE)
stopifnot(!bart57_current_inclusion(f,d)[2])
d <- rbind(d,data.frame(source_row=3L,action="retain",justification="reviewed",
  reviewed_at="test",stringsAsFactors=FALSE))
stopifnot(bart57_current_inclusion(f,d)[3])

# The registered one-tailed p is preserved. Both tails use the same t and df.
registered <- stats::pt(-2,12)
x <- data.frame(Hypothesis=c("Primary","Secondary","Secondary"),
  Measure=c("intended","earned","exploded"),
  t=c(-2,1.5,-0.5),df=c(12,12,12),
  `p value`=c(registered,2*stats::pt(-1.5,12),NA_real_),
  `Test direction`=c("Condition 1 lower","Two-sided","Two-sided"),check.names=FALSE)
report <- bart57_dual_pvalues(x,list(enabled=TRUE,two_sided_first=TRUE,
  show_one_sided=TRUE,show_both_directions=TRUE))
stopifnot(nrow(report$main)==3L,nrow(report$audit)==3L)
stopifnot(isTRUE(all.equal(report$main[["p value"]][1],registered,tolerance=1e-12)))
stopifnot(isTRUE(all.equal(report$main[["p two-sided"]][1],2*registered,tolerance=1e-12)))
stopifnot(isTRUE(all.equal(report$audit$p_one_sided_condition1_greater[1],
                             stats::pt(-2,12,lower.tail=FALSE),tolerance=1e-12)))
stopifnot(is.na(report$main[["p two-sided"]][3])) # Inference-suppressed row stays suppressed.
stopifnot(!nrow(bart57_dual_pvalues(x,list(enabled=FALSE))$audit))
cat("V57 GUIDED REVIEW ORDER / DECISION / P-VALUE VIEW TESTS PASS\n")
source("tests/test_v57_3_review.R")
source("tests/test_v57_4_inspection.R")
source("R/28_review_sensitivity_v57_5.R")
source("tests/test_v58_9_sensitivity.R")
