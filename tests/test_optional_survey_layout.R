# Self-contained optional survey layout regression; no study profile required.
source("R/07_layout.R")
a <- data.frame(steady_actual_mean=c(7,9), note=c("a","b"),
                practice_other=c("x","y"), practice=c("some","none"),
                participant_number=c("F-1","F-2"), assigned_group=c("A","B"),
                extra=c("u","v"), age=c(25,29), stringsAsFactors=FALSE)
cfg <- list(survey=list(fields=list(age=list(column="years"), practice=list(column="frequency"))),
            processing=list(keep_additional_fields=list(extra="extra_source")),
            experiment=list(design=list(condition_names=c("steady","variable"))),
            analysis=list(outcomes=list(list(name="actual_mean",primary=TRUE)),
                          contrasts=list(list(name="variable_minus_steady"))))
base <- c("participant_number","assigned_group","age","practice","extra")
check <- function(config, expected) {
  stopifnot(identical(bart_demographic_columns(a,config),expected))
  ordered <- bart_order_analyzed(a,config)
  stopifnot(identical(names(ordered)[seq_along(expected)],expected),
            identical(ordered[,names(a),drop=FALSE],a), !anyDuplicated(names(ordered)))
  dictionary <- bart_dictionary(ordered,config)
  stopifnot(identical(dictionary$column,names(ordered)),
            identical(dictionary$column[dictionary$section=="Demographics / identifiers"],expected))
}
check(cfg,base) # omitted
null_cfg <- cfg; null_cfg$survey["other_fields"] <- list(NULL)
check(null_cfg,base) # explicit YAML null
empty_cfg <- cfg; empty_cfg$survey$other_fields <- list()
check(empty_cfg,base)
empty_vector_cfg <- cfg; empty_vector_cfg$survey$other_fields <- character(0)
check(empty_vector_cfg,base)
with_other <- cfg; with_other$survey$other_fields <- list(practice_other="text", absent_other="missing")
check(with_other,c(base[1:4],"practice_other","extra"))
no_fields <- cfg; no_fields$survey$fields <- NULL
check(no_fields,c("participant_number","assigned_group","extra"))
no_survey <- cfg; no_survey$survey <- NULL
check(no_survey,c("participant_number","assigned_group","extra"))
explicit <- cfg; explicit$processing$column_layout <- list(demographics=c("practice","participant_number","missing"))
check(explicit,c("practice","participant_number"))
cat("OPTIONAL SURVEY LAYOUT PASS: omitted, null, empty, populated, no survey, explicit order\n")
