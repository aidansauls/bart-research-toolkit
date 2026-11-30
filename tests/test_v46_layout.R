# Standalone regression for study-independent participant ordering,
# original/derived side-by-side scores and cohort sample statistics.
source("R/00_common.R")
source("R/07_layout.R")
source("R/08_cohort_results.R")
source("R/04_reporting.R")
cfg<-read_profile("tests/fixtures/compatibility_paired/profile")
meta<-data.frame(participant_number=c("A","B","C"),assigned_group=c("Gray then Red","Red then Gray","Gray then Red"),
 age=c("25","30","Prefer not to answer"),driving=c("Yes","No","Prefer not to answer"),
 gender=c("Woman","Man","Another gender"),gender_other=c(NA,NA,"custom response"),
 race_ethnicity=c("White","Black or African American","Prefer not to answer"),race_ethnicity_other=c(NA,NA,NA),
 education=c("Some college","High school diploma or GED","Other"),education_other=c(NA,NA,"custom response"),
 education_field=c("Psychology",NA,"Biology"),
 red_intended_mean=c(20,30,40),gray_intended_mean=c(25,20,50),
 period1_intended_mean=c(25,30,50),period2_intended_mean=c(20,20,40),
 overall_intended_mean=c(22.5,25,45),red_minus_gray_intended_mean=c(-5,10,-10),
 period2_minus_period1_intended_mean=c(-5,-10,-10),
 red_earned_dollars=c(1,3,4),gray_earned_dollars=c(2,1,5),
 overall_earned_dollars=c(3,4,9),period1_earned_dollars=c(2,3,5),period2_earned_dollars=c(1,1,4),
 red_minus_gray_earned_dollars=c(-1,2,-1),
 red_exploded_count=c(4,3,6),gray_exploded_count=c(2,5,4),
 overall_exploded_count=c(6,8,10),
 stringsAsFactors=FALSE)
raw<-data.frame(participant_number=meta$participant_number,red_intended_mean=c("20.00","30.00",""),
 gray_intended_mean=c("24","20","50"),stringsAsFactors=FALSE)
flow<-data.frame(row_in_source=1:3,participant_number=meta$participant_number,include=rep(TRUE,3),stringsAsFactors=FALSE)
# Native side-by-side references are an opt-in display policy, not a
# prerequisite of any example profile. Exercise both policy settings.
if(is.null(cfg$processing$column_layout))cfg$processing$column_layout<-list()
cfg$processing$column_layout$show_native_next_to_calculated<-FALSE
stopifnot(identical(bart_attach_native_references(meta,raw,flow,cfg),meta))
cfg$processing$column_layout$show_native_next_to_calculated<-TRUE
cfg$processing$column_layout$omit_fully_missing_native<-TRUE
raw_before<-raw
x<-bart_attach_native_references(meta,raw,flow,cfg)
stopifnot(identical(raw,raw_before),
          identical(x$native_red_intended_mean,c(20,30,NA_real_)),
          identical(x$native_gray_intended_mean,c(24,20,50)),
          identical(x$gray_intended_mean,meta$gray_intended_mean))
x<-bart_order_analyzed(x,cfg)
stopifnot(identical(names(x)[1:11],c("participant_number","assigned_group","age","driving",
 "gender","gender_other","race_ethnicity","race_ethnicity_other","education","education_other","education_field")))
stopifnot(match("red_intended_mean",names(x))<match("red_earned_dollars",names(x)))
stopifnot(match("native_red_intended_mean",names(x))==match("red_intended_mean",names(x))+1)
stopifnot(is.na(x$native_red_intended_mean[3]),x$red_intended_mean[3]==40)
stopifnot(!anyDuplicated(names(x)))
# In testing mode the primary difference is descriptive and inferential values are NA.
tests<-data.frame(contrast="red_minus_gray",outcome="intended_mean",t=NA_real_,df=NA_real_,p_value=NA_real_,
 p_holm=NA_real_,effect_size=NA_real_,ci_lower=NA_real_,ci_upper=NA_real_,status="suppressed_testing",stringsAsFactors=FALSE)
coh<-bart_cohort_results(x,tests,cfg)
a<-coh[coh$outcome=="intended_mean",,drop=FALSE]
stopifnot(nrow(a)==1, a$treatment_mean==30, a$control_mean==mean(c(25,20,50)), a$mean_difference==mean(c(-5,10,-10)))
stopifnot(is.na(a$treatment_total),is.na(a$p_value),identical(a$effect_size_type,"Cohen dz"))
e<-coh[coh$outcome=="earned_dollars",,drop=FALSE]
stopifnot(nrow(e)==1,e$treatment_total==8,e$control_total==8,e$overall_total==16)
stopifnot(nrow(bart_manuscript_results(coh,"Primary"))==1)
# The manuscript filename is configured; it is NOT permanently "01_paired_estimation".
# v49+ deliberately allows descriptive names in figures_tables.yml.
figtest <- cfg$figures_tables
asset <- "paired_estimation"
loc <- bart_publication_location(cfg, "figures", asset, "out")
sections <- figtest$figures$sets
section_hits <- vapply(sections, function(items) asset %in% as.character(unlist(items)), logical(1))
stopifnot(sum(section_hits) == 1L)
section_index <- which(section_hits)[1]
section_name <- names(sections)[section_index]
asset_rank <- match(asset, as.character(unlist(sections[[section_index]])))
configured_label <- as.character((figtest$figures$file_labels %||% list())[[asset]] %||% asset)[1]
expected_label <- gsub("[^A-Za-z0-9_-]+", "_", configured_label)
expected_label <- gsub("_+", "_", expected_label)
expected_label <- gsub("^_+|_+$", "", expected_label)
if (!nzchar(expected_label)) expected_label <- asset
if (truth(figtest$organization$grouped %||% FALSE)) {
  expected_stem <- sprintf("%02d_%s", asset_rank, expected_label)
  expected_folder <- sprintf("%02d_%s", section_index, section_name)
  stopifnot(identical(loc$stem, expected_stem),
            identical(loc$section, section_name),
            identical(as.integer(loc$rank), as.integer(asset_rank)),
            identical(basename(loc$dir), expected_folder))
} else {
  stopifnot(identical(loc$stem, expected_label), identical(loc$section, "flat"))
}
# Regression: changing the config must change the filename, not the scientific score.
renamed_cfg <- cfg
renamed_cfg$figures_tables$figures$file_labels[[asset]] <- "Custom: Participant Contrast (Plot)"
renamed <- bart_publication_location(renamed_cfg, "figures", asset, "out")
stopifnot(grepl("Custom_Participant_Contrast_Plot$", renamed$stem))
# Validate the actual example's configured asset order, without prescribing a
# particular study's preferred first table.
idx <- bart_publication_index(cfg)
expected_assets <- function(type) {
  settings <- cfg$figures_tables[[type]]
  ordered <- as.character(unlist(settings$sets, use.names=FALSE))
  ordered[ordered %in% as.character(unlist(settings$enabled, use.names=FALSE))]
}
stopifnot(nrow(idx) > 5,
          identical(idx$asset, c(expected_assets("tables"), expected_assets("figures"))),
          identical(idx$asset_type, c(rep("tables",length(expected_assets("tables"))),
                                     rep("figures",length(expected_assets("figures"))))))
# Independent fixed oracle: define a tiny unrelated publication order with an
# intentionally disabled asset between the enabled assets. Verify both path
# policies, section/rank metadata, filtering, and a changed ordering.
order_cfg <- cfg
order_cfg$figures_tables$tables$enabled <- c("cohort_flow","experiment_overall","outcome_descriptives")
order_cfg$figures_tables$tables$sets <- list(summary=c("outcome_descriptives","primary_secondary_tests","experiment_overall"),
                                             checks=c("cohort_flow"))
order_cfg$figures_tables$tables$file_labels <- list(outcome_descriptives="Summary table",experiment_overall="Results table",cohort_flow="Flow table")
order_cfg$figures_tables$figures$enabled <- c("bar_mean_se","paired_estimation")
order_cfg$figures_tables$figures$sets <- list(visuals=c("paired_estimation","condition_violin","bar_mean_se"))
order_cfg$figures_tables$figures$file_labels <- list(paired_estimation="Comparison",bar_mean_se="Means")
expected_order <- c("outcome_descriptives","experiment_overall","cohort_flow","paired_estimation","bar_mean_se")
expected_types <- c(rep("tables",3),rep("figures",2))
order_cfg$figures_tables$organization$grouped <- FALSE
flat_idx <- bart_publication_index(order_cfg)
stopifnot(identical(flat_idx$asset,expected_order),identical(flat_idx$asset_type,expected_types),
          all(flat_idx$section %in% c("summary","checks","visuals")),all(is.na(flat_idx$rank)),
          identical(flat_idx$relative_basename,file.path(expected_types,expected_types,c("Summary_table","Results_table","Flow_table","Comparison","Means"))))
order_cfg$figures_tables$organization$grouped <- TRUE
grouped_idx <- bart_publication_index(order_cfg)
stopifnot(identical(grouped_idx$asset,expected_order),identical(grouped_idx$asset_type,expected_types),
          identical(grouped_idx$section,c("summary","summary","checks","visuals","visuals")),
          identical(as.integer(grouped_idx$rank),c(1L,3L,1L,1L,3L)),
          identical(grouped_idx$relative_basename,file.path(expected_types,c("01_summary","01_summary","02_checks","01_visuals","01_visuals"),
                  c("01_Summary_table","03_Results_table","01_Flow_table","01_Comparison","03_Means"))))
order_cfg$figures_tables$tables$sets$summary <- c("experiment_overall","primary_secondary_tests","outcome_descriptives")
reordered_idx <- bart_publication_index(order_cfg)
stopifnot(identical(reordered_idx$asset,expected_order[c(2,1,3,4,5)]),
          identical(as.integer(reordered_idx$rank),c(1L,3L,1L,1L,3L)),
          identical(reordered_idx$relative_basename[1:2],file.path("tables","01_summary",c("01_Results_table","03_Summary_table"))))

cat("v46 LAYOUT / NATIVE AUDIT / COHORT / PUBLICATION ORDER PASS.\n")
