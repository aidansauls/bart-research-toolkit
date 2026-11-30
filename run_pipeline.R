# Entry point — run from repository root: Rscript run_pipeline.R --profile=... --input=...
options(stringsAsFactors=FALSE)
args<-commandArgs(trailingOnly=TRUE)
options(bart.pipeline.run=TRUE)
# A BAT launcher sets the working directory to this file's folder; RStudio can do the same.
source("R/00_common.R")
source("R/01_preprocess.R")
source("R/02_scoring.R")
source("R/03_statistics.R")
source("R/04_reporting.R")
source("R/05_logs.R")
source("R/06_demographics.R")
source("R/07_layout.R")
source("R/08_cohort_results.R")
source("R/09_aggregate_v47.R")
source("R/10_quality_v47.R")
source("R/11_v47_figures.R")
source("R/12_v48_demographic_sensitivity.R")
source("R/13_v48_figures.R")
source("R/14_output_parity.R")
source("R/15_methods_v51.R")
source("R/16_readable_results_v52.R")
source("R/17_advanced_methods_v53.R")
source("R/18_clear_reports_v54.R")
source("R/19_preflight_v55.R")
source("R/20_identity_v56.R")
source("R/21_design_diagnostics_v56.R")
source("R/22_survey_log_review_v56.R")
source("R/24_pvalue_views_v57.R")
source("R/30_publication_v58_18.R")
run_pipeline <- function() {
 check_packages();opt<-parse_cli()
 if(!is.null(opt$input) && nzchar(opt$input) && (is.null(opt$profile) || !nzchar(opt$profile)))
   stop("Explicit input requires --profile=<study configuration directory>.")
 prof<-opt$profile %||% "configs/examples/fictional_wide"
 if(!dir.exists(prof))stop("Profile directory not found: ",prof)
 cfg<-read_profile(prof)
 structured_policy<-bart5816_output_policy(prof)
 publication_policy<-bart18_policy(prof)
 method_cfg<-bart51_methods_config(prof);report_cfg<-bart51_reports_config(prof)
 if(isTRUE(publication_policy$enabled)&&!isTRUE(publication_policy$simulation)){method_cfg$simulation<-method_cfg$simulation %||% list();method_cfg$simulation$enabled<-FALSE;method_cfg$simulation$generate_figures<-FALSE}
 validate_bart_config(cfg)
 input<-opt$input %||% cfg$experiment$source$path
 if(!file.exists(input))stop("Input file not found: ",input)

 base<-tools::file_path_sans_ext(basename(input));base<-gsub("[^A-Za-z0-9_-]","_",base)
 scope<-opt$mode %||% "all"
 if(!scope %in% c("all","preprocess","preflight"))stop("Unknown mode. Choose preflight, preprocess or all")
 output_root<-cfg$processing$output_directory %||% "outputs"
 dest<-file.path(output_root,base)
 # Archive previous generated figure/table directories to avoid stale figures or SVG
 # being mistaken for current results. Preserve files, never delete input data.
 if(scope=="all" && truth(cfg$figures_tables$organization$archive_previous_assets %||% TRUE)) {
   old_assets<-c("figures","tables")
   have<-old_assets[vapply(old_assets,function(dir) {
     path<-file.path(dest,dir);dir.exists(path) && length(list.files(path,all.files=FALSE))>0
   },logical(1))]
   if(length(have)){
     timestamp<-format(Sys.time(),"%Y%m%d_%H%M%S")
     archive<-file.path(dest,"_previous_rendered_reports",timestamp)
     for(dir in have){
       set_dir(archive)
       old<-file.path(dest,dir)
       if(!file.rename(old,file.path(archive,dir)))warning("Unable to archive previous ",dir," folder; stale files could remain")
     }
   }
 }
 for(n in c("data","review","audit","tables","figures"))set_dir(file.path(dest,n))
 # Ensure paired CSV + XLSX exports even for audit/review files and early preprocess returns.
 on.exit(tryCatch(bart50_pair_tabular_outputs(dest,cfg),error=function(e)warning("CSV/XLSX pairing failed: ",conditionMessage(e))),add=TRUE)

 # Preserve old v44-v46 participant-level Analyzed CSV and legacy review folders
 # in a clearly labeled archive rather than allowing stale reports to masquerade
 # as the new aggregate reports. Never touch original source CSV/XLSX.
 legacy <- c(file.path(dest,"data",paste0("Analyzed_",base,".csv")),
             file.path(dest,"review",paste0("Review_",base,".xlsx")),
             file.path(dest,"review",paste0("Review_Reasons_",base,".csv")),
             file.path(dest,"review","color_recognition",paste0("Color_Review_",base,".xlsx")))
 for(old in legacy)if(file.exists(old)){
   archive <- file.path(dirname(old),"_legacy_previous")
   set_dir(archive)
   relocated<-file.path(archive,paste0(format(Sys.time(),"%Y%m%d_%H%M%S"),"_",basename(old)))
   if(!file.rename(old,relocated))warning("Could not archive old report: ",old)
 }
 logfile<-file.path(dest,"audit",paste0("Pipeline_Log_",base,".txt"))
 lines<-character();note<-function(...){text<-paste(...,collapse=" ");cat(text,"\n");lines<<-c(lines,paste0(format(Sys.time(),"%Y-%m-%d %H:%M:%S")," | ",text))}
 on.exit(write_text(lines,logfile),add=TRUE)
 note("BART TOOLKIT, profile:",normalizePath(prof),"input:",normalizePath(input))
 note("Input hash (MD5):",unname(tools::md5sum(input)))
 yaml::write_yaml(structured_policy,file.path(dest,"audit","CONFIG_structured_outputs_EFFECTIVE.yml"))
 # Full resolved config in the audit folder enables reproduction of every choice.
 yaml::write_yaml(method_cfg,file.path(dest,"audit","CONFIG_methods.yml"))
 yaml::write_yaml(report_cfg,file.path(dest,"audit","CONFIG_reporting.yml"))
 for (part in c("experiment","survey","processing","analysis","figures_tables")) {
   yaml::write_yaml(cfg[[part]], file.path(dest,"audit",paste0("CONFIG_",part,".yml")))
 }
 note("R version:",R.version.string)
 note("Package versions:",paste(vapply(required_packages, function(p) paste0(p,":",as.character(utils::packageVersion(p))),character(1)),collapse="; "))
 src<-load_input(input)
 note("Original rows:",nrow(src$data),"columns:",ncol(src$data))
 save_original(src,input,file.path(dest,"data",paste0("Original_",base,".xlsx")),cfg$processing$save_original)
 save_original_csv(src,input,file.path(dest,"data",paste0("Original_",base,".csv")),cfg$processing$save_original_csv %||% cfg$processing$save_original)
 note("Raw CSV included:",truth(cfg$processing$save_original_csv %||% cfg$processing$save_original))
 excl<-opt$exclude %||% ""
 review_mode<-opt$review %||% "approved"
 pf<-bart55_run_preflight(src,cfg,prof,input,dest,excl,review_mode)
 pre<-pf$pre
 note("v55 preflight:",review_mode,"included:",sum(pre$flow$include),"excluded:",sum(!pre$flow$include),
   "review flags:",nrow(pf$cases),"verification path:",file.path(dest,"verification"))
 if(scope=="preflight") {note("Preflight-only mode: approval/verification saved; downstream statistics not run");return(invisible(pf))}
 # Config-opt-in: expose verified free-text categories to exploratory demographic
 # tables (not the confirmatory primary hypothesis). Save the effective config.
 review_opt<-bart55_review_options(prof)
 if(truth(review_opt$add_verified_categories_to_demographics %||% FALSE) && nrow(pre$processed)) {
   verified<-grep("_category$",names(pre$processed),value=TRUE)
   if(length(verified)) {
     cfg$analysis$demographics$fields<-unique(c(unlist(cfg$analysis$demographics$fields),verified))
     note("Exploratory verified free-text categories:",paste(verified,collapse=","))
     yaml::write_yaml(cfg$analysis,file.path(dest,"audit","CONFIG_ANALYSIS_EFFECTIVE_AFTER_PREFLIGHT.yml"))
   }
 }
 logdata<-list(logs=pre$logs)
 note("PsyToolkit BALLOON_RESULT events parsed:",nrow(pre$logs))
 note("Native trial targets recovered from matching logs:",sum(pre$source_audit$recovered_from_log))
 write_csv(pre$source_audit,file.path(dest,"audit",paste0("Trial_Source_Audit_",base,".csv")))
 if(nrow(pre$log_conflicts)) {
   write_csv(pre$log_conflicts,file.path(dest,"audit",paste0("Native_Log_Conflicts_",base,".csv")))
   note("WARNING: Native/log disagreements:",nrow(pre$log_conflicts),"See Native_Log_Conflicts CSV")
 }
 if(nrow(pre$logs)) {
   matched <- unique(get_uuid(pre$flow$source_id))
   orphan <- pre$logs[!(pre$logs$uuid %in% matched),,drop=FALSE]
   if(nrow(orphan)) {
      write_csv(orphan,file.path(dest,"audit",paste0("Unmatched_Experiment_Logs_",base,".csv")))
      note("Unmatched experiment-log events:",nrow(orphan),"(not added without survey row)")
   }
 }
 note("Inclusion:",sum(pre$flow$include),"Excluded or review:",sum(!pre$flow$include))
 write_csv(pre$flow,file.path(dest,"audit",paste0("Cohort_Flow_",base,".csv")))
 if(!is.null(cfg$survey$fields$age)) {
   a_spec<-cfg$survey$fields$age; age_col<-a_spec$column
   if(age_col %in% names(pre$raw)) {
     raw_age<-empty_to_na(pre$raw[[age_col]])
     age_decoded<-resolve_conditional_response(pre$raw,a_spec)
     age_state<-ifelse(is.na(raw_age),"missing",ifelse(raw_age %in% as.character(unlist(a_spec$decline_codes %||% character())),"declined",ifelse(is.na(age_decoded),"invalid","valid")))
     age_audit<-data.frame(row_in_source=pre$flow$row_in_source,participant_number=pre$flow$participant_number,raw_age=raw_age,decoded_age=age_decoded,age_status=age_state,stringsAsFactors=FALSE)
     write_csv(age_audit,file.path(dest,"audit",paste0("Age_Response_Audit_",base,".csv")))
     note("Age coding:",paste(names(table(age_state)),as.integer(table(age_state)),collapse=", "))
   }
 }
 # v47: independently categorized review records and sustained response-time flags.
 # These are quality-review triggers, not automatic exclusions; no posthoc changes
 # to the analyzed cohort can be made by simply marking a timing anomaly.
 review_detail <- bart47_review_outputs(pre,cfg,dest,base)
 note("Review categories flagged:",nrow(review_detail$index),"| Sustained-timing flags:",
      if(nrow(review_detail$timing))sum(grepl("sustained_very_(fast|slow)",review_detail$timing$review_reason)) else 0)
 # Calculate validated trial-level outcomes BEFORE writing processed rows.
 # This lets old completed sessions gain accurate summaries despite empty native columns.
 if(!nrow(pre$processed)) {
   procfile<-file.path(dest,"data",paste0("Processed_",base,".xlsx"))
   if(truth(cfg$processing$save_processed))writexl::write_xlsx(list(Processed=pre$processed),procfile)
   if(truth(cfg$processing$save_csv))write_csv(pre$processed,file.path(dest,"data",paste0("Processed_",base,".csv")))
   note("No included participants; outputs and review saved. No statistical tests run.")
   return(invisible(NULL))
 }
 score<-score_balloons(pre,cfg)
 pre$processed<-fill_processed_summaries(pre$processed,score,names(pre$raw),cfg)
 # The canonical value is R-computed; its native PsyToolkit companion is an
 # independent raw value (NA if missing), not a duplicated reconstructed score.
 pre$processed<-bart_attach_native_references(pre$processed,pre$raw,pre$flow,cfg)
 if(isTRUE(structured_policy$enabled))pre$processed<-bart5816_participants(pre,score,cfg)
 pre$processed<-bart_order_analyzed(pre$processed,cfg)
 bart5816_structured(pre,score,cfg,dest,prof,structured_policy,pf$category_members)
 procfile<-file.path(dest,"data",paste0("Processed_",base,".xlsx"))
 if(truth(cfg$processing$save_processed))writexl::write_xlsx(list(Processed=pre$processed),procfile)
 if(truth(cfg$processing$save_csv))write_csv(pre$processed,file.path(dest,"data",paste0("Processed_",base,".csv")))
 note("Processed summary mode:",cfg$processing$processed_summary_mode %||% "native")
 note("Processed columns:",paste(names(pre$processed),collapse=", "))
 # The normal analytic column remains the canonical precise R score.
 # Optional native_* columns immediately beside it are original-export comparisons.
 # No .x/.y suffixes or duplicate participant rows.
 analyzed <- pre$processed
 summary <- score$summary
 target_rows <- match(analyzed$participant_number,summary$participant_number)
 if(anyNA(target_rows))stop("Scoring failed to produce a row for every included participant")
 overwritten <- intersect(setdiff(names(analyzed),"participant_number"),names(summary))
 for(field in setdiff(names(summary),"participant_number")) {
   values <- summary[[field]][target_rows]
   if(field %in% names(analyzed)) {
     analyzed[[field]] <- values
   } else {
     analyzed[[field]] <- values
   }
 }
 analyzed <- bart_order_analyzed(analyzed,cfg)
 note("Exact R measures substituted for existing columns:",if(length(overwritten))paste(overwritten,collapse=", ") else "none")
 # Participant-level analyzed values remain in memory for statistics, never in
 # the public-facing Analyzed workbook. The participant-level source audit is
 # retained in audit/, while Processed remains one participant per row.
 if(truth(cfg$processing$save_csv) && truth(cfg$processing$save_participant_calculation_audit %||% TRUE))
   write_csv(analyzed,file.path(dest,"audit",paste0("Participant_Calculations_",base,".csv")))
 write_csv(score$trials,file.path(dest,"audit",paste0("Balloon_Math_Audit_",base,".csv")))
 qc<-reconcile_native(pre,score,cfg)
 if(nrow(qc)) {write_csv(qc,file.path(dest,"audit",paste0("Native_Reconciliation_",base,".csv")));note("Native comparisons: matched:",sum(qc$status=="matched"),"missing:",sum(qc$status=="native_missing"),"different:",sum(qc$status=="different"),"non-numeric:",sum(qc$status=="native_non_numeric"))
   if(any(qc$status %in% c("different","native_non_numeric"))) {
     affected<-qc[qc$status %in% c("different","native_non_numeric"),,drop=FALSE]
     note("DATA QUALITY - REVIEW REQUIRED:",nrow(affected),"native summary comparisons require review across",length(unique(affected$participant_number)),"participants. R-recomputed scoring retained. See private report / 06_Diagnostics / Tables / Native_Reconciliation.")
   }
 }
 if(nrow(logdata$logs)) {
   write_csv(logdata$logs,file.path(dest,"audit",paste0("Raw_Balloon_Log_",base,".csv")))
   lc<-check_log_consistency(pre,score,logdata$logs)
   if(nrow(lc)){write_csv(lc,file.path(dest,"audit",paste0("Log_Reconciliation_",base,".csv")));note("Log numeric mismatches:",sum(lc$match %in% FALSE))}
 }
 math<-c("Balloon math and definitions:","intended = selected target (automatic mode)","burst = intended >= threshold (threshold pump bursts)","actual = min(intended, threshold); includes burst pump unless configured otherwise","earnings = actual * cents_per_pump if safe, otherwise configured burst payout","bank = cumulative earnings in overall exposure order","condition mean = arithmetic mean of that participant's trials in condition","condition SD = SAMPLE standard deviation, denominator n - 1","red minus gray = within-participant red outcome minus gray outcome","period 2 minus period 1 = second block minus first block","All exact numeric calculations use R doubles; display formatting only affects exported tables.","Mechanical configuration:",capture.output(str(cfg$experiment$mechanics)))
 write_text(math,file.path(dest,"audit","SCORING_FORMULAS.txt"))
 if(scope=="preprocess"){note("Preprocess mode: skipped statistics/figures");return(invisible(list(processed=pre,score=score)))}
 sample_status <- tolower(as.character(cfg$analysis$sample_status %||% "testing"))
 inference_on <- bart53_inference_allowed(cfg)
 note("Sample status:",sample_status,"| Inferential statistics enabled:",inference_on)
 write_text(c(paste("Sample status:", sample_status),paste("Inference enabled:", inference_on),
   "A completed task is not evidence of an authentic research participant.",
   "Research mode requires analysis.enable_inference: true.",
   "Testing mode can enable PROVISIONAL p-values using analysis.allow_provisional_tests: true; these are not research findings.",
   "Check manual exclusions, honesty flags and participant identities before research-mode analysis."),
   file.path(dest,"audit","SAMPLE_VALIDITY_README.txt"))
 tests<-run_tests(analyzed,cfg,score);desc<-run_descriptives(score,cfg);trial<-run_trial_stats(score)
 advanced53<-bart53_suite(analyzed,score,cfg)
 if(nrow(advanced53$Outcome_Tests))note("v53 advanced outcome tests:",nrow(advanced53$Outcome_Tests),"| inferential label:",bart53_mode(cfg))
 cohort<-bart_cohort_results(analyzed,tests,cfg,score)
 primary_results<-bart_manuscript_results(cohort,"Primary")
 secondary_results<-bart_manuscript_results(cohort,"Secondary")
 note("Cohort-level outcomes:",nrow(cohort),"(participant-level p-values are intentionally not generated)")
 after_transitions<-run_postburst(score)
 if(nrow(after_transitions))write_csv(after_transitions,file.path(dest,"audit",paste0("Postburst_Transitions_",base,".csv")))
 after<-summarize_postburst(after_transitions)
 survey<-run_survey_frequencies(pre$processed,cfg);cors<-run_correlations(analyzed,cfg)
 demog <- bart_demographic_analysis(analyzed,cfg)
 agg <- bart47_strata(analyzed,score,cfg)
 demopack <- bart47_demographic_results(analyzed,cfg,demog)
 correlations <- bart47_correlations(analyzed,cfg)
 regressions <- bart47_regressions(analyzed,cfg)
 demographic_tests <- bart47_demographic_tests(analyzed,cfg)
 bart5816_report_results(analyzed,score,cfg,dest,structured_policy,pf$category_members,agg,advanced53,demographic_tests)
 demographic_effects <- bart48_demographic_effects(analyzed,cfg)
 demographic_models <- bart48_demographic_models(analyzed,cfg)
 demographic_age_correlations <- bart48_age_associations(analyzed,cfg)
 demographic_math <- bart48_demographic_math(analyzed,cfg)
 demographic_disclosure <- bart48_disclosure_sensitivity(analyzed,cfg)
 note("Demographic effect matrix:",nrow(demographic_effects),"rows; adjusted sensitivity:",nrow(demographic_models),"rows; age associations:",nrow(demographic_age_correlations))
 mathaudit <- bart47_math_audit(analyzed,score,cfg,agg)
 if(nrow(advanced53$Outcome_Tests))write_csv(advanced53$Outcome_Tests,file.path(dest,"audit",paste0("Advanced_Methods_Full_Precision_",base,".csv")))
 if(nrow(advanced53$Trial_Learning$slopes))write_csv(advanced53$Trial_Learning$slopes,file.path(dest,"audit",paste0("Individual_Trial_Learning_Slopes_",base,".csv")))
 write_csv(bart53_formula_dictionary(),file.path(dest,"audit","ADVANCED_METHOD_FORMULAS.csv"))
 if(nrow(demographic_math))write_csv(demographic_math,file.path(dest,"audit",paste0("Demographic_Contrast_Math_",base,".csv")))
 test_math <- bart47_test_math(analyzed,cfg,agg)
 wide_overall <- bart47_wide_overview(agg$overall)
 wide_order <- bart47_wide_overview(agg$order,grouped=TRUE)
 write_csv(mathaudit$inputs,file.path(dest,"audit",paste0("Analysis_Inputs_",base,".csv")))
 write_csv(mathaudit$arithmetic,file.path(dest,"audit",paste0("Analysis_Arithmetic_",base,".csv")))
 if(nrow(mathaudit$paired_inputs))write_csv(mathaudit$paired_inputs,file.path(dest,"audit",paste0("Paired_Contrast_Inputs_",base,".csv")))
 write_csv(mathaudit$dictionary,file.path(dest,"audit",paste0("ANALYSIS_FORMULA_DICTIONARY_",base,".csv")))
 if(nrow(test_math))write_csv(test_math,file.path(dest,"audit",paste0("Test_Statistic_Arithmetic_",base,".csv")))
 note("Aggregate outputs: overall",nrow(agg$overall),"rows; assigned-order",nrow(agg$order),"rows; correlations",nrow(correlations),"rows; regression terms",nrow(regressions))
 if(nrow(tests)) note("Descriptive standardized effects calculated:",sum(is.finite(tests$effect_size)),"of",nrow(tests),
                      "(p-values only when research mode + inference enabled)")
 note("Demographic summaries:",nrow(demog$frequencies),"category rows;",nrow(demog$outcomes),"outcome-category rows;",nrow(demog$age_associations),"age associations")
 pieces<-list(primary_results=primary_results,secondary_results=secondary_results,
   cohort_results=cohort,outcome_descriptives=desc,primary_secondary_tests=tests,trial_descriptives=trial,postburst_change=after,survey_frequencies=survey,exploratory_correlations=cors,cohort_flow=pre$flow,
   demographic_frequencies=demog$frequencies,demographic_by_group=demog$by_group,
   demographic_outcomes=demog$outcomes,demographic_missingness=demog$missingness,
   demographic_age_associations=demog$age_associations,
   experiment_overall=agg$overall,experiment_by_order=agg$order,
   age_exact=demopack$age_exact,age_bands=demopack$age_bands,
   experiment_correlations=correlations,exploratory_regressions=regressions,
   demographic_associations=demographic_tests,
   demographic_condition_effects=demographic_effects,
   demographic_adjusted_sensitivity=demographic_models,
   demographic_continuous_associations=demographic_age_correlations,
   demographic_disclosure_sensitivity=demographic_disclosure)
 for(k in names(pieces))if(is.data.frame(pieces[[k]])&&nrow(pieces[[k]])){write_csv(pieces[[k]],file.path(dest,"audit",paste0(k,".csv")));save_table(pieces[[k]],k,dest,cfg)}
 make_figures(score,analyzed,trial,dest,cfg)
 make_demographic_figures(analyzed,demog,dest,cfg)
 make_cohort_figures(analyzed,cohort,dest,cfg)
 bart47_additional_figures(demopack,correlations,dest,cfg)
 bart48_demographic_profile_figure(demographic_effects,dest,cfg)
 methods_parts<-bart51_run_methods(score,analyzed,cfg,method_cfg,pre$flow)
 bart52_publish(dest,base,cfg,report_cfg,list(advanced=advanced53,
   overall=agg$overall,order=agg$order,correlations=correlations,
   regressions=regressions,counts=demopack$frequencies,
   age_bands=demopack$age_bands,effects=demographic_effects,
   subgroups=demopack$subgroup_outcomes,associations=demographic_tests,
   age_correlations=demographic_age_correlations),methods_parts)
 bart54_publish(dest,base,prof)
 # v56: descriptive and optional provisional period/order sensitivity; never alters registered tests.
 order56<-bart56_save_diagnostics(analyzed,cfg,pre,dest)
 bart56_manual_sensitivity(analyzed,cfg,dest,score)
 bart575_export_addback(pre,cfg,dest,prof)
 note("v56 order sensitivity:",paste(order56$counts$included_sessions,collapse=" / "),"included across the two sequences")
 bart51_methods_figures(list(summary=methods_parts$Null_And_Power_Simulation),
     file.path(dest,report_cfg$readable_report_directory %||% '00_RESULTS'),method_cfg)
 note("v52 readable results written:",report_cfg$readable_report_directory %||% "00_RESULTS",
      "| mechanical QA checks:",nrow(methods_parts$QA_Checks),
      "| simulation scenarios:",nrow(methods_parts$Null_And_Power_Simulation))
 manuscript_index<-bart_publication_index(cfg)
 if(nrow(manuscript_index))write_csv(manuscript_index,file.path(dest,"PUBLICATION_ASSET_INDEX.csv"))
 # Analyzed is now aggregate-only: OVERALL experiment, ASSIGNED ORDER,
 # demographics, associations. Individual participant values never repeat here.
 v47_readme <- data.frame(topic=c("Unit of analysis","Experiment_Overall","Experiment_By_Order",
    "Demographic_Counts","Age_Bands","Demographic_Outcomes","Correlations","Regressions",
    "Inference","Participant-level source","Review","Math audit"),
    explanation=c("Each row aggregates participants, not individual balloons",
    "All included participants; one row per configured primary/secondary measure",
    "Counterbalancing/assigned order stratification; exploratory, not a separate randomized intervention",
    "Counts, prevalence and explicit declines; denominator is all retained participants",
    "Configurable age intervals; refusal and missing categories retained",
    "Descriptive outcome scores per reported demographic subgroup; tiny cells labeled",
    "Pearson/Spearman across configured continuous outcomes; pairwise valid samples",
    "Configured multivariable OLS models; model coefficients only with enough complete cases",
    paste("sample_status:",sample_status,"- inference reporting:",bart53_mode(cfg)),
    "Processed CSV/XLSX still contain each person; audit contains calculated participant outcomes and balloon-level math",
    "Separate incomplete, honesty, color, duplicate, conflict, timing and repeated-target folders",
    "audit/Analysis_Inputs, Analysis_Arithmetic, Paired_Contrast_Inputs and ANALYSIS_FORMULA_DICTIONARY"),
    stringsAsFactors=FALSE)
 bart47_write_workbooks(dest,base,list(readme=v47_readme,overall=agg$overall,order=agg$order,wide_overall=wide_overall,wide_order=wide_order,demo=demopack,
       correlations=correlations,regressions=regressions,demographic_tests=demographic_tests,
       demographic_effects=demographic_effects,demographic_models=demographic_models,
       demographic_age_correlations=demographic_age_correlations,demographic_disclosure=demographic_disclosure,math=mathaudit),cfg)
 # v51: interpretation-facing reports, mechanical QA, influence and Monte Carlo design checks.
 # Numerical testing mode gates research p-values; simulation rejection rates are
 # method properties under stated scenarios, not participant-level inference.
 # Render new aggregate tables according to existing configured output policies.
 note("Analyzed workbook: aggregate-only; independent experiment/demographic workbooks:",
      truth(bart47_reporting(cfg)$separate_workbooks %||% TRUE))
 write_text(c("BART analysis output map (v47)",
   "data/: Original CSV/XLSX, Processed participant CSV/XLSX, Analyzed aggregate XLSX, and separate experimental/demographic workbooks",
   "Analyzed_*.xlsx: EXPERIMENT overall/order, DEMOGRAPHIC frequencies/age/categories, correlations and regressions; no participant sheet",
   "Analyzed_*.csv is replaced by multiple Analyzed_<SheetName>_*.csv files, one per aggregate table",
   "tables/ and figures/: categorized by primary/supplementary/exploratory/quality sets in figures_tables.yml",
   "review/: independent reasons; REVIEW_INDEX CSV; sustained RT checks review-only by default",
   "audit/: participant calculations, balloon math, input sums/squares, contrast input pairs, formulas, configuration snapshots",
   paste("Research status:",sample_status,"Inference enabled:",inference_on),
   "Cohort p-values are not participant-level data; aggregation avoids pseudoreplication."),
   file.path(dest,"00_READ_ME_OUTPUTS.txt"))
 note("Inferential tests:",if(nrow(tests))paste(tests$status,collapse=", ")else"not available")
 if(isTRUE(publication_policy$enabled)) {
   note("Building canonical publication reports (no change to approved cohort or registered tests).")
   bart18_publish(analyzed,score,pre,cfg,dest,prof,publication_policy,tests,
     list(Demographic_Counts=demopack$frequencies,Age_Bands=demopack$age_bands,Demographic_Condition_Effects=demographic_effects,
       Demographic_Associations=demographic_tests,Demographic_Order_Adjusted=demographic_models,Age_Correlations=demographic_age_correlations,
       Outcome_Correlations=correlations,Regression_Results=regressions,Trial_Learning=advanced53$Trial_Learning$comparison,Postburst_Change=after,
       Robust_Alternative_Tests=advanced53$Outcome_Tests,Order_Effect_Modification=advanced53$Order_Effect_Modification),
     methods_parts,order56,pf$category_members,native_qc=qc)
 }
 note("Output folder:",normalizePath(dest))
 invisible(list(processed=pre,scored=score,analyzed=analyzed,tests=tests))
}
tryCatch(run_pipeline(),error=function(e){message("Pipeline failed: ",conditionMessage(e));stop(e)})
