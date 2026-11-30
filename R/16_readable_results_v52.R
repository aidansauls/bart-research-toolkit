# BART v52 — interpretation-first reporting.
# This module NEVER changes the analytic sample, scoring, test statistics, or raw data.
# It selects and relabels existing R outputs, retaining full numeric precision.

bart52_as_data <- function(x) {
  if (is.null(x) || !is.data.frame(x)) return(data.frame())
  x
}
bart52_col <- function(d, name, default=NA) {
  if (name %in% names(d)) return(d[[name]])
  rep(default, nrow(d))
}
bart52_label <- function(x, mapping=NULL) {
  x <- as.character(x)
  if (!is.null(mapping)) {
    lookup <- unlist(mapping)
    hit <- match(x,names(lookup))
    x[!is.na(hit)] <- as.character(lookup[hit[!is.na(hit)]])
  }
  x <- gsub('_',' ',x,fixed=TRUE)
  tools::toTitleCase(x)
}
bart52_outcome_label <- function(x, report) {
  known <- c(intended_mean='Intended pumps per balloon', earned_dollars='Simulated earnings ($)',
             exploded_count='Exploded balloons (count)', actual_mean='Actual pumps per balloon',
             intended_sd='Intended-pump variability (sample SD)')
  mapping <- utils::modifyList(as.list(known),report$outcome_labels %||% list())
  bart52_label(x,mapping)
}
bart52_clean_status <- function(x) {
  x <- as.character(x)
  x[grepl('testing_mode',x)] <- 'Test dataset: descriptive only'
  x[grepl('insufficient',x)] <- 'Not estimated: insufficient observations'
  x[grepl('^NA$|^$',x)] <- 'Not estimated'
  x
}
bart52_outcome_order <- function(d, report) {
  if (!nrow(d) || !('outcome' %in% names(d)))return(d)
  default <- c('intended_mean','earned_dollars','exploded_count','actual_mean','intended_sd')
  selection <- unlist(report$outcome_order %||% default, use.names=FALSE)
  pos <- match(as.character(d$outcome), selection)
  pos[is.na(pos)] <- length(selection)+seq_len(sum(is.na(pos)))
  d[order(pos,seq_len(nrow(d))),,drop=FALSE]
}

# Explicitly label the p-value provenance in every export.
bart53_safe_sheet <- function(d) if(is.data.frame(d) && ncol(d)>0) d else data.frame(Status='No eligible results for this analysis')
bart53_mode_from_data <- function(infer) if(infer) 'Enabled (check sample validity; test-data p-values provisional)' else 'Disabled / insufficient N'

bart52_main <- function(df, report, order=FALSE, include_inference=FALSE, inference_label=NULL) {
  d <- bart52_outcome_order(bart52_as_data(df),report)
  if (!nrow(d))return(data.frame(Message='No analyzable outcomes',check.names=FALSE))
  sample_n <- bart52_col(d,'n_paired')
  fallback_n <- bart52_col(d,'participants_in_stratum')
  sample_n[is.na(sample_n)] <- fallback_n[is.na(sample_n)]
  out <- data.frame(check.names=FALSE,
    'Outcome'=bart52_outcome_label(d$outcome,report),
    'Participants (N)'=sample_n,
    'Condition A'=bart52_label(bart52_col(d,'treatment'),report$condition_labels),
    'Condition A mean'=bart52_col(d,'treatment_mean'),
    'Condition B'=bart52_label(bart52_col(d,'control'),report$condition_labels),
    'Condition B mean'=bart52_col(d,'control_mean'),
    'Difference: A minus B'=bart52_col(d,'mean_difference'),
    'SD of individual differences'=bart52_col(d,'sd_difference'),
    'SE of mean difference'=bart52_col(d,'se_difference'),
    'Effect size'=bart52_col(d,'effect_size'),
    'Effect size definition'=bart52_col(d,'effect_size_type'),
    'Period 1 mean'=bart52_col(d,'period1_mean'),
    'Period 2 mean'=bart52_col(d,'period2_mean'),
    'Period 2 minus period 1'=bart52_col(d,'period2_minus_period1_mean'),
    'Analysis status'=bart52_clean_status(bart52_col(d,'test_status')))
  if (order) out <- data.frame('Starting order'=bart52_col(d,'stratum'),out,check.names=FALSE)
  if (TRUE) {
    out[['t statistic']] <- bart52_col(d,'t')
    out[['Degrees of freedom']] <- bart52_col(d,'df')
    out[['p value']] <- bart52_col(d,'p_value')
    out[['Secondary p (Holm)']] <- bart52_col(d,'p_holm')
    out[['CI lower']] <- bart52_col(d,'ci_lower')
    out[['CI upper']] <- bart52_col(d,'ci_upper')
    out[['Inference label']] <- if(is.null(inference_label))bart53_mode_from_data(include_inference) else inference_label
  }
  out
}
bart52_correlations <- function(d,report) {
  d <- bart52_as_data(d)
  if (!nrow(d))return(data.frame(Message='No correlations configured'))
  data.frame(check.names=FALSE,'Measure 1'=bart52_label(bart52_col(d,'variable_1'),report$measure_labels),
    'Measure 2'=bart52_label(bart52_col(d,'variable_2'),report$measure_labels),
    'Complete cases (N)'=bart52_col(d,'n'),'Pearson r'=bart52_col(d,'pearson_r'),
    'Spearman rho'=bart52_col(d,'spearman_rho'),
    'p value'=bart52_col(d,'p_value'),
    'Status'=bart52_clean_status(bart52_col(d,'status')))
}
bart52_demographics <- function(d,report) {
  d <- bart52_as_data(d)
  if (!nrow(d))return(data.frame(Message='No demographic responses'))
  out <- data.frame(check.names=FALSE,'Question'=bart52_label(bart52_col(d,'variable'),report$demographic_labels),
    'Response'=bart52_col(d,'category'),'Participants (n)'=bart52_col(d,'n'),
    'Sample size'=bart52_col(d,'total_n'),
    'Percent of sample'=bart52_col(d,'percent_of_all'))
  wanted <- unlist(report$demographic_order %||%
     c('assigned_group','age','age_group','driving','gender','race_ethnicity','education'),use.names=FALSE)
  key<-match(as.character(d$variable),wanted)
  key[is.na(key)]<-length(wanted)+seq_len(sum(is.na(key)))
  out[order(key,-as.numeric(out[['Participants (n)']]),seq_len(nrow(out))),,drop=FALSE]
}
bart52_age_bands <- function(d) {
 d<-bart52_as_data(d)
 if(!nrow(d))return(data.frame(Message='Age bands unavailable'))
 data.frame(check.names=FALSE,'Age band'=bart52_col(d,'age_band'),
   'Participants (n)'=bart52_col(d,'n'),'Percent of all'=bart52_col(d,'percent_of_all'))
}
bart52_subgroups <- function(d,report) {
 d<-bart52_outcome_order(bart52_as_data(d),report)
 if(!nrow(d))return(data.frame(Message='No subgroup analyses'))
 out<-data.frame(check.names=FALSE,
   'Demographic'=bart52_label(bart52_col(d,'demographic'),report$demographic_labels),
   'Response category'=bart52_col(d,'category'),
   'BART outcome'=bart52_outcome_label(bart52_col(d,'outcome'),report),
   'Subgroup N'=bart52_col(d,'n_category'),
   'With both conditions (N)'=bart52_col(d,'n_paired'),
   'Condition A mean'=bart52_col(d,'treatment_mean'),
   'Condition B mean'=bart52_col(d,'control_mean'),
   'A minus B'=bart52_col(d,'mean_condition_difference'),
   'Effect size (paired dz / independent d)'=ifelse(is.finite(suppressWarnings(as.numeric(bart52_col(d,'cohen_dz')))),
     bart52_col(d,'cohen_dz'),bart52_col(d,'cohen_d_independent')),
   'SD of paired differences'=bart52_col(d,'sd_paired_difference'),
   'SE difference'=bart52_col(d,'se_difference'),
   'Analysis status'=bart52_clean_status(bart52_col(d,'status')))
 key <- match(as.character(d$demographic),unlist(report$demographic_order %||% c('assigned_group','age_group','driving','gender','race_ethnicity','education'),use.names=FALSE))
 key[is.na(key)]<-1000
 out[order(key,as.character(out[['Response category']]),seq_len(nrow(out))),,drop=FALSE]
}
bart52_demographic_assoc <- function(d, report) {
 d<-bart52_as_data(d)
 if(!nrow(d))return(data.frame(Message='No demographic associations'))
 data.frame(check.names=FALSE,
   'Demographic'=bart52_label(bart52_col(d,'demographic'),report$demographic_labels),
   'BART measure'=bart52_label(bart52_col(d,'outcome'),report$measure_labels),
   'Complete cases (N)'=bart52_col(d,'n_valid'),
   'Categories'=bart52_col(d,'n_categories'),
   'Subgroup sizes'=bart52_col(d,'category_sizes'),
   'Eta squared (descriptive)'=bart52_col(d,'eta_squared'),
   'p value'=bart52_col(d,'p_value'),
   'Status'=bart52_clean_status(bart52_col(d,'status')))
}
bart52_qa <- function(d) {
 d<-bart52_as_data(d)
 if(!nrow(d))return(data.frame(Message='Quality checks unavailable'))
 data.frame(check.names=FALSE,'Check'=bart52_col(d,'check'),
   'Issues found'=bart52_col(d,'issues'),'Observations checked'=bart52_col(d,'cases_checked'),
   'Result'=toupper(as.character(bart52_col(d,'status'))),
   'Rule applied'=bart52_col(d,'meaning'))
}
bart52_native <- function(dest,base) {
 f<-file.path(dest,'audit',paste0('Native_Reconciliation_',base,'.csv'))
 if(!file.exists(f))return(data.frame(Check='Native spreadsheet vs reconstructed values',Count=NA_integer_,Meaning='Reconciliation data unavailable'))
 d<-tryCatch(utils::read.csv(f,stringsAsFactors=FALSE,check.names=FALSE),error=function(e)NULL)
 if(is.null(d) || !('status' %in% names(d)))return(data.frame(Check='Native spreadsheet reconciliation',Count=NA_integer_,Meaning='Unable to read comparison'))
 levels<-c('matched','native_missing','different','non_numeric')
 count<-vapply(levels,function(x)sum(d$status==x,na.rm=TRUE),integer(1))
 msg<-c('Matches after numerical comparison','Native export missing; reconstructed from trial information',
        'Values disagree; inspect native reconciliation audit','Native export could not be interpreted numerically')
 data.frame(Check=c('Native matches','Missing native summary','Native discrepancies','Non-numeric native values'),
    Count=unname(count),Meaning=msg,check.names=FALSE)
}
bart52_robust <- function(d,report) {
 d<-bart52_outcome_order(bart52_as_data(d),report)
 if(!nrow(d))return(data.frame(Message='No robust sensitivity estimates'))
 data.frame(check.names=FALSE,'Outcome'=bart52_outcome_label(bart52_col(d,'outcome'),report),
    'N'=bart52_col(d,'n'),'Mean difference'=bart52_col(d,'mean_difference'),
    'Median difference'=bart52_col(d,'median_difference'),
    '20% trimmed mean'=bart52_col(d,'trimmed_mean_20pct'),
    'Negative / zero / positive'=paste(bart52_col(d,'number_negative'),bart52_col(d,'number_zero'),bart52_col(d,'number_positive'),sep=' / '))
}
bart52_influence <- function(d,report) {
 d<-bart52_outcome_order(bart52_as_data(d),report)
 if(!nrow(d))return(data.frame(Message='No leave-one-out sensitivity estimates'))
 data.frame(check.names=FALSE,'Outcome'=bart52_outcome_label(bart52_col(d,'outcome'),report),
   'Original N'=bart52_col(d,'n_original'),'Full mean difference'=bart52_col(d,'mean_difference'),
   'Minimum after one removal'=bart52_col(d,'min_after_one_exclusion'),
   'Maximum after one removal'=bart52_col(d,'max_after_one_exclusion'),
   'Largest shift from deleting one case'=bart52_col(d,'maximum_absolute_change'),
   'Sign reversals'=bart52_col(d,'n_exclusions_reversing_direction'))
}
bart52_simulation <- function(d, null=FALSE) {
 d<-bart52_as_data(d)
 if (!nrow(d))return(data.frame(Message='Monte Carlo simulation disabled or unavailable'))
 vals<-suppressWarnings(as.numeric(bart52_col(d,'assumed_latent_effect')))
 d<-d[if(null) vals==0 else vals!=0,,drop=FALSE]
 if(!nrow(d))return(data.frame(Message='No applicable scenarios'))
 data.frame(check.names=FALSE,
   'Design'=bart52_col(d,'design'),
   'Simulated sample (N)'=bart52_col(d,'n_participants'),
   'Assumed effect (pumps)'=bart52_col(d,'assumed_latent_effect'),
   'Replications'=bart52_col(d,'replicates_valid'),
   'Nominal alpha'=bart52_col(d,'alpha'),
   'Rejection rate'=bart52_col(d,'rejection_rate'),
   'MC standard error'=bart52_col(d,'mc_se'),
   'MC interval lower'=bart52_col(d,'rejection_ci_lower'),
   'MC interval upper'=bart52_col(d,'rejection_ci_upper'),
   'Estimator bias vs simulated effect'=bart52_col(d,'bias_vs_latent_shift'),
   'RMSE'=bart52_col(d,'rmse_vs_latent_shift'),
   'Interval coverage'=bart52_col(d,'ci_coverage_vs_latent_shift'),
   'Model status'=bart52_col(d,'status'))
}
bart52_assumptions <- function(d) {
 d<-bart52_as_data(d)
 if(!nrow(d))return(data.frame(Message='Model assumptions unavailable'))
 data.frame(check.names=FALSE,'Parameter'=bart52_col(d,'setting'),'Assumed value'=bart52_col(d,'value'))
}
bart52_write_group <- function(root, stem, sheets) {
 # One interpretation-facing XLSX + a full-precision CSV for every worksheet.
 # No Excel-only results and no notebook-like technical identifiers in filenames.
 set_dir(root)
 valid<-sheets[vapply(sheets,is.data.frame,logical(1))]
 valid<-lapply(valid,function(x) {
    # An empty regression/model table is an expected result when models are
    # disabled or ineligible. Do not export a blank/zero-column CSV that
    # cannot be converted to Excel. The status is explicit, not fabricated.
    if(nrow(x)==0L || ncol(x)==0L)
      return(data.frame(Status="No estimable results for this analysis",
                        stringsAsFactors=FALSE))
    x[]<-lapply(x,function(col)if(is.factor(col))as.character(col)else col)
    x
 })
 names(valid)<-substr(make.unique(names(valid),sep='_'),1,31)
 writexl::write_xlsx(valid,file.path(root,paste0(stem,'.xlsx')))
 csvpath<-file.path(root,'CSV_Tables');set_dir(csvpath)
 for(i in seq_along(valid)) {
   dest<-file.path(csvpath,paste0(stem,'__',gsub('[^A-Za-z0-9_-]','_',names(valid)[i]),'.csv'))
   utils::write.csv(valid[[i]],dest,row.names=FALSE,na='')
 }
 utils::write.csv(valid[[1]],file.path(root,paste0(stem,'.csv')),row.names=FALSE,na='')
 invisible(NULL)
}

bart52_publish <- function(dest,base,cfg,reporting,analysis_parts,methods_parts) {
 if (!truth(reporting$enabled %||% TRUE)) return(invisible(NULL))
 root<-file.path(dest,reporting$readable_report_directory %||% '00_RESULTS')
 # Preserve earlier iterations without surfacing them as current reports.
 old<-file.path(dest,'00_OPEN_RESULTS')
 if(dir.exists(old)) {
   archival<-file.path(dest,'audit','old_front_facing_reports');set_dir(archival)
   target<-file.path(archival,paste0('v51_',format(Sys.time(),'%Y%m%d_%H%M%S')))
   if(!file.rename(old,target))warning('Unable to archive previous 00_OPEN_RESULTS; its files remain in the old folder')
 }
 if(dir.exists(root)) {
   archival<-file.path(dest,'audit','old_front_facing_reports');set_dir(archival)
   target<-file.path(archival,paste0('v52_',format(Sys.time(),'%Y%m%d_%H%M%S')))
   if(!file.rename(root,target))warning('Unable to archive older reader-friendly reports')
 }
 set_dir(root)
 rep<-reporting$readable %||% list()
 infer<-bart53_inference_allowed(cfg)
 over<-bart52_as_data(analysis_parts$overall)
 ord<-bart52_as_data(analysis_parts$order)
 advanced <- analysis_parts$advanced %||% list()
 bart52_write_group(root,'01_Study_Findings',list(
   '01_Overall'=bart52_main(over,rep,include_inference=infer,inference_label=bart53_mode(cfg)),
   '02_Starting_Order'=bart52_main(ord,rep,order=TRUE,include_inference=infer,inference_label=bart53_mode(cfg)),
   '03_Outcome_Relationships'=bart52_correlations(analysis_parts$correlations,rep),
   '04_Regression_Status'=bart52_as_data(analysis_parts$regressions),
   '05_Advanced_Methods'=bart53_safe_sheet(advanced$Outcome_Tests),
   '06_Order_Interaction'=bart53_safe_sheet(advanced$Order_Effect_Modification),
   '07_Trial_Learning'=bart53_safe_sheet(advanced$Trial_Learning$comparison)))
 bart52_write_group(root,'02_Demographics_Exploration',list(
   '01_Counts'=bart52_demographics(analysis_parts$counts,rep),
   '02_Age_Bands'=bart52_age_bands(analysis_parts$age_bands),
   '03_BART_By_Demographic'=bart52_subgroups(analysis_parts$effects,rep),
   '04_Exploratory_Associations'=bart52_demographic_assoc(analysis_parts$associations,rep)))
 bart52_write_group(root,'03_Methods_Validation',list(
   '01_Scoring_QA'=bart52_qa(methods_parts$QA_Checks),
   '02_Native_Reconciliation'=bart52_native(dest,base),
   '03_Leave_One_Out'=bart52_influence(methods_parts$Influence_Summary,rep),
   '04_Robust_Estimators'=bart52_robust(methods_parts$Robust_Estimator_Sensitivity,rep),
   '05_Null_Calibration'=bart52_simulation(methods_parts$Null_And_Power_Simulation,TRUE),
   '06_Scenario_Power'=bart52_simulation(methods_parts$Null_And_Power_Simulation,FALSE),
   '07_Simulation_Assumptions'=bart52_assumptions(methods_parts$Simulation_Assumptions),
   '08_Inference_Methods'=bart53_formula_dictionary(),
   '09_Trial_Learning_Slopes'=bart53_safe_sheet(advanced$Trial_Learning$slopes)))
 n<-if(nrow(over))unique(over$participants_in_stratum) else NA
 if(length(n)>1)n<-n[1]
 note<-c('BART | RESEARCH RESULTS','',
    paste('Dataset:',base,'| Retained sessions:',n),
    paste('Study mode:',cfg$analysis$sample_status %||% 'testing',
          '| Inference:',bart53_mode(cfg)),'',
    'OPEN IN THIS ORDER:',
    '01_Study_Findings.xlsx — Overall outcomes with p-values, CI and effect sizes; advanced tests, order interactions and trial learning on following tabs.',
    '02_Demographics_Exploration.xlsx — n and percentages by response, age bands, BART contrasts within demographic categories.',
    '03_Methods_Validation.xlsx — mechanical checks, native reconciliation, leave-one-out robustness, separate null/power simulations.',
    'All sheets have same-data CSV files in CSV_Tables/. First sheet has a same-stem CSV beside its XLSX.',
    'Publication figures remain in the separate figures/ directory with titles outside the image.', '',
    'IMPORTANT INTERPRETATION:',
    'P-VALUES IN TESTING MODE ARE PROVISIONAL CODE-VERIFICATION OUTPUTS, NOT RESEARCH EVIDENCE.',
    'The primary test is one-sided by config; secondary families use two-sided tests and multiplicity adjustment.',
    'Permutation tests condition on within-person exchangeability; bootstrap intervals assume participant-level resampling.',
    'Cohen dz is a standardized paired mean difference; it remains descriptive.',
    'Counterbalancing comparisons are exploratory; assignment order is not the red-versus-gray treatment contrast.',
    'Demographic subgroups with tiny N are descriptive only. No population conclusions from test sessions.',
    'Power and null calibration are simulations under assumptions; never interpret their rejection rates as observed experiment p-values.',
    'Native-vs-reconstructed disagreement is independently summarized in 03_Methods_Validation.xlsx; see audit/Native_Reconciliation for every entry.',
    'Scoring, exclusions, original CSV and full numerical audit are untouched by this presentation-only exporter.',
    'Underlying numeric values in XLSX and CSV are full available R precision; no intentional numeric rounding is applied.')
 write_text(note,file.path(root,'00_START_HERE.txt'))
 invisible(root)
}
