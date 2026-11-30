# BART v54 | One question per sheet, not one technical object per sheet.
# Presentation-only: never changes cohort selection, scoring, inference, or simulations.
# Reads the completed v52/v53 CSV reports. Study-specific labels remain configurable.

bart54_default <- function(x, fallback) if(is.null(x) || length(x)==0L) fallback else x
bart54_data <- function(root, family, table) {
  filename <- paste0(family, '__', table, '.csv')
  path <- file.path(root, 'CSV_Tables', filename)
  if(!file.exists(path)) {
    # RebuildReports.bat can re-render an earlier run, without re-running
    # simulations, using the v52 report tables preserved under audit/.
    audit_dir <- file.path(dirname(root),'audit')
    candidates <- if(dir.exists(audit_dir))list.files(audit_dir,
       pattern='^Superseded_v52_report_tables_',full.names=TRUE) else character()
    if(length(candidates))path <- file.path(tail(sort(candidates),1L),filename)
  }
  if(!file.exists(path)) return(data.frame())
  tryCatch(utils::read.csv(path, check.names=FALSE, stringsAsFactors=FALSE,
                           na.strings=c('', 'NA'), strip.white=TRUE),
           error=function(e) {warning('Cannot read report input ',path,': ',conditionMessage(e));data.frame()})
}
bart54_get <- function(d, column, missing=NA) {
  if(is.data.frame(d) && column %in% names(d)) return(d[[column]])
  rep(missing,if(is.data.frame(d))nrow(d) else 0L)
}
bart54_df <- function(...) data.frame(...,check.names=FALSE,stringsAsFactors=FALSE)
bart54_number <- function(x) suppressWarnings(as.numeric(as.character(x)))
bart54_names <- function(x) {
  x <- gsub('_',' ',as.character(x),fixed=TRUE)
  tools::toTitleCase(x)
}
bart54_optional_col <- function(d, key) bart54_get(d,key)
bart54_nonempty <- function(d, label) {
  if(is.data.frame(d) && ncol(d) && nrow(d)) return(d)
  bart54_df(Status=paste('No results available:', label))
}
bart54_order <- function(d, outcomes) {
  if(!nrow(d))return(d)
  col <- if('Outcome' %in% names(d)) 'Outcome' else if('Measure' %in% names(d)) 'Measure' else NULL
  if(is.null(col))return(d)
  ix <- match(as.character(d[[col]]),outcomes)
  ix[is.na(ix)] <- length(outcomes)+seq_len(sum(is.na(ix)))
  d[order(ix,seq_len(nrow(d))),,drop=FALSE]
}
bart54_outcome_map <- function(over,advanced) {
  a <- advanced[as.character(bart54_get(advanced,'stratum'))=='Overall',,drop=FALSE]
  if(nrow(a)==nrow(over) && nrow(a)>0)
     return(stats::setNames(as.character(over[['Outcome']]),as.character(a[['outcome']])))
  stats::setNames(character(),character())
}
bart54_label_code <- function(keys,map) {
  x <- as.character(keys)
  matched <- unname(map[x]);missing <- is.na(matched) | !nzchar(matched)
  matched[missing] <- bart54_names(x[missing]);matched
}
bart54_main <- function(o, a, conf=list()) {
  if(!nrow(o))return(bart54_nonempty(o,'overall outcomes'))
  # Main contrast is defined in the source analysis, not inferred from the sign.
  color_a <- as.character(o[['Condition A']][1]);color_b <- as.character(o[['Condition B']][1])
  # When multiple contrasts are analyzed, carry the condition identities explicitly.
  heterogeneous <- length(unique(paste(o[['Condition A']],o[['Condition B']])))>1
  aoverall <- a[as.character(bart54_get(a,'stratum'))=='Overall',,drop=FALSE]
  family <- rep('Secondary',nrow(o))
  if(nrow(aoverall)==nrow(o)) {
    family <- as.character(bart54_get(aoverall,'family'))
  } else family[1] <- 'Primary'
  out <- bart54_df(
    'Hypothesis'=family,
    'Measure'=o[['Outcome']],
    'Participants'=bart54_number(bart54_get(o,'Participants (N)')),
    'Condition 1 mean'=bart54_number(bart54_get(o,'Condition A mean')),
    'Condition 2 mean'=bart54_number(bart54_get(o,'Condition B mean')),
    'Condition 1 - 2'=bart54_number(bart54_get(o,'Difference: A minus B')),
    'Cohen dz / d'=bart54_number(bart54_get(o,'Effect size')),
    't'=bart54_number(bart54_get(o,'t statistic')),
    'df'=bart54_number(bart54_get(o,'Degrees of freedom')),
    'p value'=bart54_number(bart54_get(o,'p value')),
    'Holm p (secondary)'=bart54_number(bart54_get(o,'Secondary p (Holm)')),
    'CI lower'=bart54_number(bart54_get(o,'CI lower')),
    'CI upper'=bart54_number(bart54_get(o,'CI upper')))
  # A one-sided CI legitimately has an infinite bound. Label that rather
  # than presenting -Inf as though it were a broken numeric calculation.
  one_sided <- is.infinite(out[['CI lower']]) | is.infinite(out[['CI upper']])
  out[['CI lower']][!is.finite(out[['CI lower']])] <- NA_real_
  out[['CI upper']][!is.finite(out[['CI upper']])] <- NA_real_
  tails <- if(nrow(aoverall)==nrow(o)) as.character(bart54_get(aoverall,'alternative')) else rep(NA_character_,nrow(o))
  out[['Test direction']] <- ifelse(tails=='less','Condition 1 lower',ifelse(tails=='greater','Condition 1 higher','Two-sided'))
  out[['CI definition']] <- ifelse(one_sided,'One-sided bound',
      ifelse(is.na(out[['CI lower']]) & is.na(out[['CI upper']]),'Not estimated','Two-sided interval'))
  names(out)[4:6] <- c(paste0(color_a,' mean'),paste0(color_b,' mean'),paste0(color_a,' - ',color_b))
  if(heterogeneous)out<-bart54_df('Condition 1'=o[['Condition A']], 'Condition 2'=o[['Condition B']],out)
  out
}
bart54_starting <- function(o, outcomes) {
  if(!nrow(o))return(bart54_nonempty(o,'starting order'))
  a<-as.character(o[['Condition A']][1]);b<-as.character(o[['Condition B']][1])
  d<-bart54_df('Measure'=bart54_get(o,'Outcome'),
      'Starting order'=bart54_get(o,'Starting order'),
      'N'=bart54_number(bart54_get(o,'Participants (N)')),
      'Condition 1 mean'=bart54_number(bart54_get(o,'Condition A mean')),
      'Condition 2 mean'=bart54_number(bart54_get(o,'Condition B mean')),
      'Condition 1 - 2'=bart54_number(bart54_get(o,'Difference: A minus B')),
      'Cohen dz / d'=bart54_number(bart54_get(o,'Effect size')),
      'p (exploratory)'=bart54_number(bart54_get(o,'p value')))
  names(d)[4:6] <- c(paste0(a,' mean'),paste0(b,' mean'),paste0(a,' - ',b))
  bart54_order(d,outcomes)
}
bart54_advanced <- function(a,map,outcomes) {
  x<-a[as.character(bart54_get(a,'stratum'))=='Overall',,drop=FALSE]
  if(!nrow(x))return(bart54_nonempty(x,'alternative methods'))
  d<-bart54_df('Measure'=bart54_label_code(bart54_get(x,'outcome'),map),
    'N'=bart54_number(bart54_get(x,'n')),
    't-test p'=bart54_number(bart54_get(x,'t_p')),
    'Wilcoxon p'=bart54_number(bart54_get(x,'wilcoxon_p')),
    'Sign test p'=bart54_number(bart54_get(x,'sign_test_p')),
    'Permutation p'=bart54_number(bart54_get(x,'permutation_p')),
    'Bootstrap CI lower'=bart54_number(bart54_get(x,'bootstrap_ci_lower')),
    'Bootstrap CI upper'=bart54_number(bart54_get(x,'bootstrap_ci_upper')),
    'Shapiro-Wilk p'=bart54_number(bart54_get(x,'shapiro_p')),
    'Median difference'=bart54_number(bart54_get(x,'median_difference')),
    'Trimmed mean difference'=bart54_number(bart54_get(x,'trimmed_mean_difference')),
    'Negative / zero / positive'=paste(bart54_get(x,'n_negative'),bart54_get(x,'n_zero'),bart54_get(x,'n_positive'),sep=' / '))
  bart54_order(d,outcomes)
}
bart54_interaction <- function(d,map,outcomes) {
  if(!nrow(d))return(bart54_nonempty(d,'starting-order interaction'))
  out<-bart54_df('Measure'=bart54_label_code(bart54_get(d,'outcome'),map),
    'Order 1'=bart54_get(d,'order_a'),'Order 1 N'=bart54_number(bart54_get(d,'n_a')),
    'Order 1 difference'=bart54_number(bart54_get(d,'mean_difference_a')),
    'Order 2'=bart54_get(d,'order_b'),'Order 2 N'=bart54_number(bart54_get(d,'n_b')),
    'Order 2 difference'=bart54_number(bart54_get(d,'mean_difference_b')),
    'Difference between orders'=bart54_number(bart54_get(d,'order_interaction_a_minus_b')),
    'Welch p (exploratory)'=bart54_number(bart54_get(d,'p_value')))
  bart54_order(out,outcomes)
}
bart54_correlations <- function(d) {
  if(!nrow(d))return(bart54_nonempty(d,'outcome relationships'))
  bart54_df('Outcome 1'=bart54_get(d,'Measure 1'),
    'Outcome 2'=bart54_get(d,'Measure 2'),
    'N'=bart54_number(bart54_get(d,'Complete cases (N)')),
    'Pearson r'=bart54_number(bart54_get(d,'Pearson r')),
    'Spearman rho'=bart54_number(bart54_get(d,'Spearman rho')),
    'p (exploratory)'=bart54_number(bart54_get(d,'p value')))
}
bart54_demog <- function(d, outcomes, primary=TRUE, small_n=3L) {
  if(!nrow(d))return(bart54_nonempty(d,'demographic subgroup outcomes'))
  main <- as.character(d[['BART outcome']])==outcomes[1]
  d <- d[if(primary)main else !main,,drop=FALSE]
  if(!nrow(d))return(bart54_df(Status='No configured outcomes in this section'))
  o<-bart54_df('Demographic'=bart54_get(d,'Demographic'),
      'Response'=bart54_get(d,'Response category'),
      'Measure'=bart54_get(d,'BART outcome'),
      'Subgroup N'=bart54_number(bart54_get(d,'Subgroup N')),
      'Both conditions N'=bart54_number(bart54_get(d,'With both conditions (N)')),
      'Condition 1 mean'=bart54_number(bart54_get(d,'Condition A mean')),
      'Condition 2 mean'=bart54_number(bart54_get(d,'Condition B mean')),
      'Condition 1 - 2'=bart54_number(bart54_get(d,'A minus B')),
      'Cohen dz / d'=bart54_number(bart54_get(d,'Effect size (paired dz / independent d)')))
  o[['Interpretation']] <- ifelse(is.na(o[['Both conditions N']]) | o[['Both conditions N']]<small_n,
     'Small subgroup: descriptive only','Exploratory subgroup description')
  if(!primary)o<-bart54_order(o,outcomes)
  o
}
bart54_qa <- function(d) {
  if(!nrow(d))return(bart54_nonempty(d,'quality checks'))
  d
}
bart54_write_book <- function(sheets,file,settings=list()) {
  styled <- isTRUE(settings$styled_excel %||% TRUE) && requireNamespace('openxlsx',quietly=TRUE)
  if(!styled) {
    writexl::write_xlsx(sheets,file,format_headers=TRUE)
    return(invisible(file))
  }
  wb <- openxlsx::createWorkbook()
  header <- openxlsx::createStyle(fontColour='#FFFFFF',fgFill='#19334D',
      textDecoration='bold',fontSize=10,wrapText=TRUE,halign='left',valign='center')
  primary <- openxlsx::createStyle(fgFill='#E8F1F8',textDecoration='bold')
  for(sheet_name in names(sheets)) {
    x<-sheets[[sheet_name]]
    openxlsx::addWorksheet(wb,sheet_name,gridLines=FALSE)
    openxlsx::writeData(wb,sheet_name,x,withFilter=TRUE,headerStyle=header,
                        keepNA=FALSE)
    openxlsx::freezePane(wb,sheet_name,firstRow=TRUE)
    openxlsx::setRowHeights(wb,sheet_name,rows=1,heights=36)
    for(j in seq_along(x)) {
      title<-tolower(names(x)[j]); n<-nrow(x)
      width <- if(grepl('measure|outcome|demographic|interpretation|response|parameter|assumption',title)) 32 else if(grepl('category|condition|group|status|rule|check|method|order|model',title)) 23 else 17
      if(title %in% c('n','df','t','participants','subgroup n','both conditions n','order 1 n','order 2 n')) width<-11
      openxlsx::setColWidths(wb,sheet_name,cols=j,widths=width)
      if(n>0 && is.numeric(x[[j]])) {
        # Excel number formats change DISPLAY ONLY; CSV/XLSX cells keep the R doubles.
        d <- suppressWarnings(as.integer(settings$display_decimals %||% 4L))
        pd <- suppressWarnings(as.integer(settings$p_value_decimals %||% 5L))
        if(is.na(d) || d<0 || d>12)d <- 4L
        if(is.na(pd) || pd<0 || pd>12)pd <- 5L
        fmt <- if(grepl('^n$|^df$|participants|observations|count|number|sample size',title)) '0' else
          if(grepl('p value|holm p|^p |shapiro|wilcoxon|permutation',title)) paste0('0.',strrep('0',pd)) else paste0('0.',strrep('0',d))
        sty <- openxlsx::createStyle(numFmt=fmt)
        openxlsx::addStyle(wb,sheet_name,sty,rows=seq.int(2L,n+1L),cols=j,
                          gridExpand=TRUE,stack=TRUE)
      }
    }
    if(sheet_name=='01_Color_Effect' && nrow(x)>0)
      openxlsx::addStyle(wb,sheet_name,primary,rows=2,cols=seq_along(x),gridExpand=TRUE,stack=TRUE)
  }
  openxlsx::saveWorkbook(wb,file,overwrite=TRUE)
  invisible(file)
}

bart54_save <- function(root,stem,sheets,cfg=list()) {
  # One readable workbook for each scientific question; CSV+XLSX per sheet.
  good <- sheets[vapply(sheets,function(x)is.data.frame(x)&&ncol(x)>0,logical(1))]
  if(!length(good))good<-list(Results=bart54_df(Status='No results'))
  names(good)<-make.unique(substr(names(good),1L,31L))
  d <- file.path(root,'Tables');if(!dir.exists(d))dir.create(d,recursive=TRUE)
  bart54_write_book(good,file.path(root,paste0(stem,'.xlsx')),cfg)
  for(i in seq_along(good)) {
    fname<-paste0(stem,'__',gsub('[^A-Za-z0-9_-]','_',names(good)[i]))
    utils::write.csv(good[[i]],file.path(d,paste0(fname,'.csv')),row.names=FALSE,na='')
    if(isTRUE(cfg$individual_xlsx %||% TRUE))
      bart54_write_book(stats::setNames(list(good[[i]]),'Results'),
                        file.path(d,paste0(fname,'.xlsx')),cfg)
  }
  utils::write.csv(good[[1]],file.path(root,paste0(stem,'.csv')),row.names=FALSE,na='')
  invisible(good)
}

bart54_publish <- function(dest,base,profile_folder) {
  config_path <- file.path(profile_folder,'report_layout.yml')
  conf <- if(file.exists(config_path))yaml::read_yaml(config_path) else list()
  if(identical(conf$enabled,FALSE))return(invisible(NULL))
  root<-file.path(dest,'00_RESULTS')
  if(!dir.exists(root))stop('v54 report source directory missing: ',root)
  exp_stem <- '01_Study_Findings'; demo_stem <- '02_Demographics_Exploration'; methods_stem <- '03_Methods_Validation'
  read <- function(stem,tab) bart54_data(root,stem,tab)
  o<-read(exp_stem,'01_Overall');order<-read(exp_stem,'02_Starting_Order')
  adv<-read(exp_stem,'05_Advanced_Methods')
  interaction<-read(exp_stem,'06_Order_Interaction')
  cors<-read(exp_stem,'03_Outcome_Relationships');reg<-read(exp_stem,'04_Regression_Status')
  learning<-read(exp_stem,'07_Trial_Learning')
  counts<-read(demo_stem,'01_Counts');bands<-read(demo_stem,'02_Age_Bands')
  bydemo<-read(demo_stem,'03_BART_By_Demographic')
  assoc<-read(demo_stem,'04_Exploratory_Associations')
  read_audit<-function(name){
    f<-file.path(dest,'audit',name)
    if(!file.exists(f))return(data.frame())
    tryCatch(utils::read.csv(f,check.names=FALSE,stringsAsFactors=FALSE),error=function(e)data.frame())
  }
  age_links<-read_audit('demographic_age_associations.csv')
  adjusted<-read_audit('demographic_adjusted_sensitivity.csv')
  disclosure<-read_audit('demographic_disclosure_sensitivity.csv')
  qa<-read(methods_stem,'01_Scoring_QA');native<-read(methods_stem,'02_Native_Reconciliation')
  influence<-read(methods_stem,'03_Leave_One_Out');robust<-read(methods_stem,'04_Robust_Estimators')
  null<-read(methods_stem,'05_Null_Calibration');power<-read(methods_stem,'06_Scenario_Power')
  assumptions<-read(methods_stem,'07_Simulation_Assumptions')
  if(!nrow(o))stop('v54 cannot find the current overall study results; refusing to create an empty front workbook')
  outcome_order<-as.character(o[['Outcome']]);names(outcome_order)<-NULL
  map<-bart54_outcome_map(o,adv)
  if(!is.null(conf$outcome_order) && length(conf$outcome_order)){
    requested <- unlist(conf$outcome_order,use.names=FALSE)
    # Accept both machine names and existing human labels.
    wanted<-bart54_label_code(requested,map)
    wanted[wanted %in% requested] <- requested[wanted %in% requested]
    outcome_order<-unique(c(wanted,outcome_order))
  }
  main<-bart54_main(o,adv,conf)
  main<-bart54_order(main,outcome_order)
  pview <- if(exists("bart57_dual_pvalues",mode="function"))
    bart57_dual_pvalues(main,bart57_p_settings(profile_folder)) else list(main=main,audit=data.frame())
  main <- pview$main
  exp_sheets<-list(
    '01_Color_Effect'=main,
    '02_Starting_Order'=bart54_starting(order,outcome_order),
    '03_Order_Interaction'=bart54_interaction(interaction,map,outcome_order),
    '04_Method_Comparison'=bart54_advanced(adv,map,outcome_order),
    '05_Outcome_Relationships'=bart54_correlations(cors),
    '06_Regression_Status'=bart54_nonempty(reg,'regression models'),
    '07_Trial_Learning'=bart54_nonempty(learning,'trial learning'))
  if(nrow(pview$audit))exp_sheets[['08_P_Value_Directions']]<-pview$audit
  exp_switches <- c('01_Color_Effect'='main', '02_Starting_Order'='starting_order',
     '03_Order_Interaction'='order_interaction', '04_Method_Comparison'='alternative_methods',
     '05_Outcome_Relationships'='outcome_correlations',
     '06_Regression_Status'='regressions', '07_Trial_Learning'='trial_learning',
     '08_P_Value_Directions'='p_value_directions')
  exp_sheets <- exp_sheets[vapply(names(exp_sheets),function(n)
     !identical(conf$sections[[exp_switches[[n]]]],FALSE),logical(1))]
  small_n <- bart54_default(conf$small_subgroup_n,3L)
  demo_sheets<-list(
    '01_Sample_Composition'=bart54_nonempty(counts,'demographic frequencies'),
    '02_Age_Bands'=bart54_nonempty(bands,'age bands'),
    '03_Primary_By_Demographic'=bart54_demog(bydemo,outcome_order,TRUE,small_n),
    '04_Secondary_By_Demographic'=bart54_demog(bydemo,outcome_order,FALSE,small_n),
    '05_Demographic_Associations'=bart54_nonempty(assoc,'demographic associations'),
    '06_Age_Outcome_Correlations'=bart54_nonempty(age_links,'age-outcome correlations'),
    '07_Order_Adjusted_Models'=bart54_nonempty(adjusted,'order-adjusted subgroup models'),
    '08_Disclosure_Sensitivity'=bart54_nonempty(disclosure,'demographic nonresponse sensitivity'))
  # Use actual configured condition labels, not anonymous A and B.
  cond1<-as.character(o[['Condition A']][1]);cond2<-as.character(o[['Condition B']][1])
  for(nm in c('03_Primary_By_Demographic','04_Secondary_By_Demographic')){
    x<-demo_sheets[[nm]]
    names(x)[names(x)=='Condition 1 mean']<-paste0(cond1,' mean')
    names(x)[names(x)=='Condition 2 mean']<-paste0(cond2,' mean')
    names(x)[names(x)=='Condition 1 - 2']<-paste0(cond1,' - ',cond2)
    demo_sheets[[nm]]<-x
  }
  method_sheets<-list(
    '01_Scoring_Checks'=bart54_qa(qa),
    '02_Native_Discrepancies'=bart54_nonempty(native,'native reconciliation'),
    '03_Leave_One_Out'=bart54_nonempty(influence,'leave-one-out sensitivity'),
    '04_Robust_Alternatives'=bart54_nonempty(robust,'robust estimators'),
    '05_Simulated_Null'=bart54_nonempty(null,'null calibration'),
    '06_Simulated_Power'=bart54_nonempty(power,'scenario power'),
    '07_Simulation_Assumptions'=bart54_nonempty(assumptions,'simulation model assumptions'))
  if(identical(conf$sections$demographic_secondary,FALSE))
    demo_sheets[['04_Secondary_By_Demographic']] <- NULL
  if(identical(conf$sections$demographic_associations,FALSE))
    demo_sheets[['05_Demographic_Associations']] <- NULL
  if(identical(conf$sections$age_correlations,FALSE))
    demo_sheets[['06_Age_Outcome_Correlations']] <- NULL
  if(identical(conf$sections$order_adjusted_demographics,FALSE))
    demo_sheets[['07_Order_Adjusted_Models']] <- NULL
  if(identical(conf$sections$disclosure_sensitivity,FALSE))
    demo_sheets[['08_Disclosure_Sensitivity']] <- NULL
  if(identical(conf$sections$simulation,FALSE)) {
    method_sheets[['05_Simulated_Null']] <- NULL
    method_sheets[['06_Simulated_Power']] <- NULL
    method_sheets[['07_Simulation_Assumptions']] <- NULL
  }
  # Previous CSV_Tables are derived v52 outputs, not raw data. Move them to audit
  # so no one confuses two different reporting systems with separate results.
  legacy<-file.path(root,'CSV_Tables')
  if(dir.exists(legacy)){
    archive<-file.path(dest,'audit',paste0('Superseded_v52_report_tables_',format(Sys.time(),'%Y%m%d_%H%M%S')))
    if(!file.rename(legacy,archive))warning('Old report tables could not be archived: ',legacy)
  }
  previous_tables <- file.path(root,'Tables')
  if(dir.exists(previous_tables)) {
    archive <- file.path(dest,'audit',paste0('Superseded_v54_report_tables_',format(Sys.time(),'%Y%m%d_%H%M%S')))
    if(!file.rename(previous_tables,archive))warning('Previous report sheet exports could not be archived: ',previous_tables)
  }
  bart54_save(root,exp_stem,exp_sheets,conf)
  bart54_save(root,demo_stem,demo_sheets,conf)
  bart54_save(root,methods_stem,method_sheets,conf)
  msg<-c('BART | STUDY OUTPUTS',paste('Dataset:',base),
   '01_Study_Findings.xlsx: 01_Color_Effect is the single canonical hypothesis table.',
   'Follow it with starting-order sensitivity, order interaction, alternative tests and exploratory relationships.',
   '02_Demographics_Exploration.xlsx: response counts, age bands, primary and secondary outcomes separately by category.',
   '03_Methods_Validation.xlsx: actual scoring checks and discrepancies first; simulated methods under explicit assumptions later.',
   'The CSV exports under Tables/ mirror exactly the named workbook sheets.',
   'Primary directional confidence intervals may have no finite bound on one side; that blank is not missing input.',
   'Testing-mode p-values are provisional software checks, NOT research evidence.',
   'The 15 native-versus-R disagreements in this particular fixture need source verification before reporting.',
   'Raw participant records stay in data/; full calculations and source-level audit stay in audit/.',
   'Numerical values are not deliberately rounded in exported CSV/XLSX; display formatting may differ by spreadsheet application.')
  writeLines(msg,file.path(root,'00_START_HERE.txt'),useBytes=TRUE)
  message('v54 concise reports: ',root,' | outcomes: ',nrow(main),' | demographic categories: ',nrow(counts))
  invisible(root)
}
