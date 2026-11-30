# v50: one CSV and one Excel file for each current tabular output.
# For multisheet analyzed workbooks, CSV of the same basename equals the FIRST
# results sheet; all other workbook sheets have their own explicitly named CSVs.
# Original_* CSV/XLSX are preserved unchanged; never round or rewrite them.
source("R/00_common.R")

bart50_numeric_safe <- function(v,colname) {
  z<-as.character(v);present<-!is.na(z)&nzchar(z)
  if(!any(present))return(v)
  # Participant identifiers and leading-zero values must never be numericized.
  if(grepl("(^|_)(id|participant_number|source_id|participant)(_|$)",colname,ignore.case=TRUE))return(v)
  valid<-grepl("^[+-]?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)([eE][+-]?[0-9]+)?$",z[present])
  leading_zero<-grepl("^[+-]?0[0-9]+$",z[present])
  if(!all(valid)||any(leading_zero))return(v)
  as.numeric(z)
}

bart50_pair_tabular_outputs <- function(dest,cfg) {
  opt<-cfg$processing$paired_formats %||% list()
  if(!truth(opt$enabled %||% TRUE))return(invisible(NULL))
  allfiles<-list.files(dest,pattern="\\.(csv|xlsx)$",recursive=TRUE,full.names=TRUE,ignore.case=TRUE)
  normalize<-function(x) gsub("\\\\","/",x)
  # Historical reports stay archived for reproducibility, but must not
  # be treated as CURRENT tables. Older archived CSVs can be empty.
  allfiles<-allfiles[!grepl("/(?:_previous_rendered_reports|_legacy_previous|\\.bart_patch_backups|old_front_facing_reports|Superseded_v[0-9]+_report_tables_[^/]+)(?:/|$)",
                            normalize(allfiles),perl=TRUE)]
  # Machine state is not a report. Never synthesize approval/draft CSVs from XLSX.
  # Also avoid mutating source snapshots or making new pairs in archived reviews.
  state_stems<-c("APPROVED_DECISIONS","REVIEW_DECISIONS_DRAFT","FREE_TEXT_REVIEWED",
    "IDENTITY_RECONCILIATION_DRAFT","SENSITIVITY_FLAGS_DRAFT")
  allfiles<-allfiles[!toupper(tools::file_path_sans_ext(basename(allfiles)))%in%state_stems &
    !grepl("/(?:_state|verification_history|originals)(?:/|$)",normalize(allfiles),perl=TRUE,ignore.case=TRUE)]
  max_rows<-as.integer(opt$max_excel_rows %||% 1048576L)
  if(!is.finite(max_rows)||max_rows<2L)stop("processing.paired_formats.max_excel_rows is invalid")
  created<-list();failures<-list()
  for(csvfile in allfiles[grepl("\\.csv$",allfiles,ignore.case=TRUE)]) {
    xlsx<-sub("\\.csv$",".xlsx",csvfile,ignore.case=TRUE)
    if(file.exists(xlsx))next
    d<-tryCatch(utils::read.csv(csvfile,check.names=FALSE,colClasses="character",na.strings="",fileEncoding="UTF-8-BOM"),error=function(e)e)
    if(inherits(d,"error")) {failures[[length(failures)+1L]]<-paste(csvfile,conditionMessage(d));next}
    if(nrow(d)+1>max_rows) {failures[[length(failures)+1L]]<-paste(csvfile,"exceeds Excel worksheet row limit");next}
    for(nm in names(d))d[[nm]]<-bart50_numeric_safe(d[[nm]],nm)
    tryCatch({writexl::write_xlsx(list(Results=d),xlsx);created[[length(created)+1L]]<-xlsx},
      error=function(e)failures[[length(failures)+1L]]<<-paste(xlsx,conditionMessage(e)))
  }
  # Every current xlsx also has a same-stem CSV. If it is multisheet, the
  # same-stem CSV deliberately represents its opening *results* sheet; all tabs
  # are separately exported as Analyzed_<Sheet>_<basename>.csv by reporting.
  for(xlsx in allfiles[grepl("\\.xlsx$",allfiles,ignore.case=TRUE)]) {
    csvfile<-sub("\\.xlsx$",".csv",xlsx,ignore.case=TRUE)
    if(file.exists(csvfile))next
    first<-tryCatch(readxl::excel_sheets(xlsx)[1],error=function(e)e)
    if(inherits(first,"error") || !length(first)){
      failures[[length(failures)+1L]]<-paste(xlsx,"cannot read first sheet");next
    }
    d<-tryCatch(as.data.frame(readxl::read_excel(xlsx,sheet=first,.name_repair="minimal"),check.names=FALSE),error=function(e)e)
    if(inherits(d,"error")){failures[[length(failures)+1L]]<-paste(xlsx,conditionMessage(d));next}
    tryCatch({write_csv(d,csvfile);created[[length(created)+1L]]<-csvfile},
      error=function(e)failures[[length(failures)+1L]]<<-paste(csvfile,conditionMessage(e)))
  }
  if(length(failures)) {
    f<-file.path(dest,"audit","TABULAR_FORMAT_WARNINGS.txt")
    write_text(unlist(failures),f)
    warning("Not all CSV/XLSX pairs could be created. See ",f)
  }
  invisible(unlist(created))
}
