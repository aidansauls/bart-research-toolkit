# Usage: Rscript scripts/Normalize-TeamRoster.R <source.xlsx|csv> <normalized.csv>
# Read as text to preserve assigned IDs, notes and leading zeros.
args <- commandArgs(trailingOnly=TRUE)
if(length(args)!=2L)stop("Usage: Normalize-TeamRoster.R <Excel/CSV source> <output CSV>")
src <- args[[1]];out <- args[[2]]
if(!file.exists(src))stop("Roster file not found: ",src)
ext <- tolower(tools::file_ext(src))
if(ext=="xlsx" || ext=="xls") {
  if(!requireNamespace("readxl",quietly=TRUE))stop("Package readxl not installed; run Setup.bat")
  # Search named sheets for BOTH assignment fields in one header row.
  # The lab's sheet can contain large title/note blocks before its actual table.
  # Read only headings as text; never infer IDs from numeric-looking data cells.
  participant_aliases <- c("pid", "participantid", "assignedparticipantid", "participantnumber", "participantno", "participantnum")
  researcher_aliases <- c("expid", "researcherid", "experimenterid", "assignedexperimenterid", "researcherinitials", "experimenterinitials")
  clean_names <- function(x) {
    y <- gsub("[^a-z0-9]", "", tolower(trimws(as.character(x))))
    y[is.na(y)] <- ""
    y
  }
  sheets <- readxl::excel_sheets(src)
  found <- NULL
  for(sh in sheets) {
    preview <- suppressWarnings(as.data.frame(readxl::read_excel(src, sheet=sh,
      col_names=FALSE, n_max=200, col_types="text", .name_repair="minimal"),
      stringsAsFactors=FALSE))
    if(!nrow(preview))next
    for(i in seq_len(nrow(preview))) {
      row <- clean_names(unlist(preview[i,,drop=TRUE],use.names=FALSE))
      pi <- which(row %in% participant_aliases)
      ei <- which(row %in% researcher_aliases)
      if(length(pi) && length(ei) && any(outer(pi,ei,"!="))) {
        found <- list(sheet=sh, skip=i-1L)
        break
      }
    }
    if(!is.null(found))break
  }
  if(is.null(found))stop(paste0(
    "Roster workbook has no recognizable PID + ExpID/researcher header row in the first 200 rows of any sheet. ",
    "Sheets checked: ", paste(sheets,collapse=", "), ". ",
    "Put BOTH headers in one row (e.g. PID | ExpID | COMPLETION | ELIGIBILITY | REASON), ",
    "or use a CSV with those headers. The original workbook was not modified. ",
    "If the workbook visually has those headers, attach the actual XLSX for a format-specific fix."))
  d <- as.data.frame(readxl::read_excel(src,sheet=found$sheet,
     skip=found$skip,col_types="text"),stringsAsFactors=FALSE)
} else if(ext=="csv") {
  d<-utils::read.csv(src,check.names=FALSE,colClasses="character",stringsAsFactors=FALSE,fileEncoding="UTF-8-BOM")
} else stop("Unsupported roster file type: ",ext)
if(!nrow(d))stop("Roster worksheet has no data rows")
canonical <- gsub("[^a-z0-9]","",tolower(trimws(names(d))))
choose <- function(aliases,mandatory=FALSE) {
  i<-which(canonical %in% aliases)
  if(!length(i)) {
    if(mandatory)stop("Roster is missing a required column, expected one of: ",paste(aliases,collapse=", "))
    return(rep(NA_character_,nrow(d)))
  }
  trimws(as.character(d[[i[1]]]))
}
res<-data.frame(
  assigned_participant_id=choose(c("pid","participantid","assignedparticipantid","participantnumber","participantno","participantnum"),TRUE),
  assigned_experimenter_id=choose(c("expid","experimenterid","researcherid","assignedexperimenterid","researcherinitials","experimenterinitials"),TRUE),
  completion_as_recorded=choose(c("completion","status","completionstatus","completed")),
  eligibility_as_recorded=choose(c("eligibility","eligibilitystatus","eligible")),
  reason_as_recorded=choose(c("reason","exclusionreason","reasonasrecorded")),
  stringsAsFactors=FALSE)
extra_columns<-which(!canonical %in% c("pid","participantid","assignedparticipantid","participantnumber","participantno","participantnum",
 "expid","experimenterid","researcherid","assignedexperimenterid","researcherinitials","experimenterinitials",
 "completion","status","completionstatus","completed","eligibility","eligibilitystatus","eligible",
 "reason","exclusionreason","reasonasrecorded"))
notes<-vapply(seq_len(nrow(d)),function(i){
  if(!length(extra_columns))return("")
  text<-unlist(lapply(extra_columns,function(j){
    v<-trimws(as.character(d[i,j]));if(is.na(v)||!nzchar(v))return(character())
    paste0(names(d)[j],": ",v)
  }),use.names=FALSE)
  paste(text,collapse=" | ")
},character(1))
res$original_other_notes<-notes
res$original_reason<-res$reason_as_recorded
res$reason_as_recorded<-ifelse(nzchar(notes),
  paste(ifelse(is.na(res$reason_as_recorded),"",res$reason_as_recorded),notes,sep=" | "),res$reason_as_recorded)
res$source_workbook<-basename(src)
res$source_worksheet<-if(exists("found")&&!is.null(found))found$sheet else "CSV"
res$source_sheet_row<-seq_len(nrow(res))+(if(exists("found")&&!is.null(found))found$skip+1L else 1L)
# Nonparticipant marginal notes, title rows and blank filler are preserved
# in the ORIGINAL workbook, never converted to participant assignments.
res$assigned_participant_id[is.na(res$assigned_participant_id)]<-""
valid<-nzchar(trimws(res$assigned_participant_id))
res<-res[valid,,drop=FALSE]
if(!nrow(res))stop("No assigned participant IDs in roster")
if(anyDuplicated(res$assigned_participant_id))stop("Duplicate assigned participant IDs in team roster; fix source or verify manually before import")
if(!dir.exists(dirname(out)))dir.create(dirname(out),recursive=TRUE)
utils::write.csv(res,out,row.names=FALSE,na="",fileEncoding="UTF-8")
cat("TEAM ROSTER NORMALIZED:",nrow(res),"assigned rows,",ncol(res),"columns; source kept intact.\n")
cat("Original assigned IDs:",paste(head(res$assigned_participant_id,12),collapse=", "),"\n")
cat("Saved:",out,"\n")
