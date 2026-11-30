# Convert decimal-format integer ID strings for matching, never modify workbook.
normalize_integer_id <- function(x) {
  x <- as.character(x)
  sub("^([0-9]+)\\.0+$", "\\1", x, perl=TRUE)
}
normalize_roster_ids <- function(d) {
  stopifnot("assigned_participant_id" %in% names(d))
  old <- as.character(d$assigned_participant_id)
  newid <- normalize_integer_id(old)
  if(anyNA(newid) || any(!nzchar(newid)) || anyDuplicated(newid))
    stop("Blank or duplicate roster IDs after integer-format normalization; resolve the roster first.")
  d$assigned_participant_id_as_recorded <- old
  d$assigned_participant_id <- newid
  d
}
a <- commandArgs(trailingOnly=TRUE)
if(length(a)==1L && a[[1L]]=="--selftest") {
  stopifnot(identical(normalize_integer_id(c("1.0","002.00","X3","1.5","12")),c("1","002","X3","1.5","12")))
  stopifnot(inherits(try(normalize_roster_ids(data.frame(assigned_participant_id=c("1","1.0"))),silent=TRUE),"try-error"))
  cat("ROSTER ID FORMAT TEST PASS\n")
} else if(length(a)==1L) {
  p <- a[[1L]]
  d <- utils::read.csv(p,check.names=FALSE,colClasses="character",stringsAsFactors=FALSE,na.strings=NULL)
  out <- normalize_roster_ids(d)
  tmp <- paste0(p,".tmp")
  utils::write.csv(out,tmp,row.names=FALSE,na="",fileEncoding="UTF-8")
  if(!file.copy(tmp,p,overwrite=TRUE)) stop("Cannot write normalized roster matching copy")
  unlink(tmp)
  cat("Roster ID format corrections:",sum(out$assigned_participant_id != out$assigned_participant_id_as_recorded),"\n")
} else stop("Expected normalized roster CSV path or --selftest")
