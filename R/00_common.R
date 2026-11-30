# BART analysis toolkit — shared functions; no study-specific numeric assumptions here.
options(stringsAsFactors=FALSE, scipen=999)
`%||%` <- function(x,y) if (is.null(x) || length(x)==0) y else x
as_num <- function(x) suppressWarnings(as.numeric(as.character(x)))
empty_to_na <- function(x) { y <- trimws(as.character(x)); y[is.na(y) | y==""] <- NA_character_; y }
truth <- function(x) isTRUE(x)
set_dir <- function(x) if (!dir.exists(x)) dir.create(x,recursive=TRUE,showWarnings=FALSE)
# Render PNGs to a short, fresh temporary filename before delivery. Some
# graphics devices cannot write deeply nested Windows paths and return normally.
# Never treat an old file, an empty file, or a failed copy as a successful export.
bart_png_complete <- function(path) {
  size <- file.info(path)$size
  if(length(size)!=1L || is.na(size) || size<45L || dir.exists(path))return(FALSE)
  con <- file(path,open="rb");on.exit(close(con),add=TRUE)
  signature <- readBin(con,"raw",n=8L)
  seek(con,where=size-12,origin="start")
  ending <- readBin(con,"raw",n=12L)
  identical(signature,as.raw(c(137,80,78,71,13,10,26,10))) &&
    identical(ending,as.raw(c(0,0,0,0,73,69,78,68,174,66,96,130)))
}
bart_png_deliver <- function(path,render) {
  if(isTRUE(getOption("bart.trace_png_targets",FALSE)))
    cat("BART_PNG_TARGET\t",path,"\n",sep="")
  set_dir(dirname(path))
  if(!dir.exists(dirname(path)) || dir.exists(path))stop("PNG output destination unavailable: ",path)
  temp <- tempfile("bartfig_",fileext=".png")
  on.exit(unlink(temp),add=TRUE)
  render(temp)
  if(!bart_png_complete(temp))stop("PNG renderer did not produce a complete new image: ",path)
  # Keep the device away from the long path; use the filesystem copy API instead.
  # Fail closed if the host filesystem/R build cannot deliver or verify the file.
  if(!isTRUE(file.copy(temp,path,overwrite=TRUE)) || !bart_png_complete(path))
    stop("PNG delivery failed: ",path,". Choose a shorter output directory (especially on Windows).")
  expected <- unname(tools::md5sum(temp)); actual <- unname(tools::md5sum(path))
  if(anyNA(c(expected,actual)) || !identical(expected,actual))
    stop("PNG delivery checksum failed: ",path,". Choose a shorter output directory.")
  invisible(path)
}
write_csv <- function(d,p) {set_dir(dirname(p));utils::write.csv(d,p,row.names=FALSE,na=""); invisible(p)}
write_text <- function(x,p) {set_dir(dirname(p));writeLines(x,p,useBytes=TRUE)}
num_sd <- function(x) if (sum(is.finite(x)) > 1) stats::sd(x[is.finite(x)]) else NA_real_
num_mean <- function(x) if(any(is.finite(x))) mean(x[is.finite(x)]) else NA_real_
parse_cli <- function() {
 a <- commandArgs(trailingOnly=TRUE); out <- list()
 if(length(a)) for(z in a) if(grepl("^--[A-Za-z_]+=",z)) {
  j <- regexpr("=",z,fixed=TRUE)[1];out[[substring(z,3,j-1)]] <- substring(z,j+1)
 }
 out
}
required_packages <- c("yaml","readxl","writexl","ggplot2","flextable","officer","gridExtra")
check_packages <- function() {
 notfound <- required_packages[!vapply(required_packages,requireNamespace,logical(1),quietly=TRUE)]
 if(length(notfound)) stop("Packages missing: ",paste(notfound,collapse=", "),". Run Setup.bat")
}
read_profile <- function(folder) {
 out <- list(); for(n in c("experiment","survey","processing","analysis","figures_tables")) {
  file <- file.path(folder,paste0(n,".yml")); if(!file.exists(file))stop("Profile file missing: ",file)
  out[[n]] <- yaml::read_yaml(file)
 }
 out
}
# Fail early when a study's BART mechanics need an adapter this version cannot provide.
validate_bart_config <- function(cfg) {
 src <- cfg$experiment$source; dn <- cfg$experiment$design; m <- cfg$experiment$mechanics
 allowed <- list(source_format=c("wide","long"), design_type=c("within","between"),
                 response_type=c("intended","actual"), threshold_source=c("fixed","column","none"))
 checks <- list(source_format=src$format,design_type=dn$type,
                response_type=m$response_type,threshold_source=m$threshold_source)
 for(key in names(checks)) {
   value <- as.character(checks[[key]] %||% "")
   if(length(value)!=1 || !value %in% allowed[[key]])
     stop("Unsupported ",key,": ",paste(value,collapse=","),". Supported: ",paste(allowed[[key]],collapse=", "),
          ". A new scoring adapter is required; editing YAML alone cannot implement an unknown task mechanism.")
 }
 conditions <- as.character(unlist(dn$condition_names))
 if(!length(conditions) || anyDuplicated(conditions))stop("design.condition_names must list unique conditions")
 if(length(as_num(dn$trials_per_condition)) != 1 || !is.finite(as_num(dn$trials_per_condition)) || as_num(dn$trials_per_condition)<1)
   stop("design.trials_per_condition must be positive")
 if(src$format=="wide" && (!length(src$templates) || !all(conditions %in% names(src$templates))))
   stop("Wide dataset requires one source.templates pattern list per configured condition")
 if(src$format=="long") {
   fields <- src$long_columns
   if(is.null(fields) || !all(c("condition","trial","response") %in% names(fields)))
     stop("Long dataset requires long_columns: condition, trial, response")
 }
 if(m$threshold_source=="fixed" && !length(unlist(m$fixed_thresholds)))
   stop("mechanics.fixed_thresholds is required with fixed thresholds")
 if(m$response_type=="actual" && m$threshold_source=="none" && !truth(m$threshold_triggers_burst))
   message("Actual-pump design without inferred bursts: provide observed burst/payout columns for those outcomes.")
 invisible(TRUE)
}
format_group <- function(x,cfg) {
 a <- cfg$experiment$source$group_labels %||% list()
 map <- unlist(a,use.names=TRUE)
 z <- as.character(x); out <- unname(map[z]);out[is.na(out)] <- z[is.na(out)];out
}
# CSV and XLSX import retain original non-syntactic column names.
load_input <- function(path) {
 if(!file.exists(path))stop("Data file does not exist: ",path)
 if(grepl("\\.zip$",path,ignore.case=TRUE)) {
  entries <- utils::unzip(path,list=TRUE)$Name
  file <- entries[grepl("(^|/)data\\.csv$",entries,ignore.case=TRUE)]
  if(!length(file))stop("PsyToolkit ZIP has no data.csv")
  conn <- unz(path,file[1],open="r");on.exit(close(conn))
  d <- utils::read.csv(conn,check.names=FALSE,colClasses="character",na.strings=character(),fileEncoding="UTF-8-BOM")
  xlsx <- entries[grepl("(^|/)data\\.xlsx$",entries,ignore.case=TRUE)]
  return(list(data=d,raw_excel=if(length(xlsx))xlsx[1] else NULL,zip=path))
 }
 if(grepl("\\.xlsx$",path,ignore.case=TRUE)) {
  d <- as.data.frame(readxl::read_excel(path,col_types="text"),check.names=FALSE)
 } else d <- utils::read.csv(path,check.names=FALSE,colClasses="character",na.strings=character(),fileEncoding="UTF-8-BOM")
 list(data=d,raw_excel=NULL,zip=NULL)
}
save_original <- function(src, input, destination, enabled=TRUE) {
 if(!truth(enabled))return(invisible(NULL))
 set_dir(dirname(destination))
 if(!is.null(src$raw_excel)) {
  # Byte-for-byte original data.xlsx, not an R reconstruction.
  conn <- unz(src$zip,src$raw_excel,"rb")
  data <- tryCatch(readBin(conn,what="raw",n=100000000),finally=close(conn))
  writeBin(data,destination);return(invisible(destination))
 }
 if(grepl("\\.xlsx$",input,ignore.case=TRUE)) {file.copy(input,destination,overwrite=TRUE);return(invisible(destination))}
 writexl::write_xlsx(list(Raw=src$data),destination)
}

# Always preserve original CSV bytes if the input provides them. Never reserialize a
# PsyToolkit CSV when the raw source is available (encoding/quotes/headers matter).
save_original_csv <- function(src, input, destination, enabled=TRUE) {
 if(!truth(enabled))return(invisible(NULL))
 set_dir(dirname(destination))
 if(!is.null(src$zip)) {
   entries <- utils::unzip(src$zip,list=TRUE)$Name
   match_csv <- entries[grepl("(^|/)data\\.csv$",entries,ignore.case=TRUE)]
   if(length(match_csv)) {
     con <- unz(src$zip,match_csv[1],open="rb")
     bytes <- tryCatch(readBin(con,what="raw",n=1e9),finally=close(con))
     writeBin(bytes,destination)
     return(invisible(destination))
   }
 }
 if(grepl("\\.csv$",input,ignore.case=TRUE)) {
   if(!file.copy(input,destination,overwrite=TRUE))stop("Could not copy original CSV")
 } else {
   write_csv(src$data,destination) # XLSX input: faithful values, not original CSV bytes
 }
 invisible(destination)
}

find_template <- function(n,templates,columns) {
 for(t in unlist(templates)) {
  candidate <- sprintf(t,n)
  if(candidate %in% columns)return(candidate)
 }
 NA_character_
}
# Public input adapters: wide PsyToolkit and ordinary long-form BART datasets.
make_long <- function(raw,cfg) {
 source <- cfg$experiment$source; design <- cfg$experiment$design
 idcol <- source$id_column; if(!idcol %in% names(raw))stop("Missing identifier: ",idcol)
 if(source$format == "long") {
  fields <- source$long_columns
  required <- unlist(fields[c("condition","trial","response")]);if(!all(required %in% names(raw))) stop("Missing long-form columns: ",paste(setdiff(required,names(raw)),collapse=", "))
  col <- function(k) {nm <- fields[[k]];if(is.null(nm)||!nm %in% names(raw))return(rep(NA_character_,nrow(raw)));raw[[nm]]}
  d <- data.frame(source_row=match(raw[[idcol]],unique(raw[[idcol]])),source_id=raw[[idcol]],condition=tolower(trimws(as.character(col("condition")))),trial=as_num(col("trial")),response=as_num(col("response")),period=as_num(col("period")),threshold=as_num(col("threshold")),decision_ms=as_num(col("decision_ms")),reported_exploded=as_num(col("exploded")),reported_earned_cents=as_num(col("earned_cents")),stringsAsFactors=FALSE)
  if(!is.null(source$condition_codes)) {mapping <- unlist(source$condition_codes);for(k in names(mapping))d$condition[d$condition==tolower(k)]<-unname(mapping[k])}
  return(d)
 }
 n <- as.integer(design$trials_per_condition); conditions <- names(source$templates)
 if(length(conditions)<1)stop("No condition templates set")
 response_list <- list();idx<-1L
 for(i in seq_len(n))for(cond in conditions) {
  hit <- find_template(i,source$templates[[cond]],names(raw))
  if(is.na(hit) && !truth(cfg$processing$read_experiment_logs))
    stop("Missing source target column for ",cond," trial ",i,"; enable read_experiment_logs to recover old trial layouts")
  values <- if(is.na(hit))rep(NA_real_,nrow(raw)) else as_num(raw[[hit]])
  z <- data.frame(source_row=seq_len(nrow(raw)),source_id=raw[[idcol]],condition=cond,trial=i,response=values,period=rep(NA_real_,nrow(raw)),threshold=rep(NA_real_,nrow(raw)),decision_ms=rep(NA_real_,nrow(raw)),reported_exploded=rep(NA_real_,nrow(raw)),reported_earned_cents=rep(NA_real_,nrow(raw)),stringsAsFactors=FALSE)
  if(!is.null(source$order_column) && source$order_column %in% names(raw)) {
   codes <- source$order_conditions
   for(code in names(codes)) {
     series <- as.character(unlist(codes[[code]]))
     k <- as.character(raw[[source$order_column]])==code
     if(cond %in% series)z$period[k]<-match(cond,series)
   }
  }
  response_list[[idx]] <- z;idx <- idx+1L
 }
 do.call(rbind,response_list)
}
