# Adapter for the pinned PUBLIC synthetic fixture only (caller verifies SHA-256).
# Verified_Balloons may be keyed by source_row rather than a participant ID.
# For this fixture only, a validated one-to-one session key is sufficient to
# preserve participant clustering. Never use this fallback for a real study.
args <- commandArgs(trailingOnly=TRUE)
if (length(args)!=2L) stop('Usage: Export-SyntheticTrials.R verified-workbook.xlsx output.csv')
if (!requireNamespace('readxl', quietly=TRUE)) stop('readxl is required for the synthetic workbook adapter')
sheets <- readxl::excel_sheets(args[1])
cat('SYNTHETIC WORKBOOK SHEETS: ',paste(sheets,collapse=' | '),'\n',sep='')
if (!'Verified_Balloons' %in% sheets) stop('Synthetic workbook has no Verified_Balloons sheet')
x <- as.data.frame(readxl::read_excel(args[1], sheet='Verified_Balloons', col_types='text', .name_repair='minimal'), stringsAsFactors=FALSE)
raw_names <- names(x)
cat('VERIFIED_BALLOONS HEADERS: ',paste(raw_names,collapse=' | '),'\n',sep='')
cat('VERIFIED_BALLOONS DIMENSIONS: ',nrow(x),' rows, ',ncol(x),' columns\n',sep='')
# Remove separators after lowercasing. Handles spaces, snake_case and CamelCase.
norm <- function(s) gsub('[^a-z0-9]','',tolower(trimws(s)))
normalized <- norm(raw_names)
if (any(!nzchar(normalized)) || anyDuplicated(normalized)) stop('Empty or ambiguous normalized workbook headers; see headers above')
find_cols <- function(keys) match(intersect(unique(norm(keys)), normalized),normalized)
chosen <- list()
field <- function(label,keys,required=TRUE) {
  hit <- find_cols(keys)
  if (!length(hit)) {
    if (!required) return(NULL)
    stop('Synthetic workbook missing field ',label,' (accepted names: ',paste(keys,collapse=' / '),'). See actual headers above.')
  }
  chosen[[label]] <<- raw_names[hit[1L]]
  trimws(x[[hit[1L]]])
}
num <- function(label,keys) suppressWarnings(as.numeric(field(label,keys)))
# Prefer an explicit corrected or participant ID. The verified workbook's own
# stable source-row key is an acceptable synthetic-only grouping key when the
# reader's corrected-ID crosswalk lives outside this sheet. No row position
# or trial order is ever used to invent a participant assignment.
id_cols <- find_cols(c('final_participant_id','confirmed_participant_id','participant_id','participant_number','pid','participant','subject_id','subject_number'))
row_cols <- find_cols(c('source_row','row_in_source','source_row_number','source_row_id'))
session_cols <- find_cols(c('session_key','source_id','session_id','source_uuid'))
keys <- unique(c(id_cols,row_cols,session_cols))
if (!length(keys)) stop('No explicit participant or stable session key in Verified_Balloons; see actual headers above')
valid_key <- function(v) all(!is.na(v) & nzchar(v)) && length(unique(v))==21L
# Require a complete 21-key column, not just a column with a plausible name.
complete <- keys[vapply(keys,function(i) valid_key(trimws(x[[i]])),logical(1))]
if (!length(complete)) {
  for (i in keys) cat('KEY CHECK: ',raw_names[i],'; nonblank rows=',sum(!is.na(x[[i]]) & nzchar(trimws(x[[i]]))),'; distinct nonblank keys=',length(unique(x[[i]][!is.na(x[[i]]) & nzchar(trimws(x[[i]]))])),'\n',sep='')
  stop('No recognized identity/session field has 21 complete distinct keys')
}
k <- complete[1L]
key <- trimws(x[[k]])
# Multiple complete identity columns must define the same partition. This is a
# strict check that alternative keys neither merge nor split synthetic people.
for (i in setdiff(complete,k)) {
  pairs <- unique(data.frame(a=key,b=trimws(x[[i]]),stringsAsFactors=FALSE))
  if (nrow(pairs)!=21L || anyDuplicated(pairs$a) || anyDuplicated(pairs$b))
    stop('Identity/session keys disagree: ',raw_names[k],' and ',raw_names[i])
}
identity_kind <- if (k %in% id_cols) 'explicit participant identifier' else 'synthetic session key (not a recovered participant ID)'
chosen[['participant_id']] <- raw_names[k]
if (!k %in% id_cols) key <- paste0('SYNTHETIC_SESSION_',key)
cat('IDENTITY BASIS: ',raw_names[k],' | ',identity_kind,'\n',sep='')
burst <- tolower(field('exploded',c('exploded','burst','burst_flag','explosion_flag','balloon_exploded')))
burst[burst %in% c('true','yes')] <- '1'; burst[burst %in% c('false','no')] <- '0'
d <- data.frame(participant_id=key,
  condition=tolower(field('condition',c('condition','color','colour','balloon_color'))),
  period=num('period',c('period','block_period','block_number','block')),
  trial=num('trial',c('trial','trial_number','block_trial','trial_in_block','balloon_in_block')),
  intended_pumps=num('intended_pumps',c('intended_pumps','intended_target','intended_pump_target','chosen_pump_target','chosen_pumps')),
  exploded=suppressWarnings(as.numeric(burst)),
  decision_ms=num('decision_ms',c('decision_ms','decision_time_ms','decision_duration_ms')),
  stringsAsFactors=FALSE)
cat('FIELD MAPPING: ',paste(paste(names(chosen),unlist(chosen,use.names=FALSE),sep=' <- '),collapse=' | '),'\n',sep='')
# Actual fixture contract: exactly 21 synthetic people, complete 11-trial color
# blocks, two periods per person, valid outcome fields. Never truncate, impute,
# synthesize, or silently discard malformed rows to satisfy the smoke test.
stopifnot(nrow(d)==462L, length(unique(d$participant_id))==21L,
  all(!is.na(d$participant_id) & nzchar(d$participant_id)),
  all(d$condition %in% c('gray','red')), all(d$period %in% 1:2),
  all(d$trial %in% 1:11), all(is.finite(d$intended_pumps)),
  all(d$intended_pumps >= 0 & d$intended_pumps <= 72),
  all(d$exploded %in% 0:1), all(is.finite(d$decision_ms) & d$decision_ms >= 0),
  !anyDuplicated(d[c('participant_id','condition','trial')]))
bycell <- split(d, interaction(d$participant_id,d$condition,drop=TRUE))
stopifnot(length(bycell)==42L, all(vapply(bycell,function(z) nrow(z)==11L && setequal(z$trial,1:11) && length(unique(z$period))==1L,logical(1))),
  all(vapply(split(d,d$participant_id),function(z) length(unique(z$period))==2L,logical(1))))
d <- d[order(d$participant_id,d$period,d$trial),]
dir.create(dirname(args[2]),recursive=TRUE,showWarnings=FALSE)
write.csv(d,args[2],row.names=FALSE,na='')
writeLines(c('Synthetic workbook schema receipt (headers only; no identity values)',
  paste('Sheet: Verified_Balloons'),paste('Headers:',paste(raw_names,collapse=' | ')),
  paste('Identity basis:',raw_names[k],identity_kind,sep=' | '),
  paste(names(chosen),unlist(chosen,use.names=FALSE),sep=' <- '),
  'PASS: 21 complete participant/session groups, 42 color blocks, 462 trial rows.'),
  file.path(dirname(args[2]),'SYNTHETIC_SCHEMA.txt'),useBytes=TRUE)
cat('SYNTHETIC VERIFIED TRIAL EXPORT PASS: 21 participants; 462 rows; 42 complete color blocks. Expanded demo cohort, not the 17-person primary cohort.\n')
