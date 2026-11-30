# Synthetic-only checks of evidence counts and page construction.
source('R/00_common.R')
source('R/05_logs.R')
source('R/27_balloon_inspection_v57_4.R')
baseid <- '01234567-89ab-4cde-8123-123456789abc'
ids <- paste0('s.',c(baseid,'01234567-89ab-4cde-8123-123456789abd'),'.txt')
raw <- data.frame(participant=ids,participant_number=c('DELETE','22'),
                  embedded_bart=c('', 'BART.data.txt'), stringsAsFactors=FALSE)
for (i in 1:30) for (c in c('R','G')) {
  v <- c('',as.character(if(c=='R') 20+i else 10+i))
  raw[[sprintf('%s%02d_intended_pumps',c,i)]] <- v
}
flow <- data.frame(source_id=ids,row_in_source=c(1L,2L),
                   participant_number=c('DELETE','22'),stringsAsFactors=FALSE)
cfg <- list(experiment=list(source=list(templates=list(
  red='R%02d_intended_pumps',gray='G%02d_intended_pumps')),
  design=list(condition_names=c('red','gray'),trials_per_condition=30L,
              min_target=1,max_target=128)))
opt<-list(source_raw=raw,pre=list(flow=flow,trials=data.frame()),cfg=cfg,
          inspection_logs=data.frame())
e0 <- bart574_evidence(opt,1L)
e1 <- bart574_evidence(opt,2L)
stopifnot(e0$planned==60L,e0$survey_filled==0L,e0$survey_valid==0L,
          e0$log_unique==0L,bart57_row_trial_count(opt,1L)==0L)
stopifnot(e1$survey_valid==60L,bart57_row_trial_count(opt,2L)==60L)
# Matched logs must be joined only by UUID; other sessions must not inflate the count.
opt$inspection_logs <- data.frame(uuid=c(baseid,sub('c$','d',baseid)),
   condition=c('red','gray'),trial=c(1,1),intended_pumps=c(48,99),
   decision_ms=c(1500,5000),burst_flag=c(1,0),stringsAsFactors=FALSE)
stopifnot(bart574_evidence(opt,1L)$log_unique==1L)
stopifnot(bart574_evidence(opt,2L)$log_unique==1L)
stopifnot(bart574_evidence(opt,1L)$survey_filled==0L)
# Page 1 should always be capped at 10 balloon indices, not 60 screen lines.
page<-bart574_details_page(bart574_evidence(opt,2L),opt,page=1L)
stopifnot(nrow(page)==10L,identical(page$Trial,1:10),
          page$R_Target[1]=='21',page$G_Target[1]=='11')
cat('V57.4 RECORDED BALLOON EVIDENCE / UUID MATCHING / PAGED VIEW PASS\n')
