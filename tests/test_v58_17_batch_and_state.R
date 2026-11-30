# Focused synthetic test: no saved runs or real participants are opened.
for(p in list.files('R',pattern='[.]R$',full.names=TRUE))parse(file=p)
source('R/19_preflight_v55.R')
work<-tempfile('bart5817_');dir.create(work);profile<-file.path(work,'profile');dir.create(profile);folder<-file.path(work,'verification');dir.create(folder)
stopifnot(file.copy('tests/fixtures/review_contract/category_review.yml',profile))
raw<-data.frame(participant=paste0('session',1:4),education_completed=c('10','3','3','3'),education_completed_other=c('Learning a trade','','',''),education_field=c('Optics and acoustics','metereology','Botany','Unknown subject'))
q<-bart5814_queue(raw,profile); stopifnot(nrow(q)==5L)
# Suggestions require an explicit profile mapping. Missing mappings preserve the original category.
no_rules<-file.path(work,'no_rules');dir.create(no_rules)
row<-q[q$field=='education_completed',,drop=FALSE]
stopifnot(nrow(row)==1L)
expected_original<-bart5814_raw_label(row$raw_code,bart5814_labels(raw,'education_completed',no_rules))
stopifnot(identical(bart5817_suggest(row,raw,no_rules),list(categories=expected_original,basis='original (no mapping)')))
normalized<-row;normalized$raw_text<-'  LEARNING   A TRADE  '
stopifnot(identical(bart5817_suggest(normalized,raw,profile),list(categories='Apprenticeship underway',basis='config exact match')))
unknown<-row;unknown$raw_text<-'Studying instrument repair'
stopifnot(identical(bart5817_suggest(unknown,raw,no_rules),list(categories=expected_original,basis='original (no mapping)')))
d<-bart5814_empty();d<-bart5817_batch(q,d,raw,profile)
stopifnot(setequal(d$category[d$source_row==1&d$field=='education_field'],c('Optics','Acoustics')),d$category[d$source_row==1&d$field=='education_completed']=='Apprenticeship underway',d$category[d$source_row==2&d$field=='education_field']=='Meteorology')
d$category[d$source_row==2&d$field=='education_field']<-'Custom';d$category[d$source_row==4&d$field=='education_field']<-'Other custom'
stopifnot(identical(bart5817_batch(q,d,raw,profile),d)); revised<-bart5817_batch(q,d,raw,profile,TRUE)
stopifnot(revised$category[revised$source_row==2&revised$field=='education_field']=='Meteorology',revised$category[revised$source_row==4&revised$field=='education_field']=='Other custom')
bart5814_save(folder,d);stopifnot(identical(bart5814_read(folder,q),d))
# Test real batch screen with prior saved decisions; A confirms configured replacements.
original_prompt<-bart55_prompt;prompt_count<-0L;bart55_prompt<-function(message){prompt_count<<-prompt_count+1L;if(prompt_count>2L)stop('Batch confirmation loop');if(prompt_count==1L)'A'else ''}
trace<-capture.output(bart5814_review_other(list(source_raw=raw,verification_folder=folder,profile_dir=profile)))
bart55_prompt<-original_prompt;confirmed<-bart5814_read(folder,q)
stopifnot(confirmed$category[confirmed$source_row==2&confirmed$field=='education_field']=='Meteorology',confirmed$category[confirmed$source_row==4&confirmed$field=='education_field']=='Other custom',any(grepl('mapping differs',trace,fixed=TRUE)))
# Mixed legacy and nested state during migration; exact ledger survives.
legacy<-bart5817_state_path(folder,'05_Category_Review_Draft.rds');dir.create(file.path(folder,'_state'));stopifnot(file.rename(legacy,file.path(folder,'_state',basename(legacy))),identical(bart5814_read(folder,q),confirmed))
bart5814_save(folder,confirmed);stopifnot(file.exists(file.path(folder,'_state','05_Category_Review_Draft.rds')),!file.exists(legacy))
cert<-bart5816_category_snapshot(raw,folder,profile,'interactive','synthetic-md5','synthetic-config');stopifnot(identical(cert,confirmed),file.exists(file.path(folder,'_state','05_Category_Review_Approved.rds')))
stopifnot(identical(bart5816_category_snapshot(raw,folder,profile,'approved','synthetic-md5','synthetic-config'),confirmed))
legacyApproval<-file.path(folder,'APPROVED_DECISIONS.csv');writeLines('legacy',legacyApproval);stopifnot(identical(bart5817_state_path(folder,'APPROVED_DECISIONS.csv'),legacyApproval))
nestedApproval<-file.path(folder,'_state','APPROVED_DECISIONS.csv');writeLines('different',nestedApproval);stopifnot(inherits(try(bart5817_state_path(folder,'APPROVED_DECISIONS.csv'),silent=TRUE),'try-error'));unlink(nestedApproval)
identity<-data.frame(source_row=1:2,original_participant_id=c('BAD','2'),confirmed_participant_id=c('1','2'),original_researcher_id=c('BAD','QZ'),confirmed_researcher_id=c('QZ','QZ'),correction_reason=c('Fictional confirmation',''),correction_reviewed_at=c('test',''),final_include=c(TRUE,FALSE))
app<-data.frame(source_row=1:2,final_include=c(TRUE,FALSE));groups<-data.frame(source_row=2L,sensitivity_group='Color recognition')
mem<-bart5816_category_members(raw,1:4,as.character(1:4),confirmed,profile)
bart5817_focus_verification(folder,identity,data.frame(),app,groups,confirmed,mem)
stopifnot(nrow(readxl::read_xlsx(file.path(folder,'01_Identity_Changes.xlsx'),sheet='ID_Changes'))==1L,all(c('Primary_Cohort','Excluded','Sensitivity_Groups')%in%readxl::excel_sheets(file.path(folder,'02_Cohort_and_Sensitivity.xlsx'))),file.exists(file.path(folder,'03_Demographic_Groupings.xlsx')))
unlink(work,recursive=TRUE)
cat('BATCH MAPPING / MULTILABEL / KEEP CUSTOM / CONFIG REPLACEMENT / STATE MIGRATION / FOCUSED VERIFICATION PASS\n')
