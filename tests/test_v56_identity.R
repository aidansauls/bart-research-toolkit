# Synthetic, no private participants. Tests ID correction, roster comparison,
# invalid source IDs, duplicate protection and order/period sensitivity.
source("R/00_common.R")
source("R/01_preprocess.R")
source("R/05_logs.R")
source("R/19_preflight_v55.R")
source("R/21_design_diagnostics_v56.R")

cfg56<-read_profile("tests/fixtures/compatibility_paired/profile")
prof56<-tempfile("bart56_profile_");dir.create(prof56)
roster56<-file.path(prof56,"roster.csv")
write.csv(data.frame(assigned_participant_id=c("12","13","14"),
    assigned_experimenter_id=c("JQ","KW","VX"),completion_as_recorded=c("done","done","pending"),
    eligibility_as_recorded=c("","",""),reason_as_recorded=c("","","")),
    roster56,row.names=FALSE)
yaml::write_yaml(list(enabled=TRUE,participant_id_regex="^[0-9]+$",
    researcher_column="researcher_initials",
    experimenter_roster=list(enabled=TRUE,path=roster56)),file.path(prof56,"identity.yml"))
raw56<-data.frame(participant= paste0("s.",c(
     "00000000-0000-4000-8000-000000000001",
     "00000000-0000-4000-8000-000000000002",
     "00000000-0000-4000-8000-000000000003"),".txt"),
     participant_number=c("12","R3","R3"),researcher_initials=c("J.Q.","YY","NN"),stringsAsFactors=FALSE)
pre56<-list(raw=raw56,flow=data.frame(row_in_source=1:3,
    participant_number=raw56$participant_number,source_id=raw56$participant,
    reason=c("","duplicate_completed_participant_number","duplicate_completed_participant_number"),
    include=c(TRUE,FALSE,FALSE),stringsAsFactors=FALSE))
ctx56<-bart56_context(pre56,prof56,cfg56)
stopifnot(nrow(ctx56$roster)==3L,ctx56$table$roster_match[1],
    identical(ctx56$table$original_participant_id[2],"R3"))
base56<-bart56_apply_assignments(pre56,ctx56,bart56_empty_assignments(),cfg56)
stopifnot(isTRUE(base56$flow$include[1]),!base56$flow$include[2],!base56$flow$include[3],
    grepl("identity_invalid_format",base56$flow$reason[2],fixed=TRUE))
assign56<-data.frame(source_row=c(2L,3L),confirmed_participant_id=c("13","14"),
    confirmed_researcher_id=c("KW","VX"),
    justification=c("Roster checked","Roster checked"),reviewed_at=c("t","t"),stringsAsFactors=FALSE)
fixed56<-bart56_apply_assignments(pre56,ctx56,assign56,cfg56)
stopifnot(identical(fixed56$flow$participant_number,c("12","13","14")),
    all(fixed56$flow$include),identical(pre56$raw$participant_number,c("12","R3","R3")))
stopifnot(nrow(bart56_roster_coverage(ctx56,fixed56))==3L)
stopifnot(all(bart56_identity_table(ctx56,fixed56,assign56)$validation_status=="id_format_valid"))
# Existing IDs cannot be silently merged: two confirmed 13s must be held.
assign_dup<-assign56;assign_dup$confirmed_participant_id[2]<-"13"
dup56<-bart56_apply_assignments(pre56,ctx56,assign_dup,cfg56)
stopifnot(!dup56$flow$include[2],!dup56$flow$include[3],
    all(grepl("identity_duplicate",dup56$flow$reason[2:3],fixed=TRUE)))
# A blank/invalid ID can never be promoted to included just by changing a checkbox.
assign_bad<-assign56;assign_bad$confirmed_participant_id[1]<-"DELETE"
bad56<-bart56_apply_assignments(pre56,ctx56,assign_bad,cfg56)
stopifnot(grepl("identity_invalid_format",bad56$flow$reason[2],fixed=TRUE),
    !bad56$flow$include[2])
# Supplementary equal-sequence contrast is the average of order-specific contrasts,
# never balloon-level pseudoreplication.
an56<-data.frame(assigned_group=c("Red then Gray","Red then Gray","Gray then Red","Gray then Red"),
    red_intended_mean=c(10,8,7,3),gray_intended_mean=c(16,12,10,5))
out56<-bart56_order_diagnostics(an56,cfg56)
stopifnot(nrow(out56$counts)==2L,nrow(out56$sensitivity)>=1L)
z56<-out56$sensitivity[out56$sensitivity$outcome=="intended_mean",,drop=FALSE]
stopifnot(nrow(z56)==1L,abs(z56$sequence_equal_weight_difference-(-3.75))<1e-10)
cat("V56 IDENTITY, ROSTER, IMMUTABLE RAW, DUPLICATE AND SEQUENCE TESTS PASS\n")
