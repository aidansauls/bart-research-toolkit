# Self-contained synthetic regression, run against staged source (NOT study data).
options(stringsAsFactors=FALSE)
for(f in c("00_common","01_preprocess","02_scoring","03_statistics","05_logs","06_demographics","07_layout","08_cohort_results","09_aggregate_v47","10_quality_v47","17_advanced_methods_v53","19_preflight_v55","21_design_diagnostics_v56"))source(file.path("R",paste0(f,".R")))
stopifnot(identical(bart56_normalize_researcher(c("nx","Z.M.")),c("NX","ZM")))
flow<-data.frame(row_in_source=1:4,participant_number=c("1",NA,"BAD","2"),include=c(TRUE,FALSE,FALSE,TRUE),reason=c("","incomplete_trials","identity_invalid_format",""))
stopifnot(identical(bart5816_clashes(flow,3L,"2"),4L),length(bart5816_clashes(flow,3L,"19"))==0L)
stopifnot(identical(bart5816_safe_id("2025550147"),"2025550147"),
  identical(bart5816_safe_id("(202) 555-0147"),"(202) 555-0147"),
  isTRUE(bart573_contact_like_id("2025550147")))
# Stable queue: saved rows and rows already handled during the session are skipped,
# despite a repair changing participant sort order/eligibility.
orig_rec<-bart5815_recommend
bart5815_recommend<-function(row,flow,cases,opts,assignments,...)list(kind=if(row==3L)"repair"else"include")
dec<-data.frame(source_row=1L,action="retain",justification="checked",reviewed_at="test")
stopifnot(identical(bart5816_pending(c(1L,3L,4L),4L,flow,data.frame(),list(),bart56_empty_assignments(),dec,bart56_empty_sensitivity()),3L))
stopifnot(identical(bart5816_pending(c(1L,3L,4L),4L,flow,data.frame(),list(),bart56_empty_assignments(),dec,bart56_empty_sensitivity(),TRUE),c(1L,3L)))
bart5815_recommend<-orig_rec
cat("STABLE QUEUE / MISSING-ID COLLISION / FULL ID DISPLAY PASS\n")

# Regression for v58.16 Windows error: vapply defaults to naming output from
# character input, including NA and private phone-like IDs. Never use these
# names as data.frame row names. The entered ID is displayed as a value.
fixture_ids<-c("1",NA_character_,"BAD","2","BAD","", "2025550147")
stopifnot(is.null(names(bart573_safe_id(fixture_ids))),is.null(names(bart5816_safe_id(fixture_ids))))
# The actual overview calls the actual balloon inspector; its inputs must
# have the same shape as options in bart55_run_preflight. A display-only
# fixture with pre=list() has no source mapping and correctly fails.
fixture_n<-length(fixture_ids)
fixture_flow<-data.frame(row_in_source=seq_along(fixture_ids),participant_number=fixture_ids,
  source_id=sprintf("s.00000000-0000-4000-8000-%012d.txt",seq_len(fixture_n)),
  include=c(TRUE,FALSE,FALSE,TRUE,FALSE,FALSE,FALSE),reason=rep("",fixture_n))
fixture_cfg<-read_profile("tests/fixtures/compatibility_paired/profile")
fixture_raw<-data.frame(participant=fixture_flow$source_id,participant_number=fixture_ids,
  color_recognition=rep("amber",fixture_n),stringsAsFactors=FALSE)
# Include one session with zero data and another with only one real target.
# Expected trial slots alone must never count as observed balloons.
for(j in seq_len(17L)) {
  fixture_raw[[sprintf("R%02d_intended_pumps",j)]]<-c(10,NA_real_,15,20,25,30,35)
  fixture_raw[[sprintf("G%02d_intended_pumps",j)]]<-c(12,NA_real_,17,22,27,32,37)
}
for(j in seq_len(17L)) {
  if(j!=1L)fixture_raw[[sprintf("R%02d_intended_pumps",j)]][6L]<-NA_real_
  fixture_raw[[sprintf("G%02d_intended_pumps",j)]][6L]<-NA_real_
}
fixture_opts<-list(source_raw=fixture_raw,pre=list(flow=fixture_flow,raw=fixture_raw,
  trials=data.frame()),cfg=fixture_cfg,inspection_logs=data.frame())
stopifnot(identical(vapply(fixture_flow$row_in_source,function(row)bart57_row_trial_count(fixture_opts,row),integer(1)),c(34L,0L,34L,34L,34L,1L,34L)))
fixture_cases<-bart55_empty_cases()
fixture_decisions<-data.frame(source_row=integer(),action=character(),justification=character(),reviewed_at=character())
fixture_trace<-capture.output(overview<-bart57_show_overview(fixture_opts,fixture_flow,fixture_cases,fixture_decisions))
stopifnot(nrow(overview)==length(fixture_ids),identical(row.names(overview),as.character(seq_along(fixture_ids))),
  setequal(overview$Row,fixture_flow$row_in_source),
  identical(overview$Balloon_trials[match(seq_len(fixture_n),overview$Row)],c(34L,0L,34L,34L,34L,1L,34L)),
  sum(overview$PID=="(missing)")==2L,
  sum(overview$PID=="BAD")==2L,identical(overview$PID[overview$Row==7L],"2025550147"),
  any(grepl("2025550147",fixture_trace,fixed=TRUE)))
cat("COHORT OVERVIEW MISSING / DUPLICATE / CONTACT-LIKE ID / ACTUAL TRIAL COUNTS PASS\n")

# Make a full, independent survey in a temporary profile without any actual data.
work<-tempfile("bart5816_");dir.create(work)
profile<-file.path(work,"profile");dir.create(profile)
stopifnot(all(file.copy(list.files("tests/fixtures/compatibility_paired/profile",full.names=TRUE),profile)))
cfg<-read_profile(profile)
cfg$processing$manual_exclusion_file<-""
cfg$analysis$sample_status<-"testing";cfg$analysis$allow_provisional_tests<-TRUE
cfg$analysis$enable_inference<-FALSE
n<-10L
raw<-data.frame(participant=sprintf("s.00000000-0000-4000-8000-%012d.txt",1:n),participant_number=c(as.character(1:8),"BAD",""),researcher_initials=c(rep("QK",8),"BAD",""),psy_group=rep(c("1","2"),5),screen_pass=c(rep("yes",9),"no"),color_recognition=c(rep("amber",7),"violet","amber",""),completed_honestly=c(rep("yes",9),""),participant_age=c(rep("21",9),""),driving_status=rep(c("4","7"),5),participant_gender=rep(c("6","8"),5),race_ethnicity="21",education_completed=c("36",rep("32",9)),education_completed_other=c("Finishing a certificate",rep("",9)),education_field=c("Ceramics and Astronomy",rep("",9)),participant_gender_other="",race_ethnicity_other="")
for(j in 1:17) {raw[[sprintf("R%02d_intended_pumps",j)]]<-c(10+(1:9+j)%%10,NA);raw[[sprintf("G%02d_intended_pumps",j)]]<-c(15+(2*(1:9)+j)%%11,NA)}
roster<-file.path(profile,"roster.csv")
write.csv(data.frame(assigned_participant_id=1:9,assigned_experimenter_id=c(rep("QK",8),"ZM"),completion_as_recorded="Done",eligibility_as_recorded=c(rep("",7),"Excluded",""),reason_as_recorded=c(rep("",7),"attention check declined","ID recorded incorrectly")),roster,row.names=FALSE)
yaml::write_yaml(list(enabled=TRUE,participant_id_regex="^[0-9]+$",researcher_column="researcher_initials",experimenter_roster=list(enabled=TRUE,path=roster)),file.path(profile,"identity.yml"))
yaml::write_yaml(list(enabled=TRUE,require_exclusion_review=TRUE),file.path(profile,"review_flow.yml"))
yaml::write_yaml(list(repair_identity=TRUE,color_addback=list(enabled=TRUE,group="color_recognition",expected_answer="amber")),file.path(profile,"review_recommendations.yml"))
infile<-file.path(work,"synthetic.csv");write.csv(raw,infile,row.names=FALSE,na="")
src<-load_input(infile);dest<-file.path(work,"results");folder<-file.path(dest,"verification");dir.create(folder,recursive=TRUE)
# Seed a category ledger using actual source keys. Review should retain it.
q<-bart5814_queue(src$data,profile)
z1<-q[q$field=="education_completed",,drop=FALSE];z2<-q[q$field=="education_field",,drop=FALSE]
stopifnot(nrow(z1)==1L,nrow(z2)==1L)
ledger<-rbind(z1,z2,z2);ledger$category<-c("Enrolled in a certificate program","Ceramics","Astronomy");ledger$action<-"explicit_recode";ledger$reviewed_at<-"synthetic-test"
bart5814_save(folder,ledger)
# Drive the real review: default exclusions/add-backs, repair row 9, retain after
# repair, then explicit APPROVE. Every prompt is bounded to catch menu loops.
original_prompt<-bart55_prompt;switch_count<-0L
bart55_prompt<-function(message) {
  switch_count<<-switch_count+1L
  if(switch_count>55L)stop("Synthetic review exceeded 55 prompts (possible queue loop)")
  if(startsWith(message,"Correct participant ID"))return("9")
  if(startsWith(message,"Researcher ("))return("")
  if(message=="Reason: ")return("6")
  if(startsWith(message,"Type APPROVE"))return("APPROVE")
  if(startsWith(message,"Jump to"))stop("Synthetic approval unexpectedly blocked")
  if(message%in%c("Choice: ","Code: "))return("")
  stop("Unexpected review prompt: ",message)
}
cat("START: full synthetic interactive review and certification\n")
trace<-capture.output(pf<-bart55_run_preflight(src,cfg,profile,infile,dest,mode="interactive"))
bart55_prompt<-original_prompt
stopifnot(sum(grepl("PID 8 | row 8",trace,fixed=TRUE))==1L,identical(as.character(pf$pre$flow$participant_number[9]),"9"),sum(pf$pre$flow$include)==8L,!pf$pre$flow$include[8],!pf$pre$flow$include[10])
stopifnot(bart589_is_addback(pf$approval$sensitivity_reason[8]),pf$approval$final_researcher_id[9]=="ZM",nzchar(pf$approval$identity_justification[9]))
identity<-read.csv(file.path(folder,"01_Identity_Reconciliation.csv"),colClasses="character",check.names=FALSE)
stopifnot(identity$original_participant_id[9]=="BAD",identity$confirmed_participant_id[9]=="9",identity$original_researcher_id[9]=="BAD",identity$confirmed_researcher_id[9]=="ZM",nzchar(identity$correction_reviewed_at[9]),identity$final_include[9]=="TRUE")
stopifnot("Certified_Category_Coding"%in%readxl::excel_sheets(file.path(folder,"00_Verification_Master.xlsx")))
stopifnot(pf$pre$processed$education_reporting[pf$pre$processed$participant_number=="1"]=="Enrolled in a certificate program",sum(pf$category_members$field=="education_field"&pf$category_members$participant_id=="1")==2L)
# Draft modifications after approval cannot change certified replay.
altered<-ledger;altered$category[1]<-"Draft edit after certification";bart5814_save(folder,altered)
cat("START: certified approval replay\n")
replay<-bart55_run_preflight(src,cfg,profile,infile,dest,mode="approved")
stopifnot(identical(pf$pre$flow$include,replay$pre$flow$include),identical(pf$category_ledger,replay$category_ledger),replay$approval$identity_reviewed_at[9]==pf$approval$identity_reviewed_at[9])
cat("INTERACTIVE REVIEW / APPROVAL REPLAY / CERTIFIED CATEGORY LEDGER PASS\n")
# Actual scored trials, new participant-wide data and full participant summaries.
cat("START: structured participant and trial outputs\n")
score<-score_balloons(replay$pre,cfg);policy<-bart5816_output_policy(profile)
a<-bart5816_participants(replay$pre,score,cfg)
trial<-bart5816_trial_data(a,score,cfg)
stopifnot(nrow(a)==8L,nrow(trial$wide)==8L,nrow(trial$long)==272L,match("red_01_decision_ms",names(trial$wide))==match("red_01_intended_pumps",names(trial$wide))+1L,all(c("red_intended_mean","gray_intended_mean","red_minus_gray_intended_mean","red_intended_min","red_decision_ms_n_valid")%in%names(a)))
stopifnot(all(a$red_minus_gray_intended_mean==a$red_intended_mean-a$gray_intended_mean),all(a$red_decision_ms_n_valid==0))
result<-bart5816_structured(replay$pre,score,cfg,dest,profile,policy,replay$category_members)
stopifnot(nrow(result)==8L,file.exists(file.path(dest,"preprocessed","Participant_Trial_Responses.xlsx")),file.exists(file.path(dest,"preprocessed","Balloon_Trials_Long.csv")),file.exists(file.path(dest,"processed","Participant_Summaries.xlsx")))
# Sensitivity scoring must permit explicitly authorized researcher_exclusion
# annotation while respecting the actual required color flag.
cat("START: approved sensitivity eligibility\n")
app<-read.csv(file.path(folder,"APPROVED_DECISIONS.csv"),colClasses="character",check.names=FALSE)
back<-bart575_addback_from_approved(replay$pre,cfg,app,bart575_sensitivity_config(profile))
stopifnot(8L%in%back$eligible,!(10L%in%back$eligible))
cat("PREPROCESSED / PROCESSED / SENSITIVITY ELIGIBILITY PASS\n")
# Independent reference: pooled ANOVA/Tukey HSD on non-overlapping groups.
cat("START: pairwise comparison reference and output checks\n")
x<-c(1,2,3,4,5,4,5,6,7,8,9,10,11,12,13);g<-factor(rep(c("A","B","C"),each=5))
cfg$analysis$minimum_n<-6;cfg$analysis$demographics$minimum_group_n<-3
pairs<-bart5816_pairwise(x,g,cfg,policy,"test","score")
reference<-stats::TukeyHSD(stats::aov(x~g))$g
for(i in seq_len(nrow(pairs))) {
 key<-paste0(pairs$group_b[i],"-",pairs$group_a[i]);stopifnot(abs(pairs$p_tukey[i]-reference[key,"p adj"])<1e-9)
}
stopifnot(isTRUE(all.equal(pairs$p_bonferroni,stats::p.adjust(pairs$p_unadjusted,"bonferroni"))),isTRUE(all.equal(pairs$p_holm,stats::p.adjust(pairs$p_unadjusted,"holm"))))
cfg$analysis$allow_provisional_tests<-FALSE;off<-bart5816_pairwise(x,g,cfg,policy)
stopifnot(all(is.na(off$p_unadjusted)),all(is.na(off$p_tukey)),all(is.na(off$p_bonferroni)))
agg<-bart47_strata(a,score,cfg);demo<-bart47_demographic_tests(a,cfg)
bart5816_report_results(a,score,cfg,dest,policy,replay$category_members,agg,list(),demo)
stopifnot(file.exists(file.path(dest,"analyzed","primary","overall","Outcome_Results.csv")),file.exists(file.path(dest,"analyzed","primary","demographics","reviewed_education_field","Pairwise_Not_Applicable.csv")))
cat("PAIRWISE CONTRASTS, TUKEY REFERENCE, INFERENCE GATING, OVERLAP PROTECTION PASS\n")
unlink(work,recursive=TRUE)
cat("V58.16 CONSOLIDATED SYNTHETIC REGRESSION PASS\n")
