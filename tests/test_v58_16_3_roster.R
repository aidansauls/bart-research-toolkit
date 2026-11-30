# Independently authored roster display scenario. All identifiers and notes are fictional.
options(warn=1, stringsAsFactors=FALSE)
for(p in list.files('R',pattern='[.]R$',full.names=TRUE))parse(file=p,encoding='UTF-8')
for(f in c('00_common','01_preprocess','02_scoring','03_statistics','05_logs','06_demographics','07_layout','08_cohort_results','09_aggregate_v47','10_quality_v47','17_advanced_methods_v53','19_preflight_v55','21_design_diagnostics_v56'))source(file.path('R',paste0(f,'.R')))
# Deliberately unsorted roster: multiple claims, claimed withdrawal, missing
# researcher, non-roster valid code, missing IDs and a saved correction.
raw<-data.frame(pid=c('214','208','not-a-code','227',NA,'219','240','training@example.invalid','240','299','205'),
  res=c('EL','BR','SV','OLD',NA,'OD','MZ','EL','MZ','SV',NA))
flow<-data.frame(row_in_source=seq_len(nrow(raw)),participant_number=raw$pid,
  reason=c('','','identity_invalid_format','','identity_missing','','','identity_invalid_format','','',''))
roster<-data.frame(participant_id=c('231','201','219','208','240','222','214','203','244','205','235','246','250','216','252','254'),
  researcher_id=c('VT','LA','PX','BR','MZ','PX','EL','LA',NA,'LA','VT','EL','BR','EL','SV','OD'),
  completion=c('complete','','Done','cancelled','Completed','Complete','Done',NA,NA,'completed','done','pending','withdrawn','complete','','Done'),
  eligibility=ifelse(c('231','201','219','208','240','222','214','203','244','205','235','246','250','216','252','254')=='222','Review',''),
  reason=c('','','','session cancelled','','equipment checklist','','','','','room booking verified','awaiting log','schedule changed','','',''))
ctx<-list(enabled=TRUE,roster=roster,idcolumn='pid',researcher_column='res',regex='^[0-9]{3}$',
  table=data.frame(source_row=flow$row_in_source,original_participant_id=raw$pid,original_researcher_id=raw$res))
opts<-list(identity_context=ctx,pre=list(raw=raw,flow=flow),cfg=list())
a<-data.frame(source_row=4L,confirmed_participant_id='231',confirmed_researcher_id='VT',justification='fictional reservation ledger',reviewed_at='test')
before<-serialize(opts,NULL); before_a<-serialize(a,NULL)
lines<-capture.output(z<-bart5816_roster(opts,3L,a))
# Explicit independent expected status for every roster slot.
expected<-c('231'='CLAIMED','201'='UNUSED / UNCLAIMED','219'='CLAIMED','208'='CLAIMED / WITHDRAWN',
 '240'='MULTIPLE CLAIMS','222'='COMPLETED / UNCLAIMED','214'='CLAIMED','203'='UNUSED / UNCLAIMED','244'='UNASSIGNED',
 '205'='CLAIMED','235'='COMPLETED / UNCLAIMED','246'='UNCLAIMED / CHECK LOG','250'='WITHDRAWN',
 '216'='COMPLETED / UNCLAIMED','252'='UNUSED / UNCLAIMED','254'='COMPLETED / UNCLAIMED')
status<-setNames(z$status,z$participant_id)
stopifnot(identical(status[names(expected)],expected),!z$claimed[z$participant_id=='250'],z$claimed[z$participant_id=='208'])
A<-grep('^A[.] COMPLETED',lines);B<-grep('^B[.] UNMATCHED',lines);C<-grep('^C[.] PID FOUND',lines);N<-grep('^Not completion candidates',lines)
stopifnot(length(A)==1L,length(B)==1L,length(C)==1L,length(N)==1L,A<B,B<C,C<N)
la<-lines[seq.int(A+1L,B-1L)];lb<-lines[seq.int(B+1L,C-1L)];lc<-lines[seq.int(C+1L,N-1L)]
stopifnot(grepl('4 IDs',lines[A],fixed=TRUE),grepl('3 entered/current',lines[B],fixed=TRUE),grepl('5 survey claims',lines[C],fixed=TRUE),
 any(grepl('PX +[|] 222 +[|] Complete.*eligibility: Review.*equipment checklist',la)),
 any(grepl('VT +[|] 235 +[|] done.*room booking verified',la)),
 !any(grepl('LA +[|] (201|203)|BR +[|] 250|EL +[|] 246',la)),
 any(grepl('SV +[|] not-a-code +[|] row 3.*CURRENT',lb)),
 any(grepl('EL +[|] training@example[.]invalid +[|] row 8',lb)),
 any(grepl('SV +[|] 299 +[|] row 10',lb)),
 any(grepl('Survey: OD +[|] 219',lc)),any(grepl('Roster: PX +[|] 219.*researcher mismatch',lc)),
 any(grepl('Roster: BR +[|] 208.*roster marked withdrawn',lc)),
 sum(grepl('Roster: MZ +[|] 240.*multiple PID claims',lc))==2L,
 any(grepl('Roster: LA +[|] 205.*survey researcher missing',lc)),
 !any(grepl('VT +[|] 231',lc)),grepl('LA: 201,203',lines[N],fixed=TRUE),grepl('BR: 250',lines[N],fixed=TRUE),
 identical(before,serialize(opts,NULL)),identical(before_a,serialize(a,NULL)))
full<-capture.output(bart5816_roster(opts,3L,a,full=TRUE))
stopifnot(any(grepl('VT | 231 -> VT | 231 | row 4',full,fixed=TRUE)),any(grepl('Entered: OLD +[|] 227',full)),
 any(grepl('LA | 201 -> no survey PID match | UNUSED / UNCLAIMED',full,fixed=TRUE)),
 any(grepl('both IDs missing: 5',full,fixed=TRUE)),any(grepl('training@example.invalid',full,fixed=TRUE)))
current<-capture.output(z2<-bart5816_roster(opts,4L,a))
stopifnot(z2$claimed[z2$participant_id=='231'],!z2$claimed_elsewhere[z2$participant_id=='231'],z2$status[z2$participant_id=='231']=='THIS SESSION')
current_duplicate<-capture.output(z3<-bart5816_roster(opts,7L,a))
stopifnot(z3$claimed_elsewhere[z3$participant_id=='240'],z3$status[z3$participant_id=='240']=='MULTIPLE CLAIMS')
cat('SEPARATE ROSTER/SURVEY CANDIDATES / PAIR MISMATCH / UNUSED / WITHDRAWN / MULTIPLE CLAIMS / FULL ENTERED ID DISPLAY PASS\n')
