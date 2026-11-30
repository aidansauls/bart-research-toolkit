# v58.16: stable source-row review, private identity audit, approved category
# ledger and additive structured outputs. No changes to BART mechanics.
# Use the original entered value in the private review terminal.
bart5816_safe_id <- function(x) bart573_safe_id(x)
bart5816_clashes <- function(flow,row,id) {
  if(length(id)!=1L||is.na(id)||!nzchar(id))return(integer())
  as.integer(flow$row_in_source[which(!is.na(flow$participant_number)&as.character(flow$participant_number)==id&flow$row_in_source!=row)])
}
# Stable rows, independent of re-sorting/reclassification after correction.
# A saved decision is skipped only if its current default is 'advance'.
bart5816_pending <- function(rows,seen,flow,cases,opts,assignments,decisions,flags,revisit=FALSE) {
  rows<-setdiff(as.integer(rows),as.integer(seen))
  if(isTRUE(revisit)||!length(rows))return(rows)
  rows[vapply(rows,function(r) {
    if(!nzchar(bart5815_last(decisions,r,"action")))return(TRUE)
    rec<-bart5815_recommend(r,flow,cases,opts,assignments)
    !identical(bart5815_default(rec,r,flow,decisions,flags),"advance")
  },logical(1))]
}
# v58.16.4: distinguish completed roster slots from actual survey ID pairs.
# Display only. Never assign from row order, count agreement, or notes alone.
bart5816_roster <- function(opts,row,assignments,full=FALSE) {
  ctx<-opts$identity_context
  if(is.null(ctx)||!isTRUE(ctx$enabled)||!nrow(ctx$roster)){cat("No roster configured.\n");return(invisible(NULL))}
  r<-ctx$roster
  d<-bart56_identity_table(ctx,bart56_apply_assignments(opts$pre,ctx,assignments,opts$cfg),assignments)
  ids<-bart5814_text(r$participant_id); researchers<-bart5814_text(r$researcher_id)
  current_ids<-bart5814_text(d$confirmed_participant_id)
  current_res<-bart5814_text(d$confirmed_researcher_id)
  claims<-lapply(ids,function(id)which(nzchar(id)&current_ids==id))
  other<-lapply(claims,function(i)i[!is.na(d$source_row[i])&d$source_row[i]!=row])
  claimed<-lengths(claims)>0L
  used_elsewhere<-lengths(other)>0L
  is_current<-vapply(claims,function(i)row%in%d$source_row[i],logical(1))
  completion<-bart5814_text(r$completion)
  completed<-tolower(completion)%in%c("done","completed","complete")
  withdrawn<-grepl("backed[[:space:]_-]*out|withdraw|cancel|drop(ped)?[[:space:]_-]*out",tolower(completion))
  assigned<-nzchar(researchers)
  status<-ifelse(!assigned,"UNASSIGNED",ifelse(withdrawn,"WITHDRAWN",ifelse(completed,"COMPLETED / UNCLAIMED",ifelse(!nzchar(completion),"UNUSED / UNCLAIMED","UNCLAIMED / CHECK LOG"))))
  status[claimed]<-"CLAIMED"
  status[claimed&withdrawn]<-"CLAIMED / WITHDRAWN"
  status[is_current&!used_elsewhere&!withdrawn]<-"THIS SESSION"
  status[lengths(claims)>1L]<-"MULTIPLE CLAIMS"
  safe<-bart5816_safe_id
  notes<-gsub("[[:space:]]+"," ",bart5814_text(r$reason))
  notes<-sub("^\\|[ ]*notes:[ ]*","",notes,ignore.case=TRUE)
  # The workbook may include a copied column header in its extras field.
  notes[grepl("^\\|[ ]*\\.\\.\\.[0-9]+:[ ]*EXTRAS([ ]|$)",notes,ignore.case=TRUE)]<-""
  eligibility<-bart5814_text(r$eligibility)
  norm<-function(x)bart5814_text(bart56_normalize_researcher(x))
  order_idx<-order(!assigned,researchers,suppressWarnings(as.numeric(ids)),ids,na.last=TRUE)
  pair<-function(res,pid)sprintf("%-12s | %-29s",safe(res),safe(pid))
  marker<-function(k)if(isTRUE(d$source_row[k]==row))"  <-- CURRENT"else""
  detail<-function(i) {
    z<-c(if(nzchar(eligibility[i]))paste0("eligibility: ",eligibility[i]),if(nzchar(notes[i]))notes[i])
    if(length(z))paste0(" | ",paste(z,collapse=" | "))else""
  }
  changed<-function(k)!identical(bart5814_text(d$original_participant_id[k]),current_ids[k])||!identical(bart5814_text(d$original_researcher_id[k]),current_res[k])
  print_original<-function(k)if(changed(k))cat("    Entered: ",pair(d$original_researcher_id[k],d$original_participant_id[k]),"\n",sep="")
  candidates<-order_idx[assigned[order_idx]&completed[order_idx]&!claimed[order_idx]&!withdrawn[order_idx]&nzchar(ids[order_idx])]
  # Missing both fields is typically an empty/aborted response; do not imply it
  # matches a completed roster slot. Include those sessions in the full ledger.
  unresolved<-which((!nzchar(current_ids)|!current_ids%in%ids)&(nzchar(current_ids)|nzchar(current_res)))
  unresolved<-unresolved[order(d$source_row[unresolved])]
  cat("\nIDENTITY RECONCILIATION | roster and survey are separate records\n")
  cat(sprintf("\nA. COMPLETED EXPERIMENTER LOG - %d IDs without a survey PID match\n",length(candidates)))
  cat("   Expected researcher | Assigned participant ID      | Roster evidence\n")
  if(!length(candidates))cat("   None\n")
  for(i in candidates)cat("   ",pair(researchers[i],ids[i])," | ",completion[i],detail(i),"\n",sep="")
  cat(sprintf("\nB. UNMATCHED SURVEY SESSIONS - %d entered/current ID pairs\n",length(unresolved)))
  cat("   Survey researcher   | Survey participant ID        | Source row\n")
  if(!length(unresolved))cat("   None\n")
  for(k in unresolved) {
    cat("   ",pair(current_res[k],current_ids[k])," | row ",d$source_row[k],marker(k),"\n",sep="")
    print_original(k)
  }
  mismatch<-list()
  for(i in order_idx)for(k in claims[[i]]) {
    why<-c(if(length(claims[[i]])>1L)"multiple PID claims",
           if(!assigned[i])"roster researcher unassigned" else if(!nzchar(norm(current_res[k])))"survey researcher missing" else if(norm(current_res[k])!=norm(researchers[i]))"researcher mismatch",
           if(withdrawn[i])"roster marked withdrawn" else if(!completed[i])"completion not confirmed by roster")
    if(length(why))mismatch[[length(mismatch)+1L]]<-list(i=i,k=k,why=paste(why,collapse="; "))
  }
  cat(sprintf("\nC. PID FOUND, BUT PAIR OR COMPLETION NEEDS CHECK - %d survey claims\n",length(mismatch)))
  if(!length(mismatch))cat("   None\n")
  for(m in mismatch) {
    i<-m$i;k<-m$k
    cat("   Survey: ",pair(current_res[k],current_ids[k])," | row ",d$source_row[k],marker(k),"\n",sep="")
    cat("   Roster: ",pair(researchers[i],ids[i])," | ",m$why,detail(i),"\n",sep="")
    print_original(k)
  }
  # These can be seen in the full ledger, but are not routine completion matches.
  unused<-which(assigned&!claimed&!completed&!withdrawn&!nzchar(completion))
  out<-which(assigned&!claimed&withdrawn)
  brief<-function(ix)if(!length(ix))"none"else paste(vapply(unique(researchers[ix]),function(g)paste0(safe(g),": ",paste(safe(ids[ix[researchers[ix]==g]]),collapse=",")),character(1)),collapse="; ")
  cat("\nNot completion candidates: no completion recorded (",brief(unused),"); withdrew (",brief(out),").\n",sep="")
  cat("A and B are NOT paired by list order. Confirm evidence before assigning an ID.\n")
  if(full) {
    cat("\nFULL ROSTER / SURVEY CROSSWALK - one line per roster slot or survey claim\n")
    cat("   Roster researcher | Roster PID -> Survey researcher | Survey PID | Row | Status\n")
    for(i in order_idx) {
      expected<-paste(safe(researchers[i]),safe(ids[i]),sep=" | ")
      if(!length(claims[[i]]))cat("   ",expected," -> no survey PID match | ",status[i],detail(i),"\n",sep="")
      else for(k in claims[[i]]) {
        cat("   ",expected," -> ",safe(current_res[k])," | ",safe(current_ids[k])," | row ",d$source_row[k]," | ",status[i],marker(k),detail(i),"\n",sep="")
        print_original(k)
      }
    }
    blank<-which(!nzchar(current_ids)&!nzchar(current_res))
    if(length(blank))cat("   Survey rows with both IDs missing: ",paste(d$source_row[blank],collapse=", "),"\n",sep="")
  }else cat("L = full crosswalk (matched, unused, withdrawn, unassigned and original IDs).\n")
  researchers[!assigned]<-"(unassigned)"
  invisible(data.frame(participant_id=ids,researcher=researchers,claimed=claimed,completed=completed,claimed_elsewhere=used_elsewhere,withdrawn=withdrawn,status=status,stringsAsFactors=FALSE,row.names=NULL))
}
# v58.16.6: one correction entry, researcher first. Only the explicit human
# input establishes a link; no matching by list order or notes.
bart58166_pair_input <- function(input,old_id,regex) {
  x<-trimws(input); res<-""; id<-if(nzchar(x))x else old_id
  if(grepl(",",x,fixed=TRUE)) {
    if(length(gregexpr(",",x,fixed=TRUE)[[1L]])!=1L)return(list(ok=FALSE))
    parts<-strsplit(x,",",fixed=TRUE)[[1L]]
    if(length(parts)!=2L||any(!nzchar(trimws(parts))))return(list(ok=FALSE))
    res<-trimws(parts[1L]);id<-trimws(parts[2L])
  } else if(nzchar(x)&&!grepl(regex,x,perl=TRUE)) {
    parts<-strsplit(x,"[[:space:]]+")[[1L]]
    if(length(parts)==2L){res<-parts[1L];id<-parts[2L]}
  }
  ok<-length(id)==1L&&!is.na(id)&&nzchar(id)&&grepl(regex,id,perl=TRUE)&&!isTRUE(bart573_contact_like_id(id))
  list(ok=ok,id=id,researcher=res)
}
bart58166_candidates <- function(ctx,d,row,old_id) {
  r<-ctx$roster
  if(is.null(r)||!nrow(r)){cat("  No experimenter roster configured. Enter the corrected pair.\n");return(invisible(NULL))}
  ids<-bart5814_text(r$participant_id);res<-bart5814_text(r$researcher_id)
  completion<-bart5814_text(r$completion)
  notes<-bart5814_text(r$reason)
  current<-bart5814_text(d$confirmed_participant_id)
  other<-current[!is.na(d$source_row)&d$source_row!=row]
  claimed<-ids%in%other
  done<-tolower(completion)%in%c("done","completed","complete")
  keep<-nzchar(ids)&nzchar(res)&!claimed&(done|ids==old_id)
  ix<-which(keep)
  ix<-ix[order(ids[ix]!=old_id,res[ix],suppressWarnings(as.numeric(ids[ix])),ids[ix],na.last=TRUE)]
  cat("  Roster choices | type researcher,PID (or just PID)\n")
  if(!length(ix))cat("    No unclaimed completed assignments. L opens the full crosswalk.\n")
  for(k in ix) {
    note<-gsub("[[:space:]]+"," ",notes[k]);note<-sub("^[|][ ]*notes:[ ]*","",note,ignore.case=TRUE)
    tag<-if(ids[k]==old_id)"current PID; verify researcher"else"completed, unmatched"
    cat("    ",res[k],",",ids[k]," | ",tag,if(nzchar(note))paste0(" | ",note)else"","\n",sep="")
  }
  cat("  Available labels are not proof of the exact assignment.\n")
  invisible(ix)
}
bart5816_id_reason <- function(opts,id,expected) {
  p<-file.path(opts$profile_dir %||% "","review_recommendations.yml")
  config<-if(nzchar(opts$profile_dir %||% "")&&file.exists(p))yaml::read_yaml(p)else list()
  reasons<-as.character(unlist(config$identity_correction_reasons %||% c(
    "Experimenter log confirms assignment", "Participant entered researcher initials", "Duplicate or incorrect participant ID",
    "Contact information entered instead of ID", "Incorrect researcher initials", "Assignment inferred from available roster positions (exact participant label uncertain)")))
  if(!length(reasons)||anyNA(reasons)||any(!nzchar(reasons)))stop("Invalid identity_correction_reasons configuration")
  default<-as.character(config$default_identity_correction_reason %||% if(length(reasons)>=6L)reasons[6L]else reasons[1L])
  cat("Correction basis (Enter = ",default,"; choose stronger evidence only if supported):\n",sep="")
  for(j in seq_along(reasons))cat("  ",j,") ",reasons[j],"\n",sep="")
  cat("  C) custom evidence | B) cancel\n")
  repeat {
    a<-bart55_prompt("Reason: ")
    if(!nzchar(a))return(default)
    if(toupper(a)=="B")return("")
    if(toupper(a)=="C")return(bart55_prompt("Evidence: "))
    k<-suppressWarnings(as.integer(a));if(!is.na(k)&&k>=1L&&k<=length(reasons))return(reasons[k])
    cat("Choose a listed number, Enter, C or B.\n")
  }
}
bart5816_decision_reason <- function(rec,action) {
  # Do not silently approve an ambiguous age or integrity discrepancy by Enter.
  reasons<-unique(as.character(rec$reasons));reasons<-reasons[!is.na(reasons)&nzchar(reasons)]
  if(action=="exclude") default<-paste(reasons,collapse="; ") else default<-if(rec$kind=="include")"Reviewed; no remaining exclusion grounds" else ""
  choices<-if(action=="exclude")reasons else c("Experimenter log / source evidence resolves discrepancy", "Identity corrected; task data and eligibility are valid", "Review-only flag examined; no grounds for exclusion")
  cat("Reason: ",if(nzchar(default))default else "select explicit evidence", "\n",sep="")
  for(i in seq_along(choices))cat(i,") ",choices[i],"\n",sep="")
  cat("C) custom | B) cancel\n")
  repeat {
    a<-bart55_prompt(if(nzchar(default))"Enter = use displayed reason; number/C/B: "else"Number/C/B: ")
    if(!nzchar(a)&&nzchar(default))return(default)
    if(toupper(a)=="B")return("")
    if(toupper(a)=="C")return(bart55_prompt("Evidence: "))
    k<-suppressWarnings(as.integer(a));if(!is.na(k)&&k>=1L&&k<=length(choices))return(choices[k])
  }
}
# Preserve native demographics as collected; keep approved reviewed labels in
# parallel fields. Nonexclusive memberships are never treated as disjoint levels.
bart5816_category_snapshot <- function(raw,folder,profile,mode,input_md5,signature) {
  q<-bart5814_queue(raw,profile); path<-bart5817_state_path(folder,"05_Category_Review_Approved.rds")
  if(mode=="approved") {
    if(!file.exists(path)) {
      if(file.exists(bart5817_state_path(folder,"05_Category_Review_Draft.rds")))stop("Category review has not been certified. Reopen Review and APPROVE; no analysis run.")
      return(bart5814_empty())
    }
    a<-readRDS(path)
    if(!identical(a$input_md5,input_md5)||!identical(a$config_signature,signature))stop("Approved category ledger belongs to another source/configuration. Reapprove.")
    d<-a$ledger
    if(!is.data.frame(d)||!identical(names(d),names(bart5814_empty())))stop("Invalid approved category ledger")
    if(nrow(d))for(i in seq_len(nrow(d))) {
      hit<-which(q$source_row==d$source_row[i]&q$session==d$session[i]&q$field==d$field[i]&q$raw_code==d$raw_code[i]&q$raw_text==d$raw_text[i])
      if(length(hit)!=1L)stop("Approved category ledger does not match source session/response")
    }
    return(d)
  }
  d<-if(mode=="interactive")bart5814_read(folder,q)else bart5814_empty()
  if(mode=="interactive") {
    saveRDS(list(input_md5=input_md5,config_signature=signature,ledger=d),path)
    bart55_export_pair(d,"05_Category_Review_Approved",folder)
  }
  d
}
bart5816_category_members <- function(raw,rows,ids,d,profile) {
  x<-bart5814_category_tables(raw,rows,ids,d,profile)$members
  if(!nrow(x))return(x)
  # Free-text fields must be reviewed before being exposed as a category label.
  free<-bart5814_fields(raw,profile)
  for(f in names(free)[unlist(free,use.names=FALSE)==names(free)]) {
    j<-which(x$field==f&x$review_status=="unreviewed_original")
    if(length(j))x$category[j]<-"Uncoded text"
  }
  x[x$category!="" & !is.na(x$category),,drop=FALSE]
}
bart5816_reporting_fields <- function(a,m,cfg) {
  if(!nrow(m)||!nrow(a))return(a)
  for(f in unique(m$field)) {
    match_name<-names(Filter(function(spec)identical(as.character(spec$column),f),cfg$survey$fields))
    label<-if(length(match_name)==1L)match_name else f
    outname<-paste0(label,"_reporting")
    a[[outname]]<-vapply(as.character(a$participant_number),function(id){
      z<-unique(as.character(m$category[m$field==f&m$participant_id==id]));z<-z[!is.na(z)&nzchar(z)]
      if(length(z))paste(z,collapse="; ")else NA_character_
    },character(1))
  }
  a
}
bart5816_output_policy <- function(profile) {
  defaults<-list(enabled=TRUE,wide_trials=TRUE,long_trials=TRUE,participant_summaries=TRUE,
      subgroup_reports=TRUE,pairwise=TRUE,primary_adjustment="bonferroni",alpha=.05)
  p<-file.path(profile,"structured_outputs.yml")
  cfg<-if(file.exists(p))yaml::read_yaml(p)else list()
  z<-utils::modifyList(defaults,cfg %||% list())
  if(!z$primary_adjustment %in% c("bonferroni","holm","tukey","unadjusted","fisher_lsd"))stop("Unsupported primary_adjustment for supplementary reports")
  if(length(z$alpha)!=1L||!is.finite(z$alpha)||z$alpha<=0||z$alpha>=1)stop("Invalid structured-output alpha")
  z
}
bart5816_pair <- function(x,folder,stem) {
  if(!is.data.frame(x))stop("Expected structured data frame")
  bart55_export_pair(x,stem,folder)
}
bart5816_order_ids <- function(x) {
  id<-as.character(x$participant_number); n<-suppressWarnings(as.numeric(id))
  x[order(is.na(n),n,id,na.last=TRUE),,drop=FALSE]
}
bart5816_participants <- function(pre,score,cfg) {
  a<-pre$processed
  if(!nrow(a))return(a)
  hit<-match(a$participant_number,score$summary$participant_number)
  if(anyNA(hit)||anyDuplicated(a$participant_number))stop("Structured outputs: nonunique/missing score match")
  for(k in setdiff(names(score$summary),"participant_number"))a[[k]]<-score$summary[[k]][hit]
  # Additional descriptive summaries computed from the already-scored trials.
  tr<-score$trials; conds<-as.character(unlist(cfg$experiment$design$condition_names))
  for(cond in c(conds,"overall"))for(metric in c("intended_pumps","actual_pumps","decision_ms")) {
    if(!metric %in% names(tr))next
    for(stat in c("n_valid","median","sd","min","max")) {
      short<-switch(metric,intended_pumps="intended",actual_pumps="actual",decision_ms="decision_ms")
      name<-paste(cond,short,stat,sep="_")
      a[[name]]<-vapply(as.character(a$participant_number),function(id) {
        z<-tr[which(tr$participant_number==id & (cond=="overall"|tr$condition==cond)),metric];z<-as_num(z);z<-z[is.finite(z)]
        if(stat=="n_valid")return(as.numeric(length(z)))
        if(!length(z))return(NA_real_)
        switch(stat,median=stats::median(z),sd=num_sd(z),min=min(z),max=max(z))
      },numeric(1))
    }
  }
  for(pair in cfg$analysis$contrasts) {
    for(suffix in c("intended_median","intended_min","intended_max","actual_median","actual_sd","actual_min","actual_max","decision_ms_median","decision_ms_sd","decision_ms_min","decision_ms_max")) {
      x<-paste0(pair$treatment,"_",suffix);y<-paste0(pair$control,"_",suffix)
      if(all(c(x,y)%in%names(a)))a[[paste0(pair$name,"_",suffix)]]<-a[[x]]-a[[y]]
    }
  }
  # source row is a stable join key; raw contact-like entered IDs not exported.
  idx<-match(a$participant_number,pre$flow$participant_number[pre$flow$include]);rows<-pre$flow$row_in_source[pre$flow$include][idx]
  if(anyNA(rows))stop("Structured outputs: participant source-row match failed")
  a$source_row<-rows
  a<-a[,c("participant_number","source_row",setdiff(names(a),c("participant_number","source_row"))),drop=FALSE]
  bart5816_order_ids(a)
}
bart5816_trial_data <- function(a,score,cfg) {
  tr<-score$trials
  if(!nrow(tr))return(list(long=tr,wide=a))
  cols<-intersect(c("participant_number","source_row","condition","period","trial","overall_exposure","response","intended_pumps","decision_ms","threshold","actual_pumps","exploded","earned_cents","bank_after_cents","trial_origin","reported_exploded","reported_earned_cents"),names(tr))
  long<-tr[,cols,drop=FALSE]
  if(anyDuplicated(long[,c("participant_number","condition","trial")]))stop("Structured outputs: repeated trial key")
  long<-long[order(match(long$participant_number,a$participant_number),long$period,long$trial,na.last=TRUE),,drop=FALSE]
  # Demographic/response columns only in wide source-compatible view. Summaries
  # remain in processed, not repeated for every trial. Unknown extras stay in audit.
  metadata<-unique(c("participant_number","source_row", "assigned_group",names(cfg$survey$fields),names(cfg$survey$other_fields),names(cfg$processing$keep_additional_fields),grep("_reporting$",names(a),value=TRUE)))
  wide<-a[,intersect(metadata,names(a)),drop=FALSE]
  metrics<-intersect(c("intended_pumps","decision_ms","actual_pumps","threshold","exploded","earned_cents","bank_after_cents","period","overall_exposure","trial_origin","response","reported_exploded","reported_earned_cents"),names(long))
  for(cond in as.character(unlist(cfg$experiment$design$condition_names)))for(trial in seq_len(as.integer(cfg$experiment$design$trials_per_condition))) {
    z<-long[which(long$condition==cond&long$trial==trial),,drop=FALSE];hit<-match(wide$participant_number,z$participant_number)
    for(metric in metrics)wide[[paste0(cond,"_",sprintf("%02d",trial),"_",metric)]]<-z[[metric]][hit]
  }
  list(long=long,wide=wide)
}
# Pooled one-way ANOVA contrasts. All methods operate on the same common model
# (not incomparable Welch and Tukey p-values). No inference for overlapping,
# too-small or degenerate groups; protected LSD only after significant omnibus.
bart5816_pairwise <- function(y,group,cfg,policy,field="",outcome="") {
  y<-as_num(y);g<-as.character(group);ok<-is.finite(y)&!is.na(g)&!g%in%c("","Missing","Prefer not to answer","Uncoded text")
  y<-y[ok];g<-factor(g[ok]);k<-nlevels(g);n<-length(y);counts<-table(g)
  if(k<2L)return(data.frame(field=field,outcome=outcome,status="fewer_than_two_categories"))
  means<-tapply(y,g,mean);df<-n-k;minimum<-as.integer(cfg$analysis$demographics$minimum_group_n %||% 3L)
  enough<-all(counts>=minimum)&&n>=as.integer(cfg$analysis$minimum_n %||% 6L)&&df>0L
  mse<-if(df>0L)sum((y-means[as.character(g)])^2)/df else NA_real_
  f<-if(is.finite(mse)&&mse>0)sum(counts*(means-mean(y))^2)/(k-1L)/mse else NA_real_
  gate<-enough&&is.finite(f)&&bart53_inference_allowed(cfg)
  omnibus<-if(gate)stats::pf(f,k-1L,df,lower.tail=FALSE)else NA_real_
  pairs<-utils::combn(levels(g),2L,simplify=FALSE)
  z<-do.call(rbind,lapply(pairs,function(pair) {
    a<-pair[1L];b<-pair[2L];diff<-unname(means[a]-means[b]);se<-sqrt(mse*(1/as.numeric(counts[a])+1/as.numeric(counts[b])));t<-if(gate)diff/se else NA_real_
    p<-if(gate)2*stats::pt(abs(t),df,lower.tail=FALSE)else NA_real_
    ci<-if(gate)diff+c(-1,1)*stats::qt(1-(1-as.numeric(cfg$analysis$confidence_level %||% .95))/2,df)*se else c(NA_real_,NA_real_)
    data.frame(field=field,outcome=outcome,group_a=a,group_b=b,n_a=as.integer(counts[a]),n_b=as.integer(counts[b]),mean_a=unname(means[a]),mean_b=unname(means[b]),difference=diff,ci_low=ci[1],ci_high=ci[2],pooled_sd=sqrt(mse),cohens_d=if(is.finite(mse)&&mse>0)diff/sqrt(mse)else NA_real_,df=df,t_statistic=unname(t),omnibus_f=if(gate)f else NA_real_,omnibus_p=omnibus,p_unadjusted=p,p_tukey=if(gate)stats::ptukey(abs(t)*sqrt(2),k,df,lower.tail=FALSE)else NA_real_,p_fisher_lsd=if(gate&&omnibus<policy$alpha)p else NA_real_,family_size=length(pairs),status=if(!enough)"insufficient_group_sizes"else if(!is.finite(f))"degenerate_model"else bart53_mode(cfg),stringsAsFactors=FALSE)
  }))
  z$p_bonferroni<-stats::p.adjust(z$p_unadjusted,"bonferroni",n=nrow(z));z$p_holm<-stats::p.adjust(z$p_unadjusted,"holm",n=nrow(z))
  z$p_primary_adjustment<-z[[paste0("p_",policy$primary_adjustment)]]
  z$primary_adjustment<-policy$primary_adjustment;z$family<-paste(field,outcome,sep=" / ");z
}
bart5816_adjust <- function(d,pcol="p_value") {
  if(!is.data.frame(d)||!nrow(d)||!pcol%in%names(d))return(d)
  p<-as_num(d[[pcol]]);m<-length(p)
  d$p_bonferroni_family<-d$p_holm_family<-rep(NA_real_,m);d$adjustment_family_size<-integer(m)
  families<-if("family"%in%names(d))as.character(d$family)else rep("exploratory_table",m)
  for(f in unique(families)){i<-which(families==f);d$p_bonferroni_family[i]<-stats::p.adjust(p[i],"bonferroni",n=length(i));d$p_holm_family[i]<-stats::p.adjust(p[i],"holm",n=length(i));d$adjustment_family_size[i]<-length(i)}
  d
}
bart5816_structured <- function(pre,score,cfg,dest,profile,policy,members) {
  if(!isTRUE(policy$enabled)||!nrow(pre$processed))return(invisible(NULL))
  a<-bart5816_participants(pre,score,cfg)
  if(any(bart573_contact_like_id(a$participant_number)))stop("Structured output blocked: private contact detail in approved ID")
  ap<-bart5817_state_path(file.path(dest,"verification"),"APPROVED_DECISIONS.csv")
  if(file.exists(ap)) {
    approved<-utils::read.csv(ap,colClasses="character",check.names=FALSE)
    ix<-match(a$source_row,as.integer(approved$source_row))
    if(anyNA(ix))stop("Structured output: approval missing source rows")
    a$sensitivity_action<-ifelse(bart589_is_holdout(approved$sensitivity_reason[ix]),"holdout","none")
    a$sensitivity_group<-vapply(approved$sensitivity_reason[ix],function(v)if(isTRUE(bart589_is_holdout(v)))bart589_group_label(bart589_group_key(v))else"",character(1))
  }
  if(isTRUE(policy$participant_summaries))bart5816_pair(a,file.path(dest,"processed"),"Participant_Summaries")
  tr<-bart5816_trial_data(a,score,cfg)
  if(isTRUE(policy$wide_trials))bart5816_pair(tr$wide,file.path(dest,"preprocessed"),"Participant_Trial_Responses")
  if(isTRUE(policy$long_trials))bart5816_pair(tr$long,file.path(dest,"preprocessed"),"Balloon_Trials_Long")
  if(nrow(members)) {
    # Original free text remains private in verification. The membership table
    # exposes approved categories and IDs, not unreviewed contact-like text.
    visible<-members[,intersect(c("source_row","participant_id","field","category","review_status"),names(members)),drop=FALSE]
    bart5816_pair(visible,file.path(dest,"preprocessed"),"Demographic_Category_Membership")
    count<-aggregate(source_row~field+category,unique(visible),function(x)length(unique(x)));names(count)[3]<-"n_participants";count$denominator<-nrow(a);count$percent<-100*count$n_participants/count$denominator
    bart5816_pair(count,file.path(dest,"analyzed","primary","demographics"),"Reviewed_Category_Counts")
  }
  write_text(c("Approved primary cohort only. Original data/audit remain in originals and verification.","Wide: one row per participant; each condition/trial's response and reaction time stay adjacent.","Long: one row per recorded/scored balloon, chronological within participant; no missing reaction time is invented.","Processed: participant summaries only; decoded original demographics and reviewed reporting labels are separate.","Multiple categories per participant are represented in membership rows; percentages may exceed 100%.","Identity labels are join keys, not outcome values; corrected IDs trace back to private verification."),file.path(dest,"preprocessed","README.txt"))
  invisible(a)
}
bart5816_report_results <- function(a,score,cfg,dest,policy,members,agg,advanced,demog_tests) {
  if(!isTRUE(policy$enabled)||!isTRUE(policy$subgroup_reports)||!nrow(a))return(invisible(NULL))
  root<-file.path(dest,"analyzed","primary");write_text(c("Existing registered inference is unchanged.","Supplementary pairwise models use pooled ANOVA residual variance; all two-sided comparisons within one field/outcome form a family.","Bonferroni and Holm adjust all pairs in a family; Tukey-Kramer uses studentized range; Fisher LSD is protected by omnibus alpha.","Across fields/outcomes these are exploratory, not one global family. Unadjusted and LSD are not substitutes for the prespecified correction.","Nonexclusive category membership is descriptive / within-member subgroup analysis only; do not use independent-groups ANOVA on overlapping groups.",bart53_mode(cfg)),file.path(root,"README.txt"))
  bart5816_pair(bart5816_adjust(agg$overall),file.path(root,"overall"),"Outcome_Results")
  if(nrow(agg$order))for(g in unique(as.character(agg$order$stratum))) {
    slug<-gsub("[^A-Za-z0-9_-]","_",tolower(g));bart5816_pair(bart5816_adjust(agg$order[which(agg$order$stratum==g),,drop=FALSE]),file.path(root,"by_order",slug),"Outcome_Results")
  }
  if(is.list(advanced))for(n in names(advanced)) {
    if(is.data.frame(advanced[[n]])&&nrow(advanced[[n]]))bart5816_pair(advanced[[n]],file.path(root,"advanced"),n)
    else if(is.list(advanced[[n]]))for(k in names(advanced[[n]]))if(is.data.frame(advanced[[n]][[k]])&&nrow(advanced[[n]][[k]])&&k!="slopes")bart5816_pair(advanced[[n]][[k]],file.path(root,"advanced",n),k)
  }
  demo_root<-file.path(root,"demographics");bart5816_pair(bart5816_adjust(demog_tests),demo_root,"Omnibus_Exploratory")
  metrics<-bart_demo_metrics(a,cfg);categories<-bart_demo_categories(a,cfg)
  if(isTRUE(policy$pairwise))for(field in names(categories)) {
    if(field=="age")next # continuous age; age_group is the categorical version
    x<-categories[[field]];z<-lapply(metrics,function(y)bart5816_pairwise(a[[y]],x,cfg,policy,field,y));names(z)<-metrics
    folder<-file.path(demo_root,gsub("[^A-Za-z0-9_-]","_",field))
    for(y in names(z))bart5816_pair(z[[y]],folder,paste0("Pairwise_",gsub("[^A-Za-z0-9_-]","_",y)))
  }
  if(nrow(members))for(field in unique(members$field)) {
    m<-members[members$field==field,,drop=FALSE];m<-unique(m[,c("participant_id","category"),drop=FALSE]);folder<-file.path(demo_root,paste0("reviewed_",gsub("[^A-Za-z0-9_-]","_",field)))
    desc<-list();for(label in unique(m$category)) {
      i<-which(a$participant_number%in%m$participant_id[m$category==label]);if(!length(i))next
      for(outcome in metrics) {
        w<-as_num(a[[outcome]][i]);w<-w[is.finite(w)];ci<-bart53_ci(w,as.numeric(cfg$analysis$confidence_level %||% .95));desc[[length(desc)+1L]]<-data.frame(category=label,outcome=outcome,n_members=length(i),n_valid=length(w),mean=num_mean(w),sd=num_sd(w),ci_low=ci[1],ci_high=ci[2],stringsAsFactors=FALSE)
      }
    }
    if(length(desc))bart5816_pair(do.call(rbind,desc),folder,"Category_Outcome_Descriptives")
    if(isTRUE(policy$pairwise)) {
      if(anyDuplicated(m$participant_id))bart5816_pair(data.frame(status="Overlapping category membership: independent-groups ANOVA not applicable"),folder,"Pairwise_Not_Applicable")
      else {
        g<-m$category[match(a$participant_number,m$participant_id)]
        for(y in metrics)bart5816_pair(bart5816_pairwise(a[[y]],g,cfg,policy,field,y),folder,paste0("Pairwise_",gsub("[^A-Za-z0-9_-]","_",y)))
      }
    }
  }
  invisible(TRUE)
}

# v58.17: private verification state can live below _state; legacy paths remain
# usable until the organizer moves them. Never resolve conflicting copies silently.
bart5817_state_path <- function(folder,name) {
  legacy<-file.path(folder,name); nested<-file.path(folder,"_state",name)
  if(file.exists(legacy)&&file.exists(nested)) {
    if(!identical(unname(tools::md5sum(legacy)),unname(tools::md5sum(nested))))stop("Conflicting verification state: ",name)
    return(nested)
  }
  if(file.exists(nested))return(nested)
  if(file.exists(legacy))return(legacy)
  if(dir.exists(file.path(folder,"_state")))nested else legacy
}
# Read exact matching rules only; normalize case and whitespace, not meaning.
bart5817_field_rules <- function(profile,field) {
  p<-file.path(profile,"category_review.yml")
  if(!nzchar(profile)||!file.exists(p))return(list())
  z<-yaml::read_yaml(p)$fields[[field]]
  if(is.null(z))list()else z
}
bart5817_norm <- function(x)tolower(gsub("[[:space:]]+"," ",trimws(as.character(x))))
bart5817_config_labels <- function(profile,field) {
  z<-bart5817_field_rules(profile,field)
  unique(as.character(c(unlist(z$categories,use.names=FALSE),unlist(z$mappings,use.names=FALSE))))
}
bart5817_suggest <- function(x,raw,profile) {
  f<-as.character(x$field[1L]); text<-as.character(x$raw_text[1L]); code<-as.character(x$raw_code[1L]); original<-bart5814_raw_label(code,bart5814_labels(raw,f,profile))
  z<-bart5817_field_rules(profile,f); m<-z$mappings
  if(length(m)) {
    keys<-bart5817_norm(names(m));if(is.null(names(m))||anyDuplicated(keys))stop("Invalid/duplicate category mapping keys for ",f)
    i<-match(bart5817_norm(text),keys)
    if(!is.na(i)) {
      cats<-unique(trimws(as.character(unlist(m[[i]],use.names=FALSE))))
      if(!length(cats)||anyNA(cats)||any(!nzchar(cats)|nchar(cats)>100L))stop("Invalid configured category for ",f,": ",text)
      return(list(categories=cats,basis="config exact match"))
    }
  }
  # Unmapped responses retain their original category; only explicit profile mappings suggest recoding.
  list(categories=original,basis="original (no mapping)")
}
bart5817_batch <- function(q,d,raw,profile,replace_saved=FALSE) {
  key<-function(z)paste(z$source_row,z$field,sep="::")
  if(!nrow(q))return(d)
  for(j in seq_len(nrow(q))) {
    x<-q[j,,drop=FALSE];old<-d[key(d)==key(x),,drop=FALSE];p<-bart5817_suggest(x,raw,profile)
    if(nrow(old)&&(!replace_saved||p$basis=="original (no mapping)"||setequal(old$category,p$categories)))next
    add<-x[rep(1L,length(p$categories)),,drop=FALSE];add$category<-p$categories
    add$action<-if(p$basis=="original (no mapping)")"batch_keep_original"else "batch_config_confirmed"
    add$reviewed_at<-format(Sys.time(),"%Y-%m-%d %H:%M:%S %z")
    d<-rbind(d[key(d)!=key(x),,drop=FALSE],add)
  }
  d
}
# One table, one batch decision; saved custom decisions are not replaced by
# Enter. A explicitly confirms the mapped replacements shown in the table.
bart5814_review_other <- function(opts,flow=NULL,decisions=NULL) {
  raw<-opts$source_raw;folder<-opts$verification_folder;profile<-opts$profile_dir %||% ""
  if(!is.data.frame(raw)||is.null(folder)||!nzchar(folder)){cat("Category review unavailable for this input.\n");return(invisible(NULL))}
  q<-bart5814_queue(raw,profile);if(!nrow(q)){cat("No text responses to code.\n");return(invisible(NULL))}
  key<-function(z)paste(z$source_row,z$field,sep="::")
  repeat {
    d<-bart5814_read(folder,q);pending<-which(!key(q)%in%key(d));changed<-integer()
    cat("\nDEMOGRAPHIC CODING | ",nrow(q)-length(pending),"/",nrow(q)," confirmed\n",sep="")
    for(j in seq_len(nrow(q))) {
      x<-q[j,,drop=FALSE];p<-bart5817_suggest(x,raw,profile);old<-d$category[key(d)==key(x)]
      id<-if(!is.null(flow)&&all(c("row_in_source","participant_number")%in%names(flow)))bart5814_text(flow$participant_number[match(x$source_row,flow$row_in_source)])else ""
      shown<-if(length(old))paste(old,collapse=" + ")else "pending"
      differs<-length(old)>0L&&p$basis!="original (no mapping)"&&!setequal(old,p$categories)
      if(differs)changed<-c(changed,j)
      cat(sprintf("%2d) %s | %s | %s -> %s [%s%s]\n",j,if(nzchar(id))paste0("PID ",id)else paste0("row ",x$source_row),x$field,x$raw_text,paste(p$categories,collapse=" + "),shown,if(differs)"; mapping differs"else if(p$basis=="original (no mapping)")"; no mapping"else ""))
    }
    cat(length(changed)," saved classifications differ from configured suggestions.\n",sep="")
    cat("Enter = confirm all pending, keep saved | A = confirm pending + replace saved where explicit mapping differs\n")
    cat("Number = edit one | E = detailed coding menu | B = back\n")
    cmd<-toupper(trimws(bart55_prompt("Choice: ")))
    if(cmd%in%c("B","Q"))return(invisible(d))
    if(!nzchar(cmd)||cmd=="A") {
      new<-bart5817_batch(q,d,raw,profile,replace_saved=cmd=="A")
      if(!identical(new,d))bart5814_save(folder,new)
      cat("Coding confirmed: ",length(unique(key(new))),"/",nrow(q)," | prior saved classifications preserved unless A selected an explicit mapped replacement.\n",sep="")
      if(cmd=="A")next # show the just-applied batch for optional edits
      return(invisible(new))
    }
    if(cmd=="E") {bart5814_review_other_manual(opts,flow,decisions);next}
    j<-suppressWarnings(as.integer(cmd));if(is.na(j)||j<1L||j>nrow(q)){cat("Invalid selection.\n");next}
    bart5814_review_other_manual(opts,flow,decisions,initial=j)
  }
}
# Focused, human-readable verification; all underlying machine state remains
# independently available. No inferred identity or group is promoted here.
bart5817_focus_verification <- function(folder,identity,roster,approval,groups,ledger,members) {
  safe<-function(x)if(is.data.frame(x)&&ncol(x))x else data.frame(status="No applicable records")
  columns<-c("source_row","original_participant_id","confirmed_participant_id","original_researcher_id","confirmed_researcher_id","correction_reason","correction_reviewed_at","roster_researcher_after_correction","roster_completion_after_correction","roster_notes_after_correction","final_include","final_reason")
  ids<-identity[,intersect(columns,names(identity)),drop=FALSE]
  changed<-rep(FALSE,nrow(ids))
  if(all(c("original_participant_id","confirmed_participant_id","original_researcher_id","confirmed_researcher_id")%in%names(ids))) {
    changed<-bart5814_text(ids$original_participant_id)!=bart5814_text(ids$confirmed_participant_id)|bart5814_text(ids$original_researcher_id)!=bart5814_text(ids$confirmed_researcher_id)
  }
  writexl::write_xlsx(list(ID_Changes=safe(ids[changed,,drop=FALSE]),All_IDs=safe(ids),Roster=safe(roster)),file.path(folder,"01_Identity_Changes.xlsx"))
  cohort_cols<-c("source_row","final_participant_id","final_researcher_id","final_include","final_reason","action","justification","reviewed_at","sensitivity_holdout","sensitivity_reason","sensitivity_reviewed_at")
  focused<-approval[,intersect(cohort_cols,names(approval)),drop=FALSE]
  writexl::write_xlsx(list(Primary_Cohort=safe(focused),Excluded=safe(focused[which(!as.logical(approval$final_include)),,drop=FALSE]),Sensitivity_Groups=safe(groups)),file.path(folder,"02_Cohort_and_Sensitivity.xlsx"))
  writexl::write_xlsx(list(Coding_Decisions=safe(ledger),Approved_Membership=safe(members)),file.path(folder,"03_Demographic_Groupings.xlsx"))
  invisible(TRUE)
}
