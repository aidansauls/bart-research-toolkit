source("R/19_preflight_v55.R")
source("R/14_output_parity.R")
(function(){
  root<-tempfile("state_regression_");dir.create(root);on.exit(unlink(root,recursive=TRUE),add=TRUE)
  f<-file.path(root,"verification");set_dir(file.path(f,"_state"))
  state<-file.path(f,"_state","APPROVED_DECISIONS.csv");legacy<-file.path(f,"APPROVED_DECISIONS.csv")
  d<-data.frame(source_row=1:2,action=c("default","exclude"),reviewed_at=c("old","reviewed"),final_include=c(TRUE,FALSE),final_participant_id=c("001","002"),input_md5="fixture",config_signature="fixture",stringsAsFactors=FALSE)
  write_csv(d,state);hash<-tools::md5sum(state);writexl::write_xlsx(d,file.path(f,"APPROVED_DECISIONS.xlsx"))
  # Legacy parity must not reconstruct an approval from its Excel report.
  bart50_pair_tabular_outputs(root,list(processing=list()));stopifnot(!file.exists(legacy),identical(hash,tools::md5sum(state)))
  # Simulate prior replay changing an automatically generated review timestamp.
  dup<-d;dup$reviewed_at[1]<-"new";write_csv(dup,legacy)
  stopifnot(length(bart58182_recover_state(f))==1L,!file.exists(legacy),identical(hash,tools::md5sum(state)))
  stopifnot(length(list.files(file.path(root,"verification_history"),pattern="APPROVED_DECISIONS.csv",recursive=TRUE))==1L)
  # A substantive difference must not be silently repaired or overwritten.
  dup$final_include[2]<-TRUE;write_csv(dup,legacy);lh<-tools::md5sum(legacy)
  e<-tryCatch(bart58182_recover_state(f),error=identity)
  stopifnot(inherits(e,"error"),grepl("final_include",conditionMessage(e),fixed=TRUE),identical(lh,tools::md5sum(legacy)),identical(hash,tools::md5sum(state)))
  unlink(legacy);dup<-d;dup$reviewed_at[2]<-"changed explicit review";write_csv(dup,legacy)
  stopifnot(inherits(tryCatch(bart58182_recover_state(f),error=identity),"error"))
  # Regular report parity still works; archive and state are excluded.
  unlink(legacy);write_csv(data.frame(value=1),file.path(root,"normal.csv"));bart50_pair_tabular_outputs(root,list(processing=list()))
  stopifnot(file.exists(file.path(root,"normal.xlsx")),!file.exists(legacy))
  cat("REVIEW STATE DUPLICATE RECOVERY / REAL CONFLICT / IMMUTABILITY / PRESENTATION PARITY PASS\n")
})()
