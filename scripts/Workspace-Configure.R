# Configure ONLY the copied per-run YAML profile; original study configs never change.
# Usage: Rscript scripts/Workspace-Configure.R <copied-profile-dir> <roster-normalized.csv|NONE>
a <- commandArgs(trailingOnly=TRUE)
if (length(a)!=2L) stop('Expected two arguments: run profile and normalized roster or NONE')
if (!requireNamespace('yaml',quietly=TRUE)) stop('R package yaml is missing; run Setup.bat')
profile <- a[1]
roster <- a[2]
if (!dir.exists(profile)) stop('Missing cloned profile: ',profile)
process_file <- file.path(profile,'processing.yml')
if (!file.exists(process_file)) stop('Profile missing processing.yml')
processing <- yaml::read_yaml(process_file)
# The existing engine derives its run folder from the staged input basename.
# Force it to the repository outputs root only for the cloned profile.
processing$output_directory <- 'outputs'
yaml::write_yaml(processing,process_file)
identity_file <- file.path(profile,'identity.yml')
if (file.exists(identity_file) || roster!='NONE') {
  identity <- if(file.exists(identity_file))yaml::read_yaml(identity_file) else list()
  if(is.null(identity))identity<-list()
  if(roster=='NONE') {
    if(!is.null(identity$experimenter_roster)) identity$experimenter_roster$enabled<-FALSE
  } else {
    if(!file.exists(roster))stop('Normalized roster missing: ',roster)
    identity$enabled <- TRUE
    if(is.null(identity$participant_id_regex))identity$participant_id_regex <- '^.+$'
    if(is.null(identity$experimenter_roster))identity$experimenter_roster<-list()
    identity$experimenter_roster$enabled<-TRUE
    identity$experimenter_roster$path<-normalizePath(roster,winslash='/',mustWork=TRUE)
    identity$experimenter_roster$columns<-list(
      participant_id='assigned_participant_id',
      researcher_id='assigned_experimenter_id',
      completion='completion_as_recorded',
      eligibility='eligibility_as_recorded',
      reason='reason_as_recorded')
  }
  yaml::write_yaml(identity,identity_file)
}
cat('WORKSPACE PROFILE CONFIGURED:',normalizePath(profile,winslash='/'), '\n')
cat('Roster:',if(roster=='NONE')'not used' else normalizePath(roster,winslash='/'), '\n')
