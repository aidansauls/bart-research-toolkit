# Optional simulation-only run: no participant data required and no changes to other outputs.
options(stringsAsFactors=FALSE)
source('R/00_common.R')
source('R/15_methods_v51.R')
check_packages()
opt<-parse_cli()
profile<-opt$profile %||% 'configs/examples/fictional_wide'
if(!dir.exists(profile))stop('Profile not found: ',profile)
cfg<-read_profile(profile)
validate_bart_config(cfg)
method<-bart51_methods_config(profile)
if(!truth(method$simulation$enabled %||% FALSE))stop('simulation.enabled is false in ',file.path(profile,'methods.yml'))
result<-bart51_mc(cfg,method)
root<-opt$output %||% file.path('outputs','Standalone_Method_Simulations')
set_dir(root)
bart51_workbook(root,'Simulated_Operating_Characteristics',list(Null_And_Power=result$summary,Assumptions=result$assumptions,Formulas=bart51_method_dictionary()))
bart51_methods_figures(result,root,method)
yaml::write_yaml(method,file.path(root,'CONFIG_methods.yml'))
yaml::write_yaml(cfg$experiment,file.path(root,'CONFIG_experiment.yml'))
yaml::write_yaml(cfg$analysis,file.path(root,'CONFIG_analysis.yml'))
write_text(c('Simulation-only methods run; NO participant data were analyzed.',
 'Reproducible parametric scenario model, not evidence for real BART behavior.',
 paste('Profile:',profile),paste('R:',R.version.string),paste('Time:',format(Sys.time(),'%Y-%m-%d %H:%M:%S'))),
 file.path(root,'00_READ_ME.txt'))
cat('Simulation complete:',normalizePath(root),'\n')
