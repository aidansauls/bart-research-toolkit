source("R/00_common.R")
source("R/01_preprocess.R")
source("R/05_logs.R")
source("R/02_scoring.R")
source("R/04_reporting.R")
local({
  for(profile in c("tests/fixtures/compatibility_paired/profile",file.path("configs/examples",c("fictional_wide","fictional_long","fictional_actual")))) {
    cfg<-read_profile(profile)
    # Enable every figure whose applicability this regression tests, independent of demo preferences.
    cfg$figures_tables$figures$enabled<-c("paired_estimation","bar_mean_se","condition_violin","starting_order","secondary_earned_dollars","secondary_exploded_count","secondary_actual_mean","secondary_intended_sd")
    input<-load_input(cfg$experiment$source$path)
    pre<-run_preprocess(input,cfg);score<-score_balloons(pre,cfg)
    analyzed<-pre$processed
    for(k in setdiff(names(score$summary),"participant_number"))
      analyzed[[k]]<-score$summary[[k]][match(analyzed$participant_number,score$summary$participant_number)]
    a<-cfg$analysis$contrasts[[1]]$treatment;b<-cfg$analysis$contrasts[[1]]$control
    metric<-Filter(function(x)truth(x$primary),cfg$analysis$outcomes)[[1]]$name
    d<-bart_condition_plot_data(score,analyzed,a,b,metric,cfg)
    n<-nrow(analyzed)
    stopifnot(n>0,all(is.finite(d$value)),nrow(d)==(if(cfg$experiment$design$type=="between") n else 2*n))
    for(k in c(a,b)) {
      observed<-score$condition[score$condition$condition==k,,drop=FALSE]
      got<-d[d$condition==k,,drop=FALSE]
      hit<-match(got$participant,observed$participant_number)
      stopifnot(!anyNA(hit),nrow(got)==nrow(observed),!anyDuplicated(got$participant),
        isTRUE(all.equal(got$value,observed[[metric]][hit],check.attributes=FALSE)))
    }
    if(cfg$experiment$design$type=="between") {
      # A genuinely missing exposed outcome must not be silently dropped.
      bad<-analyzed; id<-d$participant[1]; cond<-d$condition[1]
      bad[bad$participant_number==id,paste0(cond,"_",metric)]<-NA_real_
      missing<-bart_condition_plot_data(score,bad,a,b,metric,cfg)
      stopifnot(nrow(missing)==nrow(d),sum(is.na(missing$value))==1L)
      # A finite unexposed cell is a data-integrity error, not a value to hide.
      other<-if(cond==a)b else a
      bad<-analyzed;bad[bad$participant_number==id,paste0(other,"_",metric)]<-1
      stopifnot(inherits(try(bart_condition_plot_data(score,bad,a,b,metric,cfg),silent=TRUE),"try-error"))
    }
    saved<-character(); warnings<-character()
    # Copy the function into this environment so that only this test intercepts
    # save_fig; production functions and output files are not altered.
    save_fig<-function(plot,name,folder,cfg) {
      if(!name %in% unlist(cfg$figures_tables$figures$enabled))return(invisible(NULL))
      saved<<-c(saved,name)
      withCallingHandlers(ggplot2::ggplotGrob(plot),warning=function(w) {
        warnings<<-c(warnings,paste(name,conditionMessage(w)))
      })
      invisible(name)
    }
    f<-make_figures;environment(f)<-environment()
    # Empty trialstats only disables the unrelated trajectory summary plot.
    f(score,analyzed,data.frame(),tempdir(),cfg)
    if(cfg$experiment$design$type=="between") {
      stopifnot(!"starting_order" %in% saved,"condition_violin" %in% saved,
        all(c("secondary_earned_dollars","secondary_exploded_count","secondary_actual_mean") %in% saved))
      stopifnot(("secondary_intended_sd" %in% saved)==(cfg$experiment$mechanics$response_type=="intended"))
      if(length(warnings))stop(paste(warnings,collapse="\n"))
    } else stopifnot("starting_order" %in% saved)
    cat("PLOT EXPOSURE PASS:",profile,"| rendered assets:",paste(saved,collapse=", "),"| warnings:",length(warnings),"\n")
  }
})
