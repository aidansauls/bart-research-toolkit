# Config-driven demographic descriptive analysis. Never treats categorical codes as numbers.
# Units are PARTICIPANTS. All testing-mode associations are descriptive (no p-values).
source("R/00_common.R")

bart_demo_cfg <- function(cfg) cfg$analysis$demographics %||% list()
bart_demo_fields <- function(a,cfg) {
  opts <- bart_demo_cfg(cfg)
  f <- as.character(unlist(opts$fields %||% names(cfg$survey$fields)))
  f <- unique(f[f %in% names(a)])
  if (truth(opts$include_assigned_group %||% TRUE) && "assigned_group" %in% names(a))
    f <- unique(c("assigned_group",f))
  f
}
bart_demo_age_groups <- function(a,cfg) {
  opts <- bart_demo_cfg(cfg)
  agecol <- as.character(opts$age_column %||% "age")
  if (!(agecol %in% names(a))) return(rep(NA_character_,nrow(a)))
  bounds <- as_num(unlist(opts$age_breaks %||% c(18,25,35,45,55,65,Inf)))
  if(length(bounds)<2 || anyNA(bounds) || is.unsorted(bounds,strictly=TRUE)) stop("analysis.demographics.age_breaks must be increasing numeric boundaries")
  x <- as_num(a[[agecol]])
  labels <- paste0(bounds[-length(bounds)],"-",bounds[-1]-1)
  labels[is.infinite(bounds[-1])] <- paste0(bounds[-length(bounds)][is.infinite(bounds[-1])],"+")
  answer <- as.character(cut(x,breaks=bounds,right=FALSE,labels=labels,include.lowest=TRUE))
  refusal <- tolower(trimws(as.character(a[[agecol]])))=="prefer not to answer"
  answer[!is.na(refusal)&refusal] <- "Prefer not to answer"
  answer
}
bart_demo_categories <- function(a,cfg) {
  f <- bart_demo_fields(a,cfg)
  if(!length(f) || !nrow(a))return(data.frame())
  d <- a[,f,drop=FALSE]
  for(nm in names(d)){
    v<-trimws(as.character(d[[nm]]));v[is.na(v)|v==""]<-"Missing"
    d[[nm]]<-v
  }
  opts<-bart_demo_cfg(cfg)
  if(truth(opts$include_age_groups %||% TRUE) && (opts$age_column %||% "age") %in% names(a)) {
    v<-bart_demo_age_groups(a,cfg);v[is.na(v)|v==""]<-"Missing"
    d$age_group<-v
  }
  d
}
bart_demo_metrics <- function(a,cfg) {
  opts<-bart_demo_cfg(cfg)
  chosen<-as.character(unlist(opts$outcomes %||% character()))
  if(!length(chosen)){
    primary<-Filter(function(z)truth(z$primary),cfg$analysis$outcomes)
    if(length(primary) && length(cfg$analysis$contrasts))
      chosen<-paste0(cfg$analysis$contrasts[[1]]$name,"_",primary[[1]]$name)
  }
  unique(chosen[chosen %in% names(a)])
}
bart_demographic_analysis <- function(a,cfg) {
  empty<-data.frame()
  if(!is.data.frame(a) || !nrow(a))return(list(frequencies=empty,by_group=empty,outcomes=empty,missingness=empty,age_associations=empty))
  categories<-bart_demo_categories(a,cfg)
  if(!ncol(categories))return(list(frequencies=empty,by_group=empty,outcomes=empty,missingness=empty,age_associations=empty))
  n_total<-nrow(a)
  freq<-list();bygroup<-list();outcomes<-list();missing<-list()
  opts<-bart_demo_cfg(cfg);min_cell<-as.integer(opts$small_cell_below_n %||% 3L)
  outcome_vars<-bart_demo_metrics(a,cfg)
  group<-if("assigned_group" %in% names(categories))categories$assigned_group else rep("All participants",n_total)
  for(field in names(categories)) {
    x<-categories[[field]]
    t<-sort(table(x),decreasing=TRUE)
    for(cat in names(t)) {
      i<-which(x==cat)
      freq[[length(freq)+1L]]<-data.frame(variable=field,category=cat,n=length(i),total_n=n_total,percent_of_all=100*length(i)/n_total,stringsAsFactors=FALSE)
      for(metric in outcome_vars) {
        v<-as_num(a[[metric]][i]);v<-v[is.finite(v)]
        outcomes[[length(outcomes)+1L]]<-data.frame(variable=field,category=cat,outcome=metric,n_in_category=length(i),n_with_outcome=length(v),mean=num_mean(v),sd=num_sd(v),median=if(length(v))stats::median(v) else NA_real_,minimum=if(length(v))min(v) else NA_real_,maximum=if(length(v))max(v) else NA_real_,interpretation=if(length(v)<min_cell)"small_cell_descriptive_only" else "descriptive_only",stringsAsFactors=FALSE)
      }
    }
    missing[[length(missing)+1L]]<-data.frame(variable=field,n_total=n_total,n_reported=sum(!x %in% c("Missing","Prefer not to answer")),n_declined=sum(x=="Prefer not to answer"),n_missing=sum(x=="Missing"),percent_reported=100*sum(!x %in% c("Missing","Prefer not to answer"))/n_total,stringsAsFactors=FALSE)
    # For each group, use the group's own denominator. Include zero-count categories.
    if(field!="assigned_group")for(g in unique(group)) {
      subgroup<-which(group==g); ng<-length(subgroup)
      for(cat in unique(x)){
        n<-sum(x[subgroup]==cat)
        bygroup[[length(bygroup)+1L]]<-data.frame(variable=field,category=cat,assigned_group=g,n=n,group_total=ng,percent_within_group=100*n/ng,stringsAsFactors=FALSE)
      }
    }
  }
  combine<-function(z)if(length(z))do.call(rbind,z) else data.frame()
  ages<-data.frame()
  agecol<-as.character(opts$age_column %||% "age")
  if(agecol %in% names(a) && length(outcome_vars)){
    age<-as_num(a[[agecol]]); r<-list()
    for(metric in outcome_vars){y<-as_num(a[[metric]]);keep<-is.finite(age)&is.finite(y)
      n<-sum(keep);ok<-n>=3 && num_sd(age[keep])>0 && num_sd(y[keep])>0
      r[[length(r)+1L]]<-data.frame(predictor=agecol,outcome=metric,n=n,pearson_r=if(ok)stats::cor(age[keep],y[keep],method="pearson") else NA_real_,spearman_rho=if(ok)stats::cor(age[keep],y[keep],method="spearman") else NA_real_,p_value=NA_real_,status=if(ok)"descriptive_no_inference" else "insufficient_n_or_variation",stringsAsFactors=FALSE)
    }
    ages<-combine(r)
  }
  list(frequencies=combine(freq),by_group=combine(bygroup),outcomes=combine(outcomes),missingness=combine(missing),age_associations=ages)
}

# Outcome-centric participant ordering: primary first, then each configured secondary family.
# Companion representations (cents/dollars, rates) remain adjacent.
bart_order_analyzed <- function(a,cfg) {
  if(!is.data.frame(a) || !nrow(a))return(a)
  demo<-unique(c("participant_number","assigned_group",names(cfg$survey$fields),names(cfg$survey$other_fields),names(cfg$processing$keep_additional_fields)))
  primary_order<-as.character(vapply(cfg$analysis$outcomes,function(o)as.character(o$name),character(1)))
  full_metrics<-unique(unlist(lapply(primary_order,function(s) {
    if(s=="earned_dollars")return(c("earned_cents","earned_dollars"))
    if(s=="exploded_count")return(c("exploded_count","explosion_rate"))
    s
  })))
  remaining<-c("intended_median","adjusted_actual_mean","decision_ms_mean")
  all_metrics<-unique(c(full_metrics,remaining))
  conds<-as.character(unlist(cfg$experiment$design$condition_names))
  diffs<-vapply(cfg$analysis$contrasts,function(z)as.character(z$name),character(1))
  prefixes<-unique(c(conds,"period1","period2","overall",diffs,"period2_minus_period1"))
  reordered<-intersect(demo,names(a))
  for(metric in all_metrics) reordered<-c(reordered,intersect(paste0(prefixes,"_",metric),names(a)))
  reordered<-unique(c(reordered,names(a)))
  a[,reordered,drop=FALSE]
}

bart_dictionary <- function(a,cfg) {
  if(!ncol(a))return(data.frame())
  categories<-c("participant_number","assigned_group",names(cfg$survey$fields),names(cfg$survey$other_fields))
  explain<-function(x){
    if(x=="participant_number")return("Study participant identifier (not the PsyToolkit UUID)")
    if(x=="assigned_group")return("Assigned presentation order or between-subject group")
    if(x %in% names(cfg$survey$fields))return(paste("Survey response:",x,"(coded labels; refusals retained)"))
    if(x %in% names(cfg$survey$other_fields))return(paste("Optional free-text survey response:",x))
    if(grepl("_earned_cents$",x))return("Simulated earnings in cents; exact integer cents")
    if(grepl("_earned_dollars$",x))return("Simulated earnings in dollars (cents divided by 100)")
    if(grepl("_exploded_count$",x))return("Number of exploded balloons")
    if(grepl("_explosion_rate$",x))return("Proportion of balloons exploded (0 to 1)")
    if(grepl("_intended_mean$",x))return("Mean target pumps before inflation, pumps per balloon")
    if(grepl("_actual_mean$",x))return("Mean pumps physically completed, pumps per balloon")
    if(grepl("_intended_sd$",x))return("Sample SD of intended pump targets (n-1 denominator), pump units")
    if(grepl("_decision_ms_mean$",x))return("Mean logged decision time in milliseconds; requires event log")
    if(grepl("_intended_median$",x))return("Median intended pump target")
    if(grepl("_adjusted_actual_mean$",x))return("Mean actual pumps excluding burst balloons")
    paste("Computed/retained participant-level field:",x)
  }
  data.frame(column=names(a),role=ifelse(names(a)%in%categories,"identifier_or_demographic","BART_outcome"),meaning=vapply(names(a),explain,character(1)),stringsAsFactors=FALSE)
}
