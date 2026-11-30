# BART methods and concise reporting. Public/generic: condition names come from configs.
# IMPORTANT: A DGP stress test is not validation of real-world participant behavior.
source('R/00_common.R')

bart51_methods_config <- function(profile) {
  p <- file.path(profile,'methods.yml')
  if(!file.exists(p)) return(list(enabled=FALSE))
  yaml::read_yaml(p)
}
bart51_reports_config <- function(profile) {
  p <- file.path(profile,'reporting.yml')
  if(!file.exists(p)) return(list(enabled=TRUE))
  yaml::read_yaml(p)
}
bart51_clean_sheets <- function(x) {
  out <- Filter(function(d) is.data.frame(d) && nrow(d)>0L && ncol(d)>0L, x)
  if(length(out)) names(out) <- substr(gsub('[^A-Za-z0-9_]','_',names(out)),1L,31L)
  out
}
bart51_workbook <- function(root,stem,sheets) {
  sheets<-bart51_clean_sheets(sheets)
  if(!length(sheets)) return(invisible(NULL))
  set_dir(root)
  target<-file.path(root,paste0(stem,'.xlsx'))
  writexl::write_xlsx(sheets,target)
  # Exactly one matching CSV for opening sheet, and one named CSV per other sheet.
  write_csv(sheets[[1]],file.path(root,paste0(stem,'.csv')))
  details<-file.path(root,'Detail_Tables');set_dir(details)
  for(nm in names(sheets))write_csv(sheets[[nm]],file.path(details,paste0(stem,'__',nm,'.csv')))
  invisible(target)
}
bart51_check <- function(label,numerator,denominator,detail,critical=FALSE) {
  status<-if(!is.finite(denominator)||denominator==0L)'not_applicable' else if(numerator==0)'pass' else if(critical)'FAIL' else 'review'
  data.frame(check=label,issues=as.numeric(numerator),cases_checked=as.numeric(denominator),status=status,meaning=detail,stringsAsFactors=FALSE)
}
bart51_mechanical_checks <- function(score,cfg) {
  d<-score$trials;m<-cfg$experiment$mechanics
  if(!nrow(d))return(bart51_check('No scored trials',1,1,'Missing scored trial data',TRUE))
  rows<-list()
  add<-function(label,bad,eligible,detail,critical=FALSE) {
    rows[[length(rows)+1L]]<<-bart51_check(label,sum(bad,na.rm=TRUE),sum(eligible,na.rm=TRUE),detail,critical)
  }
  elig<-is.finite(d$response)
  add('Response within configured limits',elig&(d$response<as_num(cfg$experiment$design$min_target)|d$response>as_num(cfg$experiment$design$max_target)),elig,'Response must fall inside allowed targets',TRUE)
  valid_period<-is.finite(d$period)
  add('Unique condition trial within participant',duplicated(d[,c('participant_number','condition','trial')]),rep(TRUE,nrow(d)),'Each participant/condition/trial appears at most once',TRUE)
  if(m$response_type=='intended' && m$threshold_source!='none' && truth(m$threshold_triggers_burst)) {
    expect_burst<-as.numeric(d$response>=d$threshold)
    eligible<-is.finite(d$response)&is.finite(d$threshold)&is.finite(d$exploded)
    add('Burst rule',eligible&(d$exploded!=expect_burst),eligible,'Expected burst if selected pumps reach threshold',TRUE)
    expected_actual<-pmin(d$response,d$threshold) - (if(!truth(m$include_burst_pump_in_actual)) expect_burst else 0)
    elig_actual<-eligible&is.finite(d$actual_pumps)
    add('Actual pumps',elig_actual&(abs(d$actual_pumps-expected_actual)>1e-8),elig_actual,'Actual pumps must follow configured bursting convention',TRUE)
    expected_earned<-ifelse(expect_burst==1,as_num(m$burst_payout_cents),expected_actual*as_num(m$cents_per_pump))
    elig_payout<-eligible&is.finite(d$earned_cents)
    add('Earnings versus rules',elig_payout&(abs(d$earned_cents-expected_earned)>1e-7),elig_payout,'Checks recorded or reconstructed cents independently against expected payout',TRUE)
  } else {
    rows[[length(rows)+1L]]<-bart51_check('Deterministic threshold oracle',0,0,'Not applicable: no intended-pump threshold model available')
  }
  bank<-ave(d$earned_cents,d$participant_number,FUN=function(x)cumsum(x))
  eligible<-is.finite(bank)&is.finite(d$bank_after_cents)
  add('Running-bank reconciliation',eligible&abs(bank-d$bank_after_cents)>1e-7,eligible,'Cumulative earnings in exposure order',TRUE)
  result<-do.call(rbind,rows);rownames(result)<-NULL;result
}
bart51_order_balance <- function(a,cfg) {
  col<-if('assigned_group'%in%names(a))'assigned_group' else NULL
  if(is.null(col))return(data.frame())
  g<-as.character(a[[col]]);tab<-table(g[!is.na(g)&nzchar(g)])
  if(!length(tab))return(data.frame())
  data.frame(order=names(tab),n=as.integer(tab),share=as.integer(tab)/sum(tab),
    imbalance_from_equal=as.integer(tab)-sum(tab)/length(tab),
    stringsAsFactors=FALSE)
}
bart51_influence <- function(a,cfg) {
  if(cfg$experiment$design$type!='within' || nrow(a)<4L)return(data.frame())
  rows<-list()
  for(ct in cfg$analysis$contrasts)for(out in cfg$analysis$outcomes) {
    left<-paste0(ct$treatment,'_',out$name);right<-paste0(ct$control,'_',out$name)
    if(!all(c(left,right)%in%names(a)))next
    dif<-as_num(a[[left]])-as_num(a[[right]])
    inds<-which(is.finite(dif));if(length(inds)<4L)next
    complete_mean<-mean(dif[inds]);complete_sd<-stats::sd(dif[inds]);n<-length(inds)
    for(i in inds){z<-dif[setdiff(inds,i)];sdz<-stats::sd(z)
      rows[[length(rows)+1L]]<-data.frame(contrast=ct$name,outcome=out$name,
        omitted_participant_number=as.character(a$participant_number[i]),n_original=n,n_remaining=length(z),
        full_mean_difference=complete_mean,leave_one_out_mean_difference=mean(z),
        change_in_estimate=mean(z)-complete_mean,
        full_cohen_dz=if(is.finite(complete_sd)&&complete_sd>0)complete_mean/complete_sd else NA_real_,
        leave_one_out_cohen_dz=if(is.finite(sdz)&&sdz>0)mean(z)/sdz else NA_real_,
        direction_changed=sign(mean(z))!=sign(complete_mean),stringsAsFactors=FALSE)
    }
  }
  if(length(rows))do.call(rbind,rows)else data.frame()
}
bart51_influence_summary <- function(d) {
  if(!nrow(d))return(data.frame())
  do.call(rbind,lapply(split(d,paste(d$contrast,d$outcome,sep='__')),function(z)
    data.frame(contrast=z$contrast[1],outcome=z$outcome[1],n_original=z$n_original[1],
      mean_difference=z$full_mean_difference[1],min_after_one_exclusion=min(z$leave_one_out_mean_difference),
      max_after_one_exclusion=max(z$leave_one_out_mean_difference),
      maximum_absolute_change=max(abs(z$change_in_estimate)),
      n_exclusions_reversing_direction=sum(z$direction_changed),stringsAsFactors=FALSE)))
}

bart51_robust_estimands <- function(a,cfg) {
  if(cfg$experiment$design$type!='within')return(data.frame())
  rows<-list()
  for(ct in cfg$analysis$contrasts)for(out in cfg$analysis$outcomes) {
    c1<-paste0(ct$treatment,'_',out$name);c2<-paste0(ct$control,'_',out$name)
    if(!all(c(c1,c2)%in%names(a)))next
    d<-as_num(a[[c1]])-as_num(a[[c2]]);d<-d[is.finite(d)]
    if(!length(d))next
    rows[[length(rows)+1L]]<-data.frame(contrast=ct$name,outcome=out$name,n=length(d),
      mean_difference=mean(d),median_difference=stats::median(d),
      trimmed_mean_20pct=mean(d,trim=0.2),
      number_negative=sum(d<0),number_zero=sum(d==0),number_positive=sum(d>0),
      mean_vs_median_discrepancy=mean(d)-stats::median(d),
      stringsAsFactors=FALSE)
  }
  if(length(rows))do.call(rbind,rows)else data.frame()
}
bart51_boundary_cases <- function(cfg) {
  m<-cfg$experiment$mechanics
  if(m$response_type!='intended' || m$threshold_source!='fixed' || !truth(m$threshold_triggers_burst))return(data.frame())
  vals<-m$fixed_thresholds
  if(is.list(vals) && !is.null(names(vals)) && any(nzchar(names(vals)))) vals<-vals[[1]]
  vals<-as_num(unlist(vals));vals<-unique(vals[is.finite(vals)])
  low<-as_num(cfg$experiment$design$min_target); high<-as_num(cfg$experiment$design$max_target)
  cases<-list();for(th in vals){for(target in unique(pmax(low,pmin(high,c(low,th-1,th,th+1,high))))){
    burst<-as.integer(target>=th)
    actual<-min(target,th)-if(!truth(m$include_burst_pump_in_actual))burst else 0
    earned<-if(burst)as_num(m$burst_payout_cents) else actual*as_num(m$cents_per_pump)
    cases[[length(cases)+1L]]<-data.frame(threshold=th,intended_pumps=target,expected_burst=burst,
      expected_actual_pumps=actual,expected_earned_cents=earned,
      case_type=if(target<th)'safe'else'burst',stringsAsFactors=FALSE)
  }}
  if(length(cases))do.call(rbind,cases)else data.frame()
}
bart51_wilson <- function(success,n,level=0.95) {
  if(n<1)return(c(NA_real_,NA_real_))
  z<-stats::qnorm((1+level)/2);p<-success/n;den<-1+z*z/n
  mid<-(p+z*z/(2*n))/den; half<-z*sqrt(p*(1-p)/n+z*z/(4*n*n))/den
  pmax(0,pmin(1,c(mid-half,mid+half)))
}
# Always retain the n-participant by trials-per-condition matrix.
# Scalar-first pmin()/pmax() can silently strip dimensions in base R,
# making rowMeans() fail before the methods workbook can be written.
bart51_bound_trials <- function(x, lower, upper) {
  if (!is.matrix(x) || !is.numeric(x) || length(dim(x)) != 2L ||
      any(dim(x) < 1L)) {
    stop('Simulation scoring requires a nonempty numeric trial matrix')
  }
  if (length(lower) != 1L || length(upper) != 1L ||
      !is.finite(lower) || !is.finite(upper) || lower >= upper) {
    stop('Invalid simulation decision bounds')
  }
  # Elementwise mutation preserves dim even for 1 x 1 matrices.
  bounded <- round(x)
  bounded[bounded < lower] <- lower
  bounded[bounded > upper] <- upper
  if (!identical(dim(bounded), dim(x))) {
    stop('Internal simulation error: trial matrix dimensions changed')
  }
  bounded
}

bart51_simulate_once <- function(n,effect,cfg,simcfg) {
  # Trial-level parametric DGP, with participant heterogeneity and shared baseline.
  # It is NOT inferred from the test cohort and is not an empirical fit.
  n<-as.integer(n);design<-cfg$experiment$design$type
  m<-simcfg$model;trial_count<-as.integer(cfg$experiment$design$trials_per_condition)
  mu<-as.numeric(m$baseline_mean %||% 28)
  sd_person<-as.numeric(m$between_person_sd %||% 9)
  sd_trial<-as.numeric(m$trial_noise_sd %||% 14)
  sd_effect<-as.numeric(m$condition_effect_sd %||% 4)
  rho<-as.numeric(m$trial_ar1 %||% 0)
  if(!is.finite(n) || n < 2L || !is.finite(trial_count) || trial_count < 1L)
    stop('Simulation n must be at least 2 and trials_per_condition at least 1')
  if(any(!is.finite(c(mu,sd_person,sd_trial,sd_effect))) ||
     any(c(sd_person,sd_trial,sd_effect) < 0))
    stop('Simulation baseline and SD parameters must be finite; SDs must be nonnegative')
  if(!is.finite(rho)||abs(rho)>=1)stop('methods simulation trial_ar1 must satisfy abs(rho)<1')
  low<-as.numeric(cfg$experiment$design$min_target %||% 1)
  high<-as.numeric(cfg$experiment$design$max_target %||% 128)
  if(!is.finite(low)||!is.finite(high)||low>=high)stop('Invalid simulation pump bounds')
  baseline<-stats::rnorm(n,mu,sd_person)
  heterogeneity<-stats::rnorm(n,0,sd_effect)
  add_noise<-function() {
    z<-matrix(stats::rnorm(n*trial_count,0,sd_trial),nrow=n,ncol=trial_count)
    if(rho!=0 && trial_count>1) {
      for(k in 2:trial_count) z[,k]<-rho*z[,k-1]+sqrt(1-rho^2)*z[,k]
    }
    z
  }
  e1<-add_noise()
  if(design=='between'){
    grp<-sample(rep(0:1,length.out=n))
    # Generate and bound EACH trial before forming the participant-level average.
    outcomes<-rowMeans(bart51_bound_trials(matrix(baseline+grp*(effect+heterogeneity),n,trial_count)+e1,low,high))
    x<-outcomes[grp==1];y<-outcomes[grp==0]
    d_hat<-mean(x)-mean(y)
    tt<-if(length(x)>1&&length(y)>1)tryCatch(stats::t.test(x,y,alternative=simcfg$alternative %||% 'less'),error=function(e)NULL)else NULL
    ci<-if(length(x)>1&&length(y)>1)tryCatch(stats::t.test(x,y,alternative='two.sided')$conf.int,error=function(e)c(NA_real_,NA_real_)) else c(NA_real_,NA_real_)
  } else {
    # Generate one participant-level condition mean from all trials; share person baseline.
    # Rounding at the individual balloon level retains genuine integer choices.
    base_noise<-add_noise();treatment_noise<-add_noise()
    control<-rowMeans(bart51_bound_trials(matrix(baseline,n,trial_count)+base_noise,low,high))
    intervention<-rowMeans(bart51_bound_trials(matrix(baseline+effect+heterogeneity,n,trial_count)+treatment_noise,low,high))
    x<-intervention;y<-control;d_hat<-mean(x-y)
    tt<-tryCatch(stats::t.test(x,y,paired=TRUE,alternative=simcfg$alternative %||% 'less'),error=function(e)NULL)
    ci<-tryCatch(stats::t.test(x,y,paired=TRUE,alternative='two.sided')$conf.int,error=function(e)c(NA_real_,NA_real_))
  }
  list(estimate=d_hat,p=if(is.null(tt))NA_real_ else unname(tt$p.value),ci=as.numeric(ci))
}
bart51_mc <- function(cfg,methods) {
  sim<-methods$simulation %||% list()
  if(!truth(sim$enabled %||% FALSE))return(list(summary=data.frame(),assumptions=data.frame()))
  if(!length(cfg$analysis$contrasts))stop('Cannot simulate without configured contrast')
  if(!cfg$experiment$mechanics$response_type %in% c('actual','intended'))stop('Unknown response type')
  set.seed(as.integer(sim$seed %||% 827165L))
  reps<-as.integer(sim$replicates %||% 500L)
  if(!is.finite(reps)||reps<100L||reps>100000L)stop('simulation.replicates must be 100..100000')
  sample_sizes<-as.integer(unlist(sim$sample_sizes %||% c(20L,40L,80L)))
  effects<-as.numeric(unlist(sim$effects %||% c(0,-2,-4)))
  if(!length(sample_sizes)||any(!is.finite(sample_sizes))||any(sample_sizes<6L)||any(sample_sizes>100000L))stop('Invalid simulation.sample_sizes')
  if(!any(effects==0)) effects<-c(0,effects)
  if(any(!is.finite(effects)))stop('Invalid simulation.effects')
  limit<-as.numeric(sim$max_total_draws %||% 300000000)
  estimated_work<-reps*sum(sample_sizes)*length(effects)*as.integer(cfg$experiment$design$trials_per_condition)*2
  if(estimated_work>limit) stop('Simulation size exceeds max_total_draws safety limit; reduce replicates or sample sizes')
  alpha<-as.numeric(sim$alpha %||% 0.05)
  if(!is.finite(alpha)||alpha<=0||alpha>=1)stop('Invalid simulation alpha')
  rows<-list()
  for(n in sample_sizes)for(delta in effects){
    samples<-lapply(seq_len(reps),function(i)bart51_simulate_once(n,delta,cfg,sim))
    est<-vapply(samples,function(z)z$estimate,numeric(1));p<-vapply(samples,function(z)z$p,numeric(1))
    ci<-do.call(rbind,lapply(samples,function(z)z$ci))
    valid<-is.finite(p); n_valid<-sum(valid)
    detected<-sum(p[valid]<alpha)
    # Covers the LATENT DGP shift. When bounded/rounded, this differs slightly
    # from the marginal observed effect; report as a diagnostic, not CI validity.
    coverage<-mean(ci[,1]<=delta & ci[,2]>=delta,na.rm=TRUE)
    wil<-bart51_wilson(detected,n_valid)
    rows[[length(rows)+1L]]<-data.frame(design=cfg$experiment$design$type,n_participants=n,assumed_latent_effect=delta,
      replicates_requested=reps,replicates_valid=n_valid,alpha=alpha,
      rejection_rate=if(n_valid)detected/n_valid else NA_real_,
      mc_se=if(n_valid) sqrt((detected/n_valid)*(1-detected/n_valid)/n_valid) else NA_real_,
      rejection_ci_lower=wil[1],rejection_ci_upper=wil[2],
      estimate_mean=mean(est,na.rm=TRUE),bias_vs_latent_shift=mean(est,na.rm=TRUE)-delta,
      rmse_vs_latent_shift=sqrt(mean((est-delta)^2,na.rm=TRUE)),
      ci_coverage_vs_latent_shift=coverage,
      interpretation=if(delta==0)'NULL CALIBRATION: proportion p < alpha' else 'SCENARIO POWER: assumption-dependent',
      status=if(n_valid<reps)'some_nonestimable'else if(delta==0 && abs(detected/n_valid-alpha)>3*sqrt(alpha*(1-alpha)/n_valid)+0.02)'null_calibration_review'else 'simulation_completed',
      stringsAsFactors=FALSE)
  }
  assumptions<-data.frame(setting=c('replicates','seed','participants_n','latent_effects','analysis_design','response_model','baseline_mean','between_person_sd','trial_noise_sd','condition_effect_sd','trial_ar1','decision_bounds','hypothesis_alternative','coverage_target','interpretation'),
   value=c(as.character(reps),as.character(sim$seed %||% 827165L),paste(sample_sizes,collapse=', '),paste(effects,collapse=', '),cfg$experiment$design$type,
   paste('Normal participant + trial variation, rounded and bounded;',cfg$experiment$mechanics$response_type,'observed decision scale'),
   as.character(sim$model$baseline_mean %||% 28),as.character(sim$model$between_person_sd %||% 9),as.character(sim$model$trial_noise_sd %||% 14),as.character(sim$model$condition_effect_sd %||% 4),as.character(sim$model$trial_ar1 %||% 0),paste(cfg$experiment$design$min_target,'to',cfg$experiment$design$max_target),as.character(sim$alternative %||% 'less'),
   'latent scenario effect (bounded observed estimand can differ)','NOT empirical evidence; cannot validate behavior without real data'),stringsAsFactors=FALSE)
  list(summary=do.call(rbind,rows),assumptions=assumptions)
}
bart51_methods_figures <- function(mc, root, methods) {
  if(!nrow(mc$summary) || !truth(methods$simulation$generate_figures %||% TRUE))return(invisible(NULL))
  folder<-file.path(root,'Methods_Figures');set_dir(folder)
  d<-mc$summary
  draw<-function(path, code) {
    grDevices::png(path,width=2400,height=1700,res=300,bg='white')
    old<-graphics::par(no.readonly=TRUE)
    on.exit({graphics::par(old);grDevices::dev.off()},add=TRUE)
    graphics::par(mar=c(4.6,5,1.0,1.0),cex=0.9)
    force(code)
  }
  nul<-d[d$assumed_latent_effect==0 & is.finite(d$rejection_rate),,drop=FALSE]
  if(nrow(nul))draw(file.path(folder,'Null_Rejection_Rate_Calibration.png'),{
    graphics::plot(nul$n_participants,nul$rejection_rate,type='b',pch=16,col='#276C91',
       xlab='Total participants',ylab='Monte Carlo rejection rate',
       ylim=c(0,max(0.12,nul$rejection_ci_upper,na.rm=TRUE)))
    graphics::segments(nul$n_participants,nul$rejection_ci_lower,nul$n_participants,nul$rejection_ci_upper,col='#276C91')
    graphics::abline(h=nul$alpha[1],lty=2,col='#555555')
  })
  pow<-d[d$assumed_latent_effect!=0 & is.finite(d$rejection_rate),,drop=FALSE]
  if(nrow(pow))draw(file.path(folder,'Power_By_Sample_Size_And_Assumed_Effect.png'),{
    effects<-sort(unique(pow$assumed_latent_effect));colors<-grDevices::hcl.colors(length(effects),'Dark 3')
    graphics::plot(range(pow$n_participants),c(0,1),type='n',
       xlab='Total participants',ylab='Estimated scenario power')
    for(j in seq_along(effects)){
      g<-pow[pow$assumed_latent_effect==effects[j],,drop=FALSE]
      g<-g[order(g$n_participants),,drop=FALSE]
      graphics::lines(g$n_participants,g$rejection_rate,type='b',lwd=2,pch=15+j,col=colors[j])
    }
    graphics::legend('bottomright',legend=paste('Shift',effects,'pumps'),col=colors,
       pch=15+seq_along(effects),lty=1,bty='n',cex=0.8)
    graphics::abline(h=0.8,lty=3,col='#777777')
  })
  invisible(folder)
}
bart51_power_thresholds <- function(sim, desired=0.80) {
  if(!is.data.frame(sim) || !nrow(sim))return(data.frame())
  vals<-sort(unique(sim$assumed_latent_effect[is.finite(sim$assumed_latent_effect) & sim$assumed_latent_effect!=0]))
  if(!length(vals))return(data.frame())
  rows<-lapply(vals,function(eff){
    z<-sim[sim$assumed_latent_effect==eff & is.finite(sim$rejection_rate),,drop=FALSE]
    good<-z[z$rejection_rate>=desired,,drop=FALSE]
    data.frame(assumed_latent_effect=eff,target_power=desired,
      first_grid_n_reaching_target=if(nrow(good))min(good$n_participants) else NA_integer_,
      maximum_tested_n=if(nrow(z))max(z$n_participants) else NA_integer_,
      maximum_observed_power=if(nrow(z))max(z$rejection_rate) else NA_real_,
      status=if(nrow(good))'scenario_grid_estimate_not_exact_required_n'else 'not_reached_within_grid',
      stringsAsFactors=FALSE)
  })
  do.call(rbind,rows)
}
bart51_method_dictionary <- function() data.frame(
  method=c('Mean score','Sample variance','Paired difference','Cohen dz','Monte Carlo rejection','Monte Carlo SE','Wilson interval','Monte Carlo bias','Monte Carlo RMSE','CI coverage','Leave-one-out','Experiment design balance'),
  formula=c('sum(x)/n','sum((x-mean(x))^2)/(n-1)','treatment_i-control_i','mean(diff)/sd(diff)','count(p<alpha)/valid_replicates','sqrt(phat*(1-phat)/R)','Wilson binomial interval using z(0.975)','mean(estimated_effect)-assumed_latent_effect','sqrt(mean((estimate-assumed_latent_effect)^2))','mean(lower<=latent_effect & upper>=latent_effect)','recompute mean difference after removing each individual','n and proportion per assigned order'),
  caveat=c('Participant is the unit for mean BART outcomes','undefined for n < 2','only for paired designs','undefined if sd(diff)=0','simulation, not observed study p-value','not variability across participants','uncertainty in simulation rejection rate','bounded choice scale may shift the estimand','compares observed bounded results with latent shift','descriptive diagnostic when latent shift is not observed-scale estimand','sensitivity, not automatic participant exclusion','descriptive; imbalance alone does not establish bad randomization'),stringsAsFactors=FALSE)

bart51_publish <- function(dest,base,cfg,reporting,analysis_parts,methods_parts) {
 if(!truth(reporting$enabled %||% TRUE))return(invisible(NULL))
 root<-file.path(dest,'00_OPEN_RESULTS');set_dir(root)
 figpath<-file.path(dest,'figures')
 experiment<-list(Overall=analysis_parts$overall,
    By_Assigned_Order=analysis_parts$order,
    Outcome_Correlations=analysis_parts$correlations,
    Regression_Models=analysis_parts$regressions)
 demographics<-list(Counts=analysis_parts$counts,Age_Bands=analysis_parts$age_bands,
    Condition_Effects_By_Demographic=analysis_parts$effects,
    Other_Subgroup_Outcomes=analysis_parts$subgroups,
    Demographic_Associations=analysis_parts$associations,
    Age_Associations=analysis_parts$age_correlations)
 bart51_workbook(root,'01_Experiment_Results',experiment)
 bart51_workbook(root,'02_Demographic_Results',demographics)
 if(length(methods_parts))bart51_workbook(root,'03_Methods_And_Sensitivity',methods_parts)
 files<-list.files(figpath,pattern='\\.png$',recursive=TRUE,full.names=TRUE)
 if(length(files)){
    idx<-data.frame(file=sub(paste0('^',normalizePath(dest,winslash='/'),'/'),'',normalizePath(files,winslash='/',mustWork=FALSE)),stringsAsFactors=FALSE)
    idx<-idx[!grepl('(^|/)_(previous|legacy)',idx$file),,drop=FALSE]
    if(nrow(idx))bart51_workbook(root,'04_Figure_Index',list(Figures=idx))
 }
 readme<-c('BART REPORTS — OPEN THESE FIRST','',
 '01_Experiment_Results.xlsx — primary/secondary outcome results, assigned-order sensitivity, correlations, regressions.',
 '02_Demographic_Results.xlsx — counts, age bands, exploratory effects and associations.',
 '03_Methods_And_Sensitivity.xlsx — model assumptions, QA checks, leave-one-out results, simulated type I/power.',
 '04_Figure_Index.xlsx — image filenames (if figures exist).',
 'A same-stem .csv mirrors the opening worksheet. Detail_Tables contains named CSVs for EVERY additional sheet.',
 '', 'All previous technical CSVs and workbooks stay in data/, audit/, tables/ and review/ for reproducibility.',
 'Do not interpret test sessions as a research sample. Simulations are assumption-driven, not observed data.',
 'A suppressed p-value does not suppress descriptive effect sizes. Method simulation rejection rates are NOT experimental p-values.',
 paste('Study mode:',cfg$analysis$sample_status %||% 'testing'),
 paste('Inference enabled:', truth(cfg$analysis$enable_inference %||% FALSE) && identical(tolower(cfg$analysis$sample_status %||% 'testing'),'research')))
 write_text(readme,file.path(root,'00_START_HERE.txt'))
 invisible(root)
}

bart51_run_methods <- function(score,analyzed,cfg,methods,flow=NULL) {
  checks<-bart51_mechanical_checks(score,cfg)
  influence<-bart51_influence(analyzed,cfg)
  mc<-bart51_mc(cfg,methods)
  list(QA_Checks=checks,Randomization_Balance=bart51_order_balance(analyzed,cfg),
    Influence_Summary=bart51_influence_summary(influence),
    Influence_Per_Participant=influence,
    Robust_Estimator_Sensitivity=bart51_robust_estimands(analyzed,cfg),
    Synthetic_Boundary_Cases=bart51_boundary_cases(cfg),
    Null_And_Power_Simulation=mc$summary,
    Power_Grid_Thresholds=bart51_power_thresholds(mc$summary),
    Simulation_Assumptions=mc$assumptions,Formula_Reference=bart51_method_dictionary())
}
