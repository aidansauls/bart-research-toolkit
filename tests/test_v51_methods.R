source('R/15_methods_v51.R')
source('R/02_scoring.R')
cfg<-read_profile('tests/fixtures/compatibility_paired/profile')
profile<-bart51_methods_config('tests/fixtures/compatibility_paired/profile')
profile$simulation$enabled<-TRUE
profile$simulation$seed<-17L
profile$simulation$replicates<-120L
profile$simulation$sample_sizes<-c(12L)
profile$simulation$effects<-c(0,-2)
q1<-bart51_mc(cfg,profile);q2<-bart51_mc(cfg,profile)
stopifnot(nrow(q1$summary)==2L,identical(q1$summary,q2$summary),
          all(q1$summary$rejection_rate>=0&q1$summary$rejection_rate<=1),
          all(q1$summary$replicates_valid>0),
          all(q1$summary$rejection_ci_lower<=q1$summary$rejection_rate),
          all(q1$summary$rejection_ci_upper>=q1$summary$rejection_rate))
# The estimator and uncertainty calculations are independent of research-mode p-values.
d<-data.frame(participant_number=sprintf('p%02d',1:6),red_intended_mean=c(10,11,12,13,14,15),
  gray_intended_mean=c(11,12,13,14,15,17),stringsAsFactors=FALSE)
loo<-bart51_influence(d,cfg)
stopifnot(nrow(loo)==6L,all(loo$n_remaining==5L),nrow(bart51_influence_summary(loo))==1L)
# Scoring invariant: test clean burst AND non-burst observations against the
# FIXED thresholds configured in experiment.yml. A threshold supplied in the
# trial input is deliberately NOT authoritative for threshold_source='fixed'.
# Old fixture incorrectly claimed response=4 burst at threshold=3, while the
# configured threshold for balloon 1 is read from the profile; the oracle correctly flagged it.
thresholds<-as_num(unlist(cfg$experiment$mechanics$fixed_thresholds))
max_target<-as_num(cfg$experiment$design$max_target)
stopifnot(cfg$experiment$mechanics$threshold_source=='fixed',
          length(thresholds)>=2L, is.finite(thresholds[1]),
          is.finite(thresholds[2]),thresholds[1]>=1,
          thresholds[1]<=max_target,thresholds[2]>1)
nonburst_target<-min(4,thresholds[2]-1)
cents_per_pump<-as_num(cfg$experiment$mechanics$cents_per_pump)
burst_payout<-as_num(cfg$experiment$mechanics$burst_payout_cents)
pre<-list(trials=data.frame(
  participant_number=c('p1','p1'),condition=c('red','red'),
  trial=c(1,2),period=c(1,1),
  response=c(thresholds[1],nonburst_target),
  threshold=c(thresholds[1],thresholds[2]),
  reported_exploded=c(1,0),
  reported_earned_cents=c(burst_payout,nonburst_target*cents_per_pump),
  decision_ms=c(100,110),stringsAsFactors=FALSE))
sc<-score_balloons(pre,cfg)
stopifnot(identical(as.numeric(sc$trials$threshold),as.numeric(thresholds[1:2])))
checks<-bart51_mechanical_checks(sc,cfg)
stopifnot(!any(checks$status=='FAIL'))
# Changing recorded/scored earnings must be caught by the INDEPENDENT payout
# oracle, not merely by the separate running-bank reconciliation.
bad_payout<-sc
bad_payout$trials$earned_cents[2]<-999
checks_bad<-bart51_mechanical_checks(bad_payout,cfg)
stopifnot(any(checks_bad$check=='Earnings versus rules' & checks_bad$status=='FAIL'))
# Changing the burst indicator must also fail the explicit threshold oracle.
bad_burst<-sc
bad_burst$trials$exploded[1]<-0
checks_burst<-bart51_mechanical_checks(bad_burst,cfg)
stopifnot(any(checks_burst$check=='Burst rule' & checks_burst$status=='FAIL'))
cat('v51 methods simulation determinism, fixed-threshold scoring and independent oracles PASS.\n')

# v51.1 regression: bounding must keep matrix dimensions for ALL shapes,
# including a one-participant/one-trial shape (without running t-tests).
matrix_cases<-list(
  matrix(c(-5,1.4,2.5,200),nrow=2,ncol=2),
  matrix(c(-5,128,200),nrow=1,ncol=3),
  matrix(c(-5,2,200),nrow=3,ncol=1),
  matrix(11.3,nrow=1,ncol=1)
)
for(mm in matrix_cases){
  bounded<-bart51_bound_trials(mm,1,128)
  stopifnot(is.matrix(bounded),identical(dim(bounded),dim(mm)),
            all(is.finite(bounded)),all(bounded>=1),all(bounded<=128),
            length(rowMeans(bounded))==nrow(mm))
}
stopifnot(identical(bart51_bound_trials(matrix(c(-3,3.6,140),nrow=1),1,128),
                    matrix(c(1,4,128),nrow=1)))

# Exercise both designs via the SAME simulator that previously crashed.
set.seed(123)
w_once<-bart51_simulate_once(13L,-2,cfg,profile$simulation)
stopifnot(is.finite(w_once$estimate),length(w_once$ci)==2L,
          is.finite(w_once$p))
between_cfg<-cfg
between_cfg$experiment$design$type<-'between'
set.seed(123)
b_once<-bart51_simulate_once(13L,-2,between_cfg,profile$simulation)
stopifnot(is.finite(b_once$estimate),length(b_once$ci)==2L,
          is.finite(b_once$p))
# A legal one-trial config cannot lose dimensions, either.
one_trial_cfg<-cfg
one_trial_cfg$experiment$design$trials_per_condition<-1L
set.seed(321)
one_trial<-bart51_simulate_once(13L,-2,one_trial_cfg,profile$simulation)
stopifnot(is.finite(one_trial$estimate),length(one_trial$ci)==2L)
# A between-subject grid must complete under the full MC function.
small_sim<-profile
small_sim$simulation$replicates<-100L
small_sim$simulation$sample_sizes<-c(13L)
small_sim$simulation$effects<-c(0,-2)
between_grid<-bart51_mc(between_cfg,small_sim)
stopifnot(nrow(between_grid$summary)==2L,
          all(between_grid$summary$replicates_valid > 0L))
cat('v51.1 matrix-preservation + within/between + one-trial simulation checks PASS.\n')
