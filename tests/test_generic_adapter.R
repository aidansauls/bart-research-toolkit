# A no-private-data test of configurable condition names, thresholds, and scores.
source("R/00_common.R")
source("R/02_scoring.R")
source("R/05_logs.R")
config <- list(
 experiment=list(
   source=list(format="long",id_column="id",long_columns=list(condition="cond",trial="trial",response="choice")),
   design=list(type="within",condition_names=list("blue","yellow"),trials_per_condition=2),
   mechanics=list(response_type="intended",threshold_source="fixed",
     fixed_thresholds=list(blue=list(5,9),yellow=list(7,8)),threshold_triggers_burst=TRUE,
     include_burst_pump_in_actual=TRUE,cents_per_pump=5,burst_payout_cents=0)
 ), analysis=list(contrasts=list(list(name="blue_minus_yellow",treatment="blue",control="yellow")))
)
validate_bart_config(config)
pre <- list(trials=data.frame(
  participant_number=rep("P1",4),condition=c("blue","yellow","blue","yellow"),
  trial=c(1,1,2,2),period=c(1,2,1,2),response=c(3,7,10,2),
  reported_exploded=rep(NA_real_,4),reported_earned_cents=rep(NA_real_,4),
  decision_ms=rep(NA_real_,4)
))
res <- score_balloons(pre,config)
stopifnot(nrow(res$trials)==4,nrow(res$summary)==1)
stopifnot(res$summary$blue_exploded_count==1,res$summary$yellow_exploded_count==1)
stopifnot(res$summary$blue_earned_cents==15,res$summary$yellow_earned_cents==10)
logline <- 'BALLOON_RESULT balloon_id: B01 color_name: BLUE condition_exposure: 1 intended_pumps: 3'
parsed <- parse_balloon_result(logline,'test-uuid','log.txt',config)
stopifnot(identical(parsed$condition,'blue'),
          identical(parsed$trial,'1'),
          identical(parsed$color_name,'BLUE'))
# A different condition name must not accidentally match condition_exposure.
explicit <- parse_balloon_result(
 'BALLOON_RESULT condition_exposure: 1 condition: yellow color_name: YELLOW intended_pumps: 4',
 'test-uuid','log.txt',config)
stopifnot(identical(explicit$condition,'yellow'))
# Generic studies can define condition lookup by color code rather than name.
code_cfg <- config
code_cfg$experiment$source$log_adapter <- list(color_codes=stats::setNames(list('blue'),'7'))
codeonly <- parse_balloon_result(
 'BALLOON_RESULT balloon_id: B01 condition_exposure: 2 color_code: 7 intended_pumps: 4',
 'test-uuid','log.txt',code_cfg)
stopifnot(identical(codeonly$condition,'blue'), identical(codeonly$trial,'2'))
cat("GENERIC ADAPTER REGRESSION PASS (exact condition parsing)\n")
