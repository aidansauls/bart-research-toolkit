source('R/00_common.R')
source('R/16_readable_results_v52.R')
sample <- data.frame(stratum='All participants',participants_in_stratum=4,
 outcome='intended_mean',treatment='red',control='gray',n_paired=4,
 treatment_mean=10.125,control_mean=11.375,mean_difference=-1.25,
 sd_difference=2,se_difference=1,effect_size=-0.625,effect_size_type='Cohen dz',
 period1_mean=9,period2_mean=12,period2_minus_period1_mean=3,
 test_status='descriptive_testing_mode_p_suppressed',stringsAsFactors=FALSE)
readable <- bart52_main(sample,list())
stopifnot(nrow(readable)==1,
 isTRUE(all.equal(readable[['A − B difference']][1],-1.25)),
 isTRUE(all.equal(readable[['Effect size']][1],-0.625)),
 !('p value' %in% names(readable)),
 all(c('Condition A mean','Condition B mean','SD of individual differences') %in% names(readable)))
# Custom profile labels must override defaults.
custom <- bart52_outcome_label('intended_mean',list(outcome_labels=list(intended_mean='Chosen target pumps')))
stopifnot(identical(custom,'Chosen Target Pumps'))
message('PASS: v52 reporting smoke checks')
