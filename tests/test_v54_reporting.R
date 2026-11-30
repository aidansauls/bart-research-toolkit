# Synthetic, no-private-data quick test of v54 report shapes.
source('R/00_common.R')
source('R/18_clear_reports_v54.R')
primary <- data.frame(check.names=FALSE,
 'Outcome'=c('Intended pumps','Earnings'),
 'Participants (N)'=c(12,12),
 'Condition A'=c('Blue','Blue'),
 'Condition A mean'=c(12,5),
 'Condition B'=c('Yellow','Yellow'),
 'Condition B mean'=c(10,6),
 'Difference: A minus B'=c(2,-1),
 'Effect size'=c(.4,-.2),
 't statistic'=c(1.1,-.7),
 'Degrees of freedom'=c(11,11),
 'p value'=c(.12,.50),
 'Secondary p (Holm)'=c(NA,.50),
 'CI lower'=c(-Inf,-3),
 'CI upper'=c(4,1))
advanced <- data.frame(stratum=c('Overall','Overall'),
   family=c('Primary','Secondary'),outcome=c('intended_mean','earned_dollars'),
   alternative=c('greater','two.sided'))
d <- bart54_main(primary,advanced)
stopifnot(nrow(d)==2,ncol(d)<=16,identical(names(d)[2],'Measure'),
          all(c('p value','Cohen dz / d','CI definition') %in% names(d)),
          is.na(d[['CI lower']][1]),d[['CI upper']][1]==4,
          d[['CI definition']][1]=='One-sided bound',
          d[['Hypothesis']][1]=='Primary')
g <- bart54_demog(data.frame(check.names=FALSE,'BART outcome'=c('Intended pumps','Earnings'),
         'Demographic'=c('Age group','Age group'),'Response category'=c('18-24','18-24'),
         'Subgroup N'=c(2,2),'With both conditions (N)'=c(2,2)),
         c('Intended pumps','Earnings'),TRUE,small_n=3L)
stopifnot(nrow(g)==1,grepl('Small subgroup',g$Interpretation[1]))
cat('v54 concise analysis-view checks PASS\n')
