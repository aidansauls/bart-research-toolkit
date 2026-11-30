# Deterministic tests without private participant data.
source('R/00_common.R')
source('R/17_advanced_methods_v53.R')
cfg<-list(analysis=list(sample_status='testing',enable_inference=FALSE,allow_provisional_tests=TRUE,
        minimum_n=4,confidence_level=.95,primary_alternative='less',
        advanced_methods=list(seed=125,permutation=list(enabled=TRUE,exact_max_n=16,replications=9999),
                              bootstrap=list(enabled=TRUE,replications=200))),
        experiment=list(design=list(type='within')))
d<-c(-4,-2,-2,-1,0,1,1,3)
first<-bart53_within_one(d,'less',cfg,125)
again<-bart53_within_one(d,'less',cfg,125)
stopifnot(identical(first$permutation_p,again$permutation_p),identical(first$boot_ci_lower,again$boot_ci_lower))
stopifnot(isTRUE(all.equal(first$paired_t_p,stats::t.test(d,alternative='less')$p.value,tolerance=1e-12)))
stopifnot(isTRUE(all.equal(first$sign_test_p,stats::binom.test(sum(d>0),sum(d!=0),alternative='less')$p.value)))
stopifnot(first$permutation_draws==2^length(d),first$boot_reps==200L)
cfg$analysis$allow_provisional_tests<-FALSE
held<-bart53_within_one(d,'less',cfg,125)
stopifnot(is.na(held$paired_t_p),is.na(held$permutation_p),is.finite(held$cohens_dz))
cfg$analysis$sample_status<-'research';cfg$analysis$enable_inference<-TRUE
research<-bart53_within_one(d,'less',cfg,125)
stopifnot(is.finite(research$paired_t_p),grepl('research',research$analysis_status))
# For a between-subject design, exact pairing/signed-rank is not reported.
cfg$experiment$design$type<-'between'
independent<-bart53_between_one(c(8,10,12,14),c(4,5,7,9),'two.sided',cfg,129)
stopifnot(is.finite(independent$paired_t_p),is.na(independent$sign_test_p))
cat('v53 advanced inference reproducibility, provisional gate and design adaptation PASS\n')
