# CLI entry for statistical extension; sources share the same testable functions.
argv<-commandArgs(trailingOnly=TRUE);arg<-function(k,default=NULL){v<-grep(paste0('^--',k,'='),argv,value=TRUE);if(length(v)>1)stop('Duplicate argument: ',k);if(length(v))substring(v,nchar(k)+4)else default}
self<-sub('^--file=','',grep('^--file=',commandArgs(FALSE),value=TRUE)[1]);root<-dirname(normalizePath(self));source(file.path(root,'Statistics.R'));source(file.path(root,'Power.R'));source(file.path(root,'Power-Extended.R'));source(file.path(root,'Report-Quality.R'))
if(!requireNamespace('yaml',quietly=TRUE))stop('Required yaml package missing; run existing setup')
mode<-arg('mode','report');cfgfile<-arg('config');out<-arg('output');if(is.null(cfgfile)||!file.exists(cfgfile)||is.null(out))stop('Supply --config and --output')
if(file.exists(out)||dir.exists(out))stop('Output folder already exists; use a fresh destination')
cfg<-yaml::read_yaml(cfgfile);stage<-paste0(out,'.staging');if(dir.exists(stage))stop('Existing staging directory; inspect previous failure');dir.create(stage,recursive=TRUE)
writeout<-function(x,name)write.csv(x,file.path(stage,name),row.names=FALSE,na='NA',fileEncoding='UTF-8')
finish<-function(){writeLines(c(paste('Mode:',mode),paste('Configuration MD5:',unname(tools::md5sum(cfgfile))),capture.output(sessionInfo())),file.path(stage,'RUN_LOG.txt'));if(!file.rename(stage,out))stop('Could not publish staged output');cat('RESULTS READY:',out,'\n')}
if(mode=='plan'){
 if(is.null(cfg$planning)||identical(cfg$planning$enabled,FALSE)){
  if(!isTRUE(cfg$extended_planning$enabled))stop('No prospective planning section enabled')
  b62_plan_extension(cfg,stage);if(!file.copy(cfgfile,file.path(stage,'Effective_Planning_Config.yml')))stop('Could not snapshot planning configuration');finish();quit(save='no',status=0)
 }
 p<-cfg$planning;stopifnot(!is.null(p));test<-p$test;alpha<-p$alpha;alt<-p$alternative;ratio<-if(is.null(p$allocation_ratio))1 else p$allocation_ratio;fam<-if(is.null(p$bonferroni_family))1 else p$bonferroni_family;stopifnot(fam>=1,fam==floor(fam));alpha_eff<-alpha/fam
 # Paired design optionally derives the difference SD from two marginal SDs and a correlation.
 if(!is.null(p$raw_difference)){
  if(test=='paired_t'){stopifnot(p$sd_treatment>0,p$sd_reference>0,abs(p$correlation)<=1);den<-sqrt(p$sd_treatment^2+p$sd_reference^2-2*p$correlation*p$sd_treatment*p$sd_reference)}else den<-p$population_sd
  stopifnot(is.finite(den),den>0);effects<-p$raw_difference/den
 }else effects<-unlist(p$effects)
 targets<-unlist(p$target_power);ns<-unlist(p$n_grid);stopifnot(length(effects)>0,length(targets)>0,length(ns)>0)
 grid<-do.call(rbind,lapply(effects,function(d)do.call(rbind,lapply(ns,function(n)b61_power(test,n,d,alpha_eff,alt,if(test=='independent_t')max(2,ceiling(n*ratio))else NULL)))))
 grid$nominal_alpha<-alpha;grid$family_size<-fam
 req<-do.call(rbind,lapply(effects,function(d)do.call(rbind,lapply(targets,function(t){r<-b61_required(test,d,t,alpha_eff,alt,ratio);if(is.null(r))return(data.frame(effect=d,target_power=t,n1=NA,n2=NA,total_n=NA,power=NA,recruit_n1=NA,recruit_n2=NA,status='unattainable within search limit or wrong direction'));loss<-if(is.null(p$loss_fraction))0 else p$loss_fraction;stopifnot(loss>=0,loss<1);data.frame(effect=d,target_power=t,n1=r$n1,n2=r$n2,total_n=r$total_n,power=r$power,recruit_n1=ceiling(r$n1/(1-loss)),recruit_n2=if(is.finite(r$n2))ceiling(r$n2/(1-loss))else NA,status='calculated')}))))
 mde<-do.call(rbind,lapply(ns,function(n)do.call(rbind,lapply(targets,function(t)data.frame(n1=n,n2=if(test=='independent_t')max(2,ceiling(n*ratio))else NA,target_power=t,minimum_detectable_standardized_effect=b61_mde(test,n,alpha_eff,t,alt,if(test=='independent_t')max(2,ceiling(n*ratio))else NULL))))))
 writeout(grid,'01_Power_Grid.csv');writeout(req,'02_Required_Sample_Size.csv');writeout(mde,'03_Minimum_Detectable_Effect.csv')
 png(file.path(stage,'Power_Curves.png'),width=1200,height=800,res=140);plot(range(grid$total_n),c(0,1),type='n',xlab='Total independent participants',ylab='Power');abline(h=targets,col='gray80',lty=2);for(i in seq_along(effects)){z<-grid[grid$effect==effects[i],];z<-z[order(z$total_n),];lines(z$total_n,z$power,col=i,lwd=2)};legend('bottomright',legend=paste('Effect',effects),col=seq_along(effects),lwd=2,bty='n');dev.off()
 writeLines(c('PROSPECTIVE PLANNING ONLY. Effects must be independently justified; not observed post hoc power.','Paired t effect = mean difference / SD of differences. Independent t assumes common population SD. z assumes known population SD.','Bonferroni planning uses alpha/family size. No claim of joint power. Recruitment inflation is an expectation, not a guarantee.','Optional Extended_Planning contains additional scenario-based methods, precision and Welch Monte Carlo when enabled. Consult its method-specific limitations.'),file.path(stage,'READ_ME.txt'));b62_plan_extension(cfg,stage);if(!file.copy(cfgfile,file.path(stage,'Effective_Planning_Config.yml')))stop('Could not snapshot planning configuration');finish()
}else if(mode=='report'){
 input<-arg('input');if(is.null(input)||!file.exists(input))stop('Supply --input=participant summary CSV')
 # Inference gate is deliberately external to the optional extension configuration.
 status<-arg('status','descriptive');stopifnot(status%in%c('descriptive','provisional','approved_exploratory'))
 infer<-status!='descriptive';d<-read.csv(input,check.names=FALSE,stringsAsFactors=FALSE,na.strings=c('','NA','NaN'),fileEncoding='UTF-8-BOM')
 id<-cfg$participant_id;if(!id%in%names(d)||anyNA(d[[id]])||any(!nzchar(trimws(as.character(d[[id]]))))||anyDuplicated(d[[id]]))stop('Missing/duplicate participant identifier')
 opts<-cfg$analysis;level<-opts$confidence;min_n<-opts$minimum_n;methods<-unlist(opts$adjustments);cohort<-arg('cohort','primary');rows<-list();bayes<-list();quality<-b63_options(cfg);diagnostics<-list()
 # Only explicitly configured numeric fields accept field-specific missing labels.
 # Keep the shared numeric primitive strict: unknown text in a numeric field is fatal.
 # Refusals are pairwise missing data, not participant exclusions.
 numeric_fields<-unique(c(unlist(lapply(cfg$outcomes,function(o)c(o$treatment,o$reference))),
   if(isTRUE(opts$correlations))unlist(cfg$correlations),
   if(isTRUE(opts$demographics))unlist(cfg$demographic_outcomes)))
 outcome_fields<-unique(unlist(lapply(cfg$outcomes,function(o)c(o$treatment,o$reference))))
 missing_policy<-cfg$numeric_missing_values
 if(!is.null(missing_policy)){
  if(!is.list(missing_policy)||is.null(names(missing_policy))||anyDuplicated(names(missing_policy)))stop('numeric_missing_values must be a named field-to-label mapping')
  if(any(names(missing_policy)%in%outcome_fields))stop('Missing-label policy must not mask invalid primary/secondary outcome values')
  if(any(!names(missing_policy)%in%unique(c(outcome_fields,unlist(cfg$correlations),unlist(cfg$demographic_outcomes)))))stop('Missing-label policy names an unconfigured numeric field')
 }
 audit<-lapply(numeric_fields,function(field){
  if(!field%in%names(d))return(data.frame(field=field,rows=nrow(d),existing_missing=NA_integer_,mapped_nonresponse=NA_integer_,finite=NA_integer_,status='not_available_in_cohort'))
  raw<-trimws(as.character(d[[field]]));before<-is.na(raw)|raw%in%c('','NA','NaN')
  labels<-if(is.null(missing_policy))character() else unlist(missing_policy[[field]],use.names=FALSE)
  if(length(labels)&&(!is.character(labels)||anyNA(labels)||any(!nzchar(trimws(labels)))||any(!is.na(suppressWarnings(as.numeric(labels))))))stop('Missing labels must be nonempty nonnumeric text: ',field)
  mapped<-!before & raw%in%labels
  raw[before|mapped]<-NA_character_
  val<-tryCatch(if(is.numeric(d[[field]]))d[[field]] else b61_num(raw),error=function(e){stop('Invalid numeric field "',field,'"; ',sum(!is.na(raw)&is.na(suppressWarnings(as.numeric(raw)))),' unrecognized value(s). Check source or explicit missing-value policy; values not printed.',call.=FALSE)})
  if(any(!is.na(val)&!is.finite(val)))stop('Nonfinite numeric field: ',field)
  d[[field]]<<-val
  data.frame(field=field,rows=nrow(d),existing_missing=sum(before),mapped_nonresponse=sum(mapped),finite=sum(is.finite(val)),status='available')
 })
 if(length(audit))writeout(do.call(rbind,audit),'00_Numeric_Field_Audit.csv')
 cat('NUMERIC FIELD VALIDATION:',nrow(d),'participant rows;',sum(vapply(audit,function(a)ifelse(is.na(a$mapped_nonresponse),0,a$mapped_nonresponse),numeric(1))),'configured nonresponse value(s) treated as missing\n')

 for(o in cfg$outcomes){
  if(!all(c(o$treatment,o$reference)%in%names(d)))stop('Missing configured outcome columns: ',o$label)
  x<-d[[o$treatment]];y<-d[[o$reference]];a<-b61_compare(x,y,TRUE,if(is.null(o$alternative))'two.sided'else o$alternative,level,min_n,infer)
  if(!is.null(quality)){a<-cbind(a,b63_effect_ci(x,y,TRUE,level,min_n,infer,quality));diagnostics[[length(diagnostics)+1L]]<-cbind(data.frame(outcome=o$label,cohort=cohort),b63_pair_diagnostic(x,y,infer))}
  rows[[length(rows)+1]]<-cbind(data.frame(outcome=o$label,cohort=cohort,family='condition_outcomes'),a)
  if(isTRUE(opts$bayesian)&&infer)bayes[[length(bayes)+1]]<-cbind(data.frame(outcome=o$label,cohort=cohort),b61_bayes(x,y,TRUE))
 }
 tab<-b61_adjust(do.call(rbind,rows),methods=methods);adj<-paste0('p_',methods);eff<-c('Cohen_d','Cohen_d_av','Cohen_dz','Hedges_g','Hedges_gz','Glass_delta');tab<-tab[,c(setdiff(names(tab),c(adj,eff,'status','notes','family_planned','family_estimable')),adj,eff,'family_planned','family_estimable','status','notes')];tab$inference_context<-status
 # Drop structurally inapplicable independent effects from paired-only table, not per-row NA.
 tab$Cohen_d<-NULL;tab$Hedges_g<-NULL
 if(!is.null(quality))tab<-b63_order_effects(tab,TRUE)
 writeout(tab,'01_Condition_Comparisons.csv');if(length(bayes))writeout(do.call(rbind,bayes),'04_Bayesian_Optional.csv')
 # Explicit numeric fields only. No correlation on arbitrary demographic codes.
 vars<-unlist(cfg$correlations);vars<-intersect(vars,names(d));if(length(vars)>=2&&isTRUE(opts$correlations)){
  pairs<-combn(vars,2,simplify=FALSE);r<-do.call(rbind,lapply(pairs,function(v)cbind(data.frame(variable_1=v[1],variable_2=v[2],family='pearson_correlations'),b61_corr(d[[v[1]]],d[[v[2]]],infer,level,min_n))))
  r<-b61_adjust(r,methods=methods);r$inference_context<-status;writeout(r,'03_Correlations.csv')
 }
 if(isTRUE(opts$demographics)){
  rr<-list();for(g in cfg$demographic_comparisons){if(!g$field%in%names(d))next
   for(v in unlist(cfg$demographic_outcomes)){if(!v%in%names(d))next
    a<-as.character(d[[g$field]]);x<-d[[v]][!is.na(a)&a==g$treatment];y<-d[[v]][!is.na(a)&a==g$reference];r<-b61_compare(x,y,FALSE,'two.sided',level,min_n,infer)
    if(!is.null(quality))r<-cbind(r,b63_effect_ci(x,y,FALSE,level,min_n,infer,quality))
    rr[[length(rr)+1]]<-cbind(data.frame(outcome=v,variable=g$field,treatment=g$treatment,reference=g$reference,family=paste0('demographic_',g$field)),r)
   }
  };if(length(rr)){r<-b61_adjust(do.call(rbind,rr),methods=methods);r$Cohen_d_av<-r$Cohen_dz<-r$Hedges_gz<-r$p_LSD<-r$p_HSD<-r$n_pairs<-NULL;r$inference_context<-status;if(!is.null(quality)){# Descriptives, test and adjusted p values, then effects and uncertainty.
   ef<-c('Cohen_d','Hedges_g','Glass_delta');ad<-paste0('p_',methods);tail<-c('family_planned','family_estimable','status','notes','inference_context');extra<-grep('(_CI_(lower|upper|status)$|_bootstrap_valid$|^effect_CI_|^effect_bootstrap_)',names(r),value=TRUE);r<-r[,c(setdiff(names(r),c(ef,ad,tail,extra)),ad,ef,extra,tail),drop=FALSE]} ;writeout(r,'02_Demographic_Comparisons.csv')}
 }
 if(!is.null(quality)){
  dd<-do.call(rbind,diagnostics);checks<-b63_integrity(d,quality$summary_checks);writeout(dd,'05_Paired_Diagnostics.csv');if(!is.null(checks))writeout(checks,'06_Summary_Integrity.csv');b63_summary(stage,tab,dd,checks,audit,cohort,status,level);if(!file.copy(cfgfile,file.path(stage,'Effective_Report_Config.yml')))stop('Could not snapshot report configuration');cat('QUALITY REPORT:',sum(dd$excluded_from_comparison),'outcome-specific incomplete pairs; ',if(is.null(checks))0 else sum(checks$mismatches),'summary check mismatches (not automatic exclusions)\n')
 }
 writeLines(c(paste('Input MD5:',unname(tools::md5sum(input))),paste('Participant rows:',nrow(d)),paste('Inference context:',status),'Additional reporting; does not replace existing approved statistics. All confidence intervals are two-sided.','Condition comparison family includes every configured outcome; adjusted p values use two-sided tests. LSD/HSD equivalence applies only to each isolated two-level paired model.',if(is.null(quality))'Effect-size intervals disabled; g_av not implemented.'else 'Effect-size CIs are participant percentile bootstrap, pointwise; g_av not implemented. See 00_READ_FIRST.txt and interval-specific status fields. NA = undefined/inapplicable/disabled.','Numeric missing labels are explicitly configured by field; 00_Numeric_Field_Audit.csv records their counts. Correlations use pairwise complete cases; no participant is excluded from other outcomes.','Pearson adjusted p values are separate from the raw exploratory Spearman results. Correlations among mathematically related measures are not independent evidence.'),file.path(stage,'READ_ME.txt'));finish()
}else if(mode=='factorial'){
 source(file.path(root,'Factorial.R'));input<-arg('input');demo<-identical(arg('demo','false'),'true');status<-arg('status','descriptive')
 if(!status%in%c('descriptive','provisional'))stop('Factorial custom inputs support descriptive or explicitly provisional inference only')
 if(demo){if(!is.null(input))stop('Demo and explicit input cannot be combined');d<-b64_demo(cfg);status<-'synthetic_demo';writeout(d,'Synthetic_Input.csv')}else{if(is.null(input)||!file.exists(input))stop('Supply a verified participant-cell CSV or explicitly request --demo=true');d<-read.csv(input,check.names=FALSE,colClasses='character',na.strings=c('','NA','NaN'),fileEncoding='UTF-8-BOM');writeLines(paste('Input MD5:',unname(tools::md5sum(input))),file.path(stage,'SOURCE_RECEIPT.txt'))}
 b64_report(d,cfg,stage,status);if(!file.copy(cfgfile,file.path(stage,'Effective_Factorial_Config.yml')))stop('Could not snapshot factorial configuration');finish()
}else if(mode=='contrast'){
 input<-arg('input');if(is.null(input)||!file.exists(input))stop('Supply --input=participant-cell CSV');status<-arg('status','descriptive');stopifnot(status%in%c('descriptive','provisional'));d<-read.csv(input,check.names=FALSE,stringsAsFactors=FALSE);rows<-list();opts<-cfg$analysis
 for(ct in cfg$contrasts){w<-unlist(ct$weights);v<-b61_contrast(d,w,cfg$participant_id,cfg$cell,cfg$outcome);a<-b61_compare(v,rep(0,length(v)),TRUE,'two.sided',opts$confidence,opts$minimum_n,status=='provisional');rows[[length(rows)+1]]<-data.frame(contrast=ct$label,family=ct$family,n_total=length(unique(d[[cfg$participant_id]])),n_complete=length(v),estimate=a$mean_difference,SE=a$SE,CI_lower=a$CI_lower,CI_upper=a$CI_upper,t=a$t,df=a$df,p_two_sided=a$p_two_sided,Cohen_dz=a$Cohen_dz,Hedges_gz=a$Hedges_gz,status=a$status,inference_context=status)}
 writeout(b61_adjust(do.call(rbind,rows),methods=unlist(opts$adjustments)),'Planned_Within_Contrasts.csv');writeLines(c('Each row of the input is one verified participant-cell summary. Duplicate keys are fatal.','Only complete cases for nonzero-weight cells enter each planned contrast. This is not an omnibus factorial ANOVA or a mixed model.'),file.path(stage,'READ_ME.txt'));finish()
}else stop('Unknown mode: ',mode)
