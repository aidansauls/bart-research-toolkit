# Synthetic fixture; no actual participant data or researcher identifiers.
a<-commandArgs(trailingOnly=TRUE)
stopifnot(length(a)==3L)
renderer<-a[[1]];cfgfile<-a[[2]];pdir<-a[[3]]
invisible(parse(file=renderer))
if(!requireNamespace('yaml',quietly=TRUE) || !requireNamespace('ggplot2',quietly=TRUE) || !requireNamespace('gridExtra',quietly=TRUE))stop('R packages yaml, ggplot2, gridExtra are required')
root<-file.path(pdir,'SyntheticRenderTest');dir.create(root,recursive=TRUE,showWarnings=FALSE)
folder<-file.path(root,'Private_Report','03_Processed');dir.create(folder,recursive=TRUE,showWarnings=FALSE)
metrics<-c('Mean intended pumps','Earnings ($)','Explosions','Mean actual pumps','Intended-pump SD')
set.seed(2301)
n<-8
base<-data.frame(seq_len(n),rep(c('GR','RG'),length.out=n),check.names=FALSE)
names(base)<-c('Participant ID','Condition order')
for (m in metrics){
 avg<-setNames(c(48,35,11,37,23),metrics)[[m]]
 base[[paste0('Gray: ',m)]]<-round(avg+stats::rnorm(n,sd=3.5),3)
 base[[paste0('Red: ',m)]]<-round(base[[paste0('Gray: ',m)]]-3.5+stats::rnorm(n,sd=1.8),3)
}
expanded<-base
new<-base[1:2,,drop=FALSE];new[['Participant ID']]<-c(9,10)
for(m in metrics){new[[paste0('Gray: ',m)]]<-new[[paste0('Gray: ',m)]]+5;new[[paste0('Red: ',m)]]<-new[[paste0('Red: ',m)]]+7}
expanded<-rbind(base,new)
utils::write.csv(base,file.path(folder,'Primary_Participant_Summaries.csv'),row.names=FALSE)
utils::write.csv(expanded,file.path(folder,'Sensitivity_color_recognition_Participant_Summaries.csv'),row.names=FALSE)
cfg<-yaml::read_yaml(cfgfile);cfg$main_figures$selected<-names(cfg$main_figures$names);cfg$main_figures$render<-list(advanced=TRUE,bar_95ci=TRUE,overlay_bar=TRUE,overlay_advanced=TRUE);cfg$main_figures$dpi<-96;cfg$main_figures$primary_size<-c(4.5,3.6);cfg$main_figures$secondary_size<-c(7,5.4)
cfg$main_figures$primary_axis<-c(20,90)
cfg$main_figures$appearance<-list(x_axis_label='Condition',font_size=17,bar_width=.76,gridlines=FALSE)
cfg$main_figures$render_only_selected<-FALSE
cfg$main_figures$cohort_labels<-list(primary='Primary cohort',sensitivity='Expanded cohort')
cfg$main_figures$y_axis<-list(steps=list(intended_pumps=10,earnings=10,explosions=5,actual_pumps=10,intended_sd=5))
quick<-file.path(root,'test_config.yml');yaml::write_yaml(cfg,quick)
rscript<-file.path(R.home('bin'),'Rscript.exe')
if(!file.exists(rscript))rscript<-file.path(R.home('bin'),'Rscript')
result<-system2(rscript,c(shQuote(renderer),shQuote(root),shQuote(quick)),stdout=TRUE,stderr=TRUE)
cat(paste(result,collapse='\n'),'\n')
status<-attr(result,'status');if(is.null(status))status<-0L
stopifnot(status==0L)
manifest<-utils::read.csv(file.path(root,'00_MAIN_FIGURES','Figure_Index.csv'))
stopifnot(nrow(manifest)==12L,all(file.exists(manifest$destination)),all(file.info(manifest$destination)$size>1000))
stopifnot(all(grepl('/00_MAIN_FIGURES/(Primary|Secondary)/(Excluded|Included|Overlay)/',
  gsub('\\\\','/',manifest$destination))))
stopifnot(all(c('secondary_overlay_advanced_4panel','secondary_overlay_bar_95ci_4panel') %in% manifest$figure_id))
settings<-utils::read.csv(file.path(root,'00_MAIN_FIGURES','Figure_Settings.csv'))
# Match configured tick steps BY OUTCOME, not by the incidental data-frame
# column attributes or integer/double storage after CSV round-trip.
# On R versions where vapply keeps row-name metadata, identical() is too
# strict despite identical scientific/numeric results.
required_steps<-setNames(c(10,10,5,10,5),metrics)
observed_steps<-setNames(suppressWarnings(as.numeric(settings$y_axis_step)),as.character(settings$outcome))
if(nrow(settings)!=length(metrics) || anyDuplicated(settings$outcome) ||
   !setequal(names(observed_steps),names(required_steps)) ||
   !isTRUE(all.equal(unname(observed_steps[names(required_steps)]),
                     unname(required_steps),tolerance=1e-12,check.attributes=FALSE))) {
 stop(paste0('Y-axis tick configuration mismatch. Expected by outcome: ',
   paste(names(required_steps),required_steps,sep='=',collapse='; '),
   '. Observed: ',paste(names(observed_steps),observed_steps,sep='=',collapse='; ')))
}
# Verify the renderer truly wrote ticks at the configured intervals; this
# is more substantive than checking the step metadata alone.
for(i in seq_len(nrow(settings))) {
 for(field in c('advanced_ticks','bar_ticks')) {
  t<-trimws(strsplit(as.character(settings[[field]][[i]]),';',fixed=TRUE)[[1]])
  tick_values<-suppressWarnings(as.numeric(t[nzchar(t)]))
  if(anyNA(tick_values) || (length(tick_values)>1L &&
      any(abs(diff(tick_values)-observed_steps[[as.character(settings$outcome[[i]])]])>1e-9))) {
   stop(paste('Incorrect plotted axis ticks:',settings$outcome[[i]],field,
              'configured step',observed_steps[[as.character(settings$outcome[[i]])]],
              'ticks',paste(t,collapse='; ')))
  }
 }
}
expected_ticks<-as.numeric(strsplit(settings$advanced_ticks[settings$outcome=='Mean intended pumps'],'; ')[[1]])
if(!isTRUE(all.equal(unname(expected_ticks),seq(20,90,10),tolerance=1e-12,check.attributes=FALSE)))
 stop('Primary axis tick breaks differ from 20,30,...,90: ',paste(expected_ticks,collapse=', '))
cat('AXIS TICKS VERIFIED BY OUTCOME: 10/10/5/10/5, correct advanced and bar intervals\n')
lines<-utils::read.csv(file.path(root,'00_MAIN_FIGURES','Overlay_Mean_Lines.csv'))
stopifnot(nrow(lines)==20L,all(lines$drawn_linetype=='solid'),length(unique(lines$cohort_mean_label))==2L,
  all(lines$cohort_mean_label %in% c('Primary cohort mean (n=8)','Expanded cohort mean (n=10)')))
for(m in metrics){
 x<-lines[lines$outcome==m,,drop=FALSE]
 stopifnot(isTRUE(all.equal(x$mean[1:2],c(mean(base[[paste0('Gray: ',m)]]),mean(base[[paste0('Red: ',m)]])),tolerance=1e-10)),
          isTRUE(all.equal(x$mean[3:4],c(mean(expanded[[paste0('Gray: ',m)]]),mean(expanded[[paste0('Red: ',m)]])),tolerance=1e-10)))
}
values<-utils::read.csv(file.path(root,'00_MAIN_FIGURES','Figure_Values_And_CIs.csv'))
stopifnot(nrow(values)==10L,all(values$n%in%c(8,10)))
# Exactly reproduce the known paired-difference values from synthetic data.
for (m in metrics){
 r<-values[values$outcome==m & values$cohort=='Primary',,drop=FALSE]
 diff<-base[[paste0('Red: ',m)]]-base[[paste0('Gray: ',m)]]
 stopifnot(nrow(r)==1L,isTRUE(all.equal(r$paired_difference,mean(diff),tolerance=1e-10)))
 half<-stats::qt(.975,length(diff)-1)*stats::sd(diff)/sqrt(length(diff))
 stopifnot(isTRUE(all.equal(r$difference_ci_high-r$paired_difference,half,tolerance=1e-9)))
}
# Test destination redirect: deselected figures belong ONLY in canonical folder.
cfg$main_figures$selected<-c('primary_bar_95ci','secondary_bar_95ci_4panel')
quick2<-file.path(root,'test_config_selected.yml');yaml::write_yaml(cfg,quick2)
result<-system2(rscript,c(shQuote(renderer),shQuote(root),shQuote(quick2)),stdout=TRUE,stderr=TRUE)
cat(paste(result,collapse='\n'),'\n'); status<-attr(result,'status');if(is.null(status))status<-0L
stopifnot(status==0L)
manifest<-utils::read.csv(file.path(root,'00_MAIN_FIGURES','Figure_Index.csv'))
stopifnot(nrow(manifest)==12L)
stopifnot(all(grepl('00_MAIN_FIGURES',manifest$destination[manifest$figure_id%in%cfg$main_figures$selected],fixed=TRUE)))
stopifnot(all(grepl('/Other_Figures/',gsub('\\\\','/',manifest$destination[!manifest$figure_id%in%cfg$main_figures$selected]),fixed=TRUE)))
stopifnot(length(list.files(file.path(root,'00_MAIN_FIGURES'),pattern='\\.png$',recursive=TRUE))==2L)
stopifnot(length(list.files(file.path(root,'Other_Figures'),pattern='\\.png$',recursive=TRUE))==10L)
stopifnot(!file.exists(file.path(root,'00_MAIN_FIGURES','RENDER_IN_PROGRESS.txt')))
stopifnot(all(c('primary_overlay_bar_95ci','primary_overlay_advanced','secondary_overlay_advanced_4panel','secondary_overlay_bar_95ci_4panel')%in%manifest$figure_id))
cat('SECONDARY OVERLAYS, TICK STEPS, SOLID LABELED MEAN LINES, SELECTED-ONLY FOLDERS PASS\n')
cat('SYNTHETIC CANONICAL FIGURE AND CONFIG ROUTING TEST PASSED\n')

# Render from external (archive-extracted) processed CSVs to a fresh output root.
external<-file.path(pdir,'ExternalReportOutput')
dir.create(external,recursive=TRUE,showWarnings=FALSE)
result<-system2(rscript,c(shQuote(renderer),shQuote(external),shQuote(quick),shQuote(folder)),stdout=TRUE,stderr=TRUE)
cat(paste(result,collapse='\n'),'\n')
status<-attr(result,'status');if(is.null(status))status<-0L
stopifnot(status==0L)
stopifnot(!dir.exists(file.path(external,'Private_Report','03_Processed')))
external_index<-utils::read.csv(file.path(external,'00_MAIN_FIGURES','Figure_Index.csv'))
stopifnot(nrow(external_index)==12L,all(file.exists(external_index$destination)))
cat('EXTERNAL PROCESSED CSV INPUT RENDER PASSED\n')

# Presentation regression: all plotted bounds cover their own CI geometry,
# not the raw participant maxima or an undrawn cohort.
for(m in metrics){
 z<-settings[settings$outcome==m,,drop=FALSE]; pp<-values[values$outcome==m & values$cohort=='Primary',,drop=FALSE]
 ss<-values[values$outcome==m & values$cohort=='Sensitivity',,drop=FALSE]
 step<-z$y_axis_step
 for(k in c('primary','sensitivity','overlay')){
  visible<-switch(k,primary=pp,sensitivity=ss,overlay=rbind(pp,ss))
  hi<-max(0,visible$gray_mean,visible$red_mean,visible$gray_ci_high,visible$red_ci_high)
  lo<-min(0,visible$gray_mean,visible$red_mean,visible$gray_ci_low,visible$red_ci_low)
  q<-function(x){v<-x/step;if(abs(v-round(v))<=1e-10)round(v)else v}
  expected_hi<-if(hi>0)(floor(q(hi))+1)*step else 0
  expected_lo<-if(lo<0)(ceiling(q(lo))-1)*step else 0
  if(expected_lo==expected_hi)expected_hi<-expected_lo+step
  stopifnot(isTRUE(all.equal(z[[paste0(k,'_bar_upper')]],expected_hi)),
            isTRUE(all.equal(z[[paste0(k,'_bar_lower')]],expected_lo)))
 }
}
stopifnot(all(settings$x_axis_label=='Condition'),all(settings$font_size==17),
          all(settings$bar_width==.76),all(!settings$gridlines))
cat('VISIBLE CI AXIS BOUNDS AND DEFAULT APPEARANCE PASS\n')
