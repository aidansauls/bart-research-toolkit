#!/usr/bin/env Rscript
# Isolated canonical manuscript figure renderer. Only writes figure files/QA,
# never edits approved research data, participants, outcomes or certificates.
options(stringsAsFactors=FALSE)
args <- commandArgs(trailingOnly=TRUE)
if (!(length(args)%in%c(2L,3L))) stop('Usage: Rscript Render-MainFigures.R <run-output-folder> <main_figures.yml> [processed-csv-folder]',call.=FALSE)
root<-normalizePath(args[[1]],mustWork=TRUE);config_file<-normalizePath(args[[2]],mustWork=TRUE)
for(pkg in c('yaml','ggplot2','gridExtra'))if(!requireNamespace(pkg,quietly=TRUE))stop('Missing R package: ',pkg,call.=FALSE)
config<-yaml::read_yaml(config_file,eval.expr=FALSE)$main_figures
if(is.null(config) || !isTRUE(config$enabled)){cat('Main figure generation disabled in config.\n');quit(status=0L)}
val<-function(v,default)if(is.null(v))default else v
assert<-function(ok,why)if(!isTRUE(ok))stop(why,call.=FALSE)
all_ids<-c('primary_advanced','primary_bar_95ci','secondary_advanced_4panel','secondary_bar_95ci_4panel',
  'sensitivity_primary_advanced','sensitivity_primary_bar_95ci','sensitivity_secondary_advanced_4panel',
  'sensitivity_secondary_bar_95ci_4panel','primary_overlay_bar_95ci','primary_overlay_advanced',
  'secondary_overlay_advanced_4panel','secondary_overlay_bar_95ci_4panel')
# Preserve the original twelve IDs and filenames; extend only the secondary family.
base_ids<-all_ids
layouts<-val(config$secondary_layouts,list())
assert(is.list(layouts),'secondary_layouts must be a mapping')
assert(all(names(layouts)%in%c('individual','grid_2x2','row_1x4','row_size')),'Unknown secondary_layouts setting')
layout_flag<-function(k){v<-val(layouts[[k]],TRUE);assert(is.logical(v)&&length(v)==1L&&!is.na(v),paste('Invalid secondary_layouts.',k));v}
layout_on<-c(individual=layout_flag('individual'),grid_2x2=layout_flag('grid_2x2'),row_1x4=layout_flag('row_1x4'))
secondary_keys<-c('earnings','explosions','actual_pumps','intended_sd')
parents<-base_ids[grepl('secondary',base_ids,fixed=TRUE)]
variants<-list()
for(parent in parents){
 stem<-sub('_4panel$','',parent)
 for(k in secondary_keys)variants[[paste0(stem,'_',k)]]<-list(parent=parent,layout='individual',metric=k)
 variants[[paste0(stem,'_1x4')]]<-list(parent=parent,layout='row_1x4',metric=NA_character_)
}
all_ids<-c(base_ids,names(variants))
selected<-as.character(unlist(val(config$selected,base_ids),use.names=FALSE))
# Backward compatibility: an untouched ten-figure config receives the two new
# overlays automatically. Customized selections remain exactly as requested.
legacy_ids<-base_ids[seq_len(10L)]
if(setequal(selected,legacy_ids) && isTRUE(val(config$promote_new_secondary_overlays,TRUE))){
 selected<-c(selected,'secondary_overlay_advanced_4panel','secondary_overlay_bar_95ci_4panel')
 message('DEFAULT FIGURE SELECTION: added both secondary overlays (12 total). Set promote_new_secondary_overlays: false to keep the former ten.')
}
assert(all(selected %in% all_ids),'main_figures.selected contains an unknown figure ID')
assert(!anyDuplicated(selected),'main_figures.selected contains duplicate figure IDs')
# Selected secondary families promote their enabled variants into MAIN_FIGURES.
# Explicit variant IDs also work without selecting the parent.
selected<-unique(c(selected,names(variants)[vapply(variants,function(v)v$parent%in%selected && layout_on[[v$layout]],logical(1))]))
ci_method<-as.character(val(config$ci_method,'within_subject_morey'))
assert(ci_method %in% c('within_subject_morey','independent_se'),'Invalid ci_method')
ci_level<-as.numeric(val(config$ci_level,0.95));assert(length(ci_level)==1L && is.finite(ci_level) && ci_level>0 && ci_level<1,'Invalid ci_level')
assert(abs(ci_level-.95)<1e-12,'This canonical plot library only labels 95% CI; choose ci_level: 0.95')
dpi<-as.integer(val(config$dpi,300));assert(length(dpi)==1L && is.finite(dpi) && dpi>=72L && dpi<=600L,'dpi out of supported range')
render<-val(config$render,list());flag<-function(n)if(is.null(render[[n]]))TRUE else isTRUE(render[[n]])
# Presentation settings are independent of scoring, cohorts and CI method.
base_appearance<-val(config$appearance,list())
assert(is.list(base_appearance),'main_figures.appearance must be a YAML mapping')
# Existing profiles without this block keep their original paths and manuscript styling.
# New example profiles explicitly enable both presets. Presentation cannot override science.
explicit_presets<-!is.null(config$presentations)
presets<-val(config$presentations,list(manuscript=list(enabled=TRUE)))
assert(is.list(presets)&&length(presets)>0L&&!is.null(names(presets))&&!anyDuplicated(names(presets))&&all(names(presets)%in%c('manuscript','poster')),'presentations must contain manuscript and/or poster mappings')
allowed_appearance<-c('x_axis_label','font_size','bar_width','gridlines','panel_spacing_pt','center_panel_titles','shared_panel_legend','bold_axis_text','stroke_scale','legend_font_size','legend_wrap_width')
for(n in names(presets)){
 v<-presets[[n]]
 assert(is.list(v)&&all(names(v)%in%c('enabled','appearance','primary_size','secondary_size','row_size','dpi')),paste('Invalid presentation:',n))
 on<-val(v$enabled,TRUE);assert(is.logical(on)&&length(on)==1L&&!is.na(on),paste('Invalid presentation enabled:',n))
 a<-val(v$appearance,list());assert(is.list(a)&&all(names(a)%in%allowed_appearance),paste('Invalid presentation appearance:',n))
}
active_presets<-intersect(c('manuscript','poster'),names(presets)[vapply(presets,function(v)isTRUE(val(v$enabled,TRUE)),logical(1))])
assert(length(active_presets)>0L,'Enable at least one presentation preset')
appearance<-base_appearance
appearance_number<-function(key,default,lo,hi){
 x<-val(appearance[[key]],default)
 assert(is.numeric(x) && length(x)==1L && is.finite(x) && x>=lo && x<=hi,
   paste('Invalid appearance.',key,sep=''))
 x
}
appearance_flag<-function(key,default){
 x<-val(appearance[[key]],default)
 assert(is.logical(x) && length(x)==1L && !is.na(x),paste('Invalid appearance.',key,sep=''))
 x
}
base_dpi<-dpi
apply_presentation<-function(n){
 v<-presets[[n]]
 a<-base_appearance
 if(n=='poster')a<-utils::modifyList(a,list(font_size=26,bold_axis_text=TRUE,stroke_scale=1.25,legend_font_size=18,legend_wrap_width=18))
 appearance<<-utils::modifyList(a,val(v$appearance,list()))
 font_size<<-appearance_number('font_size',17,8,48)
 bar_width<<-appearance_number('bar_width',.76,.35,.95)
 show_grid<<-appearance_flag('gridlines',FALSE)
 panel_spacing<<-appearance_number('panel_spacing_pt',14,4,36)
 center_titles<<-appearance_flag('center_panel_titles',TRUE)
 shared_legend<<-appearance_flag('shared_panel_legend',TRUE)
 bold_axis<<-appearance_flag('bold_axis_text',FALSE)
 stroke_scale<<-appearance_number('stroke_scale',1,.5,3)
 legend_font<<-appearance_number('legend_font_size',max(9,font_size-5),6,40)
 wrap_width<<-as.integer(appearance_number('legend_wrap_width',28,10,60))
 x_axis_label<<-val(appearance$x_axis_label,'Condition')
 assert(is.character(x_axis_label)&&length(x_axis_label)==1L&&!is.na(x_axis_label),'Invalid appearance.x_axis_label')
 dpi<<-as.integer(val(v$dpi,base_dpi));assert(length(dpi)==1L&&is.finite(dpi)&&dpi>=72L&&dpi<=600L,'Presentation dpi out of range')
 active_preset<<-n
}
# Validate all enabled appearance settings before writing files.
for(n in active_presets)apply_presentation(n)
render_only_selected<-val(config$render_only_selected,FALSE)
assert(is.logical(render_only_selected) && length(render_only_selected)==1L && !is.na(render_only_selected),'Invalid render_only_selected')
report<-file.path(root,'Private_Report');processed<-if(length(args)==3L)normalizePath(args[[3]],mustWork=TRUE) else file.path(report,'03_Processed')
primary_path<-file.path(processed,'Primary_Participant_Summaries.csv')
sens_paths<-list.files(processed,pattern='^Sensitivity_.*_Participant_Summaries\\.csv$',full.names=TRUE)
assert(file.exists(primary_path),'Missing approved primary participant summaries. Run Analyze first.')
assert(length(sens_paths)==1L,paste0('Expected exactly one sensitivity participant-summary CSV, found ',length(sens_paths),'. Refusing to guess.'))
primary<-utils::read.csv(primary_path,check.names=FALSE,stringsAsFactors=FALSE)
sensitivity<-utils::read.csv(sens_paths[[1]],check.names=FALSE,stringsAsFactors=FALSE)
cols<-c('Participant ID','Condition order',paste0(rep(c('Gray: ','Red: '),each=5L),rep(c('Mean intended pumps','Earnings ($)','Explosions','Mean actual pumps','Intended-pump SD'),2L)))
for(d in list(primary,sensitivity))assert(all(cols %in% names(d)),paste('Missing expected columns:',paste(setdiff(cols,names(d)),collapse=', ')))
metrics<-c('Mean intended pumps','Earnings ($)','Explosions','Mean actual pumps','Intended-pump SD')
short_names<-c('Intended pumps','Earnings ($)','Explosions','Actual pumps','Intended-pump SD')
metric_keys<-c('intended_pumps','earnings','explosions','actual_pumps','intended_sd')
axis_cfg<-val(config$y_axis,list())
axis_steps<-val(axis_cfg$steps,list())
axis_defaults<-c(intended_pumps=10,earnings=10,explosions=5,actual_pumps=10,intended_sd=5)
axis_step<-function(m){
 k<-metric_keys[[match(m,metrics)]]
 candidate<-val(axis_steps[[k]],axis_defaults[[k]])
 step<-suppressWarnings(as.numeric(candidate))
 assert(length(step)==1L && is.finite(step) && step>0 && step<=1000,
   paste('Invalid y_axis.steps.',k,'; use a positive numeric value'))
 step
}
axis_ticks<-function(m,range){
 step<-axis_step(m)
 lo<-ceiling((range[[1]]-1e-8)/step)*step
 hi<-floor((range[[2]]+1e-8)/step)*step
 assert(lo>hi || (hi-lo)/step+1<=50+1e-8,paste('Too many ticks for',m,'; adjust y_axis.steps'))
 out<-if(lo<=hi)seq(lo,hi,by=step)else numeric()
 out
}
cohort_labels<-val(config$cohort_labels,list())
primary_mean_label<-function()sprintf('%s mean (n=%d)',as.character(val(cohort_labels$primary,'Excluded')),nrow(primary))
expanded_mean_label<-function()sprintf('%s mean (n=%d)',as.character(val(cohort_labels$sensitivity,'Included')),nrow(sensitivity))
mean_colors<-function()stats::setNames(c('#161616','#21609C'),c(primary_mean_label(),expanded_mean_label()))
mean_lines<-function(m){
 main<-summary_ci(primary,m);over<-summary_ci(sensitivity,m)
 lab<-c(primary_mean_label(),expanded_mean_label())
 data.frame(x=rep(c(1,2),2),mean=c(main$mean,over$mean),
    cohort=factor(rep(lab,each=2),levels=lab),stringsAsFactors=FALSE)
}
key<-function(d)as.character(d[['Participant ID']])
assert(!anyDuplicated(key(primary)) && !anyDuplicated(key(sensitivity)),'Duplicate participant ID in processed dataset')
assert(all(key(primary)%in%key(sensitivity)),'Primary cohort is not a subset of sensitivity cohort')
for(m in metrics)for(color in c('Gray','Red')){
 nm<-paste0(color,': ',m)
 for(d in list(primary,sensitivity))assert(all(is.finite(suppressWarnings(as.numeric(d[[nm]])))),paste('Missing/non-numeric values in',nm))
 # If common participants differ, there is no valid add-back comparison.
 x<-as.numeric(primary[[nm]]);y<-as.numeric(sensitivity[[nm]][match(key(primary),key(sensitivity))])
 assert(isTRUE(all.equal(x,y,tolerance=1e-8,check.attributes=FALSE)),paste('Cohort value mismatch for',nm))
}
new_ids<-setdiff(key(sensitivity),key(primary));assert(length(new_ids)>0,'No participants to add back; overlay cannot be constructed')
message(sprintf('COHORTS VERIFIED: primary n=%d; sensitivity n=%d; added=%d',nrow(primary),nrow(sensitivity),length(new_ids)))
# Repeated-measures Cousineau-Morey CIs (k=2 condition levels).
summary_ci<-function(d,m) {
 y1<-as.numeric(d[[paste0('Gray: ',m)]]);y2<-as.numeric(d[[paste0('Red: ',m)]])
 n<-length(y1);assert(n>=3L,'At least three complete participants required for CI')
 tcrit<-stats::qt((1+ci_level)/2,n-1L)
 if(ci_method=='within_subject_morey'){
  person_mean<-(y1+y2)/2;grand<-mean(c(y1,y2))
  norm1<-y1-person_mean+grand;norm2<-y2-person_mean+grand
  errs<-tcrit*c(stats::sd(norm1),stats::sd(norm2))*sqrt(2)/(sqrt(n))
 } else errs<-tcrit*c(stats::sd(y1),stats::sd(y2))/sqrt(n)
 means<-c(mean(y1),mean(y2))
 data.frame(condition=factor(c('Gray','Red'),levels=c('Gray','Red')),
   x=1:2,mean=means,lower=means-errs,upper=means+errs,n=n)
}
# Independently derive the paired-difference CI (not inferred from CI overlap).
difference_ci<-function(d,m){
 diff<-as.numeric(d[[paste0('Red: ',m)]])-as.numeric(d[[paste0('Gray: ',m)]])
 delta<-mean(diff);half<-stats::qt((1+ci_level)/2,length(diff)-1)*stats::sd(diff)/sqrt(length(diff))
 c(mean=delta,lower=delta-half,upper=delta+half)
}
# Strict next tick leaves room above a CI that lands exactly on a tick.
# For negative outcomes, also extend the bottom past the lowest visible CI.
bar_axis_range<-function(lower,upper,step){
 assert(all(is.finite(c(lower,upper,step))) && step>0 && lower<=upper,'Invalid bar geometry')
 tick_index<-function(x){
  q<-x/step
  if(abs(q-round(q))<=1e-10)round(q)else q
 }
 bottom<-if(lower<0)(ceiling(tick_index(lower))-1)*step else 0
 top<-if(upper>0)(floor(tick_index(upper))+1)*step else 0
 if(bottom==top)top<-bottom+step
 c(bottom,top)
}
limits<-function(m,style,d=primary,overlay=FALSE) {
 vals<-c(as.numeric(sensitivity[[paste0('Gray: ',m)]]),as.numeric(sensitivity[[paste0('Red: ',m)]]))
 if(style=='advanced' && m=='Mean intended pumps' && !is.null(config$primary_axis)){
  ax<-as.numeric(unlist(config$primary_axis));assert(length(ax)==2L && ax[1]<ax[2] && all(is.finite(ax)),'Invalid primary_axis')
  assert(min(vals)>=ax[1] && max(vals)<=ax[2],'Configured primary_axis excludes observed values')
  return(ax)
 }
 extra<-max(0.09*diff(range(vals)),0.4)
 if(style=='bar'){
  drawn<-summary_ci(d,m)
  if(overlay)drawn<-rbind(drawn,summary_ci(sensitivity,m))
  # Use only drawn geometry, not raw observations or an undrawn cohort.
  return(bar_axis_range(min(0,drawn$mean,drawn$lower),
                        max(0,drawn$mean,drawn$upper),axis_step(m)))
 }
 c(min(vals)-extra,max(vals)+extra)
}
base_plot<-function(m,style,d=primary,overlay=FALSE){
 yl<-limits(m,style,d,overlay)
 ggplot2::ggplot()+ggplot2::scale_x_continuous(breaks=1:2,labels=c('Gray','Red'),limits=c(.51,2.49),expand=c(0,0))+
  ggplot2::scale_y_continuous(breaks=axis_ticks(m,yl),expand=ggplot2::expansion(mult=0))+
  ggplot2::coord_cartesian(ylim=yl,clip='off')+
  ggplot2::labs(x=x_axis_label,y=unname(short_names[match(m,metrics)]))+
  ggplot2::theme_classic(base_size=font_size)+ggplot2::theme(axis.line.x=ggplot2::element_line(colour='#333333'),
    axis.line.y=ggplot2::element_line(colour='#333333'),axis.ticks=ggplot2::element_line(colour='#333333'),
    axis.text=ggplot2::element_text(colour='#303030',size=font_size-2,face=if(bold_axis)'bold' else 'plain'),
    axis.title=ggplot2::element_text(size=font_size,face=if(bold_axis)'bold' else 'plain'),
    axis.text.x=ggplot2::element_text(margin=ggplot2::margin(t=5)),
    axis.text.y=ggplot2::element_text(margin=ggplot2::margin(r=5)),
    axis.title.x=ggplot2::element_text(margin=ggplot2::margin(t=10)),
    axis.title.y=ggplot2::element_text(margin=ggplot2::margin(r=10)),
    plot.margin=ggplot2::margin(panel_spacing,panel_spacing+4,panel_spacing,panel_spacing+4),panel.grid=ggplot2::element_blank(),
    panel.grid.major.y=if(show_grid)ggplot2::element_line(colour='#E9E9E9',linewidth=.24*stroke_scale)else ggplot2::element_blank(),
    legend.position='bottom',legend.box.margin=ggplot2::margin(t=7),
    legend.spacing.x=grid::unit(6,'pt'),legend.spacing.y=grid::unit(3,'pt'),
    legend.text=ggplot2::element_text(size=legend_font),
    legend.title=ggplot2::element_text(size=legend_font+1))
}
legend_wrap<-function(x)vapply(x,function(z)paste(strwrap(z,width=wrap_width),collapse='\n'),character(1),USE.NAMES=FALSE)
# Gray distribution extends left; red distribution extends right.
violin_half<-function(d,m,color){
 y<-as.numeric(d[[paste0(color,': ',m)]]);pos<-if(color=='Gray')1 else 2
 if(stats::sd(y)<1e-12) return(data.frame(x=rep(pos,4),y=rep(mean(y),4)))
 dens<-stats::density(y,n=256,from=min(y),to=max(y),cut=0)
 breadth<-.30*dens$y/max(dens$y);v<-if(color=='Gray')pos-breadth else pos+breadth
 data.frame(x=c(rep(pos,length(v)),rev(v)),y=c(dens$x,rev(dens$x)))
}
advanced_plot<-function(d,m,overlay=FALSE){
 base<-if(overlay)primary else d
 w<-data.frame(id=key(base),gray=as.numeric(base[[paste0('Gray: ',m)]]),red=as.numeric(base[[paste0('Red: ',m)]]))
 added<-if(overlay)sensitivity[key(sensitivity)%in%new_ids,,drop=FALSE] else if(identical(d,sensitivity))sensitivity[key(sensitivity)%in%new_ids,,drop=FALSE] else sensitivity[FALSE,,drop=FALSE]
 # Expanded-cohort added cases are shown only in blue, not drawn twice in gray.
 if(nrow(added))w<-w[!w$id%in%key(added),,drop=FALSE]
 p<-base_plot(m,'advanced')
 if(overlay){
  for(col in c('Gray','Red')){
   vblue<-violin_half(sensitivity,m,col)
   p<-p+ggplot2::geom_polygon(data=vblue,ggplot2::aes(x=x,y=y),inherit.aes=FALSE,
      fill='#438BC5',alpha=.20,colour=NA)
  }
 }
 for(col in c('Gray','Red')){
  vi<-violin_half(base,m,col)

  p<-p+ggplot2::geom_polygon(data=vi,ggplot2::aes(x=x,y=y),inherit.aes=FALSE,
    fill=if(col=='Gray')'#9CA3AA' else '#DDA5A8',alpha=.45,colour=NA)
 }
 # Every line type is a REAL ggplot legend mapping. There is no annotation,
 # caption, or misleading generic "solid lines" heading.
 retained_label<-'Other individual participants'
 added_label<-sprintf('Primary exclusions added back (n=%d)',length(new_ids))
 if(overlay){
  w$legend_role<-retained_label
  p<-p+ggplot2::geom_segment(data=w,
    ggplot2::aes(x=1,y=gray,xend=2,yend=red,colour=legend_role,linetype=legend_role),
    inherit.aes=FALSE,linewidth=.43*stroke_scale,alpha=.32)
 } else {
  p<-p+ggplot2::geom_segment(data=w,ggplot2::aes(x=1,y=gray,xend=2,yend=red),
    inherit.aes=FALSE,linewidth=.43*stroke_scale,alpha=.32,colour='#39464D')
 }
 p<-p+ggplot2::geom_point(data=w,ggplot2::aes(x=1,y=gray),size=.85*stroke_scale,alpha=.55,colour='#2F3B44')+
    ggplot2::geom_point(data=w,ggplot2::aes(x=2,y=red),size=.85*stroke_scale,alpha=.55,colour='#2F3B44')
 if(nrow(added)){
  aa<-data.frame(gray=as.numeric(added[[paste0('Gray: ',m)]]),red=as.numeric(added[[paste0('Red: ',m)]]))
  aa$legend_role<-added_label
  p<-p+ggplot2::geom_segment(data=aa,
    ggplot2::aes(x=1,y=gray,xend=2,yend=red,colour=legend_role,linetype=legend_role),
    inherit.aes=FALSE,linewidth=.93*stroke_scale,alpha=.95)+
    ggplot2::geom_point(data=aa,ggplot2::aes(x=1,y=gray),colour='#276FB2',size=1.65*stroke_scale)+
    ggplot2::geom_point(data=aa,ggplot2::aes(x=2,y=red),colour='#276FB2',size=1.65*stroke_scale)
 }
 if(overlay){
  means<-mean_lines(m)
  p<-p+ggplot2::geom_line(data=means,
    ggplot2::aes(x=x,y=mean,group=cohort,colour=cohort,linetype=cohort),
    inherit.aes=FALSE,linewidth=1.45*stroke_scale)+
    ggplot2::geom_point(data=means,ggplot2::aes(x=x,y=mean,colour=cohort),
      inherit.aes=FALSE,size=2.8*stroke_scale)
  labels<-c(primary_mean_label(),expanded_mean_label(),added_label,retained_label)
  colors<-stats::setNames(c('#161616','#21609C','#276FB2','#39464D'),labels)
  lines<-stats::setNames(c('solid','solid','22','solid'),labels)
  p<-p+ggplot2::scale_colour_manual(name=NULL,values=colors,breaks=labels,labels=legend_wrap,drop=FALSE)+
    ggplot2::scale_linetype_manual(name=NULL,values=lines,breaks=labels,drop=FALSE)+
    ggplot2::guides(colour=ggplot2::guide_legend(ncol=2,byrow=TRUE,
      override.aes=list(linetype=unname(lines),linewidth=c(1.45,1.45,.93,.43)*stroke_scale,
                        alpha=c(1,1,1,.62))),linetype='none')+
    ggplot2::theme(legend.text=ggplot2::element_text(size=legend_font),legend.key.width=grid::unit(1.6,'lines'))
 } else if(nrow(added)){
  # Included-only advanced plots also explain the dashed sessions in a native legend.
  p<-p+ggplot2::scale_colour_manual(name=NULL,values=stats::setNames('#276FB2',added_label),labels=legend_wrap)+
    ggplot2::scale_linetype_manual(name=NULL,values=stats::setNames('22',added_label))+
    ggplot2::guides(colour=ggplot2::guide_legend(override.aes=list(linetype='22',linewidth=.93*stroke_scale)),linetype='none')
 }
 if(!overlay){
  main<-summary_ci(base,m)
  p<-p+ggplot2::geom_segment(data=data.frame(x=1,y=main$mean[1],xend=2,yend=main$mean[2]),
      ggplot2::aes(x=x,y=y,xend=xend,yend=yend),inherit.aes=FALSE,
      colour='#161616',linetype='solid',linewidth=1.35*stroke_scale)+
    ggplot2::geom_point(data=main,ggplot2::aes(x=x,y=mean),inherit.aes=FALSE,colour='#161616',size=2.7*stroke_scale)
 }
 p
}
bar_plot<-function(d,m,overlay=FALSE){
 base<-if(overlay)primary else d
 sm<-summary_ci(base,m)
 p<-base_plot(m,'bar',base,overlay)+
  ggplot2::geom_col(data=sm,ggplot2::aes(x=x,y=mean,fill=condition),width=bar_width,alpha=.88,colour='#5E656C',linewidth=.31*stroke_scale)+
  ggplot2::scale_fill_manual(values=c(Gray='#B6BEC5',Red='#D9A4A8'),guide='none')
 if(overlay){
  over<-summary_ci(sensitivity,m)
  p<-p+ggplot2::geom_rect(data=over,ggplot2::aes(xmin=x-.22,xmax=x+.22,ymin=lower,ymax=upper),
    inherit.aes=FALSE,fill='#3A7EBB',alpha=.24)+
    ggplot2::geom_errorbar(data=sm,ggplot2::aes(x=x-.09,ymin=lower,ymax=upper),width=.11,linewidth=.73*stroke_scale,colour='#161616')+
    ggplot2::geom_point(data=transform(sm,cohort=primary_mean_label()),
      ggplot2::aes(x=x-.09,y=mean,colour=cohort),size=2.35*stroke_scale)+
    ggplot2::geom_errorbar(data=over,ggplot2::aes(x=x+.09,ymin=lower,ymax=upper),width=.11,linewidth=.83*stroke_scale,colour='#1B609F')+
    ggplot2::geom_point(data=transform(over,cohort=expanded_mean_label()),
      ggplot2::aes(x=x+.09,y=mean,colour=cohort),size=2.45*stroke_scale)+
    ggplot2::scale_colour_manual(name='Cohort means (95% CIs)',values=mean_colors(),labels=legend_wrap,drop=FALSE)+
    ggplot2::guides(colour=ggplot2::guide_legend(ncol=2,byrow=TRUE,title.position='top'))
 }else p<-p+ggplot2::geom_errorbar(data=sm,ggplot2::aes(x=x,ymin=lower,ymax=upper),width=.14,linewidth=.80*stroke_scale,colour='#111111')
 p
}
# Ensure all expected output paths are short; render atomically so a failed plot
# never masquerades as a complete figure after a rerun.
main_dir<-file.path(root,'00_MAIN_FIGURES')
# Short nested paths avoid Windows' legacy filename/path truncation.
ordinary<-file.path(root,'Other_Figures')
figure_group<-function(id){
 family<-if(grepl('secondary',id,fixed=TRUE))'Secondary' else 'Primary'
 bucket<-if(grepl('overlay',id,fixed=TRUE))'Overlay' else if(grepl('sensitivity',id,fixed=TRUE))'Included' else 'Excluded'
 file.path(family,bucket)
}

dir.create(main_dir,recursive=TRUE,showWarnings=FALSE);dir.create(ordinary,recursive=TRUE,showWarnings=FALSE)
fig_names<-val(config$names,list())
assert(is.list(fig_names),'main_figures.names must be a YAML mapping')
# New styles have defaults so old valid study configs are not overwritten.
new_fig_names<-list(secondary_overlay_advanced_4panel='11_Secondary_Overlay_Advanced4.png',
                    secondary_overlay_bar_95ci_4panel='12_Secondary_Overlay_Bars4.png')
for(id in names(new_fig_names))if(is.null(fig_names[[id]]))fig_names[[id]]<-new_fig_names[[id]]
for(id in names(variants))if(is.null(fig_names[[id]]))fig_names[[id]]<-paste0(id,'.png')
assert(all(all_ids%in%names(fig_names)),'Figure filename map incomplete in config')
check_name<-function(x){
 x<-as.character(x)
 assert(length(x)==1 && grepl('^[A-Za-z0-9][A-Za-z0-9_-]*\\.png$',x) && nchar(x)<=65,
  paste('Unsafe filename:',x));x
}
fn<-vapply(all_ids,function(k)check_name(fig_names[[k]]),character(1))
assert(!anyDuplicated(tolower(fn)),'Duplicate filename in config')
# Registry values: from these build 10 plots, only when corresponding flags enabled.
registry<-list(
 primary_advanced=list(cohort='primary',style='advanced',multi=FALSE,enabled=flag('advanced')),
 primary_bar_95ci=list(cohort='primary',style='bar',multi=FALSE,enabled=flag('bar_95ci')),
 secondary_advanced_4panel=list(cohort='primary',style='advanced',multi=TRUE,enabled=flag('advanced')),
 secondary_bar_95ci_4panel=list(cohort='primary',style='bar',multi=TRUE,enabled=flag('bar_95ci')),
 sensitivity_primary_advanced=list(cohort='sensitivity',style='advanced',multi=FALSE,enabled=flag('advanced')),
 sensitivity_primary_bar_95ci=list(cohort='sensitivity',style='bar',multi=FALSE,enabled=flag('bar_95ci')),
 sensitivity_secondary_advanced_4panel=list(cohort='sensitivity',style='advanced',multi=TRUE,enabled=flag('advanced')),
 sensitivity_secondary_bar_95ci_4panel=list(cohort='sensitivity',style='bar',multi=TRUE,enabled=flag('bar_95ci')),
 primary_overlay_bar_95ci=list(cohort='comparison',style='bar',multi=FALSE,enabled=flag('overlay_bar')),
 primary_overlay_advanced=list(cohort='comparison',style='advanced',multi=FALSE,enabled=flag('overlay_advanced')),
 secondary_overlay_advanced_4panel=list(cohort='comparison',style='advanced',multi=TRUE,enabled=flag('overlay_advanced')),
 secondary_overlay_bar_95ci_4panel=list(cohort='comparison',style='bar',multi=TRUE,enabled=flag('overlay_bar')))
# Inherit cohort/style switches from the parent BEFORE applying layout switches.
for(id in names(variants)){
 v<-variants[[id]];r<-registry[[v$parent]]
 r$layout<-v$layout;r$metric<-if(v$layout=='individual')metrics[[match(v$metric,metric_keys)]]else NA_character_
 r$multi<-v$layout=='row_1x4';r$enabled<-r$enabled && layout_on[[v$layout]]
 registry[[id]]<-r
}
for(id in base_ids){
 registry[[id]]$layout<-if(id%in%parents)'grid_2x2' else 'individual_primary'
 registry[[id]]$metric<-if(id%in%parents)NA_character_ else metrics[[1]]
 if(id%in%parents)registry[[id]]$enabled<-registry[[id]]$enabled && layout_on[['grid_2x2']]
}
disabled_selected<-selected[!vapply(registry[selected],function(x)isTRUE(x$enabled),logical(1))]
if(length(disabled_selected))message('Skipping selected disabled figures: ',paste(disabled_selected,collapse=', '))
selected<-setdiff(selected,disabled_selected)
image_size<-function(r){
 v<-presets[[active_preset]]
 s<-as.numeric(unlist(if(r$layout=='row_1x4')val(v$row_size,val(layouts$row_size,c(24,6.5)))else if(r$multi)val(v$secondary_size,val(config$secondary_size,c(11.5,8.7)))else val(v$primary_size,val(config$primary_size,c(7.4,5.6)))))
 assert(length(s)==2L && all(is.finite(s)) && all(s>=3) && all(s<=30),'Invalid image dimensions');s
}
# All panels of a cohort/style use identical legend definitions. Extract one
# nonempty native guide, then suppress only the repeated legends. Older
# ggplot2 uses guide-box; newer versions use guide-box-bottom.
panel_legend<-function(p){
 g<-ggplot2::ggplotGrob(p)
 idx<-which(g$layout$name%in%c('guide-box-bottom','guide-box'))
 for(i in idx){z<-g$grobs[[i]];if(inherits(z,'gtable')&&!inherits(z,'zeroGrob'))return(z)}
 NULL
}
make_plot<-function(id){
 r<-registry[[id]];d<-if(r$cohort=='primary')primary else sensitivity
 draw<-function(m)if(r$style=='bar')bar_plot(d,m,r$cohort=='comparison')else advanced_plot(d,m,r$cohort=='comparison')
 if(r$multi){
  plotlist<-lapply(seq_along(metrics[-1]),function(j){
    m<-metrics[-1][[j]]
    draw(m)+ggplot2::labs(title=paste0(LETTERS[[j]],'. ',unname(short_names[[match(m,metrics)]])))+
      ggplot2::theme(plot.title.position='panel',
        plot.title=ggplot2::element_text(size=font_size-1,face='bold',
          hjust=if(center_titles).5 else 0,margin=ggplot2::margin(b=12)))
  })
  ncol<-if(r$layout=='row_1x4')4L else 2L
  if(shared_legend){
    legend<-panel_legend(plotlist[[1L]])
    if(!is.null(legend)){
      plotlist<-lapply(plotlist,function(p)p+ggplot2::theme(legend.position='none'))
      # Center one legend below the entire grid, not below each panel.
      legend_row<-gridExtra::arrangeGrob(grobs=list(grid::nullGrob(),legend,grid::nullGrob()),
        nrow=1, widths=grid::unit.c(grid::unit(1,'null'),sum(legend$widths),grid::unit(1,'null')))
      panel_grid<-gridExtra::arrangeGrob(grobs=plotlist,ncol=ncol)
      return(gridExtra::arrangeGrob(grobs=list(panel_grid,legend_row),ncol=1,
        heights=grid::unit.c(grid::unit(1,'null'),sum(legend$heights)+grid::unit(12,'pt'))))
    }
  }
  gridExtra::arrangeGrob(grobs=plotlist,ncol=ncol)
 }else draw(r$metric)
}
keep<-names(registry)[vapply(registry,function(x)isTRUE(x$enabled),logical(1))]
if(render_only_selected)keep<-intersect(keep,selected)
assert(length(keep)>0L,'No figures selected and enabled')
# Record old generated destinations so changing main_figures.selected never leaves
# stale figures in the previous location. No arbitrary files are deleted.
old_index<-file.path(main_dir,'Figure_Index.csv')
old_files<-character()
if(file.exists(old_index)){
 previous<-tryCatch(utils::read.csv(old_index,stringsAsFactors=FALSE),error=function(e)NULL)
 if(!is.null(previous) && 'destination'%in%names(previous))old_files<-as.character(previous$destination)
}
incomplete_marker<-file.path(main_dir,'RENDER_IN_PROGRESS.txt')
writeLines('Rendering in progress; do not use a previous Figure_Index as evidence of completeness.',incomplete_marker)
preset_dir<-function(n)if(n=='poster')'Poster' else 'Manuscript'
manifest_id<-function(id,n)if(n=='poster')paste0('poster__',id) else id
expected_ids<-unlist(lapply(active_presets,function(n)vapply(keep,manifest_id,character(1),n=n)),use.names=FALSE)
manifest<-data.frame(figure_id=character(),cohort=character(),style=character(),destination=character(),
  n_primary=integer(),n_sensitivity=integer(),ci_method=character(),difference_primary=numeric(),difference_sensitivity=numeric(),layout=character(),outcome=character(),presentation=character(),base_figure_id=character(),stringsAsFactors=FALSE)
for(n in active_presets){
 apply_presentation(n)
 for(id in keep){
 r<-registry[[id]]
 dest_root<-if(id%in%selected)main_dir else ordinary
 if(explicit_presets)dest_root<-file.path(dest_root,preset_dir(n))
 outdir<-file.path(dest_root,figure_group(id))
 dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
 final<-file.path(outdir,fn[[id]])
 # PNG filename includes no spaces, only simple characters. Use temp .png
 # within the same folder, then rename only after successful rendering.
 tmp<-file.path(outdir,paste0('temp_',Sys.getpid(),'_',fn[[id]]))
 sz<-image_size(r)
 grDevices::png(filename=tmp,width=sz[1],height=sz[2],units='in',res=dpi,bg='white')
 ok<-FALSE
 tryCatch({
  gp<-make_plot(id)
  if(r$multi)grid::grid.draw(gp)else print(gp)
  ok<-TRUE
 },error=function(e){stop('Rendering ',id,' failed: ',conditionMessage(e),call.=FALSE)},finally={grDevices::dev.off()})
 if(!ok || !file.exists(tmp) || file.info(tmp)$size<1000L)stop('Figure incomplete: ',id,call.=FALSE)
 if(file.exists(final))unlink(final)
 if(!file.rename(tmp,final))stop('Cannot complete figure: ',final,call.=FALSE)
 manifest[nrow(manifest)+1L,]<-list(manifest_id(id,n),r$cohort,r$style,normalizePath(final,winslash='/',mustWork=TRUE),
    nrow(primary),nrow(sensitivity),ci_method,if(r$multi)NA_real_ else unname(difference_ci(primary,r$metric)[['mean']]),
    if(r$multi)NA_real_ else unname(difference_ci(sensitivity,r$metric)[['mean']]),r$layout,if(r$multi)'All secondary outcomes' else r$metric,n,id)
 message('FIGURE READY: ',n,' / ',id,' -> ',figure_group(id),'/',basename(final))
 }
}
# Make QA check usable for proofreading and Word reporting.
qa<-do.call(rbind,lapply(metrics,function(m){
 x<-summary_ci(primary,m);y<-summary_ci(sensitivity,m)
 dp<-difference_ci(primary,m);ds<-difference_ci(sensitivity,m)
 data.frame(outcome=m,cohort=c('Primary','Sensitivity'),n=c(nrow(primary),nrow(sensitivity)),
  gray_mean=c(x$mean[1],y$mean[1]),gray_ci_low=c(x$lower[1],y$lower[1]),gray_ci_high=c(x$upper[1],y$upper[1]),
  red_mean=c(x$mean[2],y$mean[2]),red_ci_low=c(x$lower[2],y$lower[2]),red_ci_high=c(x$upper[2],y$upper[2]),
  paired_difference=c(dp['mean'],ds['mean']),difference_ci_low=c(dp['lower'],ds['lower']),difference_ci_high=c(dp['upper'],ds['upper']),
  ci_method=ci_method,row.names=NULL)
}))
# Remove only previously indexed, renderer-owned files that were moved by
# a config change. Never erase an arbitrary file in a report folder.
old_roots<-c(normalizePath(main_dir,winslash='/',mustWork=TRUE),
  normalizePath(ordinary,winslash='/',mustWork=TRUE),
  normalizePath(file.path(report,'05_Figures','Canonical'),winslash='/',mustWork=FALSE))
owned_names<-unique(c(unname(fn),vapply(config$names,as.character,character(1))))
for(old in setdiff(old_files,manifest$destination)){
 if(is.na(old) || !nzchar(old) || !file.exists(old) || !(basename(old)%in%owned_names))next
 destdir<-normalizePath(dirname(old),winslash='/',mustWork=TRUE)
 if(any(vapply(old_roots,function(parent)identical(destdir,parent)||startsWith(destdir,paste0(parent,'/')),logical(1))))unlink(old)
}
utils::write.csv(qa,file.path(main_dir,'Figure_Values_And_CIs.csv'),row.names=FALSE,na='')
settings_for<-function(n){
 apply_presentation(n)
 data.frame(outcome=metrics,y_axis_step=vapply(metrics,axis_step,numeric(1)),
  advanced_ticks=vapply(metrics,function(m)paste(axis_ticks(m,limits(m,'advanced')),collapse='; '),character(1)),
  bar_ticks=vapply(metrics,function(m)paste(axis_ticks(m,limits(m,'bar',primary)),collapse='; '),character(1)),
  primary_bar_lower=vapply(metrics,function(m)limits(m,'bar',primary)[1],numeric(1)),
  primary_bar_upper=vapply(metrics,function(m)limits(m,'bar',primary)[2],numeric(1)),
  sensitivity_bar_lower=vapply(metrics,function(m)limits(m,'bar',sensitivity)[1],numeric(1)),
  sensitivity_bar_upper=vapply(metrics,function(m)limits(m,'bar',sensitivity)[2],numeric(1)),
  overlay_bar_lower=vapply(metrics,function(m)limits(m,'bar',primary,TRUE)[1],numeric(1)),
  overlay_bar_upper=vapply(metrics,function(m)limits(m,'bar',primary,TRUE)[2],numeric(1)),
  x_axis_label=x_axis_label,font_size=font_size,bar_width=bar_width,gridlines=show_grid,
  panel_spacing_pt=panel_spacing,center_panel_titles=center_titles,shared_panel_legend=shared_legend,
  primary_n=nrow(primary),expanded_n=nrow(sensitivity),presentation=n,bold_axis_text=bold_axis,stroke_scale=stroke_scale,legend_font_size=legend_font,legend_wrap_width=wrap_width,dpi=dpi,stringsAsFactors=FALSE)
}
settings<-do.call(rbind,lapply(active_presets,settings_for))
utils::write.csv(settings,file.path(main_dir,'Figure_Settings.csv'),row.names=FALSE,na='')
means_qa<-do.call(rbind,lapply(metrics,function(m){
  mm<-mean_lines(m)
  data.frame(outcome=m,cohort_mean_label=as.character(mm$cohort),condition=c('Gray','Red','Gray','Red'),
     mean=mm$mean,drawn_linetype='solid',color=unname(mean_colors()[as.character(mm$cohort)]),stringsAsFactors=FALSE)
}))
utils::write.csv(means_qa,file.path(main_dir,'Overlay_Mean_Lines.csv'),row.names=FALSE,na='')
utils::write.csv(manifest,file.path(main_dir,'Figure_Index.csv'),row.names=FALSE,na='')
readme<-c('MAIN FIGURES - quick selection','',
  paste('Primary n =',nrow(primary),'; expanded sensitivity n =',nrow(sensitivity),'; added =',length(new_ids)),
  paste('Source: approved processed participant summaries; config:',config_file),
  paste('95% CI:',if(ci_method=='within_subject_morey')'Cousineau-Morey within-subject normalized mean CIs (k=2)' else 'ordinary condition-wise mean CIs'),
  'NOTE: bar error-bar overlap is NOT the statistical test of the red-minus-gray paired difference.',
  'See Figure_Values_And_CIs.csv for separately calculated paired-difference 95% CIs.',
  'Advanced plots: gray/red half-violins, neutral paired trajectories and solid cohort mean lines.',
  'Dashed blue participant lines are labeled in the legend: excluded from the primary cohort, added back in sensitivity only. Solid blue line: expanded-cohort mean.',
  'Overlay legend has four explicit groups: primary mean, expanded mean, added-back exclusions, and ordinary retained individual trajectories.',
  'Overlay half-violin: light blue expansion shading, primary gray/red distributions in front.',
  'Overlay bars: light blue CI shading behind the original condition-color bars.',
  'New presentation-enabled configs organize plots as Manuscript or Poster > Primary/Secondary > cohort; legacy configs retain original paths.',
  'Secondary layouts: individual full-size plots, existing 2x2 panels and 1x4 rows. Toggle each in main_figures.secondary_layouts.',
  'Excluded/Included refer only to the user-defined sensitivity cohort, not to excluded participants being permanently dropped.',
  'Y-axis tick spacing comes from main_figures.y_axis.steps; pump/earnings default to 10.',
  'Bars use the next tick above the largest visible confidence limit, not raw participant maxima; advanced plots retain full observed ranges.',
  'Appearance: x_axis_label, font_size, bar_width, gridlines, panel_spacing_pt, center_panel_titles and shared_panel_legend are configurable in main_figures.appearance.',
  'The figure filenames have no embedded titles; caption them in Word.',
  'The figure index identifies which figures are in 00_MAIN_FIGURES vs Other_Figures.',
  'Edit the explicitly selected main_figures.yml for the next render.',
  'No analysis/cohort decisions are made or altered by this script.')
writeLines(readme,file.path(main_dir,'READ_ME_FIRST.txt'),useBytes=TRUE)
if(isTRUE(val(config$copy_to_shareable_candidate,FALSE))){
 share<-file.path(root,'Shareable_Candidate','Figures','Canonical');dir.create(share,recursive=TRUE,showWarnings=FALSE)
 pubidx<-manifest
 pubidx$destination<-if(explicit_presets)paste(vapply(manifest$presentation,preset_dir,character(1)),basename(manifest$destination),sep='/')else basename(manifest$destination)
 for(i in seq_len(nrow(manifest))){
  target<-file.path(share,pubidx$destination[i]);dir.create(dirname(target),recursive=TRUE,showWarnings=FALSE)
  assert(file.copy(manifest$destination[i],target,overwrite=TRUE),'Shareable figure copy failed')
 }
 utils::write.csv(pubidx,file.path(share,'Figure_Index.csv'),row.names=FALSE,na='')
}
assert(nrow(manifest)==length(expected_ids) && setequal(manifest$figure_id,expected_ids) && !anyDuplicated(manifest$destination) && all(file.exists(manifest$destination)) && all(file.info(manifest$destination)$size>1000),
 'Figure index incomplete. No completed report claimed.')
unlink(incomplete_marker)
message(sprintf('MAIN FIGURES COMPLETE: %d generated, %d selected; QA CSV saved to %s',nrow(manifest),sum(manifest$base_figure_id%in%selected),main_dir))
