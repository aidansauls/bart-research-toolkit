#!/usr/bin/env Rscript
# One friendly, self-contained HTML index for the COMPLETE report.
# No external scripts/styles, no additional statistical calculations.
options(stringsAsFactors=FALSE)
a<-commandArgs(trailingOnly=TRUE)
if(length(a)!=1L)stop('Usage: Build-ReaderDashboard.R <assembled_complete_report_folder>',call.=FALSE)
root<-normalizePath(a[[1]],mustWork=TRUE)
need<-function(rel){p<-file.path(root,rel);if(!file.exists(p))stop('Dashboard input absent: ',rel,call.=FALSE);p}
readit<-function(rel)utils::read.csv(need(rel),check.names=FALSE,stringsAsFactors=FALSE,fileEncoding='UTF-8-BOM')
prim<-readit('02_Results/Primary_Outcome_Tests.csv')
sens<-readit('02_Results/Sensitivity_Outcome_Tests.csv')
assoc<-readit('04_Demographics/00_Association_Overview.csv')
sub<-readit('04_Demographics/00_Subgroup_Paired_Results.csv')
counts<-readit('04_Demographics/00_Significance_Counts.csv')
anyassoc<-readit('04_Demographics/00_Any_Association.csv')
research<-readit('06_Researcher_Audit/02_Outcome_Differences_By_Researcher.csv')
rt<-readit('05_Exploratory/02_Reaction_Time/RT_Exploratory_Condition_Comparison.csv')
figs<-readit('01_Figures/Figure_Index.csv')
if(nrow(prim)!=5 || nrow(sens)!=5 || nrow(figs)<1 || anyDuplicated(figs$figure_id) || anyDuplicated(figs$relative_to_build_root) || nrow(counts)!=12L)
 stop('Dashboard refused incomplete results or missing significance families',call.=FALSE)
if(!all(c('Primary','Secondary','Exploratory')%in%unique(counts$outcome_family)))
 stop('Dashboard missing one or more outcome families',call.=FALSE)
if(!all(c('Primary','Sensitivity')%in%unique(sub$cohort)))stop('Dashboard missing a cohort',call.=FALSE)

esc<-function(z){
 z<-as.character(z);z[is.na(z)]<-''
 for(i in seq_along(z)){
  z[[i]]<-gsub('&','&amp;',z[[i]],fixed=TRUE)
  z[[i]]<-gsub('<','&lt;',z[[i]],fixed=TRUE)
  z[[i]]<-gsub('>','&gt;',z[[i]],fixed=TRUE)
  z[[i]]<-gsub('"','&quot;',z[[i]],fixed=TRUE)
 }
 z
}
fmt<-function(x,name=''){
 if(length(x)==0||is.na(x))return('N/A')
 if(is.numeric(x)){
  if(!is.finite(x))return('N/A')
  if(grepl('^p$|^p_|_p$|p_two|p_below|p.value|two.sided|One-sided|Bonferroni|smallest_p',name,ignore.case=TRUE)){
   if(x<0.0001 && x>0)return(sprintf('%.2e',x))
   return(formatC(x,format='f',digits=4))
  }
  if(abs(x)>10000)return(formatC(x,format='f',digits=1))
  if(abs(x)<1e-8 && x!=0)return(sprintf('%.2e',x))
  return(formatC(x,format='f',digits=if(abs(x)<10)3 else 2))
 }
 esc(x)
}
link<-function(rel,label){
 paste0('<a href="',esc(gsub(' ','%20',rel,fixed=TRUE)),'">',esc(label),'</a>')
}
html_table<-function(d,columns,labels=columns,limit=Inf){
 stopifnot(length(columns)==length(labels))
 missing<-setdiff(columns,names(d))
 if(length(missing))stop("Dashboard table missing required columns: ",paste(missing,collapse=", "),call.=FALSE)
 if(nrow(d)==0)return('<p>No matching rows.</p>')
 if(is.finite(limit) && nrow(d)>limit)d<-d[seq_len(limit),,drop=FALSE]
 head<-paste0('<thead><tr>',paste0('<th>',esc(labels),'</th>',collapse=''),'</tr></thead>')
 body<-vapply(seq_len(nrow(d)),function(i){
  z<-vapply(seq_along(columns),function(k){
   col<-columns[[k]];v<-d[[col]][i]
   text<-fmt(v,col)
   if(is.character(v))text<-esc(v)
   paste0('<td>',text,'</td>')
  },character(1))
  paste0('<tr>',paste(z,collapse=''),'</tr>')
 },character(1))
 paste0('<div class="scroll"><table>',head,'<tbody>',paste(body,collapse=''),'</tbody></table></div>')
}
section<-function(title,body,opened=FALSE){
 paste0('<details',if(opened)' open' else '', '><summary>',esc(title),'</summary><div class="inside">',body,'</div></details>')
}
fmtInt<-function(x)if(length(x)&&is.finite(x))as.character(as.integer(x))else '0'

primary_n<-as.integer(prim$N[1]);sensitivity_n<-as.integer(sens$N[1])
family_columns<-c('cohort','test_type','outcome_family','comparisons_listed','p_values_estimable',
 'nominal_p_below_0_05','BH_p_below_0_05','not_testable')
count_sorted<-counts[order(counts$cohort,counts$test_type,match(counts$outcome_family,c('Primary','Secondary','Exploratory'))),,drop=FALSE]
summary_assoc<-anyassoc[order(anyassoc$cohort,anyassoc$predictor),,drop=FALSE]
subprim<-sub[sub$outcome=='mean_intended_pumps',,drop=FALSE]
subprim<-subprim[order(subprim$cohort,subprim$predictor,subprim$category),,drop=FALSE]
assoc_best<-assoc[is.finite(assoc$p),,drop=FALSE]
assoc_best<-assoc_best[order(assoc_best$p_BH,assoc_best$p),,drop=FALSE]
rs<-research[research$outcome=='mean_intended_pumps',,drop=FALSE]
rs<-rs[order(rs$cohort,rs$researcher),,drop=FALSE]
if(!"presentation"%in%names(figs))figs$presentation<-"manuscript"
figs<-figs[order(figs$presentation,figs$relative_to_build_root),,drop=FALSE]
figs$open<-vapply(seq_len(nrow(figs)),function(i)link(figs$relative_to_build_root[[i]],'View PNG'),character(1))
figure_html<-paste0('<div class="scroll"><table><thead><tr><th>Figure</th><th>Cohort</th><th>Style</th><th>Presentation</th><th>Location</th></tr></thead><tbody>',
 paste(vapply(seq_len(nrow(figs)),function(i)paste0('<tr><td>',esc(figs$figure_id[[i]]),'</td><td>',esc(figs$cohort[[i]]),
 '</td><td>',esc(figs$style[[i]]),'</td><td>',esc(figs$presentation[[i]]),'</td><td>',figs$open[[i]],'</td></tr>'),character(1)),collapse=''),'</tbody></table></div>')

start<-c(
'<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">',
'<title>BART | Complete research output</title>',
'<style>',
'body{font:15px/1.5 system-ui,-apple-system,"Segoe UI",Arial,sans-serif;background:#f7f8fa;color:#17212b;margin:0}',
'main{max-width:1250px;margin:0 auto;padding:28px 24px 80px}h1{font-size:27px;margin:0 0 4px}h2{font-size:20px;margin:23px 0 8px}p{margin:7px 0 13px}.muted{color:#53606d}',
'.intro{padding:19px 24px;background:white;border:1px solid #d9e0e8;border-radius:10px;margin-bottom:16px}',
'.warn{padding:13px 15px;border-left:4px solid #7c6c4f;background:#fcfbf6;margin:16px 0}',
'.stats{display:flex;flex-wrap:wrap;gap:12px;margin:18px 0}.stat{padding:12px 17px;background:#fff;border:1px solid #d9e0e8;border-radius:8px;min-width:140px}.stat b{display:block;font-size:22px}',
'details{background:#fff;border:1px solid #d9e0e8;border-radius:9px;margin:12px 0;overflow:hidden}',
'summary{font-weight:650;cursor:pointer;padding:15px 19px;background:#f1f5f8}.inside{padding:15px 19px 20px}',
'.scroll{overflow:auto;max-height:530px;border:1px solid #e4e8ed;border-radius:7px}table{width:100%;border-collapse:collapse;font-size:12.5px;white-space:nowrap}',
'th{text-align:left;position:sticky;top:0;background:#eff3f6;font-weight:650}td,th{padding:8px 10px;border-bottom:1px solid #e9edf0}tbody tr:nth-child(even){background:#fbfcfd}',
'a{color:#174c80;text-decoration:underline;text-underline-offset:2px}.links{display:flex;gap:16px;flex-wrap:wrap;margin:10px 0 16px}',
'.note{font-size:13px;color:#506070;margin:9px 0}.subhead{font-weight:650;margin:20px 0 6px}',
'</style></head><body><main>',
'<div class="intro"><h1>BART — complete research report</h1><p class="muted">One navigation page for the full output; all statistics are from the saved study tables or exploratory post-analysis files.</p>',
'<div class="links">',link('01_Figures/Figure_Index.csv','All figure paths'),
link('02_Results/Primary_Outcome_Tests.csv','Primary results'),
link('04_Demographics/00_Subgroup_Paired_Results.csv','Subgroup means, SD and p'),
link('04_Demographics/00_Association_Overview.csv','Demographic association p-values'),
link('00_FILE_INDEX.csv','Every file'),'</div></div>',
'<div class="stats"><div class="stat"><b>',fmtInt(primary_n),'</b>Primary participants</div><div class="stat"><b>',fmtInt(sensitivity_n),
'</b>Sensitivity participants</div>',paste0('<div class="stat"><b>',fmtInt(nrow(figs)),'</b>Canonical figures</div>'),'<div class="stat"><b>',
fmtInt(nrow(sub)),'</b>Subgroup/outcome rows</div></div>',
'<div class="warn"><strong>Inference status:</strong> the approved source statistics may still be marked TEST / PROVISIONAL. Passing the pipeline does not authorize presenting these as confirmed study inference. Read ',
link('02_Results/00_Analysis_Status.txt','Analysis Status'),'. Subgroup and researcher tests are exploratory; small cells have no inferential p-value.</div>',
'<h2>1. Primary and secondary outcomes</h2>',
'<p>Gray and red values represent paired within-participant conditions. Positive difference = red exceeds gray. One-sided p appears only for the preconfigured primary outcome.</p>',
section('Primary cohort — main and four secondary outcomes',html_table(prim,names(prim),names(prim)),TRUE),
section(paste0('Sensitivity cohort — ',sensitivity_n-primary_n,' participants added back'),html_table(sens,names(sens),names(sens)),TRUE),
'<h2>2. Demographics — two different questions</h2>',
'<p><strong>Between-group association:</strong> does the red-minus-gray change depend on the configured demographic predictors? A significant subgroup p alone does NOT prove an association between groups.</p>',
'<p><strong>Within-subgroup comparison:</strong> for participants in each category, what are the gray/red means and SDs, paired difference, confidence interval and p-value?</p>',
section('A. Does each demographic correlate with ANY outcome?',
 paste0('<p>Tested outcomes, number of unadjusted p values below .05, number surviving Benjamini–Hochberg correction, and the smallest p-value. “None estimable” does not mean no relationship.</p>',
 html_table(summary_assoc,c('cohort','predictor','tested','p_below_0_05','BH_below_0_05','smallest_p','smallest_p_outcome','smallest_p_BH')),
 '<p>',link('04_Demographics/00_Association_Overview.csv','Full demographic-by-outcome association tests and p-values'),'</p>'),TRUE),
section('B. Subgroup means, SDs, paired effects and p-values — primary outcome',
 paste0('<p>Age bands are convenience descriptive bins; age is also analyzed continuously. “Descriptive only” means the group is too small or the paired difference is not estimable. All 10 outcomes and both cohorts are in the linked CSV.</p>',
 html_table(subprim,c('cohort','predictor','category','n','gray_mean','gray_sd','red_mean','red_sd','mean_red_minus_gray','ci95_lower','ci95_upper','cohens_dz','p_two_sided','p_BH_within_cohort','test_status')),
 '<p>',link('04_Demographics/00_Subgroup_Paired_Results.csv','Full subgroup paired tests: primary, secondary, and exploratory outcomes'),'</p>'),TRUE),
section('C. Number of comparisons reaching p < .05',
 paste0('<p>Separate types of tests and all three outcome families. “Nominal” is p &lt; .05 without correction. “BH” is p &lt; .05 after false-discovery-rate adjustment <em>within each cohort and test family</em>.</p>',
 html_table(count_sorted,family_columns),
 '<p>These are exploratory <em>counts of tests</em>, not a statement that this many genuine effects were discovered. Primary and sensitivity cohorts overlap and are not independent replications.</p>',
 '<p>',link('04_Demographics/00_Significance_Counts.csv','Download complete significance counts'),'</p>'),TRUE),
section('D. Strongest demographic–outcome associations (ranked)',
 paste0('<p>These are the smallest p-values, not proof of robust relationships. Inspect the adjusted p and group sizes.</p>',
 html_table(assoc_best,c('cohort','predictor','outcome_family','outcome','n','measure','effect','p','p_BH','reason_not_tested'),limit=25),
 '<p>',link('04_Demographics/00_Association_Overview.csv','All testable and non-testable associations'),'</p>')),
'<h2>3. Researcher and exploratory checks</h2>',
section('Researcher differences (descriptive; NOT proof of influence)',
 paste0('<p>Each researcher’s gray and red means, difference, CI and within-researcher p for the primary outcome. Whether researcher-to-researcher differences are detectable is tested separately with condition order adjustment.</p>',
 html_table(rs,c('cohort','researcher','n','gray_mean','gray_sd','red_mean','red_sd','mean_red_minus_gray','ci_lower','ci_upper','paired_p_two_sided','paired_test_status')),
 '<p>',link('06_Researcher_Audit/03_Researcher_Heterogeneity_Tests.csv','Between-researcher comparisons (order-adjusted p)'),
 ' · ',link('06_Researcher_Audit/01_Enrollment_And_Order.csv','Enrollment and presentation order'),'</p>',
 '<p class="note">Some p-values use randomization-based approximations: software shuffles assignments to estimate how unusual the observed imbalance is. Those are methodological checks, not additional outcomes. An apparent researcher effect can reflect recruitment or context.</p>')),
section('Decision time (exploratory)',
 paste0('<p>PsyToolkit decision time can include reading instructions/help; it is not isolated motor/cognitive reaction time.</p>',
 html_table(rt,c('cohort','measure','n_paired','paired_red_minus_gray','two_sided_p','test_status')),
 '<p>',link('05_Exploratory/02_Reaction_Time/RT_Data_Quality.csv','Timing quality checks'),'</p>')),
section('Correlations among outcomes',
 paste0('<p>Correlation of participant-level red-minus-gray change scores for each pair of outcomes (Pearson and Spearman); exploratory and BH-adjusted.</p>',
 '<p>',link('05_Exploratory/01_Correlations/Pairwise_Outcome_Associations/Primary_Pairwise.csv','Primary cohort correlations'),
 ' · ',link('05_Exploratory/01_Correlations/Pairwise_Outcome_Associations/Sensitivity_Pairwise.csv','Sensitivity correlations'),'</p>')),
'<h2>4. Figures and verification</h2>',
section(paste('All',nrow(figs),'canonical manuscript figures'),figure_html,TRUE),
section('Verification, provenance and detailed data',
 paste0('<p>Native versus recomputed values are <strong>verification diagnostics</strong>, not independent behavioral outcomes.</p>',
 '<p>',link('07_Verification/Native_vs_Recomputed.csv','Native vs recomputed'),
 ' · ',link('07_Verification/Researcher_Assignment_And_Missingness.csv','Researcher mapping and missingness'),
 ' · ',link('03_Clean_Data/Primary_Analysis_Ready.csv','Primary participant-level data'),
 ' · ',link('99_Build_Info/BUILD_VALIDATION.csv','Validation summary'),'</p>')),
'<p class="note">Private report — do not upload to public GitHub. Use the synthetic demo when demonstrating the repository. No participant approvals or source calculations are modified by this view.</p>',
'</main></body></html>'
)
out<-file.path(root,'00_READ_THIS_FIRST.html')
writeLines(start,out,useBytes=TRUE)
if(!file.exists(out)||file.info(out)$size<3000L)stop('Reader dashboard was not generated',call.=FALSE)
cat('READER DASHBOARD COMPLETE: ',out,'; subgroup rows=',nrow(sub),'; association rows=',nrow(assoc),'\n',sep='')
