# v58.19.9 - One complete, isolated paired-schema post-analysis delivery.
# Never runs scoring, changes participant review or overwrites prior outputs.
[CmdletBinding()]
param(
 [string]$RunName='',
 [string]$ReportZip='',
 [string]$FigureConfig='',
 [string]$ReportConfig='',
 [string]$AuditConfig='',
 [switch]$Demo,
 [switch]$OpenFolder
)
$ErrorActionPreference='Stop'
$repo=$PSScriptRoot
$suite=Join-Path $repo 'complete_suite'
$working=$null
$published=$null
function Need([string]$p) {
 if(-not(Test-Path -LiteralPath $p -PathType Leaf)) {throw ('Missing required file: '+$p)}
}
function RScriptPath {
 $resolver=Join-Path $repo 'scripts\Resolve-Interactive-R.ps1';Need $resolver
 $lines=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $resolver)
 if($LASTEXITCODE -ne 0){throw 'Rscript discovery failed'}
 $rr=@($lines|Where-Object {$_ -like 'R_PATH=*'})
 $ll=@($lines|Where-Object {$_ -like 'LIB_PATH=*'})
 if($rr.Count -ne 1){throw 'Cannot identify exactly one Rscript executable'}
 if($ll.Count -eq 1){$env:R_LIBS_USER=$ll[0].Substring(9)}
 $path=$rr[0].Substring(7);Need $path
 return $path
}
function CopyTree([string]$src,[string]$relative,[string[]]$exclude=@()){
 if(-not(Test-Path -LiteralPath $src -PathType Container)){return}
 $base=Join-Path $publication $relative
 foreach($file in @(Get-ChildItem -LiteralPath $src -File -Recurse)){
  if($file.Name -in $exclude){continue}
  $tail=$file.FullName.Substring($src.Length).TrimStart([char[]]@('\','/'))
  $dest=Join-Path $base $tail
  New-Item -ItemType Directory -Path (Split-Path -Parent $dest) -Force|Out-Null
  Copy-Item -LiteralPath $file.FullName -Destination $dest -Force
 }
}
function CopyOne([string]$source,[string]$relative,[switch]$Optional){
 if(-not(Test-Path -LiteralPath $source -PathType Leaf)){
  if($Optional){return}
  throw ('Required generated output missing: '+$source)
 }
 $target=Join-Path $publication $relative
 New-Item -ItemType Directory -Path (Split-Path -Parent $target) -Force|Out-Null
 Copy-Item -LiteralPath $source -Destination $target -Force
}
function CheckSource([string]$base,[switch]$Quiet){
 $paths=@(
  '03_Processed\Primary_Participant_Summaries.csv',
  '01_Verification\00_Verification_Master.xlsx',
  '04_Analysis\red_minus_gray\Primary\Outcome_Results.csv',
  '04_Analysis\Demographics\Reviewed_Category_Counts.csv',
  '04_Analysis\Exploratory\Demographic_Counts.csv',
  '04_Analysis\Exploratory\Age_Bands.csv',
  '04_Analysis\Exploratory\Demographic_Condition_Effects.csv',
  '04_Analysis\Exploratory\Demographic_Associations.csv',
  '04_Analysis\Exploratory\Demographic_Order_Adjusted.csv',
  '04_Analysis\Exploratory\Outcome_Correlations.csv',
  '04_Analysis\Exploratory\Age_Correlations.csv'
 )
 $missing=@($paths|Where-Object {-not(Test-Path -LiteralPath (Join-Path $base $_) -PathType Leaf)})
 $sd=Join-Path $base '03_Processed'
 $sens=@()
 if(Test-Path -LiteralPath $sd -PathType Container){
  $sens=@(Get-ChildItem -LiteralPath $sd -Filter 'Sensitivity_*_Participant_Summaries.csv' -File)
 }
 if($sens.Count -ne 1){$missing+= 'Exactly one sensitivity participant summary'}else{
  $cohort=$sens[0].BaseName -replace '_Participant_Summaries$',''
  if($cohort -cnotmatch '^Sensitivity_[A-Za-z0-9_-]+$' -or -not(Test-Path -LiteralPath (Join-Path $base ('04_Analysis/red_minus_gray/'+$cohort+'/Outcome_Results.csv')) -PathType Leaf)){$missing+='Matching sensitivity outcome results'}
 }
 if($missing.Count){
  if(-not $Quiet){throw ('Missing/inconsistent report source: '+($missing -join '; '))}
  return $false
 }
 return $true
}
function ExtractZip([string]$zip,[string]$dest,[string]$run){
 Need $zip
 Add-Type -AssemblyName System.IO.Compression.FileSystem
 New-Item -ItemType Directory -Path $dest -Force|Out-Null
 $archive=[IO.Compression.ZipFile]::OpenRead($zip)
 try {
  $prefix=$run+'/Private_Report/'
  $allow='^(03_Processed/(Primary_Participant_Summaries|Sensitivity_[A-Za-z0-9_-]+_Participant_Summaries)\.csv|01_Verification/(00_Verification_Master|03_Demographic_Groupings)\.xlsx|02_Preprocessed/Balloon_Trials_Long\.csv|04_Analysis/Demographics/Reviewed_Category_Counts\.csv|04_Analysis/Exploratory/(Demographic_Counts|Age_Bands|Demographic_Condition_Effects|Demographic_Associations|Demographic_Order_Adjusted|Outcome_Correlations|Age_Correlations)\.csv|04_Analysis/red_minus_gray/(Primary|Sensitivity_[A-Za-z0-9_-]+)/Outcome_Results\.csv|06_Diagnostics/Tables/(Native_Reconciliation|Mechanical_Checks|Trial_Field_Missingness)\.csv)$'
  $n=0
  foreach($entry in $archive.Entries){
   $name=$entry.FullName.Replace('\','/')
   if(-not $name.StartsWith($prefix,[StringComparison]::Ordinal)){continue}
   $rel=$name.Substring($prefix.Length)
   if($rel -cnotmatch $allow){continue}
   $target=Join-Path $dest ($rel.Replace('/','\'))
   New-Item -ItemType Directory -Path (Split-Path -Parent $target) -Force|Out-Null
   $input=$entry.Open();$output=[IO.File]::Create($target)
   try{$input.CopyTo($output)}finally{$output.Dispose();$input.Dispose()}
   $n++
  }
  Write-Host ('REPORT ZIP: extracted '+$n+' allowlisted files for '+$run)
 }finally{$archive.Dispose()}
 [void](CheckSource $dest)
}
function InvokeR([string]$label,[string]$file,[string[]]$arguments){
 Need $file
 Write-Host ('=== '+$label+' ===')
 & $rscript --vanilla $file @arguments
 if($LASTEXITCODE -ne 0){throw ($label+' failed (R exit '+$LASTEXITCODE+')')}
}
function CsvRows([string]$file){return @(Import-Csv -LiteralPath $file).Count}
try {
 if($Demo){$RunName='SYNTHETIC_COMPLETE_DEMO'}
 if($RunName -cnotmatch '^[A-Za-z][A-Za-z0-9_-]{1,63}$'){throw 'Invalid run name'}
 $configDir=if($Demo){Join-Path $suite 'configs\fictional_paired'}elseif($env:BART_REPORT_CONFIG_DIR){$env:BART_REPORT_CONFIG_DIR}else{Join-Path $repo ('workspace\runs\'+$RunName+'\profile')}
 if(-not $FigureConfig){$FigureConfig=Join-Path $configDir 'main_figures.yml'}
 if(-not $ReportConfig){$ReportConfig=Join-Path $configDir 'report_view.yml'}
 if(-not $AuditConfig){$AuditConfig=Join-Path $configDir 'association_audit.yml'}
 foreach($f in @($FigureConfig,$ReportConfig,$AuditConfig)){Need $f}
 if(-not $Demo){
  $stateFile=Join-Path $repo ('workspace\runs\'+$RunName+'\state.json');Need $stateFile
  $state=Get-Content -LiteralPath $stateFile -Raw|ConvertFrom-Json
  if([string]$state.name -cne $RunName){throw 'State belongs to a different approved run'}
  $original=Join-Path $repo ('outputs\'+$RunName)
  if(-not(Test-Path -LiteralPath $original -PathType Container)){throw 'Original approved output missing'}
  if([IO.Path]::GetFullPath([string]$state.output_folder) -ine [IO.Path]::GetFullPath($original)){
   throw 'Run state output does not match approved output path'
  }
 }
 $rscript=RScriptPath
 $base=Join-Path $repo ('outputs\_complete\'+$RunName)
 New-Item -ItemType Directory -Path $base -Force|Out-Null
 $stamp=Get-Date -Format 'yyyyMMdd_HHmmss_fff'
 $final=Join-Path $base ('C_'+$stamp)
 if(Test-Path -LiteralPath $final){throw 'Unique completed output already exists'}
 $working=Join-Path $env:TEMP ('BART_Complete_'+[guid]::NewGuid().ToString('N'))
 $renderRoot=Join-Path $working 'render'
 $publication=Join-Path $working 'publication'
 $auditRoot=Join-Path $working 'audit'
 foreach($dir in @($renderRoot,$publication)){
  New-Item -ItemType Directory -Path $dir -Force|Out-Null
 }
 Write-Host ('COMPLETE OUTPUT '+ $(if($Demo){'SYNTHETIC DEMO'}else{$RunName}))
 Write-Host ('FRESH FINAL FOLDER: '+$final)
 $private=$null
 if($Demo){
  $private=Join-Path $working 'demo\Private_Report'
  InvokeR 'Create entirely synthetic complete-report input' (Join-Path $suite 'tests\Generate-CompleteDemo.R') @($private)
  [void](CheckSource $private)
 }else{
  if($ReportZip){
   $private=Join-Path $working 'extracted\Private_Report'
   ExtractZip $ReportZip $private $RunName
  }else{
   $candidates=@(
    (Join-Path $repo ('outputs\_reports\'+$RunName+'\Private_Report')),
    (Join-Path $original 'Private_Report')
   )
   foreach($candidate in $candidates){
    if((Test-Path -LiteralPath $candidate -PathType Container) -and (CheckSource $candidate -Quiet)){
     $private=$candidate;break
    }
   }
   if(-not $private){
    $candidates=@(
     (Join-Path $HOME ('Downloads\'+$RunName+'.zip')),
     (Join-Path $repo ('outputs\_exports\'+$RunName+'.zip')),
     (Join-Path $repo ('outputs\_exports\'+$RunName+'\'+$RunName+'.zip')),
     (Join-Path $original ($RunName+'.zip'))
    )
    $z=@($candidates|Where-Object {Test-Path -LiteralPath $_ -PathType Leaf})
    if($z.Count -eq 0){throw 'No complete private source in outputs/_reports or matching ZIP. Use -ReportZip C:\path\to\run.zip'}
    $private=Join-Path $working 'extracted\Private_Report'
    ExtractZip $z[0] $private $RunName
   }
  }
 }
 Write-Host ('APPROVED REPORT SOURCE: '+$private)
 $inputHashes=@()
 $sources=@(
  (Join-Path $private '03_Processed\Primary_Participant_Summaries.csv'),
  (Get-ChildItem -LiteralPath (Join-Path $private '03_Processed') -Filter 'Sensitivity_*_Participant_Summaries.csv' -File|Select-Object -First 1 -ExpandProperty FullName),
  (Join-Path $private '01_Verification\00_Verification_Master.xlsx')
 )
 foreach($f in $sources){$inputHashes+= [pscustomobject]@{source=$f;sha256=(Get-FileHash -LiteralPath $f -Algorithm SHA256).Hash}}
 InvokeR '1/3 Main figure rendering' (Join-Path $suite 'scripts\Render-MainFigures.R') @($renderRoot,$FigureConfig,(Join-Path $private '03_Processed'))
 InvokeR '2/3 Statistical, demographic, RT and verification report' (Join-Path $suite 'scripts\Build-ReadableReport.R') @($renderRoot,$private,$ReportConfig)
 InvokeR '3/3 Demographic associations and researcher audit' (Join-Path $suite 'scripts\Build-AssociationAudit.R') @($private,$AuditConfig,$auditRoot,$RunName)
 foreach($h in $inputHashes){
  if((Get-FileHash -LiteralPath $h.source -Algorithm SHA256).Hash -ne $h.sha256){throw 'Report source changed during rendering: '+$h.source}
 }
 Write-Host '=== Assemble one readable build ==='
 $figRoot=Join-Path $renderRoot '00_MAIN_FIGURES'
 $readRoot=Join-Path $renderRoot '01_RESEARCH_REPORT'
 $figureRaw=Join-Path $figRoot 'Figure_Index.csv'
 $reportRaw=Join-Path $readRoot 'REPORT_INDEX.csv'
 $auditRaw=Join-Path $auditRoot '00_FILE_INDEX.csv'
 foreach($f in @($figureRaw,$reportRaw,$auditRaw)){Need $f}
 CopyTree (Join-Path $figRoot 'Primary') '01_Figures\Primary'
 CopyTree (Join-Path $figRoot 'Secondary') '01_Figures\Secondary'
 foreach($preset in @('Manuscript','Poster')){CopyTree (Join-Path $figRoot $preset) ('01_Figures\'+$preset)}
 CopyTree (Join-Path $renderRoot 'Other_Figures') '01_Figures\Other_Unselected'
 CopyOne (Join-Path $figRoot 'READ_ME_FIRST.txt') '01_Figures\README.txt'
 foreach($f in @('Figure_Values_And_CIs.csv','Figure_Settings.csv','Overlay_Mean_Lines.csv')){
  CopyOne (Join-Path $figRoot $f) ('01_Figures\Figure_QA\'+$f)
 }
 CopyTree (Join-Path $readRoot '01_Results') '02_Results'
 CopyTree (Join-Path $readRoot '02_Processed') '03_Clean_Data'
 CopyTree (Join-Path $readRoot '03_Verification') '07_Verification'
 CopyTree (Join-Path $readRoot '04_Demographics') '04_Demographics\01_Descriptive'
 CopyTree (Join-Path $readRoot '05_Exploratory\Correlations') '05_Exploratory\01_Correlations\Source_Engine'
 $rtRoot=Join-Path $readRoot '05_Exploratory\Reaction_Time'
 if(Test-Path -LiteralPath $rtRoot){
  foreach($f in @(Get-ChildItem -LiteralPath $rtRoot -File)){
   $target=if($f.Extension -ieq '.png'){'01_Figures\Exploratory\Reaction_Time\'+$f.Name}else{'05_Exploratory\02_Reaction_Time\'+$f.Name}
   CopyOne $f.FullName $target
  }
 }
 CopyOne (Join-Path $auditRoot '00_Outcome_Dictionary.csv') '00_OUTCOME_DICTIONARY.csv'
 CopyOne (Join-Path $auditRoot '01_Demographics\00_Inputs_And_Researcher_Mapping.csv') '07_Verification\Researcher_Assignment_And_Missingness.csv'
 CopyOne (Join-Path $auditRoot '01_Demographics\01_Demographic_Outcome_Associations.csv') '04_Demographics\02_Outcome_Associations\Demographic_Outcome_Associations.csv'
 CopyOne (Join-Path $auditRoot '01_Demographics\02_Category_Means.csv') '04_Demographics\02_Outcome_Associations\Category_Means.csv' -Optional
 CopyOne (Join-Path $auditRoot '01_Demographics\03_ASSOCIATION_START_HERE.csv') '04_Demographics\00_Association_Overview.csv'
 CopyOne (Join-Path $auditRoot '01_Demographics\04_SUBGROUP_MEANS_AND_P.csv') '04_Demographics\00_Subgroup_Paired_Results.csv'
 CopyOne (Join-Path $auditRoot '01_Demographics\05_HOW_MANY_TESTS_ARE_SIGNIFICANT.csv') '04_Demographics\00_Significance_Counts.csv'
 CopyOne (Join-Path $auditRoot '01_Demographics\06_DEMOGRAPHIC_ANY_ASSOCIATION.csv') '04_Demographics\00_Any_Association.csv'
 CopyTree (Join-Path $auditRoot '02_Outcome_Correlations') '05_Exploratory\01_Correlations\Pairwise_Outcome_Associations'
 CopyTree (Join-Path $auditRoot '03_Researcher_Audit') '06_Researcher_Audit'
 CopyTree (Join-Path $auditRoot '04_Figures') '01_Figures\Exploratory\Researcher_Audit'
 # The original figure CSV contains absolute paths into the temporary staging
 # area. Rewrite each destination to a portable path relative to this build.
 $figureIndex=@(Import-Csv -LiteralPath $figureRaw)
 $canonical=@()
 foreach($fig in $figureIndex){
  $path=[string]$fig.destination
  $normalized=$path.Replace('\','/')
  $sep='/00_MAIN_FIGURES/';$start=$normalized.IndexOf($sep,[StringComparison]::OrdinalIgnoreCase)
  if($start -ge 0){$relative='01_Figures/'+$normalized.Substring($start+$sep.Length)}else{
   $sep='/Other_Figures/';$start=$normalized.IndexOf($sep,[StringComparison]::OrdinalIgnoreCase)
   if($start -lt 0){throw ('Unexpected figure location: '+$path)}
   $relative='01_Figures/Other_Unselected/'+$normalized.Substring($start+$sep.Length)
  }
  Need (Join-Path $publication $relative)
  $canonical+=[pscustomobject]@{
   figure_id=$fig.figure_id;cohort=$fig.cohort;style=$fig.style
   relative_to_build_root=$relative
   primary_n=$fig.n_primary;sensitivity_n=$fig.n_sensitivity
   ci_method=$fig.ci_method;layout=$fig.layout;outcome=$fig.outcome;presentation=$fig.presentation;base_figure_id=$fig.base_figure_id
  }
 }
 $canonical|Export-Csv -LiteralPath (Join-Path $publication '01_Figures\Figure_Index.csv') -NoTypeInformation -Encoding UTF8
 # Mandatory completeness checks BEFORE publishing the output folder.
 if($canonical.Count -lt 1 -or @($canonical.figure_id | Sort-Object -Unique).Count -ne $canonical.Count -or @($canonical.relative_to_build_root | Sort-Object -Unique).Count -ne $canonical.Count){throw 'Missing or duplicate canonical figure index entries'}
 foreach($fig in $canonical){if((Get-Item -LiteralPath (Join-Path $publication $fig.relative_to_build_root)).Length -lt 1000){throw 'Figure appears empty'}}
 foreach($name in @('Primary_Outcome_Tests.csv','Sensitivity_Outcome_Tests.csv')){
  $p=Join-Path $publication ('02_Results\'+$name);Need $p
  if((CsvRows $p) -ne 5){throw ('Expected exactly five outcomes: '+$name)}
 }
 foreach($name in @('Primary_Analysis_Ready.csv','Sensitivity_Analysis_Ready.csv')){Need (Join-Path $publication ('03_Clean_Data\'+$name))}
 foreach($f in @(
   '04_Demographics\00_Association_Overview.csv',
   '04_Demographics\00_Subgroup_Paired_Results.csv',
   '04_Demographics\00_Significance_Counts.csv',
   '04_Demographics\00_Any_Association.csv'
 )){Need (Join-Path $publication $f)}
 $sg=@(Import-Csv -LiteralPath (Join-Path $publication '04_Demographics\00_Subgroup_Paired_Results.csv'))
 if($sg.Count -lt 10){throw 'Subgroup table unexpectedly empty'}
 foreach($family in @('Primary','Secondary','Exploratory')){
  foreach($cohort in @('Primary','Sensitivity')){
   if(@($sg|Where-Object {$_.cohort -eq $cohort -and $_.outcome_family -eq $family}).Count -eq 0){
    throw ('Subgroup table missing '+$cohort+' / '+$family)
   }
  }
 }
 foreach($key in @('gray_mean','gray_sd','red_mean','red_sd','mean_red_minus_gray','p_two_sided','p_BH_within_cohort','test_status')){
  if($key -notin $sg[0].PSObject.Properties.Name){throw ('Subgroup detail missing column: '+$key)}
 }
 $sig=@(Import-Csv -LiteralPath (Join-Path $publication '04_Demographics\00_Significance_Counts.csv'))
 if($sig.Count -ne 12){throw ('Expected 12 significance-count groups, found '+$sig.Count)}
 foreach($line in $sig){
  if([int]$line.comparisons_listed -ne ([int]$line.p_values_estimable + [int]$line.not_testable)){
   throw ('Significance-count accounting mismatch: '+$line.cohort+' / '+$line.test_type)
  }
  if([int]$line.BH_p_below_0_05 -gt [int]$line.p_values_estimable -or
     [int]$line.nominal_p_below_0_05 -gt [int]$line.p_values_estimable){
   throw 'Impossible significance count'
  }
 }
 foreach($f in @(
   '05_Exploratory\02_Reaction_Time\RT_Data_Quality.csv',
   '05_Exploratory\02_Reaction_Time\RT_Exploratory_Condition_Comparison.csv',
   '04_Demographics\02_Outcome_Associations\Demographic_Outcome_Associations.csv',
   '05_Exploratory\01_Correlations\Pairwise_Outcome_Associations\Primary_Pairwise.csv',
   '05_Exploratory\01_Correlations\Pairwise_Outcome_Associations\Sensitivity_Pairwise.csv',
   '06_Researcher_Audit\01_Enrollment_And_Order.csv',
   '06_Researcher_Audit\02_Outcome_Differences_By_Researcher.csv',
   '06_Researcher_Audit\03_Researcher_Heterogeneity_Tests.csv',
   '07_Verification\Researcher_Assignment_And_Missingness.csv',
   '07_Verification\Native_vs_Recomputed.csv'
 )){Need (Join-Path $publication $f)}
 $pstats=@(Import-Csv -LiteralPath (Join-Path $publication '02_Results\Primary_Outcome_Tests.csv'))
 $sstats=@(Import-Csv -LiteralPath (Join-Path $publication '02_Results\Sensitivity_Outcome_Tests.csv'))
 $directional=@($pstats[0].PSObject.Properties.Name|Where-Object {$_ -like 'One-sided p*'})
 $sdir=@($sstats[0].PSObject.Properties.Name|Where-Object {$_ -like 'One-sided p*'})
 if($directional.Count -gt 1 -or $directional.Count -ne $sdir.Count -or ($directional.Count -eq 1 -and $directional[0] -cne $sdir[0])){throw 'Directional column mismatch'}
 foreach($cohortName in @('Primary','Sensitivity')){
  $tbl=if($cohortName -eq 'Primary'){$pstats}else{$sstats}
  $chosen=@($tbl|Where-Object {$_.outcome -eq 'Mean intended pumps'})
  if($chosen.Count -ne 1){throw 'Primary outcome absent or duplicated'}
  if($directional.Count -eq 1){
   foreach($row in $tbl){
    $one=$row.PSObject.Properties[$directional[0]].Value
    if($row.outcome -eq 'Mean intended pumps'){
     $parsed=0.0
     if(-not [double]::TryParse([string]$one,[ref]$parsed) -or [double]::IsNaN($parsed) -or $parsed -lt 0 -or $parsed -gt 1){throw 'Primary directional p missing/invalid'}
    }elseif($one -ne 'N/A'){throw 'Secondary directional column must be N/A'}
   }
  }
 }
 $rtt=@(Import-Csv -LiteralPath (Join-Path $publication '05_Exploratory\02_Reaction_Time\RT_Exploratory_Condition_Comparison.csv'))
 if($rtt.Count -ne 4){throw ('Expected both cohorts x mean/median RT (4 rows), found '+$rtt.Count)}
 # The demo must exercise estimable paired RT t-tests. Real research data
 # may legitimately have essentially constant differences; those cases
 # remain in the report with test_status and a blank inferential p-value.
 if($Demo){
  foreach($entry in $rtt){
   $pv=0.0
   if($entry.test_status -ne 'estimated' -or
      -not [double]::TryParse([string]$entry.two_sided_p,[ref]$pv) -or
      [double]::IsNaN($pv) -or $pv -lt 0 -or $pv -gt 1){
    throw ('Synthetic RT inference did not produce a valid paired test: '+$entry.cohort+' / '+$entry.measure)
   }
  }
 }
 $assoc=@(Import-Csv -LiteralPath (Join-Path $publication '04_Demographics\02_Outcome_Associations\Demographic_Outcome_Associations.csv'))
 foreach($f in @('Primary','Secondary','Exploratory')){
  if(-not(@($assoc|Where-Object {$_.outcome_family -eq $f}).Count -gt 0)){
   throw ('Demographic-outcome associations missing family: '+$f)
  }
 }
 # Verification must reflect the actual accepted/sensitivity cohort sizes.
 $pdata=@(Import-Csv -LiteralPath (Join-Path $publication '03_Clean_Data\Primary_Analysis_Ready.csv'))
 $sdata=@(Import-Csv -LiteralPath (Join-Path $publication '03_Clean_Data\Sensitivity_Analysis_Ready.csv'))
 if($pdata.Count -ne [int]$canonical[0].primary_n -or $sdata.Count -ne [int]$canonical[0].sensitivity_n){
  throw 'Figure and processed cohort sample sizes disagree'
 }
 $info=Join-Path $publication '99_Build_Info';New-Item -ItemType Directory -Path $info -Force|Out-Null
 CopyOne $FigureConfig '99_Build_Info\Config_Figures.yml'
 CopyOne $ReportConfig '99_Build_Info\Config_Report.yml'
 CopyOne $AuditConfig '99_Build_Info\Config_Associations.yml'
 $inputManifest=@()
 foreach($h in $inputHashes){$inputManifest+= [pscustomobject]@{
  input_type=[IO.Path]::GetFileName($h.source);sha256=$h.sha256
 }}
 $inputManifest|Export-Csv -LiteralPath (Join-Path $info 'Input_Hashes.csv') -NoTypeInformation -Encoding UTF8
 $valid=[pscustomobject]@{run=$RunName;is_synthetic_demo=[bool]$Demo;generated_at=(Get-Date).ToString('o');
  primary_n=$pdata.Count;sensitivity_n=$sdata.Count;figure_count=$canonical.Count;
  primary_outcome_rows=$pstats.Count;sensitivity_outcome_rows=$sstats.Count;
  rt_comparison_rows=$rtt.Count;demographic_association_rows=$assoc.Count;
  validation='PASS';source_status='See 02_Results/00_Analysis_Status.txt'}
 $valid|Export-Csv -LiteralPath (Join-Path $info 'BUILD_VALIDATION.csv') -NoTypeInformation -Encoding UTF8
 # A separate reader-facing dashboard points to this assembled build, not temporary staging paths.
 InvokeR '4/4 Accessible report overview, subgroup p-values and significance counts' `
  (Join-Path $suite 'scripts\Build-ReaderDashboard.R') @($publication)
 Need (Join-Path $publication '00_READ_THIS_FIRST.html')
 $front=@(
 'COMPLETE BART OUTPUT - ONE INSPECTABLE RUN','',
 'OPEN 00_READ_THIS_FIRST.html FIRST. It links the whole report and explains demographic subgroups, effect sizes, p-values and caveats.',
 ('Run: '+$RunName),('Primary N: '+$pdata.Count+' | Sensitivity N: '+$sdata.Count),
 ('Canonical main figures: '+$canonical.Count+' | RT paired comparisons: '+$rtt.Count),'',
 '01_Figures/ - primary/secondary manuscript plots and separate exploratory RT/researcher figures.',
 '02_Results/ - primary and sensitivity outcome tables; primary-only one-sided p.',
 '03_Clean_Data/ - compact participant-level primary and sensitivity datasets.',
 '04_Demographics/ - sample description and demographic x outcome associations.',
 '05_Exploratory/ - within-outcome correlations, age correlations and decision times.',
 '06_Researcher_Audit/ - recruitment, order balance, effects by researcher, sensitivity checks.',
 '07_Verification/ - native vs calculated, coding decisions, researcher ID mapping.',
 '99_Build_Info/ - configuration snapshots, hashes and validation counts.',
 '00_FILE_INDEX.csv - every delivered output with relative location.',
 '',
 'CAUTIONS:',
 'The original analysis marks saved outcomes as provisional/test-mode; see 02_Results/00_Analysis_Status.txt.',
 'Study data must NOT be presented as approved inference merely because this report passed integrity tests.',
 'Researcher differences are exploratory associations, NOT evidence of experimenter misconduct.',
 'Decision time can include help/instruction reading; NOT a pure reaction time.',
 'Demographic comparisons are exploratory and may be sparse.',
 'Do not post this PRIVATE complete report to public GitHub; use the synthetic demo instead.',
 'The approved original outputs, scoring and participant decisions have not been modified.'
 )
 if($Demo){$front=@('!!! SYNTHETIC DEMO - NO REAL PARTICIPANTS, NOT RESEARCH INFERENCE !!!','')+$front}
 Set-Content -LiteralPath (Join-Path $publication 'START_HERE.txt') -Value $front -Encoding UTF8
 $entries=@()
 foreach($file in @(Get-ChildItem -LiteralPath $publication -Recurse -File)){
  if($file.Name -eq '00_FILE_INDEX.csv'){continue}
  $rel=$file.FullName.Substring($publication.Length).TrimStart([char[]]@('\','/')).Replace('\','/')
  $category=$rel.Split('/')[0]
  $kind=if($file.Extension -ieq '.png'){'Figure'}elseif($file.Extension -ieq '.csv'){'Table'}else{'Documentation/configuration'}
  $rows=$null;$columns=$null
  if($file.Extension -ieq '.csv'){
    $csv=@(Import-Csv -LiteralPath $file.FullName)
    $rows=$csv.Count
    if($rows -gt 0){$columns=$csv[0].PSObject.Properties.Count}
  }
  $entries+= [pscustomobject]@{relative_file=$rel;section=$category;type=$kind;rows=$rows;columns=$columns;size_bytes=$file.Length}
 }
 $entries|Sort-Object relative_file|Export-Csv -LiteralPath (Join-Path $publication '00_FILE_INDEX.csv') -NoTypeInformation -Encoding UTF8
 if(@($entries|Where-Object {$_.size_bytes -eq 0}).Count -gt 0){throw 'A delivered output is empty; refusing to publish'}
 # A fresh timestamped directory appears ONLY after all three generators,
 # the cross-section checks, and the portable index have succeeded.
 [IO.Directory]::Move($publication,$final)
 $published=$final
 Set-Content -LiteralPath (Join-Path $base 'LATEST_COMPLETE.txt') -Value $final -Encoding UTF8
 Write-Host '=== COMPLETE BUILD VALIDATED AND PUBLISHED ==='
 Write-Host ('FIGURES: '+$canonical.Count+' | PRIMARY: '+$pdata.Count+' | SENSITIVITY: '+$sdata.Count)
 Write-Host ('DEMOGRAPHIC ASSOCIATION ROWS: '+$assoc.Count+' | RT comparisons: '+$rtt.Count)
 Write-Host ('FILE INDEX: '+(Join-Path $final '00_FILE_INDEX.csv'))
 Write-Host ('OUTPUT: '+$final)
 if($OpenFolder){Start-Process explorer.exe -ArgumentList ('"'+$final+'"')}
 exit 0
}catch{
 Write-Host ('COMPLETE BUILD STOPPED: '+$_.Exception.Message)
 Write-Host 'No new complete report was published. Previous approved reports were not changed.'
 exit 1
}finally{
 if($working -and (Test-Path -LiteralPath $working -PathType Container)){
  Remove-Item -LiteralPath $working -Recurse -Force -ErrorAction SilentlyContinue
 }
}
