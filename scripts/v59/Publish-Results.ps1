# v59.1: Publish to outputs/_results. Repackage a validated engine result into one easy-to-browse output.
# Read-only towards the source; publish atomically only after checks pass.
[CmdletBinding()]
param(
 [Parameter(Mandatory=$true)][string]$RepositoryRoot,
 [Parameter(Mandatory=$true)][string]$RunName,
 [Parameter(Mandatory=$true)][string]$SourceFolder,
 [ValidateSet('Enhanced','Generic')][string]$Mode='Enhanced',
 [switch]$Synthetic,
 [switch]$OpenFolder,
 [string]$OutputRoot=''
)
$ErrorActionPreference='Stop'
if($RunName -cnotmatch '^[A-Za-z][A-Za-z0-9_-]{1,63}$'){throw 'Unsafe run name'}
if(-not(Test-Path -LiteralPath $SourceFolder -PathType Container)){throw ('Source report does not exist: '+$SourceFolder)}
$SourceFolder=(Resolve-Path -LiteralPath $SourceFolder).ProviderPath
$RepositoryRoot=(Resolve-Path -LiteralPath $RepositoryRoot).ProviderPath
if(-not $OutputRoot){$OutputRoot=Join-Path $RepositoryRoot 'outputs\_results'}
$root=Join-Path $OutputRoot $RunName
New-Item -ItemType Directory -Path $root -Force|Out-Null
$staging=Join-Path $root ('_INCOMPLETE_'+[guid]::NewGuid().ToString('N'))
$final=Join-Path $root ('R_'+(Get-Date -Format 'yyyyMMdd_HHmmss_fff')+'_'+[guid]::NewGuid().ToString('N').Substring(0,4))
$script:publishItems=New-Object System.Collections.Generic.List[object]
$script:sourceEvidence=New-Object System.Collections.Generic.List[object]
function AddFile([string]$source,[string]$dest,[string]$description,[switch]$Required){
 if(-not(Test-Path -LiteralPath $source -PathType Leaf)){
  if($Required){throw ('Required report file missing: '+$source)}
  return
 }
 if([IO.Path]::IsPathRooted($dest) -or $dest.Contains('..')){throw ('Unsafe destination: '+$dest)}
 $target=Join-Path $staging $dest
 $dir=Split-Path -Parent $target
 New-Item -ItemType Directory -Path $dir -Force|Out-Null
 Copy-Item -LiteralPath $source -Destination $target -Force
 if((Get-FileHash -LiteralPath $source -Algorithm SHA256).Hash -ne (Get-FileHash -LiteralPath $target -Algorithm SHA256).Hash){throw ('Copy check failed: '+$dest)}
 $script:publishItems.Add([pscustomobject]@{file=$dest.Replace('\','/');description=$description})
}
function AddFolder([string]$source,[string]$relative,[string]$description){
 if(-not(Test-Path -LiteralPath $source -PathType Container)){return}
 foreach($f in @(Get-ChildItem -LiteralPath $source -File -Recurse)){
  $sub=$f.FullName.Substring($source.Length).TrimStart([char[]]@('\','/'))
  AddFile $f.FullName (Join-Path $relative $sub) $description
 }
}
function AddNamed([string]$rel,[string]$out,[string]$description,[switch]$Required){
 AddFile (Join-Path $SourceFolder $rel) $out $description -Required:$Required
}
function WriteText([string]$rel,[string[]]$lines,[string]$description){
 $target=Join-Path $staging $rel
 New-Item -ItemType Directory -Path (Split-Path -Parent $target) -Force|Out-Null
 Set-Content -LiteralPath $target -Value $lines -Encoding UTF8
 $script:publishItems.Add([pscustomobject]@{file=$rel.Replace('\','/');description=$description})
}
$done=$false
try {
 New-Item -ItemType Directory -Path $staging -Force|Out-Null
 if($Mode -eq 'Enhanced'){
  foreach($test in @('02_Results\Primary_Outcome_Tests.csv','02_Results\Sensitivity_Outcome_Tests.csv','01_Figures\Figure_Index.csv','99_Build_Info\BUILD_VALIDATION.csv')){
   if(-not(Test-Path -LiteralPath (Join-Path $SourceFolder $test) -PathType Leaf)){throw ('Enhanced report preflight missing '+$test)}
  }
  $validation=@(Import-Csv -LiteralPath (Join-Path $SourceFolder '99_Build_Info\BUILD_VALIDATION.csv'))
  if($validation.Count -ne 1 -or $validation[0].validation -ne 'PASS') {throw 'Source complete report has no PASS validation record'}
  if(([bool]$Synthetic) -ne ([string]$validation[0].is_synthetic_demo -eq 'True')){throw 'Synthetic and real report status do not agree'}
  $fig=@(Import-Csv -LiteralPath (Join-Path $SourceFolder '01_Figures\Figure_Index.csv'))
  if($fig.Count -lt 1 -or @($fig.figure_id | Sort-Object -Unique).Count -ne $fig.Count -or @($fig.relative_to_build_root | Sort-Object -Unique).Count -ne $fig.Count){throw 'Missing or duplicate manuscript figure index entries'}
  if($validation[0].PSObject.Properties.Name -contains 'figure_count'){if([int]$validation[0].figure_count -ne $fig.Count){throw 'Figure count does not match completed build'}}
  foreach($row in $fig){
   $rel=[string]$row.relative_to_build_root
   if(-not $rel.StartsWith('01_Figures/',[StringComparison]::Ordinal) -or $rel.Contains('..')){throw ('Unsafe figure index path: '+$rel)}
   $original=Join-Path $SourceFolder ($rel.Replace('/','\'))
   if(-not(Test-Path -LiteralPath $original -PathType Leaf) -or (Get-Item -LiteralPath $original).Length -lt 1000){throw ('Missing/empty manuscript figure '+$rel)}
  }
  $p=@(Import-Csv -LiteralPath (Join-Path $SourceFolder '02_Results\Primary_Outcome_Tests.csv'))
  $s=@(Import-Csv -LiteralPath (Join-Path $SourceFolder '02_Results\Sensitivity_Outcome_Tests.csv'))
  if($p.Count -ne 5 -or $s.Count -ne 5){throw 'Main results must contain five outcomes per cohort'}
  # Main study results in first folder, not buried in _reports or HTML.
  AddNamed '02_Results\Primary_Outcome_Tests.csv' '01_Results\01_Main_Outcomes\Primary_Cohort.csv' 'Five primary/secondary outcome tests; primary sample' -Required
  AddNamed '02_Results\Sensitivity_Outcome_Tests.csv' '01_Results\01_Main_Outcomes\Sensitivity_Cohort.csv' 'Five outcomes with excluded participants added back' -Required
  AddNamed '04_Demographics\00_Subgroup_Paired_Results.csv' '01_Results\02_Demographics\Subgroup_Means_SDs_Pvalues.csv' 'Each demographic category: sample size, means, SDs, paired effects, p' -Required
  AddNamed '04_Demographics\00_Association_Overview.csv' '01_Results\02_Demographics\Does_Demographic_Predict_Outcome.csv' 'Between-group demographic outcome associations; not within-subgroup p'
  AddNamed '04_Demographics\00_Any_Association.csv' '01_Results\02_Demographics\Any_Association_By_Demographic.csv' 'Whether any demographic association was detected among tested outcomes'
  AddNamed '04_Demographics\00_Significance_Counts.csv' '01_Results\02_Demographics\Number_Of_Significant_Tests.csv' 'Nominal and BH-adjusted counts; interpret with caution'
  AddNamed '04_Demographics\02_Outcome_Associations\Demographic_Outcome_Associations.csv' '01_Results\02_Demographics\All_Demographic_Outcome_Associations.csv' 'Long-form association estimates and p-values'
  AddFolder (Join-Path $SourceFolder '04_Demographics\01_Descriptive') '01_Results\02_Demographics\Sample_Description' 'Counts, age distribution and demographic coding descriptives'
  AddNamed '05_Exploratory\01_Correlations\Pairwise_Outcome_Associations\Primary_Pairwise.csv' '01_Results\03_Correlations\Primary_Outcome_Pairs.csv' 'Pearson/Spearman outcome correlations for primary cohort'
  AddNamed '05_Exploratory\01_Correlations\Pairwise_Outcome_Associations\Sensitivity_Pairwise.csv' '01_Results\03_Correlations\Sensitivity_Outcome_Pairs.csv' 'Pearson/Spearman outcome correlations for sensitivity cohort'
  AddFolder (Join-Path $SourceFolder '05_Exploratory\01_Correlations\Source_Engine') '01_Results\03_Correlations\Additional_Source_Tests' 'Additional exploratory correlations from source engine'
  AddNamed '05_Exploratory\02_Reaction_Time\RT_Exploratory_Condition_Comparison.csv' '01_Results\04_Exploratory\Decision_Time_Comparisons.csv' 'Mean/median decision time; not pure reaction time'
  AddNamed '05_Exploratory\02_Reaction_Time\RT_Data_Quality.csv' '04_Verification\Decision_Time_Quality.csv' 'Outlier and missingness checks for decision times'
  AddNamed '06_Researcher_Audit\01_Enrollment_And_Order.csv' '01_Results\05_Researcher_Checks\Enrollment_And_Order.csv' 'Researcher sample sizes and order balance'
  AddNamed '06_Researcher_Audit\02_Outcome_Differences_By_Researcher.csv' '01_Results\05_Researcher_Checks\Means_SDs_Pvalues_By_Researcher.csv' 'Exploratory subgroup outcome summaries by researcher'
  AddNamed '06_Researcher_Audit\03_Researcher_Heterogeneity_Tests.csv' '01_Results\05_Researcher_Checks\Between_Researcher_Differences.csv' 'Order-adjusted diagnostic tests; no causal inference'
  AddFolder (Join-Path $SourceFolder '01_Figures\Primary') '02_Figures\Primary' 'Primary-outcome publication figure'
  AddFolder (Join-Path $SourceFolder '01_Figures\Secondary') '02_Figures\Secondary' 'Secondary outcome figures and layouts'
  foreach($preset in @('Manuscript','Poster')){AddFolder (Join-Path $SourceFolder ('01_Figures\'+$preset)) ('02_Figures\'+$preset) ('Canonical '+$preset+' figures')}
  AddFolder (Join-Path $SourceFolder '01_Figures\Other_Unselected') '02_Figures\Other_Unselected' 'Unselected enabled manuscript figure variants'
  AddFolder (Join-Path $SourceFolder '01_Figures\Exploratory') '02_Figures\Exploratory' 'Exploratory timing/researcher diagnostic figure'
  AddFolder (Join-Path $SourceFolder '03_Clean_Data') '03_Data\Participant_Level' 'Clean participant-level analysis data'
  AddNamed '00_OUTCOME_DICTIONARY.csv' '03_Data\Outcome_Dictionary.csv' 'Definitions and units for all outcomes'
  AddFolder (Join-Path $SourceFolder '07_Verification') '04_Verification\Source_Checks' 'Native/recomputed values and researcher/coding provenance'
  AddNamed '02_Results\00_Analysis_Status.txt' '99_Technical\Analysis_Status.txt' 'Source inference/provisional designation'
  AddNamed '99_Build_Info\BUILD_VALIDATION.csv' '99_Technical\Source_Validation.csv' 'Source counts and completeness checks' -Required
  AddNamed '01_Figures\Figure_Index.csv' '99_Technical\Original_Figure_Index.csv' 'Source report figure paths'
 } else {
  # The universal core handles different BART designs; this view must NOT fake
  # paired_demo-only figures, subgroup p-values or researcher tests.
  $hasData=Test-Path -LiteralPath (Join-Path $SourceFolder 'data') -PathType Container
  $hasResults=Test-Path -LiteralPath (Join-Path $SourceFolder '00_RESULTS') -PathType Container
  if(-not($hasData -or $hasResults)){throw 'Generic analysis output has no data or results folder'}
  $engineRoot=Join-Path $SourceFolder '00_RESULTS'
  if(Test-Path -LiteralPath $engineRoot -PathType Container){
   foreach($file in @(Get-ChildItem -LiteralPath $engineRoot -File | Where-Object {$_.Extension.ToLowerInvariant() -in @('.xlsx','.csv','.txt')})){
    AddFile $file.FullName (Join-Path '01_Results\Engine_Summaries' $file.Name) 'Core pipeline statistical/descriptive summary'
   }
  }
  if(-not(Test-Path -LiteralPath (Join-Path $staging '01_Results\Engine_Summaries') -PathType Container)){
   AddFolder $engineRoot '01_Results\Engine_Results' 'Generic engine output: no top-level summary was found'
  }
  AddFolder (Join-Path $SourceFolder 'figures') '02_Figures\Engine_Figures' 'Figures produced by the configured core engine'
  AddFolder (Join-Path $SourceFolder 'processed') '03_Data\Processed' 'Source processed participant records'
  if(-not(Test-Path -LiteralPath (Join-Path $staging '03_Data\Processed'))){
   $d=Join-Path $SourceFolder 'data'
   if(Test-Path -LiteralPath $d){
    foreach($f in @(Get-ChildItem -LiteralPath $d -File -Filter 'Processed_*')){AddFile $f.FullName (Join-Path '03_Data\Processed' $f.Name) 'Processed participant records'}
   }
  }
  AddFolder (Join-Path $SourceFolder 'verification') '04_Verification\Human_Review' 'Human review decision records'
  WriteText '01_Results\READ_ME_GENERIC.txt' @(
   'GENERIC BART PIPELINE OUTPUT',
   'This profile is not validated against the paired_demo-specific enhanced report schema.',
   'Only outputs actually generated by the core engine are shown. Missing fancy figures or',
   'researcher tests are NOT automatically estimated.',
   'Review inference settings, exclusions and scoring verification before using p-values.'
  ) 'Limits of the generic adapter output'
 }
 $legend=@(
 '01_Results : study conclusions and statistical tables; open this first.',
 '  01_Main_Outcomes : five planned outcomes in primary and sensitivity cohorts (enhanced only).',
 '  02_Demographics : subgroup means/SD/p AND between-group tests; different questions.',
 '  03_Correlations : outcome pairs, plus source exploratory correlations.',
 '  04_Exploratory : decision times and other exploratory analyses.',
 '  05_Researcher_Checks : group balance and heterogeneity; NOT a test of misconduct.',
 '02_Figures : actual images organized by outcome and inclusion policy.',
 '03_Data : clean data and outcome dictionary.',
 '04_Verification : scoring reconciliation, source metadata and decision-time quality.',
 '99_Technical : source report ZIP and provenance; inspect for full traceability.'
 )
 WriteText 'FOLDER_GUIDE.txt' $legend 'Folder guide: what each directory contains'
 WriteText 'START_HERE.txt' @(
 'BART v59 | ONE STUDY REPORT',
 '',
 ('Study: '+$RunName),
 ('Type: '+ $(if($Synthetic){'SYNTHETIC EXAMPLE - no real participants'}else{'PRIVATE study data'})),
 ('Report mode: '+$Mode),
 '',
 'Open 01_Results first for statistics; 02_Figures for manuscript plots.',
 'Use FOLDER_GUIDE.txt for the folder structure and 00_FILE_INDEX.csv for exact files.',
 '',
 'WHAT IS NOT CLAIMED:',
 'Passing the renderer validates generated files, NOT study inference or all possible BART designs.',
 'Paired p inside a demographic group does not prove groups differ; check the association test.',
 'If source analysis is marked TEST/PROVISIONAL, publication of inferential claims is not authorized.',
 'Decision time can include help/instruction reading; not pure reaction time.',
 'Small subgroup tests and researcher checks are exploratory and often underpowered.',
 'Source audit material is preserved in 99_Technical/Underlying_Complete_Report.zip.',
 'NEVER upload a real-study report or participant data to a public repository.'
 ) 'Entry point for all study results'
 # The full original report is retained as ONE archive rather than cluttering the
 # readable directories. Exclude any previous technical archive via source selection.
 Add-Type -AssemblyName System.IO.Compression.FileSystem
 $archiveFile=Join-Path $staging '99_Technical\Underlying_Complete_Report.zip'
 New-Item -ItemType Directory -Path (Split-Path -Parent $archiveFile) -Force|Out-Null
 if($SourceFolder.StartsWith($staging,[StringComparison]::OrdinalIgnoreCase)){throw 'Report source cannot be inside its publication folder'}
 [IO.Compression.ZipFile]::CreateFromDirectory($SourceFolder,$archiveFile,[IO.Compression.CompressionLevel]::Optimal,$false)
 $script:publishItems.Add([pscustomobject]@{file='99_Technical/Underlying_Complete_Report.zip';description='All original technical outputs; preserved without expanding hundreds of files'})
 $sourceHash=(Get-FileHash -LiteralPath $archiveFile -Algorithm SHA256).Hash
 WriteText '99_Technical\PROVENANCE.txt' @(
 ('Source directory: '+$SourceFolder),('Source report archive SHA256: '+$sourceHash),
 ('Generated: '+[DateTime]::UtcNow.ToString('o')),('Mode: '+$Mode),('Synthetic: '+[bool]$Synthetic)
 ) 'Source folder and SHA256 for the technical archive'
 $index=@($script:publishItems | Sort-Object file)
 if($index.Count -lt 5){throw ('Unusually small report: '+$index.Count+' files')}
 foreach($row in $index){
  $p=Join-Path $staging $row.file
  if(-not(Test-Path -LiteralPath $p -PathType Leaf) -or (Get-Item -LiteralPath $p).Length -eq 0){throw ('Published file missing/empty: '+$row.file)}
 }
 $index|Export-Csv -LiteralPath (Join-Path $staging '00_FILE_INDEX.csv') -NoTypeInformation -Encoding UTF8
 # The final directory appears only after file integrity and index checks pass.
 $(& {
# BART_V631_PUBLICATION_RETRY_BEGIN
param(
    [Parameter(Mandatory=$true)][string]$Source,
    [Parameter(Mandatory=$true)][string]$Destination,
    [ValidateRange(1,10)][int]$MaxAttempts=7,
    [int[]]$Delays=@(1,2,4,8,12,16),
    [scriptblock]$MoveOperation={param($s,$d) [IO.Directory]::Move($s,$d)}
)
# Retry only the final rename of an already validated staging directory.
# Never copy an incomplete result into a final directory or overwrite a result.
$Source=[IO.Path]::GetFullPath($Source)
$Destination=[IO.Path]::GetFullPath($Destination)
if(-not [string]::Equals([IO.Path]::GetDirectoryName($Source),[IO.Path]::GetDirectoryName($Destination),[StringComparison]::OrdinalIgnoreCase)){
    throw 'Publication retry requires source and destination to be sibling directories.'
}
if([IO.Path]::GetFileName($Source) -notlike '_INCOMPLETE_*' -or [IO.Path]::GetFileName($Destination) -notlike 'R_*'){
    throw 'Publication retry refuses unexpected staging or final directory names.'
}
for($attempt=1;$attempt -le $MaxAttempts;$attempt++){
    if(-not (Test-Path -LiteralPath $Source -PathType Container)){throw ('Publication staging directory missing or inaccessible: '+$Source)}
    if(Test-Path -LiteralPath $Destination){throw ('Publication destination already exists; refusing overwrite: '+$Destination)}
    try{
        & $MoveOperation $Source $Destination
        if((Test-Path -LiteralPath $Source) -or -not (Test-Path -LiteralPath $Destination -PathType Container)){
            throw 'Directory rename did not produce the expected source/destination state.'
        }
        if($attempt -gt 1){Write-Host ('Publication rename succeeded on attempt '+$attempt)}
        return
    }catch{
        $caught=$_.Exception
        $retryable=$false
        $permanent=$false
        for($e=$caught;$null -ne $e;$e=$e.InnerException){
            if($e -is [IO.IOException] -or $e -is [UnauthorizedAccessException]){$retryable=$true}
            if($e -is [IO.PathTooLongException] -or $e -is [IO.DirectoryNotFoundException] -or $e -is [IO.FileNotFoundException]){$permanent=$true}
        }
        Write-Host ('Publication rename attempt '+$attempt+'/'+$MaxAttempts+' failed: '+$caught.Message)
        if($permanent -or -not $retryable -or $attempt -ge $MaxAttempts -or -not (Test-Path -LiteralPath $Source -PathType Container) -or (Test-Path -LiteralPath $Destination)){
            Write-Host ('Publication failed; source path length='+$Source.Length+'; destination path length='+$Destination.Length)
            throw
        }
        $delay=0
        if($Delays.Count -gt 0){$delay=$Delays[[Math]::Min($attempt-1,$Delays.Count-1)]}
        Write-Host ('Retrying directory rename in '+$delay+' second(s).')
        if($delay -gt 0){Start-Sleep -Seconds $delay}
    }
}
# BART_V631_PUBLICATION_RETRY_END

} ($staging) ($final))
 $done=$true
 Set-Content -LiteralPath (Join-Path $root 'LATEST.txt') -Value $final -Encoding UTF8
 Write-Host ('V59 RESULTS READY: '+$final)
 Write-Host ('Main files indexed: '+$index.Count+' | Mode: '+$Mode)
 if($OpenFolder){Start-Process -FilePath 'explorer.exe' -ArgumentList ('"'+$final+'"')}
} finally {
 if(-not $done -and (Test-Path -LiteralPath $staging)){Remove-Item -LiteralPath $staging -Recurse -Force -ErrorAction SilentlyContinue}
}
