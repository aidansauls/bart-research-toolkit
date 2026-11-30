param(
  [Parameter(Mandatory=$true)][string]$RunName,
  [int]$PipelineExitCode=0
)
$ErrorActionPreference='Stop'
$repo=(Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).ProviderPath
if($RunName -cnotmatch '^[A-Za-z][A-Za-z0-9_-]{1,63}$'){throw 'Unsafe run name'}
$stateFile=Join-Path $repo ('workspace\runs\'+$RunName+'\state.json')
if(-not(Test-Path -LiteralPath $stateFile -PathType Leaf)){throw "Run state missing: $stateFile"}
$state=Get-Content -LiteralPath $stateFile -Raw | ConvertFrom-Json
$target=Join-Path $repo ('outputs\'+$RunName)
if(-not(Test-Path -LiteralPath $target -PathType Container)){throw "Output folder missing: $target"}
if($state.name -cne $RunName -or $state.output_folder -ne $target){throw 'Run state points to a different output folder'}
$originals=Join-Path $target 'originals'
$logs=Join-Path $target 'logs'
$processed=Join-Path $target 'processed'
$analyzed=Join-Path $target 'analyzed'
foreach($p in @($originals,$logs,$processed,$analyzed)){
  if(-not(Test-Path -LiteralPath $p)){New-Item -ItemType Directory -Path $p -Force|Out-Null}
}
function Mirror([string]$source,[string]$destination) {
  if(-not(Test-Path -LiteralPath $source -PathType Leaf)){return}
  $folder=Split-Path -Parent $destination
  if(-not(Test-Path -LiteralPath $folder)){New-Item -ItemType Directory -Path $folder -Force|Out-Null}
  $fromHash=(Get-FileHash -LiteralPath $source -Algorithm SHA256).Hash
  if((Test-Path -LiteralPath $destination -PathType Leaf) -and
     (Get-FileHash -LiteralPath $destination -Algorithm SHA256).Hash -eq $fromHash){return}
  Copy-Item -LiteralPath $source -Destination $destination -Force
  if((Get-FileHash -LiteralPath $destination -Algorithm SHA256).Hash -ne $fromHash){throw "Copied file failed SHA-256 verification: $destination"}
}
function Bucket([string]$name) {
  if($name -match '(?i)(simulation|power|precision|type.?i|monte.?carlo)'){return '05_simulation'}
  if($name -match '(?i)(demograph|age|education|gender|race|driving)'){return '03_demographics'}
  if($name -match '(?i)(secondary|earn|explos|actual|variab|sd_|correlation|regress)'){return '02_secondary_exploratory'}
  if($name -match '(?i)(order|learning|trajectory|period|trial|post.?burst)'){return '04_learning_and_order'}
  if($name -match '(?i)(method|assumpt|verification|sensitiv|validation|mechanic|scoring)'){return '06_methods_and_checks'}
  return '01_primary_and_overall'
}
# Original PsyToolkit files may be inside one ZIP. Extract copies with safe, source-preserving names.
if([IO.Path]::GetExtension([string]$state.input_snapshot).ToLowerInvariant() -eq '.zip') {
  try {
    Add-Type -AssemblyName System.IO.Compression.FileSystem
    $archive=[IO.Compression.ZipFile]::OpenRead([string]$state.input_snapshot)
    try {
      $total=0L
      foreach($entry in $archive.Entries){
        if($entry.FullName.EndsWith('/')){continue}
        $n=$entry.FullName.Replace('\\','/')
        if($n.Contains('..') -or $n.StartsWith('/') -or $n.Contains(':')){continue}
        # Recognize original data only; do not unpack arbitrary binaries in the archive.
        $approved=($n -match '(^|/)survey_data/[^/]+\.txt$') -or
                  ($n -match '(^|/)experiment_data/[^/]+\.txt$') -or
                  ($n -match '(^|/)(data\.csv|data\.xlsx|data_times\.csv|survey\.txt)$')
        if(-not $approved){continue}
        $total += [long]$entry.Length
        if($total -gt 450000000L){Write-Warning 'Archive extraction limited to 450 MB of recognized raw contents.';break}
        $outfile=Join-Path (Join-Path $originals 'extracted_psytoolkit') $n.Replace('/','\')
        $parent=Split-Path -Parent $outfile
        if(-not(Test-Path -LiteralPath $parent)){New-Item -ItemType Directory -Path $parent -Force|Out-Null}
        # Do not silently overwrite already extracted raw evidence.
        if(-not(Test-Path -LiteralPath $outfile -PathType Leaf)){
          $inputStream=$entry.Open()
          try {
            $outputStream=[IO.File]::Open($outfile,[IO.FileMode]::CreateNew,[IO.FileAccess]::Write)
            try {$inputStream.CopyTo($outputStream)}finally {$outputStream.Dispose()}
          } finally {$inputStream.Dispose()}
        }
      }
    } finally {$archive.Dispose()}
  } catch { Write-Warning ('Raw ZIP extraction skipped: '+$_.Exception.Message) }
}
# Publication v58.18 writes a separate staged canonical report. Do not mirror
# legacy tables, figures, or audit records into redundant organized folders.
$verification=Join-Path $target 'verification'
# Move only known presentation artifacts. Engine state remains separately
# recoverable, and legacy lookup continues to work during migration.
if($PipelineExitCode -eq 0 -and (Test-Path -LiteralPath $verification -PathType Container)) {
  $stateFolder=Join-Path $verification '_state'
  New-Item -ItemType Directory -Path $stateFolder -Force | Out-Null
  $stateNames=@('APPROVED_DECISIONS.csv','APPROVAL_CERTIFICATE.txt','REVIEW_DECISIONS_DRAFT.csv','FREE_TEXT_REVIEWED.csv','IDENTITY_RECONCILIATION_DRAFT.csv','SENSITIVITY_FLAGS_DRAFT.csv','05_Category_Review_Approved.rds','05_Category_Review_Draft.rds','05_Category_Review_Draft.rds.previous')
  foreach($name in $stateNames){
    $from=Join-Path $verification $name; $to=Join-Path $stateFolder $name
    if(Test-Path -LiteralPath $from -PathType Leaf){
      if((Test-Path -LiteralPath $to -PathType Leaf) -and ((Get-FileHash -LiteralPath $from -Algorithm SHA256).Hash -ne (Get-FileHash -LiteralPath $to -Algorithm SHA256).Hash)){Write-Host ('REVIEW STATE NEEDS ATTENTION: '+$name+' has different copies. Both preserved; no overwrite. Export packaging stopped.');exit 2}
      Mirror $from $to
      Remove-Item -LiteralPath $from -Force
    }
  }
  $detailGroups=[ordered]@{
    'identity'=@('01_Identity_Reconciliation','01_Experimenter_Roster_Coverage','03_Original_vs_Confirmed_Identities','03_Identity_And_Experimenter_Roster')
    'cohort'=@('00_Preflight_Summary','01_Source_Rows','02_Review_Cases','06_Final_Inclusion_Decisions','04_Sensitivity_Group_Register','04_Sensitivity_Groups')
    'demographics'=@('05_Category_Review_Approved','05_Category_Review_Draft','06_Free_Text_Coding')
    'trial_checks'=@('02_Survey_Log_Checks','03_All_Trial_Inventory','03_Balloon_Verification','04_Mechanical_Comparisons','05_Native_Summary_Checks')
  }
  foreach($section in $detailGroups.Keys){
    foreach($stem in $detailGroups[$section]){
      foreach($ext in @('.csv','.xlsx')){
        $name=$stem+$ext; $from=Join-Path $verification $name
        if(Test-Path -LiteralPath $from -PathType Leaf){
          $to=Join-Path (Join-Path (Join-Path $verification 'details') $section) $name
          Mirror $from $to
          Remove-Item -LiteralPath $from -Force
        }
      }
    }
  }
}
$approved=(Test-Path -LiteralPath (Join-Path $verification '_state\APPROVED_DECISIONS.csv') -PathType Leaf) -or (Test-Path -LiteralPath (Join-Path $verification 'APPROVED_DECISIONS.csv') -PathType Leaf)
$inputHash=(Get-FileHash -LiteralPath ([string]$state.input_snapshot) -Algorithm SHA256).Hash.ToLowerInvariant()
if($inputHash -ne [string]$state.input_sha256){throw 'Run input SHA256 changed. Check state and data before any approved analysis.'}
$readme=@(
  '# BART analysis run: '+$RunName,
  '',
  'This is a local, potentially sensitive research-data folder. Do not commit it to GitHub.',
  '',
  '- **Originals:** byte-for-byte copies of the selected primary input, any supplied roster,',
  '  the original selected config, and (when appropriate) extracted original PsyToolkit logs.',
  '- **Verification:** start with 00_Verification_Master.xlsx; focused identity, cohort and grouping workbooks; details and _state contain the supporting evidence and saved machine records.',
  '- **Preprocessed:** cleaned individual trial responses, wide and long; reviewed category membership.',
  '- **Processed:** participant-level summary data; Participant_Summaries contains fully calculated outcomes.',
  '- **Engine outputs:** retained in their existing locations for reproducibility and approval replay.',
  '- **Canonical reports:** outputs/_reports/'+$RunName+' (new versions do not mirror legacy result files).',
  '',
  'Open the canonical Private_Report for organized tables and figure choices. The original engine output remains private.',
  '',
  'Unprovided formats are not invented. Some tables may not have PNG or DOCX files.',
  'Verification/audit mathematical evidence comes from the underlying R exports; the',
  'organizer does not itself recompute any result or certify the statistical methods.',
  '',
  'Original selected file/folder: '+$state.input_original,
  'Staged input SHA256: '+$inputHash,
  'Original config location: '+$state.profile_original,
  'Review approval file exists: '+$approved,
  'Last R process exit code: '+$PipelineExitCode
)
$readme -join "`r`n" | Set-Content -LiteralPath (Join-Path $target '00_README_RUN.md') -Encoding UTF8
foreach($pair in @(
  @('originals','Raw imported sources, unchanged, with matching SHA256 inventory.'),
  @('verification','Inspect the master workbook first; source rows and participant IDs are distinct.'),
  @('preprocessed','One row per included participant (wide) or balloon trial (long); category membership is nonexclusive.'),
  @('processed','One row per included participant; checks and raw responses remain in verification.'),
  @('analyzed','Aggregate outcome and demographic results; inspect inference gates before reporting.'),
  @('figures','PNG images created by the selected R configuration, grouped by topic.'),
  @('tables','Only formats actually generated by R are present; grouped by topic.'),
  @('logs','Run summary and original-source hashes. Detailed scientific audits remain in audit/.'))){
  $folder=Join-Path $target $pair[0]
  if(-not(Test-Path -LiteralPath $folder)){New-Item -ItemType Directory -Path $folder -Force | Out-Null}
  $readmeFile=Join-Path $folder 'README.txt'
  if(-not(Test-Path -LiteralPath $readmeFile -PathType Leaf)){$pair[1]|Set-Content -LiteralPath $readmeFile -Encoding UTF8}
}
# Hash manifest: only the original requested sources, not the regenerated analysis files.
$manifest=@(Get-ChildItem -LiteralPath $originals -File -Recurse | Sort-Object FullName | ForEach-Object {
  [pscustomobject]@{relative_file=$_.FullName.Substring($originals.Length+1);
    sha256=(Get-FileHash -LiteralPath $_.FullName -Algorithm SHA256).Hash.ToLowerInvariant();bytes=$_.Length}
})
$manifest|Export-Csv -LiteralPath (Join-Path $logs '00_ORIGINAL_SOURCE_HASHES.csv') -NoTypeInformation -Encoding UTF8
$summary=@('BART WORKSPACE RUN '+$RunName,'Organized at '+(Get-Date -Format o),
  'Input SHA256 '+$inputHash,'R exit '+$PipelineExitCode,'Approval file present '+$approved,
  'Originals copied '+$manifest.Count,
  'No scientific calculations run by organizer; this is a file organization step.')
$summary | Set-Content -LiteralPath (Join-Path $logs '00_RUN_SUMMARY.txt') -Encoding UTF8
Write-Host ('ORGANIZED: '+$target)
Write-Host ('Approved-cohort file present: '+$approved+' | R exit code: '+$PipelineExitCode)
