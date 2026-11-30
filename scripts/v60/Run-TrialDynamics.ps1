[CmdletBinding()]
param(
 [Parameter(Mandatory=$true)][string]$RepositoryRoot,
 [Parameter(Mandatory=$true)][string]$RunName,
 [string]$InputPath='',
 [string]$RscriptPath='',
 [switch]$NoOpen
)
$ErrorActionPreference='Stop'
$repo=(Resolve-Path -LiteralPath $RepositoryRoot).ProviderPath
if($RunName -notmatch '^[A-Za-z0-9][A-Za-z0-9_.-]{0,100}$'){throw 'Invalid run name'}
$script=Join-Path $repo 'scripts\v60\Explore-TrialDynamics.R'
if(!(Test-Path -LiteralPath $script -PathType Leaf)){throw 'Exploratory R script not installed'}
if(-not $RscriptPath){
 $lines=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File (Join-Path $repo 'scripts\Resolve-Interactive-R.ps1'))
 if($LASTEXITCODE -ne 0){throw 'Rscript could not be resolved; use BART.bat -Action Doctor'}
 foreach($line in $lines){if($line -match '^R_PATH=(.*)$'){$RscriptPath=$matches[1]};if($line -match '^LIB_PATH=(.*)$'){$env:R_LIBS_USER=$matches[1]}}
}
if(!(Test-Path -LiteralPath $RscriptPath -PathType Leaf)){throw ('Rscript not found: '+$RscriptPath)}
# The enhanced demo starts from a bundled workbook, not a persistent private CSV.
# For the exact demo name only, derive fresh trials from the same pinned fixture.
# Never fall back to fictional trials for a real run. Explicit inputs still take precedence.
$demoWorkbook='';$demoWorkbookHash=''
if(-not $InputPath -and $RunName -ceq 'SYNTHETIC_COMPLETE_DEMO'){
 $demoWorkbook=Join-Path $repo 'complete_suite\tests\Synthetic_Verification_Master.xlsx'
 $expected='7fd906a93f42a783201cbbf075d0783e67d59b9677e22d3a75d63f3916e14f3e'
 if(-not(Test-Path -LiteralPath $demoWorkbook -PathType Leaf)){throw 'Bundled synthetic verification workbook is missing; clean demo cannot run'}
 $demoWorkbookHash=(Get-FileHash -LiteralPath $demoWorkbook -Algorithm SHA256).Hash.ToLowerInvariant()
 if($demoWorkbookHash -ne $expected){throw 'Synthetic verification workbook checksum mismatch; refusing to analyze unverified fixture'}
 $exporter=Join-Path $repo 'scripts\v60\Export-SyntheticTrials.R'
 if(-not(Test-Path -LiteralPath $exporter -PathType Leaf)){throw 'Synthetic workbook adapter missing'}
 $cache=Join-Path $repo ('outputs\_trial_dynamics\_synthetic_source_cache\'+[guid]::NewGuid().ToString('N'))
 $target=Join-Path $cache 'Balloon_Trials_Long.csv'
 Write-Host 'TRIAL SOURCE: pinned bundled verified workbook (21-person expanded synthetic cohort)'
 & $RscriptPath --vanilla $exporter $demoWorkbook $target
 if($LASTEXITCODE -ne 0 -or -not(Test-Path -LiteralPath $target -PathType Leaf)){throw 'Synthetic verified workbook trial export failed; inspect detected headers and identity checks above'}
 $schemaReceipt=Join-Path $cache 'SYNTHETIC_SCHEMA.txt'
 if(-not(Test-Path -LiteralPath $schemaReceipt -PathType Leaf)){throw 'Synthetic schema receipt missing'}
 $InputPath=$target
}
if(-not $InputPath){
 $candidate=Join-Path $repo ('outputs\_reports\'+$RunName+'\Private_Report\02_Preprocessed\Balloon_Trials_Long.csv')
 if(Test-Path -LiteralPath $candidate -PathType Leaf){$InputPath=$candidate}
 if(-not $InputPath){
  $parent=Join-Path $repo ('outputs\_complete\'+$RunName)
  if(Test-Path -LiteralPath $parent -PathType Container){
   $found=@(Get-ChildItem -LiteralPath $parent -File -Recurse -Filter 'Balloon_Trials_Long.csv' -ErrorAction SilentlyContinue |
      Where-Object {$_.FullName -match '[\\/]02_Preprocessed[\\/]'} | Sort-Object LastWriteTimeUtc -Descending)
   if($found.Count){$InputPath=$found[0].FullName}
  }
 }
}
# Archived complete reports also retain the trial-long CSV. Extract ONLY that member,
# into the private outputs cache; never extract or modify the original ZIP.
if(-not $InputPath){
 Add-Type -AssemblyName System.IO.Compression.FileSystem
 $roots=@(
  (Join-Path $repo ('outputs\_complete\'+$RunName)),
  (Join-Path $repo ('outputs\_results\'+$RunName)),
  (Join-Path $repo ('outputs\_reports\'+$RunName))
 )
 foreach($folder in $roots){
  if(-not(Test-Path -LiteralPath $folder -PathType Container)){continue}
  $archives=@(Get-ChildItem -LiteralPath $folder -Recurse -File -Filter '*.zip' -ErrorAction SilentlyContinue | Sort-Object LastWriteTimeUtc -Descending)
  foreach($archive in $archives){
   $zip=$null
   try{
    $zip=[IO.Compression.ZipFile]::OpenRead($archive.FullName)
    $members=@($zip.Entries|Where-Object {$_.FullName.Replace('\','/') -match '(^|/)02_Preprocessed/Balloon_Trials_Long[.]csv$'})
    if($members.Count){
     $cache=Join-Path $repo ('outputs\_trial_dynamics\_private_source_cache\'+$RunName)
     New-Item -ItemType Directory -Path $cache -Force|Out-Null
     $target=Join-Path $cache ('Balloon_Trials_Long_'+[guid]::NewGuid().ToString('N')+'.csv')
     $read=$members[0].Open();$write=[IO.File]::Create($target)
     try{$read.CopyTo($write)}finally{$write.Dispose();$read.Dispose()}
     $InputPath=$target
     Write-Host ('TRIAL SOURCE: extracted private trial-long CSV from archived complete report '+$archive.Name)
     break
    }
   }catch{Write-Warning ('Could not inspect archived source '+$archive.Name+': '+$_.Exception.Message)}
   finally{if($zip){$zip.Dispose()}}
  }
  if($InputPath){break}
 }
}
if(-not $InputPath -or -not(Test-Path -LiteralPath $InputPath -PathType Leaf)){
 throw ('Trial-level source unavailable for '+$RunName+'. Supply -InputPath for approved Balloon_Trials_Long.csv or build the complete report.')
}
$InputPath=(Resolve-Path -LiteralPath $InputPath).ProviderPath
$sha=(Get-FileHash -LiteralPath $InputPath -Algorithm SHA256).Hash.ToLowerInvariant()
$latest=Join-Path $repo ('outputs\_results\'+$RunName+'\LATEST.txt')
$root=$null
if(Test-Path -LiteralPath $latest -PathType Leaf){
 $root=(Get-Content -LiteralPath $latest -Raw).Trim()
 if(-not(Test-Path -LiteralPath $root -PathType Container)){$root=$null}
}
if(-not $root){$root=Join-Path $repo ('outputs\_trial_dynamics\'+$RunName)}
$stamp='TD_'+(Get-Date -Format 'yyyyMMdd_HHmmss_fff')+'_'+[guid]::NewGuid().ToString('N').Substring(0,4)
$base=Join-Path $root '01_Results\04_Exploratory\Trial_Dynamics'
$destination=Join-Path $base $stamp
$plots=Join-Path $root ('02_Figures\Exploratory\Trial_Dynamics\'+$stamp)
New-Item -ItemType Directory -Path $destination -Force|Out-Null
$sample=if($demoWorkbook){'SYNTHETIC DEMONSTRATION - expanded 21-person cohort'}elseif($RunName -match '(?i)SYNTHETIC|DEMO|EXAMPLE'){'SYNTHETIC DEMONSTRATION'}else{'APPROVED REPORT SOURCE — EXPLORATORY'}
Write-Host ('TRIAL EXPLORATION: '+$RunName)
Write-Host ('Source SHA-256: '+$sha)
& $RscriptPath --vanilla $script ('--input='+$InputPath) ('--output='+$destination) ('--status='+$sample)
if($LASTEXITCODE -ne 0){throw 'R trial-dynamics analysis failed. Previous report files were left intact.'}
$expected=@('00_FINDINGS_SUMMARY.txt','00_Data_Coverage.csv','02_Trial_Trend_Tests.csv','03_Intended_Pumps_By_Trial.csv',
 '06_Post_Explosion_Descriptives.csv','07_Post_Explosion_Paired_Tests.csv','READ_ME.txt')
foreach($name in $expected){if(-not(Test-Path -LiteralPath (Join-Path $destination $name) -PathType Leaf)){throw ('Missing exploratory output: '+$name)}}
$figures=@(Get-ChildItem -LiteralPath (Join-Path $destination 'Figures') -File -Filter *.png -ErrorAction SilentlyContinue)
if($figures.Count -lt 1){throw 'No trial-dynamics figures were generated'}
$coverage=@(Import-Csv -LiteralPath (Join-Path $destination '00_Data_Coverage.csv'))
$transitionRows=@($coverage|Where-Object {$_.metric -eq 'valid_transitions'})
if($transitionRows.Count -ne 1){throw 'Coverage metadata is incomplete'}
if(([int]$transitionRows[0].value -gt 0) -and $figures.Count -lt 2){throw 'Post-explosion figure missing despite valid recorded transitions'}
New-Item -ItemType Directory -Path $plots -Force|Out-Null
foreach($f in $figures){Move-Item -LiteralPath $f.FullName -Destination (Join-Path $plots $f.Name) -Force}
Remove-Item -LiteralPath (Join-Path $destination 'Figures') -Recurse -Force
# Pseudonymous participant-level files belong to private verification rather than the reader-facing tables.
$private=Join-Path $root ('04_Verification\Trial_Dynamics_Private\'+$stamp)
New-Item -ItemType Directory -Path $private -Force|Out-Null
foreach($f in @(Get-ChildItem -LiteralPath $destination -File -Filter '*_PRIVATE.csv')){Move-Item -LiteralPath $f.FullName -Destination (Join-Path $private $f.Name) -Force}
Set-Content -LiteralPath (Join-Path $destination 'PROVENANCE.txt') -Encoding UTF8 -Value @(
 ('Source SHA-256: '+$sha),('Original source: '+$InputPath),('Analysis: '+$script),('Private transitions: '+$private),
 ('Plots: '+$plots),'Exploratory, not preregistered; participant-level analyses, no causal interpretation.'
)
if($demoWorkbook){
 Add-Content -LiteralPath (Join-Path $destination 'PROVENANCE.txt') -Encoding UTF8 -Value @(
  ('Synthetic verified workbook: '+$demoWorkbook),('Synthetic workbook SHA-256: '+$demoWorkbookHash),
  'Cohort: all 21 synthetic participants in the verified workbook; not the 17-person primary subset.'
 )
 Copy-Item -LiteralPath $schemaReceipt -Destination (Join-Path $destination 'SYNTHETIC_SCHEMA.txt')
 Add-Content -LiteralPath (Join-Path $destination 'PROVENANCE.txt') -Encoding UTF8 -Value 'Identity grouping and source-column mapping: SYNTHETIC_SCHEMA.txt' 
}
Set-Content -LiteralPath (Join-Path $base 'LATEST.txt') -Value $destination -Encoding UTF8
Write-Host ('EXPLORATORY RESULTS READY: '+$destination)
Write-Host ('FIGURES: '+$plots)
if(-not $NoOpen){Start-Process -FilePath 'explorer.exe' -ArgumentList ('"'+$destination+'"')}
