# End-to-end public examples + synthetic enhanced reporting + optional real input/config and approved report.
# No recorded research data is rewritten. All receipts and temporary profile overrides are under outputs/_smoke.
[CmdletBinding()]
param(
 [Parameter(Mandatory=$true)][string]$RepositoryRoot,
 [string]$RunName='',
 [string]$DataPath='',
 [string]$ConfigPath='',
 [switch]$StrictReal,
 [switch]$PublicOnly,
 [switch]$SkipRelease,
 [switch]$NoOpen
)
$ErrorActionPreference='Stop'
$repo=(Resolve-Path -LiteralPath $RepositoryRoot).ProviderPath
$stamp='S_'+(Get-Date -Format 'yyyyMMdd_HHmmss_fff')+'_'+[guid]::NewGuid().ToString('N').Substring(0,5)
$dir=Join-Path $repo ('outputs\_smoke\'+$stamp)
New-Item -ItemType Directory -Path $dir -Force|Out-Null
$rows=New-Object System.Collections.Generic.List[object]
$failures=0
$start=Get-Date
function Add-Result([string]$name,[string]$status,[string]$detail){
 $script:rows.Add([pscustomobject]@{check=$name;status=$status;detail=$detail;utc=(Get-Date).ToUniversalTime().ToString('o')})
 $script:rows | Export-Csv -LiteralPath (Join-Path $script:dir 'SMOKE_RESULTS.csv') -NoTypeInformation -Encoding UTF8
 Write-Host ('['+$status+'] '+$name+': '+$detail) -ForegroundColor $(if($status -eq 'PASS'){'Green'}elseif($status -eq 'FAIL'){'Red'}else{'Yellow'})
}
function Step([string]$name,[scriptblock]$work){
 Write-Host '';Write-Host ('=== '+$name+' ===') -ForegroundColor Cyan
 try{& $work;Add-Result $name 'PASS' 'Completed and validated expected outputs'}
 catch{$script:failures++;Add-Result $name 'FAIL' $_.Exception.Message}
}
function Call([string]$file,[string[]]$arguments,[string]$logname){
 if(-not(Test-Path -LiteralPath $file -PathType Leaf)){throw ('Missing script '+$file)}
 $log=Join-Path $script:dir $logname
 # Use a child PowerShell process for predictable native exit code handling in PS 5.1.
 $commandArgs=@('-NoProfile','-ExecutionPolicy','Bypass','-File',$file)+$arguments
 $oldPreference=$ErrorActionPreference
 try{
  $ErrorActionPreference='Continue' # PS5.1 treats native stderr warnings as ErrorRecords with Stop.
  & powershell.exe @commandArgs 2>&1 | ForEach-Object {
   $line=[string]$_
   Write-Host $line
   Add-Content -LiteralPath $log -Value $line -Encoding UTF8
  }
  $exit=$LASTEXITCODE
 }finally{$ErrorActionPreference=$oldPreference}
 if($exit -ne 0){throw ('exit '+$exit+'; see '+$log)}
}
function Recent([string]$parent,[string]$file){
 if(-not(Test-Path -LiteralPath $parent -PathType Container)){throw ('No output root: '+$parent)}
 $paths=@(Get-ChildItem -LiteralPath $parent -Recurse -File -Filter $file -ErrorAction SilentlyContinue | Sort-Object LastWriteTimeUtc -Descending)
 if(!$paths.Count){throw ('Missing '+$file+' under '+$parent)}
 return $paths[0].FullName
}
function LatestReport([string]$name){
 $f=Join-Path $repo ('outputs\_results\'+$name+'\LATEST.txt')
 if(-not(Test-Path -LiteralPath $f -PathType Leaf)){throw ('No latest report for '+$name)}
 $dest=(Get-Content -LiteralPath $f -Raw).Trim()
 if(-not(Test-Path -LiteralPath $dest -PathType Container)){throw ('Published report folder not found: '+$dest)}
 $figs=@(Get-ChildItem -LiteralPath (Join-Path $dest '02_Figures') -Recurse -File -Filter *.png -ErrorAction SilentlyContinue)
 if($figs.Count -lt 12){throw ('Expected 12 publication figures, found '+$figs.Count)}
 return $dest
}
function ResolveR(){
 $resolver=Join-Path $repo 'scripts\Resolve-Interactive-R.ps1'
 if(-not(Test-Path -LiteralPath $resolver)){throw 'R resolver missing'}
 $lines=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $resolver)
 if($LASTEXITCODE -ne 0){throw 'Unable to locate R. Run BART.bat -Action Setup'}
 $r='';foreach($line in $lines){if($line -match '^R_PATH=(.*)$'){$r=$matches[1]};if($line -match '^LIB_PATH=(.*)$'){$env:R_LIBS_USER=$matches[1]}}
 if(-not $r -or -not(Test-Path -LiteralPath $r -PathType Leaf)){throw 'Rscript path unavailable'}
 return $r
}
function ProbeRaw([string]$data,[string]$config,[string]$r){
 if(-not(Test-Path -LiteralPath $data -PathType Leaf)){throw ('Data file missing: '+$data)}
 if(-not(Test-Path -LiteralPath $config -PathType Container)){throw ('Config folder missing: '+$config)}
 $sha=(Get-FileHash -LiteralPath $data -Algorithm SHA256).Hash
 $profile=Join-Path $script:dir 'test_only_profile'
 Copy-Item -LiteralPath $config -Destination $profile -Recurse -Force
 $preflight=Join-Path $profile 'preflight.yml'
 $processing=Join-Path $profile 'processing.yml'
 if(-not(Test-Path -LiteralPath $preflight) -or -not(Test-Path -LiteralPath $processing)){throw 'Custom profile is missing processing.yml or preflight.yml'}
 $pf=[IO.File]::ReadAllText($preflight)
 if($pf -notmatch '(?m)^allow_automatic:\s*(true|false)'){throw 'Could not find allow_automatic in test profile'}
 $pf=[regex]::Replace($pf,'(?m)^allow_automatic:\s*(true|false)(?:\s*#.*)?','allow_automatic: true # TEST ONLY: compatibility probe, NOT research approval')
 [IO.File]::WriteAllText($preflight,$pf)
 $proc=[IO.File]::ReadAllText($processing)
 if($proc -notmatch '(?m)^output_directory:'){throw 'No output_directory in processing.yml'}
 $probeDir=(Join-Path $script:dir 'raw_probe_outputs').Replace('\','/')
 $proc=[regex]::Replace($proc,'(?m)^output_directory:.*$','output_directory: "'+$probeDir+'"')
 [IO.File]::WriteAllText($processing,$proc)
 $log=Join-Path $script:dir 'real_substitution_preflight.txt'
 Push-Location $script:repo
 try{
  # Test-only preflight. Never run actual statistics with automatic cohort certification.
  $oldPreference=$ErrorActionPreference
  try{
   $ErrorActionPreference='Continue'
   & $r --vanilla (Join-Path $script:repo 'run_pipeline.R') ('--profile='+$profile) ('--input='+$data) '--mode=preflight' '--review=automatic' 2>&1 |
    ForEach-Object {$line=[string]$_;Write-Host $line;Add-Content -LiteralPath $log -Value $line}
   $rawExit=$LASTEXITCODE
  }finally{$ErrorActionPreference=$oldPreference}
  if($rawExit -ne 0){throw ('Real raw-data/config preprocessing failed, exit '+$rawExit)}
 }finally{Pop-Location}
 if((Get-FileHash -LiteralPath $data -Algorithm SHA256).Hash -ne $sha){throw 'Original real input hash changed (unexpected)'}
 $file=Recent (Join-Path $script:dir 'raw_probe_outputs') 'Original_*.csv'
 if(-not(Test-Path -LiteralPath $file -PathType Leaf)){throw 'Preflight did not export a source snapshot'}
 Add-Content -LiteralPath (Join-Path $script:dir 'SMOKE_NOTES.txt') -Value @(
  'SUBSTITUTED REAL INPUT VERIFIED FOR PARSING AND PREFLIGHT ONLY.',
  'Test-copy config automatic approval MUST NOT be used as final research cohort approval.',
  ('Data SHA-256 (unchanged): '+$sha),('Config source: '+$config),('Data source: '+$data),
  'A separate existing approved-run report checks downstream statistics and figures.'
 )
}
Write-Host ('BART INTEGRATION SMOKE: '+$dir)
if($PublicOnly -and $StrictReal){throw 'PublicOnly and StrictReal are incompatible'}
Step 'R environment and required packages' {
 Call (Join-Path $repo 'BART.ps1') @('-Action','Doctor','-NoOpen') '01_doctor.log'
}
if($PublicOnly){
 Step 'Exact public source boundary, syntax and focused review regressions' {
  Call (Join-Path $repo 'scripts\Test-SourceBoundary.ps1') @('-RepositoryRoot',$repo,'-RscriptPath',(ResolveR)) '00_source_boundary.log'
 }
}
Step 'Three raw-data examples + three YAML profiles' {
 Call (Join-Path $repo 'BART.ps1') @('-Action','Examples','-NoOpen') '02_public_examples.log'
 $receipt=Recent (Join-Path $repo 'outputs\_example_tests') 'EXAMPLE_TEST_RESULTS.csv'
 $data=@(Import-Csv -LiteralPath $receipt)
 if($data.Count -ne 3 -or @($data|Where-Object {$_.status -ne 'PASS'}).Count){throw ('Examples receipt does not contain three PASS cases: '+$receipt)}
 Copy-Item -LiteralPath $receipt -Destination (Join-Path $dir 'PUBLIC_EXAMPLE_RECEIPT.csv')
}
Step 'Enhanced synthetic complete report and configured figure variants' {
 Call (Join-Path $repo 'BART.ps1') @('-Action','Example','-NoOpen') '03_enhanced_demo.log'
 $dest=LatestReport 'SYNTHETIC_COMPLETE_DEMO'
 Set-Content -LiteralPath (Join-Path $dir 'ENHANCED_PUBLISHED_LOCATION.txt') -Value $dest
}
Step 'V61 statistical reference and synthetic report/planning workflow' {
 Call (Join-Path $repo 'scripts\v61\Run.ps1') @('-RepositoryRoot',$repo,'-Action','Test','-NoOpen') 'V61_statistics.log'
}
Step 'Trial-dynamics controlled synthetic unit test' {
 $r=ResolveR
 $qa=Join-Path $script:dir 'trial_dynamics_qa'
 $scriptPath=Join-Path $repo 'scripts\v60\Explore-TrialDynamics.R'
 $unit=Join-Path $repo 'scripts\v60\Test-TrialDynamics.R'
 if(-not(Test-Path -LiteralPath $unit)){throw 'Unit test not installed'}
 $oldPreference=$ErrorActionPreference
 try{
  $ErrorActionPreference='Continue'
  & $r --vanilla $unit $scriptPath $qa 2>&1 | ForEach-Object {
   $line=[string]$_; Write-Host $line;Add-Content -LiteralPath (Join-Path $script:dir '04_trial_dynamics_unit.log') -Value $line
  }
  $unitExit=$LASTEXITCODE
 }finally{$ErrorActionPreference=$oldPreference}
 if($unitExit -ne 0){throw 'Trial-dynamics regression failed'}
}
Step 'Synthetic exploratory trial slopes and post-explosion analyses' {
 $r=ResolveR
 Call (Join-Path $repo 'scripts\v60\Run-TrialDynamics.ps1') @('-RepositoryRoot',$repo,'-RunName','SYNTHETIC_COMPLETE_DEMO','-RscriptPath',$r,'-NoOpen') '04_explore_demo.log'
 # Validate the new appendix in THIS report, not the newest matching CSV anywhere in outputs.
 $report=LatestReport 'SYNTHETIC_COMPLETE_DEMO'
 $base=Join-Path $report '01_Results\04_Exploratory\Trial_Dynamics'
 $pointer=Join-Path $base 'LATEST.txt'
 if(!(Test-Path -LiteralPath $pointer -PathType Leaf)){throw 'Current synthetic report is missing its trial-dynamics pointer'}
 $current=(Get-Content -LiteralPath $pointer -Raw).Trim()
 $prefix=[IO.Path]::GetFullPath($base).TrimEnd('\')+'\'
 if(-not([IO.Path]::GetFullPath($current).StartsWith($prefix,[StringComparison]::OrdinalIgnoreCase))){throw 'Trial-dynamics pointer escapes current report'}
 foreach($name in @('07_Post_Explosion_Paired_Tests.csv','02_Trial_Trend_Tests.csv','00_Data_Coverage.csv','PROVENANCE.txt','SYNTHETIC_SCHEMA.txt')){
  if(!(Test-Path -LiteralPath (Join-Path $current $name) -PathType Leaf)){throw ('Current appendix missing '+$name)}
 }
 $coverage=@(Import-Csv -LiteralPath (Join-Path $current '00_Data_Coverage.csv'))
 foreach($expect in @(@{metric='source_rows';value='462'},@{metric='unique_participants';value='21'},@{metric='valid_transitions';value='420'})){
  $row=@($coverage|Where-Object {$_.metric -eq $expect.metric})
  if($row.Count -ne 1 -or [string]$row[0].value -ne $expect.value){throw ('Synthetic trial coverage mismatch: '+$expect.metric)}
 }
 foreach($name in @('07_Post_Explosion_Paired_Tests.csv','02_Trial_Trend_Tests.csv')){
  $tests=@(Import-Csv -LiteralPath (Join-Path $current $name))
  if($tests.Count -ne 3){throw ('Synthetic inferential table incomplete: '+$name)}
  foreach($test in $tests){if([string]::IsNullOrWhiteSpace([string]$test.p_two_sided) -and $test.status -notin @('insufficient_n','constant_difference_no_t_test')){throw ('Unexpected missing p-value: '+$name)}}
 }
 $prov=Get-Content -LiteralPath (Join-Path $current 'PROVENANCE.txt') -Raw
 if($prov -notmatch 'Synthetic workbook SHA-256: 7fd906a93f42a783201cbbf075d0783e67d59b9677e22d3a75d63f3916e14f3e'){throw 'Synthetic trial appendix did not use the pinned workbook'}
 Copy-Item -LiteralPath (Join-Path $current '00_Data_Coverage.csv') -Destination (Join-Path $script:dir 'SYNTHETIC_TRIAL_COVERAGE.csv')
 Copy-Item -LiteralPath (Join-Path $current 'SYNTHETIC_SCHEMA.txt') -Destination (Join-Path $script:dir 'SYNTHETIC_SCHEMA.txt')
 Write-Host 'Verified workbook handoff: 21 participants, 462 trial rows, 420 adjacent transitions.'
}
if(-not $PublicOnly){
 
 if(-not $ConfigPath -and $env:BART_PRIVATE_PROFILE){$ConfigPath=$env:BART_PRIVATE_PROFILE}
 if($DataPath -and $ConfigPath){
  Step 'Substituted real ZIP/CSV + real config: isolated import and preflight' {ProbeRaw $DataPath $ConfigPath (ResolveR)}
 }else{
  if($StrictReal){$failures++;Add-Result 'Substituted real input and config' 'FAIL' 'Provide explicit -DataPath and -ConfigPath'}
  else{Add-Result 'Substituted real input and config' 'SKIP' 'No real raw data/config supplied; NOT TESTED'}
 }
 $state=Join-Path $repo ('workspace\runs\'+$RunName+'\state.json')
 if($RunName -and (Test-Path -LiteralPath $state -PathType Leaf)){
  Step 'Actual approved-run analysis/report with existing saved decision state' {
   Call (Join-Path $repo 'BART.ps1') @('-Action','Report','-RunName',$RunName,'-NoOpen') '05_approved_report.log'
   $dest=LatestReport $RunName
   Call (Join-Path $repo 'scripts\v60\Run-TrialDynamics.ps1') @('-RepositoryRoot',$repo,'-RunName',$RunName,'-RscriptPath',(ResolveR),'-NoOpen') '06_real_trial_dynamics.log'
   Call (Join-Path $repo 'scripts\v61\Run.ps1') @('-RepositoryRoot',$repo,'-Action','Stats','-RunName',$RunName,'-NoOpen') 'V61_real_statistics.log'
   Set-Content -LiteralPath (Join-Path $dir 'REAL_PUBLISHED_LOCATION.txt') -Value $dest
  }
 }else{
  if($StrictReal){$failures++;Add-Result 'Approved saved-run complete report' 'FAIL' ('Approved run state missing: '+$state)}
  else{Add-Result 'Approved saved-run complete report' 'SKIP' 'No matching saved run; NOT TESTED'}
 }
}
if(-not $SkipRelease){
 $releaseBefore=@(Get-ChildItem -LiteralPath (Join-Path $repo 'outputs\_releases') -File -Filter 'BART_PUBLIC_*.zip' -ErrorAction SilentlyContinue | ForEach-Object {$_.FullName})
 Step 'Clean GitHub release ZIP: root contains only one launcher' {
  Call (Join-Path $repo 'scripts\v60\Build-PublicRelease.ps1') @('-RepositoryRoot',$repo,'-NoOpen') '07_public_release.log'
  $newArchives=@(Get-ChildItem -LiteralPath (Join-Path $repo 'outputs\_releases') -File -Filter 'BART_PUBLIC_*.zip' | Where-Object {$_.FullName -notin $releaseBefore})
  if($newArchives.Count -ne 1){throw 'Expected exactly one new public release archive from this smoke run'}
  $archive=$newArchives[0].FullName
  Add-Type -AssemblyName System.IO.Compression.FileSystem
  $zip=[IO.Compression.ZipFile]::OpenRead($archive)
  try{
   $names=@($zip.Entries|ForEach-Object {$_.FullName.Replace('\','/')})
   $rootBats=@($names|Where-Object {$_ -match '^[^/]+[.]bat$'})
   if($rootBats.Count -ne 1 -or $rootBats[0] -cne 'BART.bat'){throw ('Release has unexpected root launchers: '+($rootBats -join ', '))}
   if(@($names|Sort-Object -Unique).Count -ne $names.Count){throw 'Duplicate normalized ZIP entry names'}
   foreach($necessary in @('BART.bat','BART.ps1','scripts/v60/Smoke.ps1','scripts/v60/Explore-TrialDynamics.R','scripts/v60/Export-SyntheticTrials.R','complete_suite/tests/Synthetic_Verification_Master.xlsx','run_pipeline.R')){
    if(@($names|Where-Object {$_ -ceq $necessary}).Count -ne 1){throw ('Release missing '+$necessary)}
   }
  }finally{$zip.Dispose()}
  Set-Content -LiteralPath (Join-Path $dir 'RELEASE_CANDIDATE_LOCATION.txt') -Value $archive
 }
 Step 'Freshly extracted GitHub source: public end-to-end smoke' {
  $receipt=Join-Path $script:dir 'RELEASE_CANDIDATE_LOCATION.txt'
  if(-not(Test-Path -LiteralPath $receipt -PathType Leaf)){throw 'No release passed archive validation in this smoke run; refusing stale candidate'}
  $archive=(Get-Content -LiteralPath $receipt -Raw).Trim()
  $newrepo=Join-Path $script:dir 'clean_release_checkout'
  Expand-Archive -LiteralPath $archive -DestinationPath $newrepo -Force
  $launcher=Join-Path $newrepo 'BART.bat'
  if(-not(Test-Path -LiteralPath $launcher -PathType Leaf)){throw 'Unpacked GitHub release has no BART.bat'}
  & $launcher -Action Smoke -PublicOnly -SkipRelease -NoOpen 2>&1 | ForEach-Object {
   $line=[string]$_;Write-Host $line;Add-Content -LiteralPath (Join-Path $script:dir '08_clean_release_smoke.log') -Value $line
  }
  if($LASTEXITCODE -ne 0){throw 'Clean extracted GitHub source smoke failed; not publishable'}
 }
}
$notes=@(
 ('BART smoke report: '+$stamp),('Date UTC: '+(Get-Date).ToUniversalTime().ToString('o')),
 ('Repository: '+$repo),('Passed: '+@($rows|Where-Object {$_.status -eq 'PASS'}).Count),
 ('Failed: '+$failures),('Skipped: '+@($rows|Where-Object {$_.status -eq 'SKIP'}).Count),
 'SYNTHETIC examples check source adapters, scoring and reporting.',
 'SUBSTITUTED REAL preflight is a non-publishing compatibility probe with a temporary test profile.',
 'APPROVED RUN checks a previously approved saved snapshot and downstream reports.',
 'These two real checks are NOT a new automatically approved real research run.',
 'Actual private raw data and review files stay outside the packaged diagnostic ZIP.'
)
$notes | Set-Content -LiteralPath (Join-Path $dir 'SMOKE_SUMMARY.txt') -Encoding UTF8
# Diagnostic ZIP: only receipts/text; raw probe output is deliberately excluded.
$bundle=Join-Path $dir 'SEND_THIS_DIAGNOSTIC.zip'
Add-Type -AssemblyName System.IO.Compression.FileSystem
$tmp=Join-Path $dir '_diagnostic_staging'
New-Item -ItemType Directory -Path $tmp -Force|Out-Null
foreach($f in @(Get-ChildItem -LiteralPath $dir -File|Where-Object {$_.Extension -in @('.csv','.txt','.log')})){
 Copy-Item -LiteralPath $f.FullName -Destination (Join-Path $tmp $f.Name) -Force
}
[IO.Compression.ZipFile]::CreateFromDirectory($tmp,$bundle)
Remove-Item -LiteralPath $tmp -Recurse -Force
Write-Host '';Write-Host ('SMOKE RESULT: '+$(if($failures){'FAIL'}else{'PASS'})) -ForegroundColor $(if($failures){'Red'}else{'Green'})
Write-Host ('Report: '+(Join-Path $dir 'SMOKE_SUMMARY.txt'))
Write-Host ('Diagnostic ZIP (PRIVATE; review before sharing): '+$bundle)
if(-not $NoOpen){Start-Process -FilePath 'explorer.exe' -ArgumentList ('"'+$dir+'"')}
if($failures){exit 1}else{exit 0}
