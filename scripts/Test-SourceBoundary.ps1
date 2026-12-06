[CmdletBinding()]
param([Parameter(Mandatory=$true)][string]$RepositoryRoot,[Parameter(Mandatory=$true)][string]$RscriptPath)
$ErrorActionPreference='Stop'
$root=(Resolve-Path -LiteralPath $RepositoryRoot).ProviderPath
& (Join-Path $root 'scripts\v60\Build-PublicRelease.ps1') -RepositoryRoot $root -CheckOnly -NoOpen
$paths=@(Get-Content -LiteralPath (Join-Path $root 'PUBLIC_SOURCE_PATHS.txt'))
foreach($rel in $paths|Where-Object {$_ -match '[.]ps1$'}){
 $tokens=$null;$errors=$null
 [void][System.Management.Automation.Language.Parser]::ParseFile((Join-Path $root $rel),[ref]$tokens,[ref]$errors)
 if($errors.Count){throw ('PowerShell parse failed: '+$rel+' '+($errors|Out-String))}
}
# Independent test processes: collect every failure before rejecting the gate.
$failures=New-Object 'System.Collections.Generic.List[string]'
function Invoke-BoundaryTest([string]$label,[string]$exe,[string[]]$arguments){
 Write-Host ('SOURCE REGRESSION: '+$label)
 try{
  & $exe @arguments
  if($LASTEXITCODE -ne 0){throw ('exit '+$LASTEXITCODE)}
  Write-Host ('SOURCE REGRESSION PASS: '+$label)
 }catch{
  $message=$label+': '+$_.Exception.Message
  $failures.Add($message)
  Write-Host ('SOURCE REGRESSION FAIL: '+$message)
 }
}
Push-Location $root
try{
 Invoke-BoundaryTest 'runtime layout and launcher routing' 'powershell.exe' @('-NoProfile','-ExecutionPolicy','Bypass','-File',(Join-Path $root 'tests\test_runtime_layout.ps1'))
 Invoke-BoundaryTest 'named configuration and results navigation' 'powershell.exe' @('-NoProfile','-ExecutionPolicy','Bypass','-File',(Join-Path $root 'tests\test_named_config_and_navigation.ps1'))
 Invoke-BoundaryTest 'starter profile wizard' 'powershell.exe' @('-NoProfile','-ExecutionPolicy','Bypass','-File',(Join-Path $root 'tests\test_starter_profiles.ps1'))
 Invoke-BoundaryTest 'R source parse' $RscriptPath @('--vanilla',(Join-Path $root 'scripts\Test-SourceParse.R'))
 # Each test that is safe standalone runs in a new process, no shared test globals.
 foreach($name in @('test_reader_dashboard_schema.R','test_optional_survey_layout.R','test_v44_safety.R','test_v46_layout.R','test_independent_plot_exposure.R','test_v55_preflight.R','test_v58_16_3_roster.R','test_v58_16_6_pair_entry.R','test_v58_16_5_full_id_display.R','test_v58_17_batch_and_state.R','test_v58_16_consolidated.R','test_v58_18_publication.R')){
  Invoke-BoundaryTest $name $RscriptPath @('--vanilla',(Join-Path $root ('tests\'+$name)))
 }
}finally{Pop-Location}
if($failures.Count -gt 0){throw ('Source boundary failed: '+($failures -join '; '))}
Write-Host 'SOURCE BOUNDARY / PARSING / FOCUSED REVIEW TESTS PASS'
