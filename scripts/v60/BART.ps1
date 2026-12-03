# Single user-facing launcher. All legacy launchers remain intact and callable, but can be hidden from Explorer.
[CmdletBinding()]
param(
 [ValidateSet('Menu','Smoke','Example','Examples','New','Review','Analyze','Report','Explore','Release','Open','Doctor','Setup','Status','Config','ShowLegacy','HideLegacy','Help','Plan','Stats','TestStats','Factorial','Figures','NewConfig')]
 [string]$Action='Menu',
 [string]$RunName='',
 [string]$DataPath='',
 [string]$ConfigPath='',
 [string]$TrialsPath='',
 [switch]$StrictReal,
 [switch]$PublicOnly,
 [switch]$SkipRelease,
 [switch]$NoOpen,
 [switch]$SkipReview,
 [switch]$Provisional
)
$ErrorActionPreference='Stop'
$repo=(Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..\..')).ProviderPath
$legacy=Join-Path $repo 'BART.ps1'
function RunFile([string]$file,[string[]]$arguments){
 if(-not(Test-Path -LiteralPath $file -PathType Leaf)){throw ('Required script missing: '+$file)}
 & powershell.exe -NoProfile -ExecutionPolicy Bypass -File $file @arguments
 if($LASTEXITCODE -ne 0){throw ('Command failed (exit '+$LASTEXITCODE+'): '+[IO.Path]::GetFileName($file))}
}
function Legacy([string]$name){
 $arguments=@('-Action',$name)
 if($RunName -and $name -in @('Analyze','Review','Report')){$arguments+=@('-RunName',$RunName)}
 if($name -eq 'New'){
  if($ConfigPath){$arguments+=@('-ProfilePath',$ConfigPath)}
  if($DataPath){$arguments+=@('-InputPath',$DataPath)}
  if($RunName){$arguments+=@('-RunName',$RunName)}
  if($SkipReview){$arguments+='-SkipReview'}
 }
 if($NoOpen -or $name -in @('Doctor','Examples')){$arguments+='-NoOpen'}
 RunFile $legacy $arguments
}
function Explore([string]$name){
 if(-not $name){throw 'Supply -RunName for trial dynamics'}
 $arguments=@('-RepositoryRoot',$repo,'-RunName',$name)
 if($TrialsPath){$arguments+=@('-InputPath',$TrialsPath)}
 if($NoOpen){$arguments+='-NoOpen'}
 RunFile (Join-Path $PSScriptRoot 'Run-TrialDynamics.ps1') $arguments
}
function Hide([bool]$visible){
 $count=0
 foreach($file in @(Get-ChildItem -LiteralPath $repo -File -Filter '*.bat' -Force)){
  if($file.Name -ieq 'BART.bat'){continue}
  if($visible){& attrib.exe -h $file.FullName | Out-Null}else{& attrib.exe +h $file.FullName | Out-Null}
  if($LASTEXITCODE -ne 0){throw ('Cannot change Explorer visibility for '+$file.Name)}
  $count++
 }
 Write-Host (($count.ToString())+' legacy root launchers '+$(if($visible){'visible'}else{'hidden'})+'; their contents have not been moved or deleted.')
}
function Expansion([string]$kind){
 $a=@('-RepositoryRoot',$repo,'-Action',$kind)
 if($RunName){$a+=@('-RunName',$RunName)}
 if($DataPath){$a+=@('-DataPath',$DataPath)}
 if($ConfigPath){$a+=@('-ConfigPath',$ConfigPath)}
 if($NoOpen){$a+='-NoOpen'}
 if($kind -eq 'Factorial' -and $Provisional){$a+='-Provisional'}
 RunFile (Join-Path $repo 'scripts\v61\Run.ps1') $a
}
function ShowMenu(){
 while($true){
  Write-Host ''
  Write-Host 'BART RESEARCH TOOLKIT' -ForegroundColor Cyan
  Write-Host '  1  Smoke test (examples + real study + GitHub release candidate)'
  Write-Host '  2  Run synthetic reporting example'
  Write-Host '  3  Build approved study report + trial dynamics'
  Write-Host '  4  Run exploratory trial analyses only'
  Write-Host '  5  Open latest report'
  Write-Host '  6  Build clean public source ZIP'
  Write-Host '  7  Advanced original workspace'
  Write-Host '  8  Show/hide legacy launchers'
  Write-Host '  9  Plan a study (power and required N)'
  Write-Host '  10 Expanded statistical tables from a processed report'
  Write-Host '  11 Statistical reference and synthetic workflow tests'
  Write-Host '  12 Factorial analysis (synthetic mixed-design example)'
  Write-Host '  Q  Quit'
  $choice=(Read-Host 'Choose').Trim().ToUpperInvariant()
  if($choice -eq 'Q'){return}
  switch($choice){
   '1'{$name=Read-Host ('Approved run ['+$RunName+']');if($name){$RunName=$name};$Action='Smoke';$StrictReal=$true;break}
   '2'{$Action='Example';break}
   '3'{$name=Read-Host ('Approved run ['+$RunName+']');if($name){$RunName=$name};$Action='Report';break}
   '4'{$name=Read-Host ('Run name ['+$RunName+']');if($name){$RunName=$name};$Action='Explore';break}
   '5'{$Action='Open';break}
   '6'{$Action='Release';break}
   '7'{RunFile $legacy @();continue}
   '8'{$v=Read-Host 'Show legacy launchers again? Y=show, N=hide';Hide ($v -match '^(?i)y');continue}
   '9'{$Action='Plan';break}
   '10'{$name=Read-Host ('Saved run ['+$RunName+']');if($name){$RunName=$name};$Action='Stats';break}
   '11'{$Action='TestStats';break}
   '12'{$Action='Factorial';break}
   default{Write-Host 'Invalid option.';continue}
  }
  try{Dispatch}catch{Write-Host ('ERROR: '+$_.Exception.Message) -ForegroundColor Red}
  $Action='Menu'
 }
}
function Dispatch(){
 switch($Action){
  'Menu'{ShowMenu}
  'Smoke'{
   $arguments=@('-RepositoryRoot',$repo);if($RunName){$arguments+=@('-RunName',$RunName)}
   if($DataPath){$arguments+=@('-DataPath',$DataPath)}
   if($ConfigPath){$arguments+=@('-ConfigPath',$ConfigPath)}
   if($StrictReal){$arguments+='-StrictReal'}
   if($PublicOnly){$arguments+='-PublicOnly'}
   if($SkipRelease){$arguments+='-SkipRelease'}
   if($NoOpen){$arguments+='-NoOpen'}
   RunFile (Join-Path $PSScriptRoot 'Smoke.ps1') $arguments
  }
  'Plan'{Expansion 'Plan'}
  'Factorial'{Expansion 'Factorial'}
  'Stats'{Expansion 'Stats'}
  'TestStats'{Expansion 'Test'}
  'Explore'{Explore $RunName}
  'Example'{Legacy 'Example';Explore 'SYNTHETIC_COMPLETE_DEMO'}
  'Report'{if(-not $RunName){throw 'Supply -RunName for complete reporting'};Legacy 'Report';Explore $RunName;Expansion 'Stats'}
  'Analyze'{if(-not $RunName){throw 'Supply -RunName for analysis'};Legacy 'Analyze';try{Explore $RunName}catch{if($RunName -ceq 'SYNTHETIC_COMPLETE_DEMO' -or $env:BART_REQUIRE_TRIAL_DYNAMICS -eq '1'){throw};Write-Warning ('Generic analysis complete; trial appendix failed or unsupported: '+$_.Exception.Message)}}
  'Release'{ $args=@('-RepositoryRoot',$repo);if($NoOpen){$args+='-NoOpen'};RunFile (Join-Path $PSScriptRoot 'Build-PublicRelease.ps1') $args }
  'ShowLegacy'{Hide $true}
  'HideLegacy'{Hide $false}
  'NewConfig'{RunFile (Join-Path $repo 'scripts\CreateStudyConfig.ps1') @()}
  'Figures'{if(-not $RunName){throw 'Supply -RunName for figure rendering'};$a=@('-RunName',$RunName);if($ConfigPath){$a+=@('-ConfigPath',$ConfigPath)};RunFile (Join-Path $repo 'RunFigures.ps1') $a}
  'Setup'{RunFile (Join-Path $repo 'scripts\Setup-R.ps1') @()}
  'Open'{Legacy 'Open'}
  'Help'{Write-Host 'BART.bat -Action Smoke [-StrictReal] [-PublicOnly] [-DataPath path] [-ConfigPath path] [-RunName name]';Write-Host 'BART.bat -Action Example|Examples|Review|Analyze|Report|Explore|Release|Doctor|Open|Setup|ShowLegacy|Plan|Stats|TestStats|Factorial|NewConfig|Figures'}
  default{Legacy $Action}
 }
}
try{Dispatch}catch{Write-Host ('BART ERROR: '+$_.Exception.Message) -ForegroundColor Red;exit 1}
