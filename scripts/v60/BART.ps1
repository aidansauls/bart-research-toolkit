# Single user-facing launcher. All legacy launchers remain intact and callable, but can be hidden from Explorer.
[CmdletBinding()]
param(
 [ValidateSet('Menu','Smoke','Example','Examples','New','Review','Analyze','Report','Explore','Release','Open','Doctor','Setup','Status','Config','ShowLegacy','HideLegacy','Help','Plan','Stats','TestStats','Factorial','Figures','NewConfig','NewReportConfig')]
 [string]$Action='Menu',
 [string]$RunName='',
 [string]$DataPath='',
 [string]$ConfigPath='',
 [string]$TrialsPath='',
 [string]$RosterPath='',
 [string]$ReportZip='',
 [string]$ReportConfigDir='',
 [ValidateSet('WideIntended','LongIntended','LongActual')][string]$Template,
 [ValidateSet('Root','Tables','Figures','Manuscript','Poster','ExploratoryFigures','Data','Verification','Technical')][string]$ResultSection='Root',
 [switch]$CoreOnly,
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
 if($RunName -and $name -in @('Analyze','Review','Report','Open')){$arguments+=@('-RunName',$RunName)}
 if($name -eq 'New'){
  if($ConfigPath){$arguments+=@('-ProfilePath',$ConfigPath)}
  if($DataPath){$arguments+=@('-InputPath',$DataPath)}
  if($RunName){$arguments+=@('-RunName',$RunName)}
  if($RosterPath){$arguments+=@('-RosterPath',$RosterPath)}
  if($SkipReview){$arguments+='-SkipReview'}
 }
 if($name -eq 'Open' -and $ResultSection -ne 'Root'){$arguments+=@('-ResultSection',$ResultSection)}
 if($ReportZip -and $name -in @('Report','Analyze')){$arguments+=@('-ReportZip',$ReportZip)}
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
 $items=[ordered]@{
  '1'=@('Setup','Install/check R packages')
  '2'=@('Examples','Try fictional raw-data examples')
  '3'=@('NewConfig','Copy a study configuration')
  '4'=@('New','Register a study and review data')
  '5'=@('Review','Review/certify a saved run')
  '6'=@('Analyze','Analyze an approved run')
  '7'=@('Report','Build reports from an approved run')
  '8'=@('Figures','Regenerate enhanced figures only')
  '9'=@('Open','Open published results')
  '10'=@('NewReportConfig','Copy enhanced-report configurations')
  '11'=@('Example','Try the enhanced fictional report')
  '12'=@('Doctor','Check the environment')
  '13'=@('Plan','Plan sample size/power')
  '14'=@('Explore','Explore saved trial data')
  '15'=@('Stats','Expanded statistical tables')
  '16'=@('Factorial','Factorial analysis (see guide)')
  '17'=@('Smoke','Developer: public-only regression tests')
  '18'=@('Release','Developer: build source-only release archive')
  '19'=@('Help','Show command-line help')
 }
 while($true){
  Write-Host ''
  Write-Host 'BART RESEARCH TOOLKIT - STUDY WORKFLOW' -ForegroundColor Cyan
  foreach($key in $items.Keys){Write-Host ('  '+$key+'  '+$items[$key][1])}
  Write-Host '  Q  Quit'
  $choice=(Read-Host 'Choose').Trim().ToUpperInvariant()
  if($choice -eq 'Q'){return}
  if(-not $items.Contains($choice)){Write-Host 'Invalid option.';continue}
  $selected=[string]$items[$choice][0]
  # Use a fresh process per command; no stale run name or config from a prior menu choice.
  $a=@('-Action',$selected)
  if($selected -in @('Analyze','Report','Figures','Explore','Stats')){
   $name=(Read-Host 'Saved run name (blank cancels)').Trim()
   if(-not $name){continue}
   $a+=@('-RunName',$name)
  }
  if($selected -in @('Analyze','Report')){
   $a+='-CoreOnly'
   $dir=(Read-Host 'Optional enhanced report config folder (blank uses saved/default config)').Trim()
   if($dir){$a+=@('-ReportConfigDir',$dir)}
  }
  if($selected -eq 'Figures'){
   $file=(Read-Host 'Optional main_figures.yml path (blank uses saved/default config)').Trim()
   if($file){$a+=@('-ConfigPath',$file)}
  }
  if($selected -eq 'New'){
   $name=(Read-Host 'New run name (blank generates a name)').Trim()
   if($name){$a+=@('-RunName',$name)}
   $roster=(Read-Host 'Optional researcher roster path (blank skips)').Trim()
   if($roster){$a+=@('-RosterPath',$roster)}
  }
  if($selected -eq 'Open'){
   $section=(Read-Host 'Section (Root/Tables/Figures/Manuscript/Poster/ExploratoryFigures/Data/Verification/Technical; blank = Root)').Trim()
   if($section){$a+=@('-ResultSection',$section)}
  }
  if($selected -eq 'Smoke'){$a+=@('-PublicOnly','-NoOpen')}
  try{RunFile $PSCommandPath $a}catch{Write-Host ('ERROR: '+$_.Exception.Message) -ForegroundColor Red}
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
  'Report'{if(-not $RunName){throw 'Supply -RunName for complete reporting'};Legacy 'Report';if(-not $CoreOnly){Explore $RunName;Expansion 'Stats'}}
  'Analyze'{if(-not $RunName){throw 'Supply -RunName for analysis'};Legacy 'Analyze';if($CoreOnly){return};try{Explore $RunName}catch{if($RunName -ceq 'SYNTHETIC_COMPLETE_DEMO' -or $env:BART_REQUIRE_TRIAL_DYNAMICS -eq '1'){throw};Write-Warning ('Generic analysis complete; trial appendix failed or unsupported: '+$_.Exception.Message)}}
  'Release'{ $args=@('-RepositoryRoot',$repo);if($NoOpen){$args+='-NoOpen'};RunFile (Join-Path $PSScriptRoot 'Build-PublicRelease.ps1') $args }
  'ShowLegacy'{Hide $true}
  'HideLegacy'{Hide $false}
  'NewConfig'{
   if($RunName -or $Template -or $DataPath){
    if(-not $RunName -or -not $Template){throw 'Named copy requires both -RunName and -Template (WideIntended, LongIntended, LongActual).'}
    $a=@('-Name',$RunName,'-Template',$Template);if($DataPath){$a+=@('-DataPath',$DataPath)}
    RunFile (Join-Path $repo 'scripts\config\New-StudyConfig.ps1') $a
   }else{RunFile (Join-Path $repo 'scripts\CreateStudyConfig.ps1') @()}
  }
  'NewReportConfig'{$a=@();if($RunName){$a+=@('-Name',$RunName)};RunFile (Join-Path $repo 'scripts\config\New-ReportConfig.ps1') $a}
  'Figures'{if(-not $RunName){throw 'Supply -RunName for figure rendering'};$a=@('-RunName',$RunName);if($ConfigPath){$a+=@('-ConfigPath',$ConfigPath)};if($ReportZip){$a+=@('-ReportZip',$ReportZip)};RunFile (Join-Path $repo 'RunFigures.ps1') $a}
  'Setup'{RunFile (Join-Path $repo 'scripts\runtime\Setup-R.ps1') @()}
  'Open'{Legacy 'Open'}
  'Help'{Write-Host 'BART.bat -Action Smoke [-StrictReal] [-PublicOnly] [-DataPath path] [-ConfigPath path] [-RunName name]';Write-Host 'BART.bat -Action Example|Examples|Review|Analyze|Report|Explore|Release|Doctor|Open|Setup|ShowLegacy|Plan|Stats|TestStats|Factorial|NewConfig|NewReportConfig|Figures';Write-Host 'New: -RunName name -ConfigPath folder -DataPath file [-RosterPath file]';Write-Host 'Analyze/Report: -RunName name [-CoreOnly] [-ReportConfigDir folder] [-ReportZip file]';Write-Host 'Figures: -RunName name [-ConfigPath main_figures.yml] [-ReportZip file]';Write-Host 'NewConfig: [-RunName name -Template WideIntended|LongIntended|LongActual [-DataPath file]]';Write-Host 'Open: [-RunName name] [-ResultSection Root|Tables|Figures|Manuscript|Poster|ExploratoryFigures|Data|Verification|Technical] [-NoOpen]'}
  default{Legacy $Action}
 }
}
try{
 Set-Location -LiteralPath $repo
 if($ReportConfigDir){
  $resolved=(Resolve-Path -LiteralPath $ReportConfigDir -ErrorAction Stop).ProviderPath
  if(-not(Test-Path -LiteralPath $resolved -PathType Container)){throw 'Report config must be a folder'}
  foreach($name in @('main_figures.yml','report_view.yml','association_audit.yml')){if(-not(Test-Path -LiteralPath (Join-Path $resolved $name) -PathType Leaf)){throw ('Missing report configuration: '+$name)}}
  $env:BART_REPORT_CONFIG_DIR=$resolved
 }
 Dispatch
}catch{Write-Host ('BART ERROR: '+$_.Exception.Message) -ForegroundColor Red;exit 1}
