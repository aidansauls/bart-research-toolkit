# Exercise the actual interactive wizard in a disposable source tree, with scripted responses.
[CmdletBinding()]
param()
$ErrorActionPreference='Stop'
$repo=(Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).ProviderPath
$temp=Join-Path ([IO.Path]::GetTempPath()) ('bart-wizard-'+[guid]::NewGuid().ToString('N').Substring(0,12))
# The wizard is a child script: $script: would refer to its script scope, not
# this test's queue. Use one explicitly shared, process-local queue. The
# source-boundary runner launches this test in a fresh PowerShell process.
if(Get-Variable -Name BART_StarterWizardTestAnswers -Scope Global -ErrorAction SilentlyContinue){
 throw 'Unexpected preexisting wizard test queue; run in a fresh PowerShell process.'
}
function Read-Host([string]$Prompt){
 if($global:BART_StarterWizardTestAnswers.Count -eq 0){throw ('Unexpected wizard prompt: '+$Prompt)}
 return $global:BART_StarterWizardTestAnswers.Dequeue()
}
function Assert([bool]$ok,[string]$message){if(-not $ok){throw ('STARTER PROFILE TEST: '+$message)}}
Push-Location $repo
try{
 New-Item -ItemType Directory -Path (Join-Path $temp 'scripts'),(Join-Path $temp 'configs\examples') -Force|Out-Null
 Copy-Item -LiteralPath (Join-Path $repo 'scripts\CreateStudyConfig.ps1') -Destination (Join-Path $temp 'scripts')
 foreach($case in @(@{choice='1';name='fictional_wide';k=9;trialAnswer='';pathAnswer='';direction='';status=''},@{choice='2';name='fictional_long';k=7;trialAnswer='';pathAnswer='';direction='';status=''},@{choice='3';name='fictional_actual';k=8;trialAnswer='';pathAnswer='';direction='';status=''},@{choice='2';name='fictional_long';k=13;trialAnswer='13';pathAnswer='inputs/demo file.csv';direction='greater';status='research'})){
  $template=Join-Path $temp ('configs\examples\'+$case.name)
  if(-not(Test-Path -LiteralPath $template)){Copy-Item -LiteralPath (Join-Path $repo ('configs\examples\'+$case.name)) -Destination $template -Recurse}
  $before=@(Get-ChildItem -LiteralPath $template -File|Get-FileHash -Algorithm SHA256|ForEach-Object {$_.Hash})
  $profileName='Wizard_'+$case.choice+'_'+$case.k
  $global:BART_StarterWizardTestAnswers=New-Object 'System.Collections.Generic.Queue[string]'
  foreach($a in @($profileName,$case.choice,$case.trialAnswer,$case.direction,$case.status,$case.pathAnswer,'CREATE')){$global:BART_StarterWizardTestAnswers.Enqueue([string]$a)}
  & (Join-Path $temp 'scripts\CreateStudyConfig.ps1')
  Assert ($global:BART_StarterWizardTestAnswers.Count -eq 0) 'Not all mock answers consumed'
  $profile=Join-Path $temp ('study_configs\'+$profileName)
  Assert (Test-Path -LiteralPath $profile -PathType Container) 'Profile missing'
  $expectedInput=if($case.pathAnswer){$case.pathAnswer}else{'example_data/'+$case.name+'.csv'}
  $expectedDirection=if($case.direction){$case.direction}else{'two.sided'}
  $expectedStatus=if($case.status){$case.status}else{'testing'}
  $experiment=[IO.File]::ReadAllText((Join-Path $profile 'experiment.yml'))
  $analysis=[IO.File]::ReadAllText((Join-Path $profile 'analysis.yml'))
  $preflight=[IO.File]::ReadAllText((Join-Path $profile 'preflight.yml'))
  Assert ($experiment -match ('(?m)^  path: '+[regex]::Escape("'"+$expectedInput+"'")+'\r?$')) 'Input default/custom path differs'
  Assert ($experiment -match ('(?m)^  trials_per_condition: '+$case.k+'\r?$')) 'Trial count differs'
  Assert ($analysis -match ('(?m)^primary_alternative: '+[regex]::Escape($expectedDirection)+'\r?$')) 'Direction differs'
  Assert ($analysis -match ('(?m)^sample_status: '+$expectedStatus+'\r?$')) 'Sample status differs'
  Assert ($analysis -match '(?m)^enable_inference: false\r?$') 'Inference must remain disabled'
  Assert ($preflight -match '(?m)^allow_automatic: false\r?$') 'Automatic review must remain disabled'
  foreach($f in @('survey.yml','processing.yml','figures_tables.yml','identity.yml','methods.yml','reporting.yml','publication.yml')){
   Assert ((Get-FileHash -LiteralPath (Join-Path $profile $f)).Hash -eq (Get-FileHash -LiteralPath (Join-Path $template $f)).Hash) ('Unexpected change: '+$f)
  }
  $after=@(Get-ChildItem -LiteralPath $template -File|Get-FileHash -Algorithm SHA256|ForEach-Object {$_.Hash})
  Assert (@(Compare-Object $before $after).Count -eq 0) 'Template changed'
  Write-Host ('STARTER PROFILE PASS: '+$profileName)
 }
}finally{
 Pop-Location
 Remove-Variable -Name BART_StarterWizardTestAnswers -Scope Global -ErrorAction SilentlyContinue
 if(Test-Path -LiteralPath $temp){Remove-Item -LiteralPath $temp -Recurse -Force}
}
Write-Host 'STARTER PROFILE WIZARD PASS: all three defaults and custom long-form research profile; inference/review gates retained.'
