[CmdletBinding()]
param([Parameter(Mandatory=$true)][string]$RepositoryRoot,[ValidateSet('Plan','Stats','Test','Factorial')][string]$Action,[string]$RunName='', [string]$DataPath='', [string]$ConfigPath='', [switch]$NoOpen,[switch]$Provisional)
$ErrorActionPreference='Stop'
$repo=(Resolve-Path -LiteralPath $RepositoryRoot).ProviderPath
$r='';foreach($line in @(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File (Join-Path $repo 'scripts\Resolve-Interactive-R.ps1'))){if($line -match '^R_PATH=(.*)$'){$r=$matches[1]};if($line -match '^LIB_PATH=(.*)$'){$env:R_LIBS_USER=$matches[1]}}
if($LASTEXITCODE -ne 0 -or -not $r -or !(Test-Path -LiteralPath $r -PathType Leaf)){throw 'R unavailable; use the existing setup workflow'}
$stamp='V61_'+(Get-Date -Format 'yyyyMMdd_HHmmss_fff')+'_'+[guid]::NewGuid().ToString('N').Substring(0,6)
$cfgRoot=Join-Path $repo 'configs\examples\statistical_expansion'
function RunR([string]$script,[string[]]$argv){
 $old=$ErrorActionPreference;try{$ErrorActionPreference='Continue';& $r --vanilla $script @argv 2>&1|ForEach-Object {Write-Host ([string]$_);if($script:log){Add-Content -LiteralPath $script:log -Value ([string]$_) -Encoding UTF8}};$code=$LASTEXITCODE}finally{$ErrorActionPreference=$old};if($code -ne 0){throw ('R failed: '+[IO.Path]::GetFileName($script)+' exit '+$code)}
}
$log=$null
if($Action -eq 'Test'){
 $dest=Join-Path $repo ('outputs\_smoke\'+$stamp);New-Item -ItemType Directory -Path $dest -Force|Out-Null;$log=Join-Path $dest 'V61_TEST.log'
 RunR (Join-Path $PSScriptRoot 'Test.R') @()
 RunR (Join-Path $PSScriptRoot 'Test-Workflow.R') @((Join-Path $dest 'workflow'))
 Set-Content -LiteralPath (Join-Path $dest 'V61_TEST_STATUS.txt') -Value 'PASS: statistical reference tests and synthetic report/planning CLI. NOT a full raw-input BART smoke test.' -Encoding UTF8
}elseif($Action -eq 'Factorial'){
 if($DataPath -and !$ConfigPath){throw 'Custom factorial data require an explicit -ConfigPath'}
 if(!$ConfigPath){$ConfigPath=Join-Path $cfgRoot 'factorial_2x2_mixed.yml'}
 $parent=Join-Path $repo 'outputs\Factorial_Analysis';New-Item -ItemType Directory -Path $parent -Force|Out-Null;$dest=Join-Path $parent $stamp;$log=Join-Path $parent ($stamp+'.log')
 $args=@('--mode=factorial',('--config='+$ConfigPath),('--output='+$dest))
 if($DataPath){$args+=('--input='+$DataPath);if($Provisional){$args+='--status=provisional'}}else{$args+='--demo=true'}
 RunR (Join-Path $PSScriptRoot 'Run.R') $args
}elseif($Action -eq 'Plan'){
 if(!$ConfigPath){$ConfigPath=Join-Path $cfgRoot 'power_plan.yml'}
 $parent=Join-Path $repo 'outputs\Study_Planning';New-Item -ItemType Directory -Path $parent -Force|Out-Null;$dest=Join-Path $parent $stamp;$log=Join-Path $parent ($stamp+'.log')
 RunR (Join-Path $PSScriptRoot 'Run.R') @('--mode=plan',('--config='+$ConfigPath),('--output='+$dest))
}else{
 if($RunName -notmatch '^[A-Za-z0-9][A-Za-z0-9_.-]{0,100}$'){throw 'Supply the exact saved run name'}
 if(!$ConfigPath){$localConfig=Join-Path $repo ('workspace\runs\'+$RunName+'\profile\statistical_expansion.yml');$ConfigPath=if(Test-Path -LiteralPath $localConfig -PathType Leaf){$localConfig}elseif($RunName -ceq 'SYNTHETIC_COMPLETE_DEMO'){Join-Path $cfgRoot 'paired_report.yml'}elseif($env:BART_STATISTICAL_CONFIG){$env:BART_STATISTICAL_CONFIG}else{throw 'Supply an explicit -ConfigPath for private processed-report statistics'}}
 # The source must be a processed report from the selected run, not an unreviewed raw export.
 if(!$DataPath){
  $roots=@((Join-Path $repo ('outputs\_reports\'+$RunName)),(Join-Path $repo ('outputs\_complete\'+$RunName)),(Join-Path $repo ('outputs\_results\'+$RunName)),(Join-Path $repo ('outputs\'+$RunName)))
  $dirs=@();$archives=@();foreach($p in $roots){if(Test-Path -LiteralPath $p -PathType Container){$dirs+=@(Get-ChildItem -LiteralPath $p -Recurse -File -Filter 'Primary_Participant_Summaries.csv'|Where-Object {$_.Directory.Name -eq '03_Processed' -and $_.Directory.Parent.Name -eq 'Private_Report'});$archives+=@(Get-ChildItem -LiteralPath $p -Recurse -File -Filter '*.zip')}}
  if($dirs.Count){$DataPath=($dirs|Sort-Object LastWriteTimeUtc -Descending|Select-Object -First 1).Directory.FullName}else{
   Add-Type -AssemblyName System.IO.Compression.FileSystem
   foreach($f in @($archives|Sort-Object LastWriteTimeUtc -Descending)){$z=$null;try{$z=[IO.Compression.ZipFile]::OpenRead($f.FullName);if(@($z.Entries|Where-Object {$_.FullName.Replace('\','/') -match '(^|/)Private_Report/03_Processed/Primary_Participant_Summaries[.]csv$'}).Count -eq 1){$DataPath=$f.FullName;break}}finally{if($z){$z.Dispose()}}}
  }
 }
 if(!$DataPath){throw 'No processed report located. Provide -DataPath with an approved private report ZIP or 03_Processed directory.'}
 $DataPath=(Resolve-Path -LiteralPath $DataPath).ProviderPath
 $runRoot=Join-Path $repo ('outputs\_results\'+$RunName)
 $parent=Join-Path $runRoot 'Statistical_Expansion'
 $latest=Join-Path $runRoot 'LATEST.txt';if(Test-Path -LiteralPath $latest -PathType Leaf){$current=(Get-Content -LiteralPath $latest -Raw).Trim();if(Test-Path -LiteralPath $current -PathType Container){$current=(Resolve-Path -LiteralPath $current).ProviderPath;$prefix=[IO.Path]::GetFullPath($runRoot).TrimEnd('\')+'\';if($current.StartsWith($prefix,[StringComparison]::OrdinalIgnoreCase)){$parent=Join-Path $current '01_Results\Statistical_Expansion'}}}
 New-Item -ItemType Directory -Path $parent -Force|Out-Null;$dest=Join-Path $parent $stamp;New-Item -ItemType Directory -Path $dest|Out-Null;$log=Join-Path $dest 'RUN.log';$tmp=Join-Path $env:TEMP ('BART_v61_'+[guid]::NewGuid().ToString('N'));New-Item -ItemType Directory -Path $tmp|Out-Null
 try{
  $sources=@();if(Test-Path -LiteralPath $DataPath -PathType Container){$sources=@(Get-ChildItem -LiteralPath $DataPath -File|Where-Object {$_.Name -eq 'Primary_Participant_Summaries.csv' -or $_.Name -match '^Sensitivity_.+_Participant_Summaries[.]csv$'});foreach($f in $sources){Copy-Item -LiteralPath $f.FullName -Destination $tmp}}
  else{Add-Type -AssemblyName System.IO.Compression.FileSystem;$z=[IO.Compression.ZipFile]::OpenRead($DataPath);try{$members=@($z.Entries|Where-Object {$_.FullName.Replace('\','/') -match '(^|/)Private_Report/03_Processed/(Primary_Participant_Summaries|Sensitivity_[^/]+_Participant_Summaries)[.]csv$'});if(@($members|Where-Object {$_.Name -eq 'Primary_Participant_Summaries.csv'}).Count -ne 1){throw 'Archive must contain exactly one private primary summary'};foreach($m in $members){$f=Join-Path $tmp $m.Name;if(Test-Path -LiteralPath $f){throw 'Duplicate summary member'};$a=$m.Open();$b=[IO.File]::Create($f);try{$a.CopyTo($b)}finally{$a.Dispose();$b.Dispose()}}}finally{$z.Dispose()}}
  $primary=Join-Path $tmp 'Primary_Participant_Summaries.csv';if(!(Test-Path -LiteralPath $primary -PathType Leaf)){throw 'Primary participant summary missing'}
  $files=@(Get-ChildItem -LiteralPath $tmp -File -Filter '*Participant_Summaries.csv'|Sort-Object Name)
  # Preserve inference gate from saved run profile; arbitrary archives are descriptive unless a matching run profile is present.
  # This extension deliberately never promotes data to research status; supplementary p values are provisional.
  $status='descriptive';$analysis=Join-Path $repo ('workspace\runs\'+$RunName+'\profile\analysis.yml')
  if(Test-Path -LiteralPath $analysis -PathType Leaf){$text=[IO.File]::ReadAllText($analysis);if(($text -match '(?m)^sample_status:\s*testing\s*(?:#.*)?$' -and $text -match '(?m)^allow_provisional_tests:\s*true\s*(?:#.*)?$') -or ($text -match '(?m)^sample_status:\s*research\s*(?:#.*)?$' -and $text -match '(?m)^enable_inference:\s*true\s*(?:#.*)?$')){$status='provisional'}}
  # If explicitly supplied, source is not bound to saved approvals; never enable inference from a run-name label alone.
  if($PSBoundParameters.ContainsKey('DataPath')){$status='descriptive'}
  $receipt=@();foreach($f in $files){$cohort=$f.BaseName.Replace('_Participant_Summaries','');$target=Join-Path $dest $cohort;RunR (Join-Path $PSScriptRoot 'Run.R') @('--mode=report',('--input='+$f.FullName),('--config='+$ConfigPath),('--output='+$target),('--cohort='+$cohort),('--status='+$status));if(!(Test-Path -LiteralPath (Join-Path $target '01_Condition_Comparisons.csv') -PathType Leaf)){throw 'Condition comparisons missing'};$receipt+=[pscustomobject]@{cohort=$cohort;source_sha256=(Get-FileHash -LiteralPath $f.FullName -Algorithm SHA256).Hash;participant_rows=@(Import-Csv -LiteralPath $f.FullName).Count;status=$status}}
  $receipt|Export-Csv -LiteralPath (Join-Path $dest 'SOURCE_RECEIPT.csv') -NoTypeInformation -Encoding UTF8
  Set-Content -LiteralPath (Join-Path $dest '00_START_HERE.txt') -Encoding UTF8 -Value @('Supplementary statistical expansion. Existing approved reports and figures are unchanged.',('Source: '+$DataPath),('Inference: '+$status),'Each cohort directory contains condition effects and applicable demographic and correlation tables.','The report mapping is configurable. See README in each cohort. Explicit source substitution is descriptive only unless reviewed separately.')
 }finally{Remove-Item -LiteralPath $tmp -Recurse -Force -ErrorAction SilentlyContinue}
}
Write-Host ('V61 OUTPUT: '+$dest);if(!$NoOpen){Start-Process -FilePath 'explorer.exe' -ArgumentList ('"'+$dest+'"')}
