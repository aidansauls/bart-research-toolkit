# Noninteractive starter copy. No inference, review, data import, or overwriting.
[CmdletBinding()]
param([Parameter(Mandatory=$true)][string]$Name,
 [Parameter(Mandatory=$true)][ValidateSet('WideIntended','LongIntended','LongActual')][string]$Template,
 [string]$DataPath='')
$ErrorActionPreference='Stop'
$repo=(Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..\..')).ProviderPath
if($Name -cnotmatch '^[A-Za-z][A-Za-z0-9_-]{1,39}$'){throw 'Use 2-40 safe characters, starting with a letter.'}
$sourceName=switch($Template){'WideIntended'{'fictional_wide'} 'LongIntended'{'fictional_long'} 'LongActual'{'fictional_actual'}}
$source=Join-Path $repo ('configs\examples\'+$sourceName)
$parent=Join-Path $repo 'study_configs';$target=Join-Path $parent $Name
if(Test-Path -LiteralPath $target){throw 'Configuration exists; refusing to overwrite.'}
if(-not $DataPath){$DataPath='study_data/'+$Name+'.csv'}
if($DataPath -match '[\x00-\x1f\x7f]'){throw 'Data path must be a single line.'}
$files=@(Get-ChildItem -LiteralPath $source -Force)
if($files.Count -lt 6){throw 'Incomplete starter template.'}
foreach($f in $files){if($f.PSIsContainer -or ($f.Attributes -band [IO.FileAttributes]::ReparsePoint) -or $f.Extension -ne '.yml'){throw 'Unexpected starter template member.'}}
foreach($dir in @($repo,(Join-Path $repo 'configs'),(Join-Path $repo 'configs\examples'),$source)){
 if((Get-Item -LiteralPath $dir -Force).Attributes -band [IO.FileAttributes]::ReparsePoint){throw 'Linked template path.'}
}
if(-not(Test-Path -LiteralPath $parent)){New-Item -ItemType Directory -Path $parent|Out-Null}
if(-not(Test-Path -LiteralPath $parent -PathType Container) -or ((Get-Item -LiteralPath $parent -Force).Attributes -band [IO.FileAttributes]::ReparsePoint)){throw 'Invalid study configuration directory.'}
$tmp=Join-Path $parent ('.new-'+[guid]::NewGuid().ToString('N'))
New-Item -ItemType Directory -Path $tmp|Out-Null
try{
 foreach($f in $files){Copy-Item -LiteralPath $f.FullName -Destination (Join-Path $tmp $f.Name)}
 $experiment=Join-Path $tmp 'experiment.yml';$text=[IO.File]::ReadAllText($experiment)
 $pattern='(?m)^  path:[^\r\n]*'
 if([regex]::Matches($text,$pattern).Count -ne 1){throw 'Expected exactly one source path field.'}
 $replacement="  path: '"+($DataPath -replace "'","''")+"'"
 $text=[regex]::Replace($text,$pattern,[System.Text.RegularExpressions.MatchEvaluator]{param($m) $replacement})
 [IO.File]::WriteAllText($experiment,$text,(New-Object System.Text.UTF8Encoding($false)))
 $analysis=[IO.File]::ReadAllText((Join-Path $tmp 'analysis.yml'))
 foreach($setting in @('sample_status: testing','enable_inference: false','allow_provisional_tests: false')){
  if($analysis -cnotmatch ('(?m)^'+[regex]::Escape($setting)+'\r?$')){throw 'Starter inference safeguards missing.'}
 }
 if([IO.File]::ReadAllText((Join-Path $tmp 'preflight.yml')) -cnotmatch '(?m)^allow_automatic: false\r?$'){throw 'Starter review safeguard missing.'}
 @('START HERE - independent starter configuration',('Template: '+$Template),('Input placeholder or selected path: '+$DataPath),
  '1. Put the actual export in study_data (or use its explicit path). The configured path is not checked at creation.',
  '2. Edit experiment.yml: actual column names, order, condition names, thresholds, trials and rewards.',
  '3. Edit survey.yml and processing.yml to match actual data.',
  '4. Check analysis.yml and preflight.yml; formal inference and automatic approval remain disabled.',
  '5. Register with New and the explicit input path; review before analysis.',
  ('BART.bat -Action New -RunName '+$Name+' -ConfigPath .\study_configs\'+$Name+' -DataPath <actual-file>'),
  ('BART.bat -Action Review -RunName '+$Name),('BART.bat -Action Analyze -RunName '+$Name+' -CoreOnly'),
  ('BART.bat -Action Open -RunName '+$Name+' -ResultSection Tables'),
  'This is a starter, NOT a validated custom task. Do not commit research files or approvals to Git.') | Set-Content -LiteralPath (Join-Path $tmp 'START_HERE.txt') -Encoding UTF8
 if(Test-Path -LiteralPath $target){throw 'Destination appeared during creation; refusing to overwrite.'}
 [IO.Directory]::Move($tmp,$target)
 Write-Host ('CREATED STUDY CONFIGURATION: '+$target)
 Write-Host 'Read START_HERE.txt and edit the copied YAML files. No data were read and no analysis was run.'
}finally{if(Test-Path -LiteralPath $tmp){Remove-Item -LiteralPath $tmp -Recurse -Force}}
