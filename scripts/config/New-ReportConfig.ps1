# Create a separately editable enhanced paired-report configuration bundle.
[CmdletBinding()]
param([string]$Name='')
$ErrorActionPreference='Stop'
$repo=(Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..\..')).ProviderPath
if(-not $Name){$Name=(Read-Host 'New report configuration name (e.g. MyStudy_Report)').Trim()}
if($Name -cnotmatch '^[A-Za-z][A-Za-z0-9_-]{1,39}$'){throw 'Use 2-40 safe characters, beginning with a letter.'}
$parent=Join-Path $repo 'study_configs'
$dest=Join-Path $parent $Name
if(Test-Path -LiteralPath $dest){throw 'Configuration already exists; refusing to overwrite.'}
$source=Join-Path $repo 'complete_suite\configs\fictional_paired'
$files=@('main_figures.yml','report_view.yml','association_audit.yml')
foreach($f in $files){if(-not(Test-Path -LiteralPath (Join-Path $source $f) -PathType Leaf)){throw ('Missing template: '+$f)}}
if(-not(Test-Path -LiteralPath $parent)){New-Item -ItemType Directory -Path $parent|Out-Null}
if((Get-Item -LiteralPath $parent -Force).Attributes -band [IO.FileAttributes]::ReparsePoint){throw 'Configuration directory is a link; use a normal local directory.'}
$tmp=Join-Path $parent ('.new-'+[guid]::NewGuid().ToString('N'))
New-Item -ItemType Directory -Path $tmp|Out-Null
try{
 foreach($f in $files){Copy-Item -LiteralPath (Join-Path $source $f) -Destination (Join-Path $tmp $f)}
 @('Enhanced paired-summary reporting template; not a generic factorial renderer.',
   'Edit this copy before use. Check all outcome labels, condition labels, CI method, predictors and cohort definitions.',
   'Both manuscript and poster versions are enabled in main_figures.yml by default.',
   'Use the normal approval workflow. These report settings cannot authorize inference.',
   ('BART.bat -Action Report -RunName MyStudy -CoreOnly -ReportConfigDir .\study_configs\'+$Name),
   ('BART.bat -Action Figures -RunName MyStudy -ConfigPath .\study_configs\'+$Name+'\main_figures.yml')) | Set-Content -LiteralPath (Join-Path $tmp 'START_HERE.txt') -Encoding UTF8
 if(Test-Path -LiteralPath $dest){throw 'Destination appeared during copying; refusing to overwrite.'}
 [IO.Directory]::Move($tmp,$dest)
 Write-Host ('CREATED REPORT CONFIGURATION: '+$dest)
 Write-Host 'Read START_HERE.txt and edit the copied YAML files.'
}finally{if(Test-Path -LiteralPath $tmp){Remove-Item -LiteralPath $tmp -Recurse -Force}}
