# Source-only release gate. A reviewed path inventory and hash manifest are required.
[CmdletBinding()]
param([Parameter(Mandatory=$true)][string]$RepositoryRoot,[switch]$NoOpen,[switch]$CheckOnly)
$ErrorActionPreference='Stop'
$repo=(Resolve-Path -LiteralPath $RepositoryRoot).ProviderPath
$manifestPath=Join-Path $repo 'PUBLIC_SOURCE_MANIFEST.csv'
$inventoryPath=Join-Path $repo 'PUBLIC_SOURCE_PATHS.txt'
$rows=@(Import-Csv -LiteralPath $manifestPath)
$names=@(Get-Content -LiteralPath $inventoryPath | Where-Object {$_ -ne ''})
if($rows.Count -lt 100 -or $names.Count -ne $rows.Count){throw 'Incomplete reviewed inventory'}
if(@($names|Sort-Object -Unique).Count -ne $names.Count -or @($rows.path|Sort-Object -Unique).Count -ne $rows.Count){throw 'Duplicate reviewed path'}
if(@(Compare-Object @($names|Sort-Object) @($rows.path|Sort-Object) -CaseSensitive).Count){throw 'Inventory and manifest disagree'}
$fixturePaths=@('example_data/fictional_wide.csv','example_data/fictional_long.csv','example_data/fictional_actual.csv','tests/fixtures/compatibility_paired/FICTIONAL_COMPATIBILITY.csv','complete_suite/tests/Synthetic_Verification_Master.xlsx')
function SafeSource([string]$rel){
 if($rel -cnotmatch '^[A-Za-z0-9_.-]+(?:/[A-Za-z0-9_.-]+)*$' -or $rel -match '(?:^|/)[.]{1,2}(?:/|$)'){throw 'Invalid reviewed path'}
 if($rel -match '(?i)(^|/)(workspace|outputs|results|study_data|study_configs|studies|local|private|[.]git|[.]bart_patch_backups)(/|$)'){throw 'Private path selected'}
 if($rel -match '(?i)[.](csv|xlsx|xls|zip|rds|rdata|log|json)$' -and $rel -cnotin $fixturePaths){throw 'Unreviewed data or archive extension'}
 $p=$repo
 foreach($part in $rel.Split('/')){
  $p=Join-Path $p $part
  $item=Get-Item -LiteralPath $p -Force
  if(($item.Attributes -band [IO.FileAttributes]::ReparsePoint) -ne 0){throw ('Reparse point in release source: '+$rel)}
 }
 if(-not(Test-Path -LiteralPath $p -PathType Leaf)){throw ('Missing source: '+$rel)}
 return $p
}
# Neither manifest nor inventory may be a link. Manifest is excluded from its own hash list.
foreach($meta in @($manifestPath,$inventoryPath)){if((Get-Item -LiteralPath $meta -Force).Attributes -band [IO.FileAttributes]::ReparsePoint){throw 'Linked release metadata'}}
foreach($row in $rows){
 $p=SafeSource $row.path
 if($row.sha256 -cnotmatch '^[a-f0-9]{64}$' -or (Get-FileHash -LiteralPath $p -Algorithm SHA256).Hash.ToLowerInvariant() -cne $row.sha256 -or (Get-Item -LiteralPath $p).Length -ne [long]$row.bytes){throw ('Unreviewed change: '+$row.path)}
}
foreach($required in (@('BART.bat','BART.ps1','run_pipeline.R','scripts/v60/Smoke.ps1','scripts/v60/Build-PublicRelease.ps1','PUBLIC_SOURCE_PATHS.txt','.gitignore','.gitattributes','README.md')+$fixturePaths)){if($required -cnotin $names){throw ('Required public source missing: '+$required)}}
$rootBats=@($names|Where-Object {$_ -match '^[^/]+[.]bat$'})
if($rootBats.Count -ne 1 -or $rootBats[0] -cne 'BART.bat'){throw 'Exactly one root launcher required'}
# Generic privacy scan only; local study-specific denylist is not distributed.
$sensitive='(?i)([A-Z]:[\\/]Users[\\/]|[\\/]Users[\\/][^\\/]+[\\/]|BEGIN (RSA |EC |OPENSSH )?PRIVATE KEY|ghp_[A-Za-z0-9]{20,}|github_pat_[A-Za-z0-9_]{20,})'
foreach($row in $rows){if($row.path -match '(?i)[.](r|ps1|bat|md|txt|yml|yaml|py|csv)$' -and [regex]::IsMatch([IO.File]::ReadAllText((SafeSource $row.path)),$sensitive)){throw ('Privacy scan blocked: '+$row.path)}}
& (Join-Path $repo 'scripts\v59\Test-ExampleFixtures.ps1') -PayloadRoot $repo
Write-Host ('PUBLIC SOURCE INVENTORY PASS: '+$rows.Count+' reviewed files')
if($CheckOnly){return}
# Release generation is a source-checkout operation, not a private installation operation.
foreach($privateDir in @('study_data','study_configs','configs/studies','local','.bart_patch_backups')){if(Test-Path -LiteralPath (Join-Path $repo $privateDir)){throw 'Build releases in an isolated source-only checkout, not in a private installation'}}
$releases=Join-Path $repo 'outputs\_releases';New-Item -ItemType Directory -Path $releases -Force|Out-Null
$zip=Join-Path $releases ('BART_PUBLIC_'+(Get-Date -Format 'yyyyMMdd_HHmmss_fff')+'_'+[guid]::NewGuid().ToString('N').Substring(0,6)+'.zip')
$partial=$zip+'.partial'
Add-Type -AssemblyName System.IO.Compression.FileSystem;Add-Type -AssemblyName System.IO.Compression
try{
 $archive=[IO.Compression.ZipFile]::Open($partial,[IO.Compression.ZipArchiveMode]::Create)
 try{foreach($row in $rows){[void][IO.Compression.ZipFileExtensions]::CreateEntryFromFile($archive,(SafeSource $row.path),$row.path,[IO.Compression.CompressionLevel]::Optimal)};[void][IO.Compression.ZipFileExtensions]::CreateEntryFromFile($archive,$manifestPath,'PUBLIC_SOURCE_MANIFEST.csv',[IO.Compression.CompressionLevel]::Optimal)}finally{$archive.Dispose()}
 $archive=[IO.Compression.ZipFile]::OpenRead($partial)
 try{
  if(@(Compare-Object @($names+@('PUBLIC_SOURCE_MANIFEST.csv')|Sort-Object) @($archive.Entries.FullName|Sort-Object) -CaseSensitive).Count){throw 'Archive differs from reviewed inventory'}
  $sha=[Security.Cryptography.SHA256]::Create()
  try{foreach($row in $rows){$entry=$archive.GetEntry($row.path);$stream=$entry.Open();try{$actual=[BitConverter]::ToString($sha.ComputeHash($stream)).Replace('-','').ToLowerInvariant()}finally{$stream.Dispose()};if($actual -cne $row.sha256 -or $entry.Length -ne [long]$row.bytes){throw ('Archive hash mismatch: '+$row.path)}}}finally{$sha.Dispose()}
 }finally{$archive.Dispose()}
 Move-Item -LiteralPath $partial -Destination $zip
 Write-Host ('PUBLIC RELEASE CANDIDATE: '+$zip)
 Write-Host 'Runtime tests and human privacy/license review are required before publication.'
 if(-not $NoOpen){Start-Process explorer.exe -ArgumentList ('"'+$releases+'"')}
}finally{if(Test-Path -LiteralPath $partial){Remove-Item -LiteralPath $partial -Force}}
