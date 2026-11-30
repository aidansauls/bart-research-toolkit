param(
 [Parameter(Mandatory=$true)][string]$Resolver,
 [Parameter(Mandatory=$true)][string]$FixtureBase
)
$ErrorActionPreference='Stop'
function Assert([bool]$v,[string]$reason){if(-not $v){throw ('FIGURE ARCHIVE TEST FAILED: '+$reason)}}
Add-Type -AssemblyName System.IO.Compression.FileSystem
$study='paired_demo_SYNTHETIC'
$workspace=Join-Path $FixtureBase 'PowershellZipTest'
$inputs=Join-Path $FixtureBase 'SyntheticRenderTest\Private_Report\03_Processed'
Assert (Test-Path -LiteralPath (Join-Path $inputs 'Primary_Participant_Summaries.csv')) 'synthetic input missing'
$package=Join-Path $workspace ('zip_contents\'+$study+'\Private_Report\03_Processed')
$out=Join-Path $workspace ('outputs\'+$study)
New-Item -ItemType Directory -Path $package,$out -Force | Out-Null
Get-ChildItem -LiteralPath $inputs -Filter '*_Participant_Summaries.csv' -File | ForEach-Object {
 Copy-Item -LiteralPath $_.FullName -Destination $package
}
$zip=Join-Path $workspace ($study+'.zip')
[IO.Compression.ZipFile]::CreateFromDirectory((Join-Path $workspace 'zip_contents'),$zip)
$staged=Join-Path $workspace 'temporary_csvs'
$resolved=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $Resolver -OutputFolder $out -RunName $study -Repository $workspace -StagingFolder $staged -ReportZip $zip)
Assert ($LASTEXITCODE -eq 0) 'zip resolver exit code'
$resolvedDir=@($resolved | Where-Object {Test-Path -LiteralPath $_ -PathType Container})
Assert ($resolvedDir.Count -eq 1) 'zip resolver did not return one directory path'
Assert ([IO.Path]::GetFullPath($resolvedDir[0]) -ieq [IO.Path]::GetFullPath($staged)) 'unexpected CSV path'
foreach($f in @(Get-ChildItem -LiteralPath $inputs -Filter '*_Participant_Summaries.csv' -File)){
 $actual=Join-Path $staged $f.Name
 Assert (Test-Path -LiteralPath $actual -PathType Leaf) ('missing extracted file: '+$f.Name)
 Assert ((Get-FileHash -LiteralPath $actual -Algorithm SHA256).Hash -eq (Get-FileHash -LiteralPath $f.FullName -Algorithm SHA256).Hash) ('checksum mismatch: '+$f.Name)
}
# Local sources win; the ZIP is not consulted when the extracted local data is complete.
$local=Join-Path $out 'Private_Report\03_Processed';New-Item -ItemType Directory -Path $local -Force|Out-Null
Get-ChildItem -LiteralPath $inputs -Filter '*_Participant_Summaries.csv' -File | ForEach-Object {Copy-Item -LiteralPath $_.FullName -Destination $local}
$resolved=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $Resolver -OutputFolder $out -RunName $study -Repository $workspace -StagingFolder (Join-Path $workspace 'unused'))
$resolvedDir=@($resolved | Where-Object {Test-Path -LiteralPath $_ -PathType Container})
Assert ($LASTEXITCODE -eq 0 -and $resolvedDir.Count -eq 1) 'local source resolution exit'
Assert ([IO.Path]::GetFullPath($resolvedDir[0]) -ieq [IO.Path]::GetFullPath($local)) 'local source did not take priority'
# v58.18 writes to outputs/_reports/<run>/Private_Report, not outputs/<run>.
# The resolver must find that exact directory automatically without ZIP input.
$canonical=Join-Path $workspace ('outputs\_reports\'+$study+'\Private_Report\03_Processed')
New-Item -ItemType Directory -Path $canonical -Force | Out-Null
Get-ChildItem -LiteralPath $inputs -Filter '*_Participant_Summaries.csv' -File | ForEach-Object {Copy-Item -LiteralPath $_.FullName -Destination $canonical}
$located=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $Resolver -OutputFolder $out -RunName $study -Repository $workspace -StagingFolder (Join-Path $workspace 'unused_canonical'))
$actual=@($located | Where-Object {Test-Path -LiteralPath $_ -PathType Container})
Assert ($LASTEXITCODE -eq 0 -and $actual.Count -eq 1) 'canonical _reports discovery returned no unique path'
Assert ([IO.Path]::GetFullPath($actual[0]) -ieq [IO.Path]::GetFullPath($canonical)) 'canonical _reports not prioritized over older outputs path'
Remove-Item -LiteralPath $local -Recurse -Force
$located=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $Resolver -OutputFolder $out -RunName $study -Repository $workspace -StagingFolder (Join-Path $workspace 'unused_canonical_2'))
$actual=@($located | Where-Object {Test-Path -LiteralPath $_ -PathType Container})
Assert ($LASTEXITCODE -eq 0 -and $actual.Count -eq 1) 'canonical _reports discovery when old path missing'
Assert ([IO.Path]::GetFullPath($actual[0]) -ieq [IO.Path]::GetFullPath($canonical)) 'canonical _reports discovery incorrect'
Write-Host 'CANONICAL outputs/_reports/<run>/Private_Report DISCOVERY PASS.'
Remove-Item -LiteralPath $canonical -Recurse -Force
# The legacy local directory was already removed above. Assert it stays
# absent, rather than trying to delete it twice under ErrorActionPreference=Stop.
Assert (-not(Test-Path -LiteralPath $local -PathType Container)) 'legacy local source unexpectedly reappeared'
# A run-name mismatch in an archive must never silently supply a different run's data.
# A matching named-run ZIP under outputs/<run> should be found automatically.
$autoZip=Join-Path $out ($study+'.zip')
Copy-Item -LiteralPath $zip -Destination $autoZip
$autoStage=Join-Path $workspace 'automatic_zip_csvs'
$automatic=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $Resolver -OutputFolder $out -RunName $study -Repository $workspace -StagingFolder $autoStage)
$automaticDir=@($automatic | Where-Object {Test-Path -LiteralPath $_ -PathType Container})
Assert ($LASTEXITCODE -eq 0 -and $automaticDir.Count -eq 1) 'auto ZIP resolution failed'
Assert ([IO.Path]::GetFullPath($automaticDir[0]) -ieq [IO.Path]::GetFullPath($autoStage)) 'auto ZIP source path incorrect'
$old=$global:ErrorActionPreference
$global:ErrorActionPreference='Continue'
$wrong=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $Resolver -OutputFolder $out -RunName 'paired_demo_WRONG' -Repository $workspace -StagingFolder (Join-Path $workspace 'wrong') -ReportZip $zip 2>&1)
Assert ($LASTEXITCODE -ne 0) 'accepted ZIP for wrong run'
$global:ErrorActionPreference=$old
Write-Host 'REPORT ZIP AUTO-DISCOVERY, LOCAL PRIORITY, SHA-256 AND CROSS-RUN REJECTION PASS.'
