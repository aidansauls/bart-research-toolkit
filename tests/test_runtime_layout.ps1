# Run in a fresh process; no real study data or approval access.
[CmdletBinding()]
param()
$ErrorActionPreference='Stop'
$repo=(Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).ProviderPath
function Assert([bool]$condition,[string]$message){if(-not $condition){throw ('RUNTIME LAYOUT TEST: '+$message)}}
function InvokeChild([string]$path,[string[]]$argsList,[int]$expected=0){
 $old=$ErrorActionPreference
 try{$ErrorActionPreference='Continue';$out=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $path @argsList 2>&1 | ForEach-Object {$_.ToString()});$code=$LASTEXITCODE}
 finally{$ErrorActionPreference=$old}
 Assert ($code -eq $expected) ('Unexpected child exit: '+[IO.Path]::GetFileName($path)+' expected '+$expected+' got '+$code+' '+($out -join ' '))
 return $out
}
# Real discovery via the old and new path. This also tests the machine's R library discovery.
$old=@(InvokeChild (Join-Path $repo 'scripts\Resolve-Interactive-R.ps1') @())
$new=@(InvokeChild (Join-Path $repo 'scripts\runtime\Resolve-Interactive-R.ps1') @())
Assert (@($old|Where-Object {$_ -like 'R_PATH=*'}).Count -eq 1) 'Missing R path'
Assert (@($old|Where-Object {$_ -like 'LIB_PATH=*'}).Count -eq 1) 'Missing R library path'
Assert (($old -join "`n") -ceq ($new -join "`n")) 'Compatibility resolver differs from canonical resolver'
. (Join-Path $repo 'scripts\Find-Rscript.ps1')
Assert ($null -ne (Get-Command Find-BartRscript -CommandType Function -ErrorAction SilentlyContinue)) 'Dot-source compatibility lost'
Assert ($null -ne (Get-Command Set-BartUserLibrary -CommandType Function -ErrorAction SilentlyContinue)) 'Dot-source library helper lost'
Write-Host 'RUNTIME RESOLVER COMPATIBILITY PASS'
# Disposable routing tree; route tests stub the endpoints, never execute a study.
$temp=Join-Path ([IO.Path]::GetTempPath()) ('bart-layout-'+[guid]::NewGuid().ToString('N').Substring(0,12))
Push-Location $repo
try{
 foreach($dir in @('scripts\v60','scripts\config','scripts\runtime','complete_suite\configs')){New-Item -ItemType Directory -Path (Join-Path $temp $dir) -Force|Out-Null}
 Copy-Item -LiteralPath (Join-Path $repo 'scripts\v60\BART.ps1') -Destination (Join-Path $temp 'scripts\v60')
 Copy-Item -LiteralPath (Join-Path $repo 'scripts\config\New-ReportConfig.ps1') -Destination (Join-Path $temp 'scripts\config')
 Copy-Item -LiteralPath (Join-Path $repo 'complete_suite\configs\fictional_paired') -Destination (Join-Path $temp 'complete_suite\configs\fictional_paired') -Recurse
 Copy-Item -LiteralPath (Join-Path $repo 'scripts\Run-R.ps1') -Destination (Join-Path $temp 'scripts')
 $launcher=Join-Path $temp 'scripts\v60\BART.ps1'
 $template=Join-Path $temp 'complete_suite\configs\fictional_paired'
 $before=@(Get-ChildItem -LiteralPath $template -File|Sort-Object Name|Get-FileHash|ForEach-Object {$_.Hash})
 $null=InvokeChild $launcher @('-Action','NewReportConfig','-RunName','Fictional_Report')
 $bundle=Join-Path $temp 'study_configs\Fictional_Report'
 foreach($f in @('main_figures.yml','report_view.yml','association_audit.yml')){
  Assert ((Get-FileHash -LiteralPath (Join-Path $bundle $f)).Hash -eq (Get-FileHash -LiteralPath (Join-Path $template $f)).Hash) ('Copied config differs: '+$f)
 }
 Assert (Test-Path -LiteralPath (Join-Path $bundle 'START_HERE.txt')) 'Missing instructions'
 $null=InvokeChild $launcher @('-Action','NewReportConfig','-RunName','Fictional_Report') 1
 $null=InvokeChild $launcher @('-Action','NewReportConfig','-RunName','..\escape') 1
 $after=@(Get-ChildItem -LiteralPath $template -File|Sort-Object Name|Get-FileHash|ForEach-Object {$_.Hash})
 Assert (@(Compare-Object $before $after).Count -eq 0) 'Templates changed'
 Write-Host 'REPORT CONFIGURATION COPY AND OVERWRITE REJECTION PASS'
 # The actual legacy Open action, using a deliberately fictional results pointer.
 Copy-Item -LiteralPath (Join-Path $repo 'BART.ps1') -Destination $temp
 $pub=Join-Path $temp 'outputs\_results\Fictional_Run\R_Example'
 New-Item -ItemType Directory -Path $pub -Force|Out-Null
 Set-Content -LiteralPath (Join-Path (Split-Path -Parent $pub) 'LATEST.txt') -Value $pub
 $lines=@(InvokeChild $launcher @('-Action','Open','-RunName','Fictional_Run','-NoOpen'))
 Assert (@($lines|Where-Object {$_ -ceq ('RESULTS FOLDER: '+$pub)}).Count -eq 1) 'Named results routing or -NoOpen failed'
 # Replace only this disposable endpoint with a parameter capture stub.
 @'
param([string]$Action,[string]$RunName,[string]$InputPath,[string]$ProfilePath,[string]$RosterPath,[string]$ReportZip,[switch]$SkipReview,[switch]$NoOpen)
if($Action -eq 'New' -and ($RunName -cne 'Fictional_Run' -or $RosterPath -cne 'roster file.csv' -or $InputPath -cne 'input file.csv' -or $ProfilePath -cne 'study configs' -or -not $SkipReview)){exit 19}
if($Action -in @('Report','Analyze') -and ($RunName -cne 'Fictional_Run' -or $ReportZip -cne 'archive.zip' -or -not $NoOpen -or -not $env:BART_REPORT_CONFIG_DIR)){exit 20}
Write-Output 'ENDPOINT PASS'
exit 0
'@ | Set-Content -LiteralPath (Join-Path $temp 'BART.ps1') -Encoding UTF8
 $lines=@(InvokeChild $launcher @('-Action','New','-RunName','Fictional_Run','-RosterPath','roster file.csv','-DataPath','input file.csv','-ConfigPath','study configs','-SkipReview'))
 Assert ('ENDPOINT PASS' -cin $lines) 'New parameter route failed'
 foreach($action in @('Analyze','Report')){
  $lines=@(InvokeChild $launcher @('-Action',$action,'-RunName','Fictional_Run','-ReportZip','archive.zip','-ReportConfigDir',$bundle,'-CoreOnly','-NoOpen'))
  Assert ('ENDPOINT PASS' -cin $lines) ('Report route failed: '+$action)
 }
 $null=InvokeChild $launcher @('-Action','Report','-RunName','Fictional_Run','-ReportConfigDir',(Join-Path $temp 'missing'),'-CoreOnly') 1
 Write-Host 'LAUNCHER ARGUMENT ROUTING AND NAMED RESULTS PASS'
 # Check old Run-R wrapper passes named arguments and the native exit code.
 @'
param([string]$Mode,[string]$ReviewMode,[string]$ConfigDir,[string]$InputFile,[string]$Exclude,[switch]$Smoke)
if($Mode -cne 'preflight' -or $ReviewMode -cne 'approved' -or $ConfigDir -cne 'config space' -or $InputFile -cne 'input space.csv' -or $Exclude -cne '7' -or -not $Smoke){exit 18}
exit 17
'@ | Set-Content -LiteralPath (Join-Path $temp 'scripts\runtime\Run-R.ps1') -Encoding UTF8
 $null=InvokeChild (Join-Path $temp 'scripts\Run-R.ps1') @('-Mode','preflight','-ReviewMode','approved','-ConfigDir','config space','-InputFile','input space.csv','-Exclude','7','-Smoke') 17
 Write-Host 'RUNTIME WRAPPER ARGUMENTS AND EXIT CODE PASS'
}finally{Pop-Location;if(Test-Path -LiteralPath $temp){Remove-Item -LiteralPath $temp -Recurse -Force}}
Write-Host 'RUNTIME LAYOUT AND LAUNCHER TESTS PASS'
