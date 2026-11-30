$ErrorActionPreference='Stop'
try {
  $repo=(Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).ProviderPath
  $needed=@(
    'scripts\Workspace-Select.ps1','scripts\Workspace-Organize.ps1',
    'scripts\Workspace-Configure.R','scripts\Resolve-Interactive-R.ps1',
    'scripts\Run-Interactive-R.bat','scripts\Normalize-TeamRoster.R',
    'example_data\README.md','example_data\fictional_wide.csv',
    'example_data\fictional_long.csv',
    'example_data\fictional_actual.csv',
    'configs\examples\fictional_wide\experiment.yml',
    'configs\examples\fictional_long\experiment.yml',
    'configs\examples\fictional_actual\experiment.yml',
    'R\19_preflight_v55.R')
  foreach($rel in $needed) {
    if(-not(Test-Path -LiteralPath (Join-Path $repo $rel) -PathType Leaf)) {throw "Missing prerequisite: $rel"}
  }
  $resolver=Join-Path $PSScriptRoot 'Resolve-Interactive-R.ps1'
  $r=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $resolver)
  if($LASTEXITCODE -ne 0) {throw 'Cannot resolve R; run Setup.bat'}
  $rp=@($r | Where-Object {$_ -like 'R_PATH=*'} | Select-Object -First 1)
  $lp=@($r | Where-Object {$_ -like 'LIB_PATH=*'} | Select-Object -First 1)
  if($rp.Count -ne 1 -or $lp.Count -ne 1){throw 'R resolver did not report both R_PATH and LIB_PATH'}
  $env:R_LIBS_USER=[string]$lp[0].Substring(9)
  $rscript=[string]$rp[0].Substring(7)
  $file=Join-Path $PSScriptRoot 'Workspace-Configure.R'
  $adapter=Join-Path $PSScriptRoot 'Normalize-TeamRoster.R'
  $env:BART_WORKSPACE_RPARSE_FILE=$file
  $env:BART_WORKSPACE_ROSTER_PARSER_FILE=$adapter
  $expression="invisible(parse(file=Sys.getenv('BART_WORKSPACE_RPARSE_FILE'))); invisible(parse(file=Sys.getenv('BART_WORKSPACE_ROSTER_PARSER_FILE'))); stopifnot(requireNamespace('yaml',quietly=TRUE),requireNamespace('readxl',quietly=TRUE)); cat('R helpers parse + yaml/readxl available',intToUtf8(10))"
  & $rscript --vanilla -e $expression
  if($LASTEXITCODE -ne 0){throw 'R helper parse or package validation failed'}
  Remove-Item Env:BART_WORKSPACE_RPARSE_FILE -ErrorAction SilentlyContinue
  Remove-Item Env:BART_WORKSPACE_ROSTER_PARSER_FILE -ErrorAction SilentlyContinue
  # PowerShell script syntax is checked by the native Windows parser WITHOUT running it.
  foreach($name in @('Workspace-Select.ps1','Workspace-Organize.ps1','Workspace-SelfTest.ps1')){
    $target=Join-Path $PSScriptRoot $name
    $tokens=$null;$parseErrors=$null
    [System.Management.Automation.Language.Parser]::ParseFile($target,[ref]$tokens,[ref]$parseErrors)|Out-Null
    if($null -ne $parseErrors -and $parseErrors.Count -gt 0){throw "PowerShell parse errors in $name : $($parseErrors[0].Message)"}
  }
  & powershell.exe -NoProfile -ExecutionPolicy Bypass -File (Join-Path $PSScriptRoot 'Workspace-Select.ps1') -SelfTest
  if($LASTEXITCODE -ne 0){throw 'Guided selector navigation self-test failed'}
  Write-Host 'BART WORKSPACE SELFTEST PASS: templates present, R helper parses, YAML available, PowerShell scripts parse.' -ForegroundColor Green
  exit 0
} catch {
  Remove-Item Env:BART_WORKSPACE_RPARSE_FILE -ErrorAction SilentlyContinue
  Remove-Item Env:BART_WORKSPACE_ROSTER_PARSER_FILE -ErrorAction SilentlyContinue
  Write-Host ('WORKSPACE SELFTEST FAILED: '+$_.Exception.Message) -ForegroundColor Red
  exit 1
}
