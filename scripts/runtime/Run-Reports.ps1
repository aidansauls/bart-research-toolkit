param(
  [string]$ConfigDir='',
  [string]$Dataset=''
)
$ErrorActionPreference='Stop'
$root=Split-Path -Parent (Split-Path -Parent $PSScriptRoot)
Set-Location -LiteralPath $root
. (Join-Path $PSScriptRoot 'Find-Rscript.ps1')
try {
  $rscriptPath=Find-BartRscript -RepositoryRoot $root
  if(-not $rscriptPath){throw 'R not found. Run Setup.bat first.'}
  $null=Set-BartUserLibrary -RscriptPath $rscriptPath
  & $rscriptPath (Join-Path $root 'rebuild_reports.R') "--profile=$ConfigDir" "--dataset=$Dataset"
  if($LASTEXITCODE -ne 0){throw 'R report regeneration failed. See error details above.'}
  exit 0
} catch {
  Write-Host ('ERROR: '+$_.Exception.Message) -ForegroundColor Red
  exit 1
}
