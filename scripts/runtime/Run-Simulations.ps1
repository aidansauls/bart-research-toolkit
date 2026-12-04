param([string]$ConfigDir='configs/examples/fictional_wide')
$ErrorActionPreference='Stop'
$root=Split-Path -Parent (Split-Path -Parent $PSScriptRoot)
Set-Location -LiteralPath $root
. (Join-Path $PSScriptRoot 'Find-Rscript.ps1')
try {
  $exe=Find-BartRscript -RepositoryRoot $root
  if(-not $exe) { throw 'R not found. Run Setup.bat.' }
  $null=Set-BartUserLibrary -RscriptPath $exe
  & $exe (Join-Path $root 'run_simulations.R') "--profile=$ConfigDir"
  if($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
  exit 0
} catch {
  Write-Host ('Simulation failed: '+$_.Exception.Message) -ForegroundColor Red
  exit 1
}
