# Shared runtime for RunPipeline.bat, RunPreprocess.bat and RunSmokeTest.bat.
# -ConfigDir intentionally avoids the PowerShell automatic $PROFILE variable.
param(
    [ValidateSet('all', 'preprocess', 'preflight')][string]$Mode = 'all',
    [ValidateSet('interactive','approved','automatic')][string]$ReviewMode = 'interactive',
    [string]$ConfigDir = '',
    [string]$InputFile = '',
    [string]$Exclude = '',
    [switch]$Smoke
)
$ErrorActionPreference = 'Continue'
$repoRoot = Split-Path -Parent (Split-Path -Parent $PSScriptRoot)
Set-Location -LiteralPath $repoRoot
. (Join-Path $PSScriptRoot 'Find-Rscript.ps1')

try {
    $rscriptPath = Find-BartRscript -RepositoryRoot $repoRoot
    if (-not $rscriptPath) {
        Write-Host 'R was not found. Run Setup.bat first.' -ForegroundColor Red
        exit 2
    }
    $libraryDir = Set-BartUserLibrary -RscriptPath $rscriptPath
} catch {
    Write-Host ('R configuration failed: ' + $_.Exception.Message) -ForegroundColor Red
    exit 3
}
$env:BART_RSCRIPT = $rscriptPath
Write-Host ('Using R: ' + $rscriptPath)
Write-Host ('R package library: ' + $libraryDir)

if ($Smoke) {
    & $rscriptPath (Join-Path $repoRoot 'tests\smoke_test.R')
} else {
    $arguments = @(
        (Join-Path $repoRoot 'run_pipeline.R'),
        "--profile=$ConfigDir",
        "--input=$InputFile",
        "--exclude=$Exclude",
        "--mode=$Mode",
        "--review=$ReviewMode"
    )
    & $rscriptPath @arguments
}
$runStatus = $LASTEXITCODE
if ($null -eq $runStatus) { exit 1 }
exit $runStatus
