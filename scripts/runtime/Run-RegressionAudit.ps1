# Shared R resolver, same library as Setup.bat and RunSmokeTest.bat.
$ErrorActionPreference = 'Stop'
$repoRoot = Split-Path -Parent (Split-Path -Parent $PSScriptRoot)
Set-Location -LiteralPath $repoRoot
. (Join-Path $PSScriptRoot 'Find-Rscript.ps1')
try {
    $rscriptPath = Find-BartRscript -RepositoryRoot $repoRoot
    if (-not $rscriptPath) { throw 'Rscript.exe not found. Run Setup.bat.' }
    $libraryDir = Set-BartUserLibrary -RscriptPath $rscriptPath
    Write-Host ('Using R: ' + $rscriptPath)
    Write-Host ('R package library: ' + $libraryDir)
    & $rscriptPath (Join-Path $repoRoot 'tests\regression_audit_v55_3.R')
    $exitCode = $LASTEXITCODE
    if ($null -eq $exitCode) { exit 1 }
    exit $exitCode
} catch {
    Write-Host ('REGRESSION AUDIT ERROR: ' + $_.Exception.Message) -ForegroundColor Red
    exit 1
}
