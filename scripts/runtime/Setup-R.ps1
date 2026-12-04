# Launched by Setup.bat. No R PATH modifications or administrator permissions needed.
$ErrorActionPreference = 'Continue'
$repoRoot = Split-Path -Parent (Split-Path -Parent $PSScriptRoot)
Set-Location -LiteralPath $repoRoot
. (Join-Path $PSScriptRoot 'Find-Rscript.ps1')

Write-Host ''
Write-Host 'BART R SETUP v41 (corrected root-level scripts)' -ForegroundColor Cyan
Write-Host '[1/3] Searching for installed R...' 
try {
    $rscriptPath = Find-BartRscript -RepositoryRoot $repoRoot
} catch {
    Write-Host ('R detection failed: ' + $_.Exception.Message) -ForegroundColor Red
    exit 1
}

if (-not $rscriptPath) {
    Write-Host ''
    Write-Host 'No working R installation was detected in PATH, the registry, or standard folders.' -ForegroundColor Yellow
    Write-Host 'If R is installed in a custom folder, paste its path below.'
    Write-Host 'Example: C:\Program Files\R\R-4.5.2 (or its bin\Rscript.exe)'
    $manualPath = Read-Host 'Custom R path (ENTER if R is not installed)'
    if (-not [string]::IsNullOrWhiteSpace($manualPath)) {
        try {
            $rscriptPath = Find-BartRscript -RepositoryRoot $repoRoot -ManualPath $manualPath
        } catch {
            Write-Host ('Could not use that path: ' + $_.Exception.Message) -ForegroundColor Red
            exit 1
        }
    }
}

if (-not $rscriptPath) {
    Write-Host ''
    Write-Host 'SETUP STOPPED: R is not installed, or the installed Rscript.exe could not run.' -ForegroundColor Red
    Write-Host 'R download: https://cran.r-project.org/bin/windows/base/'
    Write-Host 'Install R, then double-click Setup.bat again. RStudio alone is insufficient.'
    exit 2
}

Write-Host ('Found R: ' + $rscriptPath) -ForegroundColor Green
$cacheFile = Join-Path $repoRoot '.rscript-path.txt'
try {
    # Persist the verified path so subsequent runs need no prompting or repeated search.
    [System.IO.File]::WriteAllText($cacheFile, $rscriptPath, ([System.Text.UTF8Encoding]::new($false)))
} catch {
    Write-Host 'Notice: R was found, but its location could not be cached. Runs will still search.' -ForegroundColor Yellow
}

Write-Host '[2/3] Configuring the personal R package library...'
try {
    $libraryDir = Set-BartUserLibrary -RscriptPath $rscriptPath
    Write-Host ('Package library: ' + $libraryDir)
} catch {
    Write-Host ('SETUP FAILED: ' + $_.Exception.Message) -ForegroundColor Red
    exit 3
}

Write-Host '[3/3] Checking required packages. Only missing packages will be installed...'
& $rscriptPath (Join-Path $repoRoot 'scripts\setup_packages.R')
$setupStatus = $LASTEXITCODE
if ($setupStatus -ne 0) {
    Write-Host ''
    Write-Host 'PACKAGE SETUP FAILED. The R installation was found successfully.' -ForegroundColor Red
    Write-Host 'Review the R package error above. Common causes: network restrictions or CRAN download failures.'
    if ($null -eq $setupStatus) { exit 4 }
    exit $setupStatus
}

Write-Host ''
Write-Host 'SETUP COMPLETE - R and all required packages are available.' -ForegroundColor Green
Write-Host 'Next: double-click RunSmokeTest.bat, then RunPipeline.bat.'
exit 0
