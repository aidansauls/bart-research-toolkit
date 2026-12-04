# Resolve R and its package library without launching the interactive process.
# The calling CMD file runs Rscript.exe directly, preserving keyboard stdin.
$ErrorActionPreference = 'Stop'
try {
    $repoRoot = Split-Path -Parent (Split-Path -Parent $PSScriptRoot)
    . (Join-Path $PSScriptRoot 'Find-Rscript.ps1')
    $rscriptPath = Find-BartRscript -RepositoryRoot $repoRoot
    if (-not $rscriptPath) { throw 'Rscript.exe not found. Run Setup.bat.' }
    $libraryDir = Set-BartUserLibrary -RscriptPath $rscriptPath
    [Console]::Out.WriteLine('R_PATH=' + $rscriptPath)
    [Console]::Out.WriteLine('LIB_PATH=' + $libraryDir)
    exit 0
} catch {
    [Console]::Error.WriteLine('R resolution failed: ' + $_.Exception.Message)
    exit 1
}
