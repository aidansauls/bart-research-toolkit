# Compatibility entry point; implementation is in scripts/runtime.
param(
    [ValidateSet('all','preprocess','preflight')][string]$Mode='all',
    [ValidateSet('interactive','approved','automatic')][string]$ReviewMode='interactive',
    [string]$ConfigDir='', [string]$InputFile='', [string]$Exclude='', [switch]$Smoke
)
$ErrorActionPreference='Stop'
& (Join-Path $PSScriptRoot 'runtime\Run-R.ps1') @PSBoundParameters
exit $LASTEXITCODE
