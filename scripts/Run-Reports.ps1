# Compatibility entry point; implementation is in scripts/runtime.
param([string]$ConfigDir='', [string]$Dataset='')
$ErrorActionPreference='Stop'
& (Join-Path $PSScriptRoot 'runtime\Run-Reports.ps1') @PSBoundParameters
exit $LASTEXITCODE
