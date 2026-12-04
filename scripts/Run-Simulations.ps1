# Compatibility entry point; implementation is in scripts/runtime.
param([string]$ConfigDir='configs/examples/fictional_wide')
$ErrorActionPreference='Stop'
& (Join-Path $PSScriptRoot 'runtime\Run-Simulations.ps1') @PSBoundParameters
exit $LASTEXITCODE
