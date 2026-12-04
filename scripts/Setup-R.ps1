# Compatibility entry point; implementation is in scripts/runtime.
$ErrorActionPreference='Stop'
& (Join-Path $PSScriptRoot 'runtime\Setup-R.ps1')
exit $LASTEXITCODE
