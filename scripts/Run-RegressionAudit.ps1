# Compatibility entry point; implementation is in scripts/runtime.
$ErrorActionPreference='Stop'
& (Join-Path $PSScriptRoot 'runtime\Run-RegressionAudit.ps1')
exit $LASTEXITCODE
