[CmdletBinding()]
param([Parameter(Mandatory=$true)][string]$RepositoryRoot,[switch]$NoOpen,[switch]$CheckOnly)
$ErrorActionPreference='Stop'
& (Join-Path $PSScriptRoot '..\v60\Build-PublicRelease.ps1') -RepositoryRoot $RepositoryRoot -NoOpen:$NoOpen -CheckOnly:$CheckOnly
