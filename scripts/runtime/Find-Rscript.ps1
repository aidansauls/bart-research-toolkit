# BART Universal R: Windows R discovery and a shared user library.
# This file is DOT-SOURCED by Setup-R.ps1 and Run-R.ps1; it does not launch by itself.
# Avoid PowerShell automatic variable names (especially $HOME and $PROFILE).

function Find-BartRscript {
    param(
        [Parameter(Mandatory = $true)][string]$RepositoryRoot,
        [string]$ManualPath = ''
    )

    $candidates = New-Object 'System.Collections.Generic.List[string]'
    $seen = @{}

    function Add-RCandidate([string]$candidatePath) {
        if ([string]::IsNullOrWhiteSpace($candidatePath)) { return }
        $candidatePath = [Environment]::ExpandEnvironmentVariables($candidatePath.Trim().Trim('"'))
        $key = $candidatePath.ToLowerInvariant()
        if (-not $seen.ContainsKey($key)) {
            $seen[$key] = $true
            $candidates.Add($candidatePath)
        }
    }

    function Add-RInstallDir([string]$installDir) {
        if ([string]::IsNullOrWhiteSpace($installDir)) { return }
        $installDir = [Environment]::ExpandEnvironmentVariables($installDir.Trim().Trim('"'))
        Add-RCandidate (Join-Path $installDir 'Rscript.exe')
        Add-RCandidate (Join-Path $installDir 'bin\Rscript.exe')
        Add-RCandidate (Join-Path $installDir 'bin\x64\Rscript.exe')
        Add-RCandidate (Join-Path $installDir 'bin\i386\Rscript.exe')
        # Some users select the bin folder itself, or the R-4.x installation folder.
    }

    function Add-RUserPath([string]$userPath) {
        if ([string]::IsNullOrWhiteSpace($userPath)) { return }
        $userPath = [Environment]::ExpandEnvironmentVariables($userPath.Trim().Trim('"'))
        if ($userPath -match '(?i)\.(exe)$') {
            if ($userPath -match '(?i)R\.exe$') {
                Add-RCandidate ($userPath -replace '(?i)R\.exe$', 'Rscript.exe')
            } else {
                Add-RCandidate $userPath
            }
        } else {
            Add-RInstallDir $userPath
        }
    }

    # Explicit preference, saved R path, and PATH come first.
    Add-RUserPath $ManualPath
    Add-RUserPath $env:BART_RSCRIPT
    $cacheFile = Join-Path $RepositoryRoot '.rscript-path.txt'
    if (Test-Path -LiteralPath $cacheFile -PathType Leaf) {
        try { Add-RUserPath ([System.IO.File]::ReadAllText($cacheFile)) } catch { }
    }
    try {
        foreach ($name in @('Rscript.exe', 'Rscript')) {
            foreach ($commandInfo in @(Get-Command $name -All -ErrorAction SilentlyContinue)) {
                if ($commandInfo -and $commandInfo.Source) { Add-RCandidate $commandInfo.Source }
            }
        }
    } catch { }
    Add-RUserPath $env:R_HOME

    # R for Windows registers its installation path. Check both user/machine and 32-/64-bit views.
    foreach ($registryKey in @(
        'HKCU:\Software\R-core\R',
        'HKLM:\Software\R-core\R',
        'HKLM:\Software\WOW6432Node\R-core\R',
        'HKCU:\Software\WOW6432Node\R-core\R'
    )) {
        if (-not (Test-Path -LiteralPath $registryKey)) { continue }
        try {
            $properties = Get-ItemProperty -LiteralPath $registryKey -ErrorAction Stop
            Add-RInstallDir $properties.InstallPath
            foreach ($versionKey in @(Get-ChildItem -LiteralPath $registryKey -ErrorAction SilentlyContinue)) {
                $versionProperties = Get-ItemProperty -LiteralPath $versionKey.PSPath -ErrorAction SilentlyContinue
                if ($versionProperties) { Add-RInstallDir $versionProperties.InstallPath }
            }
        } catch { }
    }

    # Standard system/per-user installs, plus common Scoop installation locations.
    $baseDirs = New-Object 'System.Collections.Generic.List[string]'
    foreach ($base in @($env:ProgramFiles, ${env:ProgramFiles(x86)})) {
        if (-not [string]::IsNullOrWhiteSpace($base)) { $baseDirs.Add((Join-Path $base 'R')) }
    }
    if ($env:LOCALAPPDATA) {
        $baseDirs.Add((Join-Path $env:LOCALAPPDATA 'Programs\R'))
        $baseDirs.Add((Join-Path $env:LOCALAPPDATA 'R'))
    }
    if ($env:USERPROFILE) {
        $baseDirs.Add((Join-Path $env:USERPROFILE 'R'))
        $baseDirs.Add((Join-Path $env:USERPROFILE 'scoop\apps\r'))
    }
    if ($env:SCOOP) { $baseDirs.Add((Join-Path $env:SCOOP 'apps\r')) }
    if ($env:ProgramData) { $baseDirs.Add((Join-Path $env:ProgramData 'R')) }

    foreach ($baseDir in $baseDirs) {
        if (-not (Test-Path -LiteralPath $baseDir -PathType Container)) { continue }
        Add-RInstallDir $baseDir
        try {
            # Only inspect immediate child folders; never scan an entire drive.
            foreach ($subDir in @(Get-ChildItem -LiteralPath $baseDir -Directory -ErrorAction SilentlyContinue |
                Sort-Object Name -Descending)) {
                Add-RInstallDir $subDir.FullName
            }
        } catch { }
    }

    # Confirm the selected file RUNS. A stale registry/cache entry is not a valid R install.
    foreach ($candidate in $candidates) {
        try {
            if (-not (Test-Path -LiteralPath $candidate -PathType Leaf)) { continue }
            $resolvedPath = (Resolve-Path -LiteralPath $candidate -ErrorAction Stop).ProviderPath
            if ($resolvedPath -notmatch '(?i)\\Rscript\.exe$') { continue }
            $probeResult = & $resolvedPath '-e' "cat('BART_R_READY')" 2>$null
            if ($LASTEXITCODE -eq 0 -and (($probeResult -join '') -eq 'BART_R_READY')) {
                return $resolvedPath
            }
        } catch { }
    }
    return $null
}

function Set-BartUserLibrary {
    param([Parameter(Mandatory = $true)][string]$RscriptPath)

    # Use one predictable writable library per R major/minor version. Set it before
    # BOTH setup and ordinary runs so successfully installed packages remain findable.
    $reportedVersion = (& $RscriptPath '-e' 'cat(as.character(getRversion()))' 2>$null) -join ''
    $versionMatch = [regex]::Match($reportedVersion, '^(\d+)\.(\d+)')
    if ($LASTEXITCODE -ne 0 -or -not $versionMatch.Success) {
        throw 'Could not determine the installed R version while configuring the package library.'
    }
    $versionPart = 'R-' + $versionMatch.Groups[1].Value + '.' + $versionMatch.Groups[2].Value
    $userBase = $env:LOCALAPPDATA
    if (-not $userBase) { $userBase = Join-Path $env:USERPROFILE 'AppData\Local' }
    if (-not $userBase) { throw 'Could not locate the Windows user application-data folder.' }
    $libraryDir = Join-Path $userBase ('BART_Universal_R\library\' + $versionPart)
    if (-not (Test-Path -LiteralPath $libraryDir -PathType Container)) {
        $null = New-Item -ItemType Directory -Path $libraryDir -Force -ErrorAction Stop
    }
    $env:R_LIBS_USER = $libraryDir
    return $libraryDir
}
