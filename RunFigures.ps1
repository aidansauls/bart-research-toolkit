# Canonical BART manuscript figure launcher. Does not alter review or statistical code.
param(
  [ValidateSet('Render','AnalyzeAndRender')][string]$Action='Render',
  [string]$RunName='',
  [string]$ConfigPath='',
  [string]$ReportZip=''
)
$ErrorActionPreference='Stop'
$repo=$PSScriptRoot
Set-Location -LiteralPath $repo
function Require-File([string]$path) {
  if(-not(Test-Path -LiteralPath $path -PathType Leaf)){throw ('Required file missing: '+$path)}
}
function Find-R {
  $resPath=Join-Path $repo 'scripts\Resolve-Interactive-R.ps1'
  if(Test-Path -LiteralPath $resPath -PathType Leaf){
    $res=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $resPath)
    if($LASTEXITCODE -ne 0){throw 'R location resolver failed.'}
    $matches=@($res | Where-Object {$_ -like 'R_PATH=*'})
    $libs=@($res | Where-Object {$_ -like 'LIB_PATH=*'})
    if($matches.Count -eq 1){
      $r=[string]$matches[0].Substring(7)
      if($libs.Count -eq 1){$env:R_LIBS_USER=[string]$libs[0].Substring(9)}
      Require-File $r
      return $r
    }
  }
  $cmd=Get-Command Rscript.exe -ErrorAction SilentlyContinue
  if($null -ne $cmd){return $cmd.Source}
  throw 'Cannot find Rscript. Run Setup.bat if R is not installed.'
}
try {
  if(-not $RunName){
    $states=@(Get-ChildItem -LiteralPath (Join-Path $repo 'workspace\runs') -Filter 'state.json' -Recurse -File |
      Sort-Object LastWriteTimeUtc -Descending)
    if($states.Count -lt 1){throw 'No saved study runs. Use RunStudy.ps1 to create one.'}
    $RunName=$states[0].Directory.Name
  }
  if($RunName -cnotmatch '^[A-Za-z][A-Za-z0-9_-]{1,63}$'){throw 'Invalid run name'}
  $statePath=Join-Path $repo ('workspace\runs\'+$RunName+'\state.json')
  Require-File $statePath
  $state=Get-Content -LiteralPath $statePath -Raw | ConvertFrom-Json
  if([string]$state.name -cne $RunName){throw 'Saved run state does not match run name.'}
  $out=Join-Path $repo ('outputs\'+$RunName)
  if([IO.Path]::GetFullPath([string]$state.output_folder) -ine [IO.Path]::GetFullPath($out)){
    throw 'Output folder differs from the saved run state. Refusing to guess.'
  }
  if($Action -eq 'AnalyzeAndRender'){
    Write-Host 'FIRST: rerun approved analysis. No participant re-review.'
    & powershell.exe -NoProfile -ExecutionPolicy Bypass -File (Join-Path $repo 'RunStudy.ps1') -Action Analyze -RunName $RunName
    if($LASTEXITCODE -ne 0){throw 'Approved analysis failed. Skipping figures; old files retained.'}
  }
  if(-not $ConfigPath){
    $ConfigPath=if($env:BART_REPORT_CONFIG_DIR){Join-Path $env:BART_REPORT_CONFIG_DIR 'main_figures.yml'}else{Join-Path ([string]$state.profile_snapshot) 'main_figures.yml'}
  }
  Require-File $ConfigPath
  # Report packaging may put the processed CSVs in a named export ZIP rather
  # than leave Private_Report extracted under outputs/<run>.
  $resolver=Join-Path $repo 'scripts\Resolve-MainFigureInputs.ps1'
  Require-File $resolver
  $tempCsv=Join-Path $env:TEMP ('BART_FigureInputs_'+[guid]::NewGuid().ToString('N'))
  $sourceDir=$null
  try {
    $resolveArgs=@('-NoProfile','-ExecutionPolicy','Bypass','-File',$resolver,
      '-OutputFolder',$out,'-RunName',$RunName,'-Repository',$repo,
      '-StagingFolder',$tempCsv)
    if($ReportZip){$resolveArgs+=@('-ReportZip',$ReportZip)}
    # Preserve the subprocess error text. The previous launcher replaced every
    # specific resolution problem with the same generic message.
    $priorPreference=$ErrorActionPreference
    try {
      $ErrorActionPreference='Continue'
      $sourceDirResult=@(& powershell.exe @resolveArgs 2>&1 | ForEach-Object { $_.ToString() })
      $resolutionExit=$LASTEXITCODE
    } finally { $ErrorActionPreference=$priorPreference }
    if($resolutionExit -ne 0){
      $details=($sourceDirResult -join ' ').Trim()
      if($details.Length -gt 1800){$details=$details.Substring(0,1800)+' [truncated]'}
      throw ('Figure-input discovery failed. '+$details+' Your approved run was not changed.')
    }
    $sourceDir=@($sourceDirResult | Where-Object { Test-Path -LiteralPath $_ -PathType Container } | Select-Object -Last 1)
    if($sourceDir.Count -ne 1){throw 'Figure-input resolver returned no unique data directory.'}
    Write-Host ('FIGURE INPUT FOLDER: '+$sourceDir[0])
    $r=Find-R
    $script=Join-Path $repo 'scripts\Render-MainFigures.R'
    Require-File $script
    Write-Host ('RENDER FIGURES: '+$RunName)
    Write-Host ('CONFIG: '+$ConfigPath)
    & $r $script $out $ConfigPath ([string]$sourceDir[0])
    if($LASTEXITCODE -ne 0){throw ('Figure renderer exited with error '+$LASTEXITCODE)}
  } finally {
    if(Test-Path -LiteralPath $tempCsv -PathType Container){Remove-Item -LiteralPath $tempCsv -Force -Recurse}
  }
  Write-Host ('DONE. Open: '+(Join-Path $out '00_MAIN_FIGURES'))
  exit 0
}catch{
  Write-Host ('FIGURE RUN STOPPED: '+$_.Exception.Message)
  exit 1
}
