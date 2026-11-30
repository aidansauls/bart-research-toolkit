# Locate approved participant summaries locally or inside a matching report ZIP.
# Output: one absolute path to a directory containing the two required CSV files.
# No review, scoring, or study source files are changed.
param(
  [Parameter(Mandatory=$true)][string]$OutputFolder,
  [Parameter(Mandatory=$true)][string]$RunName,
  [Parameter(Mandatory=$true)][string]$Repository,
  [Parameter(Mandatory=$true)][string]$StagingFolder,
  [string]$ReportZip=''
)
$ErrorActionPreference='Stop'
if($RunName -cnotmatch '^[A-Za-z][A-Za-z0-9_-]{1,63}$') {throw 'Invalid run name.'}
$primary='Primary_Participant_Summaries.csv'
$sensPattern='^Sensitivity_[A-Za-z0-9_-]+_Participant_Summaries\.csv$'
# Publication layer stores report files under outputs/_reports/<run>, not
# outputs/<run>. Check the actual destination first; preserve old layouts as
# fallbacks for older versions and manually extracted exports.
$localCandidates=@(
  (Join-Path $Repository ('outputs\_reports\'+$RunName+'\Private_Report\03_Processed')),
  (Join-Path $OutputFolder 'Private_Report\03_Processed'),
  (Join-Path $Repository ('outputs\_exports\'+$RunName+'\Private_Complete\Report\03_Processed'))
)
$attempts=New-Object 'System.Collections.Generic.List[string]'
if(-not $ReportZip){
  foreach($processed in $localCandidates){
    if(-not(Test-Path -LiteralPath $processed -PathType Container)){
      [void]$attempts.Add(('MISSING FOLDER: '+$processed))
      continue
    }
    $mainPath=Join-Path $processed $primary
    $matches=@(Get-ChildItem -LiteralPath $processed -File | Where-Object {$_.Name -match $sensPattern})
    if((Test-Path -LiteralPath $mainPath -PathType Leaf) -and $matches.Count -eq 1){
      Write-Output ([IO.Path]::GetFullPath($processed))
      return
    }
    if($matches.Count -gt 1){
      throw ('Multiple sensitivity summaries in '+$processed+': '+($matches.Name -join ', ')+'. Choose one explicitly; no cohort was assumed.')
    }
    [void]$attempts.Add(('INCOMPLETE FOLDER: '+$processed+' (primary='+
      [bool](Test-Path -LiteralPath $mainPath -PathType Leaf)+'; sensitivity='+$matches.Count+')'))
  }
}
$candidates=New-Object 'System.Collections.Generic.List[string]'
if($ReportZip){
  if(-not(Test-Path -LiteralPath $ReportZip -PathType Leaf)){throw ('Report ZIP not found: '+$ReportZip)}
  [void]$candidates.Add(([IO.Path]::GetFullPath($ReportZip)))
}else{
  $exact=@(
    (Join-Path $OutputFolder ($RunName+'.zip')),
    (Join-Path $Repository ('exports\'+$RunName+'.zip')),
    (Join-Path $HOME ('Downloads\'+$RunName+'.zip')),
    (Join-Path $OutputFolder 'Private_Complete.zip'),
    (Join-Path $Repository ('outputs\_exports\'+$RunName+'\Private_Complete.zip'))
  )
  foreach($path in $exact){if(Test-Path -LiteralPath $path -PathType Leaf){[void]$candidates.Add(([IO.Path]::GetFullPath($path)))}}
  # Browser downloads sometimes add (1), (2), etc. after the run name.
  $downloads=Join-Path $HOME 'Downloads'
  if(Test-Path -LiteralPath $downloads -PathType Container){
    $extra=@(Get-ChildItem -LiteralPath $downloads -File -Filter ($RunName+'*.zip') |
      Sort-Object LastWriteTimeUtc -Descending)
    foreach($item in $extra){
      if(-not $candidates.Contains($item.FullName)){[void]$candidates.Add($item.FullName)}
    }
  }
}
if($candidates.Count -eq 0){
  throw ('No processed participant summaries found for '+$RunName+'. Examined: '+
    ($attempts -join '; ')+'. Also checked ZIP candidates in Downloads/outputs. To specify a ZIP, use -ReportZip with its full path.')
}
Add-Type -AssemblyName System.IO.Compression
Add-Type -AssemblyName System.IO.Compression.FileSystem
$errors=@()
foreach($zipPath in $candidates){
  $archive=$null
  try{
    $archive=[IO.Compression.ZipFile]::OpenRead($zipPath)
    # Accept only a matching named-run root, or a bare Private_Report root in an
    # explicitly selected ZIP. Never select data from an unrelated run folder.
    $roots=@(($RunName+'/Private_Report/03_Processed/'))
    if($ReportZip){$roots+=@('Private_Report/03_Processed/')}
    $found=$null
    foreach($prefix in $roots){
      $members=@($archive.Entries | Where-Object {($_.FullName -replace '\\','/').StartsWith($prefix,[StringComparison]::OrdinalIgnoreCase)})
      $main=@($members | Where-Object {($_.FullName -replace '\\','/') -ieq ($prefix+$primary)})
      $sensitivity=@($members | Where-Object {
        $rel=($_.FullName -replace '\\','/').Substring($prefix.Length)
        $rel -match $sensPattern
      })
      if($main.Count -eq 1 -and $sensitivity.Count -eq 1){
        $found=@($main[0],$sensitivity[0]);break
      }
      if($main.Count -gt 1 -or $sensitivity.Count -gt 1){throw 'Ambiguous participant-summary members inside report ZIP.'}
    }
    if($null -eq $found){throw 'No matching pair of Primary and Sensitivity participant CSVs for this run.'}
    if(-not(Test-Path -LiteralPath $StagingFolder -PathType Container)){
      New-Item -ItemType Directory -Path $StagingFolder -Force | Out-Null
    }
    foreach($entry in $found){
      if($entry.Length -le 0 -or $entry.Length -gt 25000000){throw 'Participant CSV size outside permitted bounds.'}
      # The destination uses only hardcoded primary name / regex-validated basename.
      $basename=[IO.Path]::GetFileName(($entry.FullName -replace '\\','/'))
      if(($basename -cne $primary) -and ($basename -cnotmatch $sensPattern)){
        throw 'Unexpected CSV filename in ZIP.'
      }
      $dst=Join-Path $StagingFolder $basename
      $srcStream=$entry.Open()
      try{
        $dstStream=[IO.File]::Open($dst,[IO.FileMode]::Create,[IO.FileAccess]::Write,[IO.FileShare]::None)
        try{$srcStream.CopyTo($dstStream)}finally{$dstStream.Dispose()}
      }finally{$srcStream.Dispose()}
      if((Get-Item -LiteralPath $dst).Length -ne $entry.Length){throw 'Incomplete CSV extraction from ZIP.'}
    }
    Write-Verbose ('FIGURE INPUT SOURCE: archived report ZIP '+$zipPath)
    Write-Output ([IO.Path]::GetFullPath($StagingFolder))
    return
  }catch{
    $errors+=([IO.Path]::GetFileName($zipPath)+': '+$_.Exception.Message)
    if($ReportZip){throw ('Specified report ZIP rejected: '+$_.Exception.Message)}
  }finally{
    if($null -ne $archive){$archive.Dispose()}
  }
}
throw ('Could not locate a matching processed report for '+$RunName+'. '+($errors -join ' | ')+
  '. Pass -ReportZip <full path> to select the correct exported report.')
