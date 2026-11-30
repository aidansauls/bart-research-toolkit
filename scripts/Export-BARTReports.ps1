param([Parameter(Mandatory=$true)][string]$RunName)
$ErrorActionPreference='Stop'
$root=(Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).Path
if($RunName -cnotmatch '^[A-Za-z][A-Za-z0-9_-]{1,63}$'){throw 'Invalid run name'}
$engine=Join-Path $root ('outputs\'+$RunName)
$report=Join-Path $root ('outputs\_reports\'+$RunName)
$private=Join-Path $report 'Private_Report';$candidate=Join-Path $report 'Shareable_Candidate'
if(-not(Test-Path -LiteralPath (Join-Path $report 'PUBLICATION_COMPLETE.txt') -PathType Leaf)){throw 'No completed publication report. Run Analyze first.'}
if(-not(Test-Path -LiteralPath $private -PathType Container)){throw 'Private report missing.'}
$parent=Join-Path $root 'outputs\_exports';New-Item -ItemType Directory -Path $parent -Force | Out-Null
$target=Join-Path $parent $RunName
$stage=Join-Path $parent ('.stage_'+[guid]::NewGuid().ToString('N').Substring(0,12));$old=$null
Add-Type -AssemblyName System.IO.Compression.FileSystem
function CheckedZip([string]$dir,[string]$zip){
    [IO.Compression.ZipFile]::CreateFromDirectory($dir,$zip,[IO.Compression.CompressionLevel]::Optimal,$false)
    $archive=[IO.Compression.ZipFile]::OpenRead($zip)
    try{
      $files=@(Get-ChildItem -LiteralPath $dir -File -Recurse -Force)
      $entries=@($archive.Entries | Where-Object {$_.Name -ne ''})
      if($files.Count -ne $entries.Count){throw ('ZIP entry count differs: '+$zip)}
      foreach($f in $files){$rel=$f.FullName.Substring($dir.Length+1).Replace('\','/');$e=@($entries|Where-Object {$_.FullName.Replace('\','/') -ceq $rel});if($e.Count -ne 1 -or $e[0].Length -ne $f.Length){throw ('ZIP entry verification failed: '+$rel)}}
    }finally{$archive.Dispose()}
}
try{
    New-Item -ItemType Directory -Path $stage | Out-Null
    $complete=Join-Path $stage 'Private_Complete';New-Item -ItemType Directory -Path $complete | Out-Null
    Copy-Item -LiteralPath $engine -Destination (Join-Path $complete 'Engine_Output') -Recurse -Force
    Copy-Item -LiteralPath $private -Destination (Join-Path $complete 'Report') -Recurse -Force
    $snapshot=Join-Path $root ('workspace\runs\'+$RunName)
    if(Test-Path -LiteralPath $snapshot -PathType Container){Copy-Item -LiteralPath $snapshot -Destination (Join-Path $complete 'Run_Snapshot') -Recurse -Force}
    'PRIVATE - contains sensitive experimental records. Do not share or commit.' | Set-Content -LiteralPath (Join-Path $complete 'PRIVATE.txt') -Encoding ASCII
    CheckedZip $complete (Join-Path $stage 'Private_Complete.zip')
    if(Test-Path -LiteralPath $candidate -PathType Container){
        $safeDest=Join-Path $stage 'Shareable_Candidate'
        Copy-Item -LiteralPath $candidate -Destination $safeDest -Recurse -Force
        CheckedZip $safeDest (Join-Path $stage 'Shareable_Candidate.zip')
    }
    if(Test-Path -LiteralPath $target){$old=Join-Path $parent ('.old_'+[guid]::NewGuid().ToString('N').Substring(0,12));Move-Item -LiteralPath $target -Destination $old}
    Move-Item -LiteralPath $stage -Destination $target
    if($old){Remove-Item -LiteralPath $old -Recurse -Force}
    Write-Host ('EXPORTS READY: '+$target)
    Write-Host 'Shareable_Candidate is pseudonymized, not anonymous. Confirm release permission.'
}catch{
    if($old -and (Test-Path -LiteralPath $old) -and -not(Test-Path -LiteralPath $target)){Move-Item -LiteralPath $old -Destination $target}
    throw
}finally{if(Test-Path -LiteralPath $stage){Remove-Item -LiteralPath $stage -Recurse -Force}}
