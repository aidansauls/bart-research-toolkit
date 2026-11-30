# Configured study runner. No temporary selection file or Workspace.bat.
param(
 [ValidateSet('Update','Review','Analyze')][string]$Action='Review',
 [string]$RunName='',
 [string]$DataZip='',
 [string]$ProfilePath='',
 [string]$RosterPath='',
 [switch]$ReviewOnly,
 [switch]$RefreshCategoryRules
)
$ErrorActionPreference='Stop'
$root=$PSScriptRoot
Set-Location -LiteralPath $root
function Hash-File([string]$p){return (Get-FileHash -LiteralPath $p -Algorithm SHA256).Hash.ToLowerInvariant()}
function Need-File([string]$p){if(-not(Test-Path -LiteralPath $p -PathType Leaf)){throw ('Missing file: '+$p)}}
function Copy-Checked([string]$from,[string]$to){
 $hash=Hash-File $from
 Copy-Item -LiteralPath $from -Destination $to -ErrorAction Stop
 if((Hash-File $to) -ne $hash -or (Hash-File $from) -ne $hash){throw ('Source changed during copying: '+$from)}
}
function Update-Default([string]$from,[string]$to,[string]$backupDir){
 if(Test-Path -LiteralPath $to -PathType Leaf){
  if((Hash-File $from) -eq (Hash-File $to)){return}
 }
 # Stage beside destination, then replace using Windows atomic replace if it exists.
 $tmp=$to+'.'+[guid]::NewGuid().ToString('N')+'.tmp'
 try {
  Copy-Checked $from $tmp
  if(Test-Path -LiteralPath $to -PathType Leaf){[IO.File]::Replace($tmp,$to,(Join-Path $backupDir ([IO.Path]::GetFileName($to))))}
  else{[IO.File]::Move($tmp,$to)}
 } finally {if(Test-Path -LiteralPath $tmp){Remove-Item -LiteralPath $tmp -Force}}
}
function Get-LatestState {
 $base=Join-Path $root 'workspace\runs'
 if(-not(Test-Path -LiteralPath $base)){return $null}
 $items=@(Get-ChildItem -LiteralPath $base -Directory | ForEach-Object {
   $p=Join-Path $_.FullName 'state.json'
   if(Test-Path -LiteralPath $p -PathType Leaf){Get-Item -LiteralPath $p}
 } | Sort-Object LastWriteTimeUtc -Descending)
 if($items.Count){return ($items[0].Directory.Name)}
 return $null
}
function Get-State([string]$name){
 if($name -cnotmatch '^[A-Za-z][A-Za-z0-9_-]{1,63}$'){throw 'Invalid run name.'}
 $folder=Join-Path $root ('workspace\runs\'+$name)
 $sf=Join-Path $folder 'state.json'; Need-File $sf
 $s=Get-Content -LiteralPath $sf -Raw | ConvertFrom-Json
 if([string]$s.name -cne $name){throw 'Saved run name mismatch.'}
 Need-File ([string]$s.input_snapshot)
 Need-File (Join-Path ([string]$s.profile_snapshot) 'experiment.yml')
 $expectedInput=Join-Path $folder ('input\'+$name+'.zip')
 if([IO.Path]::GetFullPath([string]$s.input_snapshot) -ine [IO.Path]::GetFullPath($expectedInput)){throw 'Saved ZIP path is not the expected run snapshot.'}
 if([IO.Path]::GetFullPath([string]$s.profile_snapshot) -ine [IO.Path]::GetFullPath((Join-Path $folder 'profile'))){throw 'Saved profile path does not match the run.'}
 if((Hash-File ([string]$s.input_snapshot)) -ine [string]$s.input_sha256){throw 'Saved ZIP checksum mismatch.'}
 return $s
}
function New-Study {
 $canonical=Join-Path $root 'study_data\CurrentData.zip'
 if(-not $DataZip){
   Write-Host 'Updated experiment ZIP (not the roster workbook).'
   Write-Host ('Enter a full path, or Enter to use '+$canonical)
   $chosen=([string](Read-Host 'ZIP path (Q cancels)')).Trim().Trim('"')
   if($chosen -ieq 'Q'){return ''}
   if(-not $chosen){$chosen=$canonical}
 } else{$chosen=$DataZip}
 Need-File $chosen; Need-File $RosterPath
 $src=(Resolve-Path -LiteralPath $chosen).ProviderPath
 $rosterSrc=(Resolve-Path -LiteralPath $RosterPath).ProviderPath
 if([IO.Path]::GetExtension($src) -ine '.zip'){throw 'Choose the new PsyToolkit ZIP export.'}
 if([IO.Path]::GetExtension($rosterSrc) -ine '.xlsx'){throw 'Roster must be an XLSX workbook.'}
 Add-Type -AssemblyName System.IO.Compression.FileSystem
 $z=[IO.Compression.ZipFile]::OpenRead($src)
 try{if(-not @($z.Entries | Where-Object {$_.Name -ieq 'data.csv'}).Count){throw 'ZIP contains no PsyToolkit data.csv.'}}finally{$z.Dispose()}
 $dataHash=Hash-File $src
 $old=Get-LatestState
 if($old){
   $oldFile=Join-Path $root ('workspace\runs\'+$old+'\state.json')
   $oldState=Get-Content -LiteralPath $oldFile -Raw | ConvertFrom-Json
   if($dataHash -ieq [string]$oldState.input_sha256){
     Write-Host 'WARNING: this ZIP is byte-for-byte identical to your most recent saved run. It cannot contain a newly added participant.'
     if((Read-Host 'Type YES only for a roster-only refresh; otherwise Enter to cancel') -ine 'YES'){return ''}
   }
 }
 $profileBase=if($ProfilePath){$ProfilePath}elseif($env:BART_PRIVATE_PROFILE){$env:BART_PRIVATE_PROFILE}else{throw 'Supply -ProfilePath for a new study'}
 foreach($n in @('experiment.yml','survey.yml','processing.yml','analysis.yml')){Need-File (Join-Path $profileBase $n)}
 $name=$RunName
 if(-not $name){$name='BART_'+(Get-Date -Format 'yyyyMMdd_HHmmss')}
 if($name -cnotmatch '^[A-Za-z][A-Za-z0-9_-]{1,63}$'){throw 'Invalid run name.'}
 $wd=Join-Path $root ('workspace\runs\'+$name);$od=Join-Path $root ('outputs\'+$name)
 if((Test-Path -LiteralPath $wd) -or (Test-Path -LiteralPath $od)){throw 'Run already exists. Choose another name.'}
 $resolver=Join-Path $root 'scripts\Resolve-Interactive-R.ps1'
 $res=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $resolver)
 if($LASTEXITCODE -ne 0){throw 'R resolver failed.'}
 $rp=@($res | Where-Object {$_ -like 'R_PATH=*'} | Select-Object -First 1)
 $lp=@($res | Where-Object {$_ -like 'LIB_PATH=*'} | Select-Object -First 1)
 if($rp.Count -ne 1 -or $lp.Count -ne 1){throw 'R resolver did not return paths.'}
 $r=[string]$rp[0].Substring(7);$env:R_LIBS_USER=[string]$lp[0].Substring(9)
 foreach($n in @('Normalize-TeamRoster.R','Normalize-RosterIntegerIDs.R','Workspace-Configure.R')){Need-File (Join-Path $root ('scripts\'+$n))}
 $dataFolder=Join-Path $wd 'input';$profile=Join-Path $wd 'profile';$rosterFolder=Join-Path $wd 'roster';$originals=Join-Path $od 'originals'
 $made=$false
 try{
   New-Item -ItemType Directory -Path $dataFolder,$profile,$rosterFolder,$originals -Force | Out-Null
   $made=$true
   $snapshot=Join-Path $dataFolder ($name+'.zip')
   Copy-Checked $src $snapshot
   if((Hash-File $snapshot) -ne $dataHash){throw 'ZIP changed after selection.'}
   Copy-Checked $snapshot (Join-Path $originals 'CurrentData.zip')
   $originalRoster=Join-Path $originals 'team_roster_original.xlsx'
   Copy-Checked $rosterSrc $originalRoster
   Copy-Item -LiteralPath $profileBase -Destination (Join-Path $originals 'requested_config') -Recurse
   foreach($f in @(Get-ChildItem -LiteralPath $profileBase -Force)){Copy-Item -LiteralPath $f.FullName -Destination $profile -Recurse -Force}
   $norm=Join-Path $rosterFolder 'Normalized_Experimenter_Roster.csv'
   & $r (Join-Path $root 'scripts\Normalize-TeamRoster.R') $originalRoster $norm | Out-Host
   if($LASTEXITCODE -ne 0){throw 'Roster import failed. No run created.'}
   & $r (Join-Path $root 'scripts\Normalize-RosterIntegerIDs.R') $norm | Out-Host
   if($LASTEXITCODE -ne 0){throw 'Roster ID normalization failed. No run created.'}
   & $r (Join-Path $root 'scripts\Workspace-Configure.R') $profile $norm | Out-Host
   if($LASTEXITCODE -ne 0){throw 'Run profile configuration failed.'}
   $s=[ordered]@{version='58.11';name=$name;created_utc=[DateTime]::UtcNow.ToString('o');
     profile_original=$profileBase;input_original=$src;input_kind='file';input_snapshot=$snapshot;input_sha256=$dataHash;
     profile_snapshot=$profile;roster_original=$rosterSrc;roster_normalized=$norm;output_folder=$od}
   # Commit state before updating convenient shared defaults. No old run is touched.
   $s | ConvertTo-Json -Depth 5 | Set-Content -LiteralPath (Join-Path $wd 'state.json') -Encoding UTF8
 }catch{
   if($made){foreach($folder in @($wd,$od)){if(Test-Path -LiteralPath $folder){Remove-Item -LiteralPath $folder -Recurse -Force}}}
   throw
 }
 $backupDir=Join-Path $wd 'previous_shared_inputs'
 New-Item -ItemType Directory -Path $backupDir -Force | Out-Null
 try{
   New-Item -ItemType Directory -Path (Split-Path -Parent $canonical) -Force | Out-Null
   Update-Default $snapshot $canonical $backupDir
   Update-Default $originalRoster (Join-Path $root 'EXPERIMENT LOG.xlsx') $backupDir
 }catch{Write-Warning ('Saved run is ready; shared default update failed: '+$_.Exception.Message)}
 Write-Host ('NEW RUN: '+$name)
 Write-Host 'Previous runs unchanged. Review decisions start fresh; source row numbers may have shifted.'
 return $name
}
try{
 if($Action -eq 'Update'){
   $RunName=New-Study
   if(-not $RunName){Write-Host 'Cancelled. No new run created.';exit 0}
   $Action='Review'
 }elseif(-not $RunName){$RunName=Get-LatestState}
 if(-not $RunName){throw 'No saved study found. Use -Action Update.'}
 $s=Get-State $RunName
 $bat=Join-Path $root 'scripts\Run-Interactive-R.bat';Need-File $bat
 if($RefreshCategoryRules){
   if($Action -ne 'Review'){throw '-RefreshCategoryRules requires Review (explicit reapproval).'}
   $srcRules=Join-Path ([string]$s.profile_original) 'category_review.yml'
   $dstRules=Join-Path ([string]$s.profile_snapshot) 'category_review.yml'
   Need-File $srcRules
   $rulesBackup=Join-Path (Split-Path -Parent ([string]$s.profile_snapshot)) ('category_rules_history\'+(Get-Date -Format 'yyyyMMdd_HHmmss_fff'))
   New-Item -ItemType Directory -Path $rulesBackup -Force | Out-Null
   Update-Default $srcRules $dstRules $rulesBackup
   Write-Host 'Category recommendation rules copied into saved profile. Existing certified decisions are unchanged until APPROVE.'
 }
 $mode=if($Action -eq 'Review' -and $ReviewOnly){'preflight'}else{'all'}
 $review=if($Action -eq 'Analyze'){'approved'}else{'interactive'}
 $publicationStart=[DateTime]::UtcNow
 Write-Host ('RUN: '+$RunName+' | '+$Action+' | ZIP checksum verified')
 & $bat ('--profile='+([string]$s.profile_snapshot)) ('--input='+([string]$s.input_snapshot)) '--exclude=' ('--mode='+$mode) ('--review='+$review)
 $code=$LASTEXITCODE
 $organizer=Join-Path $root 'scripts\Workspace-Organize.ps1'
 if(Test-Path -LiteralPath $organizer){
   & powershell.exe -NoProfile -ExecutionPolicy Bypass -File $organizer -RunName $RunName -PipelineExitCode $code
   if($code -eq 0 -and $LASTEXITCODE -ne 0){
     $code=$LASTEXITCODE
     Write-Host 'STATUS: R analysis completed; final file organization failed. Reports may exist, but export packaging has not completed. Saved input and approval remain private.'
   }
 }
 if($code -eq 0 -and $mode -eq 'all'){
   $publication=Join-Path $root ('outputs\_reports\'+$RunName)
   $marker=Join-Path $publication 'PUBLICATION_COMPLETE.txt'
   if((Test-Path -LiteralPath $marker -PathType Leaf) -and (Get-Item -LiteralPath $marker).LastWriteTimeUtc -ge $publicationStart){
     Write-Host ('CANONICAL REPORT: '+(Join-Path $publication 'Private_Report'))
     if(Test-Path -LiteralPath (Join-Path $publication 'EXPORT_REQUESTED.txt') -PathType Leaf){
       & powershell.exe -NoProfile -ExecutionPolicy Bypass -File (Join-Path $root 'scripts\Export-BARTReports.ps1') -RunName $RunName
       if($LASTEXITCODE -ne 0){$code=$LASTEXITCODE;Write-Host 'Publication exists; archive creation failed.'}
     }
   }
 }
 Write-Host ('Output: '+[string]$s.output_folder)
 exit $code
}catch{Write-Host ('STOPPED: '+$_.Exception.Message);exit 1}
