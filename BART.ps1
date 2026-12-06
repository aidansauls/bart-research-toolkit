# BART v59 - one interface. All scientific calculations remain in the existing R engine.
# Windows PowerShell 5.1 compatible. Local/private data only; no network uploads.
[CmdletBinding()]
param(
 [ValidateSet('Menu','Example','New','Review','Analyze','Report','Open','Doctor','Status','Config','Examples','Release')]
 [string]$Action='Menu',
 [string]$RunName='',
 [string]$InputPath='',
 [string]$ProfilePath='',
 [string]$RosterPath='',
 [string]$ReportZip='',
 [ValidateSet('Root','Tables','Figures','Manuscript','Poster','ExploratoryFigures','Data','Verification','Technical')][string]$ResultSection='Root',
 [switch]$NoOpen,
 [switch]$SkipReview
)
$ErrorActionPreference='Stop'
$repo=$PSScriptRoot
$pub=Join-Path $repo 'scripts\v59\Publish-Results.ps1'
function Need([string]$path){if(-not(Test-Path -LiteralPath $path -PathType Leaf)){throw ('Required file missing: '+$path)}}
function RunPS([string]$scriptFile,[string[]]$arguments){
 Need $scriptFile
 & powershell.exe -NoProfile -ExecutionPolicy Bypass -File $scriptFile @arguments
 if($LASTEXITCODE -ne 0){throw ('Command failed: '+[IO.Path]::GetFileName($scriptFile)+' (exit '+$LASTEXITCODE+')')}
}
function GetR {
 $resolver=Join-Path $repo 'scripts\Resolve-Interactive-R.ps1';Need $resolver
 $lines=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $resolver)
 if($LASTEXITCODE -ne 0){throw 'R could not be located; run BART.bat -Action Setup'}
 $r=@($lines|Where-Object {$_ -like 'R_PATH=*'})
 $l=@($lines|Where-Object {$_ -like 'LIB_PATH=*'})
 if($r.Count -ne 1){throw 'R resolver returned no executable'}
 if($l.Count -eq 1){$env:R_LIBS_USER=$l[0].Substring(9)}
 $path=$r[0].Substring(7);Need $path
 return $path
}
function ValidName([string]$name){return $name -cmatch '^[A-Za-z][A-Za-z0-9_-]{1,63}$'}
function ChooseRun {
 if($RunName){if(-not(ValidName $RunName)){throw 'Invalid run name'};return $RunName}
 $base=Join-Path $repo 'workspace\runs'
 if(-not(Test-Path -LiteralPath $base)){throw 'No saved runs; use New or Example'}
 $runs=@(Get-ChildItem -LiteralPath $base -Directory|Where-Object {Test-Path -LiteralPath (Join-Path $_.FullName 'state.json')}|Sort-Object LastWriteTimeUtc -Descending)
 if($runs.Count -eq 0){throw 'No saved runs; use New or Example'}
 if($runs.Count -eq 1){return $runs[0].Name}
 Write-Host '';Write-Host 'SELECT A SAVED STUDY:'
 for($i=0;$i -lt $runs.Count;$i++){Write-Host ('  '+($i+1)+') '+$runs[$i].Name)}
 $choice=(Read-Host 'Study number, or Q to cancel').Trim()
 if($choice -eq 'Q'){throw 'Cancelled'}
 $n=0;if(-not([int]::TryParse($choice,[ref]$n)) -or $n -lt 1 -or $n -gt $runs.Count){throw 'Invalid study selection'}
 return $runs[$n-1].Name
}
function State([string]$name){
 if(-not(ValidName $name)){throw 'Invalid run name'}
 $path=Join-Path $repo ('workspace\runs\'+$name+'\state.json');Need $path
 $s=Get-Content -LiteralPath $path -Raw|ConvertFrom-Json
 if([string]$s.name -cne $name){throw 'State refers to a different run'}
 foreach($f in @([string]$s.input_snapshot,(Join-Path ([string]$s.profile_snapshot) 'experiment.yml'))){Need $f}
 if((Get-FileHash -LiteralPath ([string]$s.input_snapshot) -Algorithm SHA256).Hash.ToLowerInvariant() -ne ([string]$s.input_sha256).ToLowerInvariant()){
  throw 'Input snapshot hash changed; refusing to analyze'
 }
 $expected=Join-Path $repo ('outputs\'+$name)
 if([IO.Path]::GetFullPath([string]$s.output_folder) -ine [IO.Path]::GetFullPath($expected)){throw 'Run output path mismatch'}
 return $s
}
function GetProfile {
 if($ProfilePath){$candidate=$ProfilePath.Trim('"')}
 else {
  $profiles=@(foreach($base in @((Join-Path $repo 'study_configs'),(Join-Path $repo 'configs'))){
   if(Test-Path -LiteralPath $base -PathType Container){
    Get-ChildItem -LiteralPath $base -Recurse -File -Filter 'experiment.yml'|Where-Object {
     $d=$_.DirectoryName;$ok=$true
     foreach($needed in @('survey.yml','processing.yml','analysis.yml','figures_tables.yml')){
      if(-not(Test-Path -LiteralPath (Join-Path $d $needed) -PathType Leaf)){$ok=$false}
     }
     $ok
    }|Sort-Object DirectoryName
   }
  })
  if($profiles.Count -eq 0){throw 'No usable study profiles found in configs'}
  Write-Host '';Write-Host 'CHOOSE STUDY DESIGN (these are templates, NOT datasets):'
  for($i=0;$i -lt $profiles.Count;$i++){
   $d=$profiles[$i].DirectoryName
   $desc=if($d.StartsWith((Join-Path $repo 'study_configs')+[IO.Path]::DirectorySeparatorChar,[StringComparison]::OrdinalIgnoreCase)){'Your copied/custom profile'}elseif($d -match 'fictional_wide'){'Fictional wide, intended pumps'}elseif($d -match 'fictional_long'){'Long format, intended pumps'}elseif($d -match 'fictional_actual'){'Long format, actual pumps'}else{'Custom configured profile'}
   Write-Host ('  '+($i+1)+') '+$d+' | '+$desc)
  }
  $n=0;$choice=(Read-Host 'Profile number').Trim()
  if(-not([int]::TryParse($choice,[ref]$n)) -or $n -lt 1 -or $n -gt $profiles.Count){throw 'Invalid profile choice'}
  $candidate=$profiles[$n-1].DirectoryName
 }
 if(Test-Path -LiteralPath $candidate -PathType Leaf){$candidate=Split-Path -Parent $candidate}
 if(-not(Test-Path -LiteralPath $candidate -PathType Container)){throw ('Profile folder not found: '+$candidate)}
 $candidate=(Resolve-Path -LiteralPath $candidate).ProviderPath
 foreach($f in @('experiment.yml','survey.yml','processing.yml','analysis.yml','figures_tables.yml')){Need (Join-Path $candidate $f)}
 return $candidate
}
function NewStudy {
 $profile=GetProfile
 $chosenInput=$InputPath
 if(-not $chosenInput){$chosenInput=Read-Host 'Data path (.csv, .xlsx, .zip or PsyToolkit export folder)'}
 $chosenInput=$chosenInput.Trim().Trim('"')
 if(-not(Test-Path -LiteralPath $chosenInput)){throw ('Data path does not exist: '+$chosenInput)}
 $isFolder=Test-Path -LiteralPath $chosenInput -PathType Container
 if($isFolder){Need (Join-Path $chosenInput 'data.csv')}
 elseif([IO.Path]::GetExtension($chosenInput).ToLowerInvariant() -notin @('.csv','.xlsx','.zip')){throw 'Input must be CSV, XLSX, ZIP or a PsyToolkit export folder containing data.csv'}
 $chosenInput=(Resolve-Path -LiteralPath $chosenInput).ProviderPath
 $name=$RunName
 if(-not $name){$name='BART_'+(Get-Date -Format 'yyyyMMdd_HHmmss')}
 if(-not(ValidName $name)){throw 'Invalid run name'}
 $dest=Join-Path $repo ('workspace\runs\'+$name)
 $rawOut=Join-Path $repo ('outputs\'+$name)
 if((Test-Path -LiteralPath $dest) -or (Test-Path -LiteralPath $rawOut)){throw ('Study name already exists: '+$name)}
 $r=GetR
 $made=$false
 try {
  New-Item -ItemType Directory -Path $dest,$rawOut -Force|Out-Null;$made=$true
  $inDir=Join-Path $dest 'input';$prDir=Join-Path $dest 'profile';$originals=Join-Path $rawOut 'originals'
  New-Item -ItemType Directory -Path $inDir,$prDir,$originals -Force|Out-Null
  foreach($f in @(Get-ChildItem -LiteralPath $profile -Force)){Copy-Item -LiteralPath $f.FullName -Destination $prDir -Force -Recurse}
  $ext=if($isFolder){'.zip'}else{[IO.Path]::GetExtension($chosenInput).ToLowerInvariant()}
  $snap=Join-Path $inDir ($name+$ext)
  if($isFolder){
   Add-Type -AssemblyName System.IO.Compression.FileSystem
   [IO.Compression.ZipFile]::CreateFromDirectory($chosenInput,$snap,[IO.Compression.CompressionLevel]::Optimal,$false)
  }else{Copy-Item -LiteralPath $chosenInput -Destination $snap -Force}
  $hash=(Get-FileHash -LiteralPath $snap -Algorithm SHA256).Hash.ToLowerInvariant()
  $rosterNormalized='NONE';$rosterOriginal=''
  if($RosterPath){
   $rpath=$RosterPath.Trim('"');Need $rpath
   if([IO.Path]::GetExtension($rpath).ToLowerInvariant() -notin @('.csv','.xlsx','.xls')){throw 'Roster must be .csv, .xlsx, or .xls'}
   $rosterOriginal=Join-Path $originals ('roster_original'+[IO.Path]::GetExtension($rpath))
   Copy-Item -LiteralPath $rpath -Destination $rosterOriginal
   $rosterNormalized=Join-Path $dest 'Normalized_Experimenter_Roster.csv'
   & $r --vanilla (Join-Path $repo 'scripts\Normalize-TeamRoster.R') $rosterOriginal $rosterNormalized | Out-Host
   if($LASTEXITCODE -ne 0){throw 'Roster normalization failed'}
  }
  & $r --vanilla (Join-Path $repo 'scripts\Workspace-Configure.R') $prDir $rosterNormalized | Out-Host
  if($LASTEXITCODE -ne 0){throw 'Study-specific config setup failed'}
  $info=[ordered]@{
   version='59';name=$name;created_utc=[DateTime]::UtcNow.ToString('o');
   profile_original=$profile;profile_snapshot=$prDir;input_original=$chosenInput;input_snapshot=$snap;
   input_sha256=$hash;input_kind=if($isFolder){'folder'}else{'file'};
   roster_original=$rosterOriginal;roster_normalized=if($rosterNormalized -eq 'NONE'){''}else{$rosterNormalized};
   output_folder=$rawOut
  }
  $info|ConvertTo-Json -Depth 5|Set-Content -LiteralPath (Join-Path $dest 'state.json') -Encoding UTF8
  Write-Host ('CREATED: '+$name+' | Source snapshotted (SHA256 '+$hash.Substring(0,12)+'...)')
  Write-Host ('Study configuration copy: '+$prDir)
  Write-Host 'The original input and configuration were not modified.'
  return $name
 }catch{
  if($made){foreach($p in @($dest,$rawOut)){if(Test-Path -LiteralPath $p){Remove-Item -LiteralPath $p -Recurse -Force -ErrorAction SilentlyContinue}}}
  throw
 }
}
function RunCore([string]$name,[string]$mode){
 $s=State $name
 $runner=Join-Path $repo 'scripts\Run-Interactive-R.bat';Need $runner
 Write-Host ('STUDY '+$name+' | '+$(if($mode -eq 'preflight'){'Participant review'}else{'Approved analysis'}))
 $flags=@('--profile='+([string]$s.profile_snapshot),'--input='+([string]$s.input_snapshot),'--exclude=',
  '--mode='+$(if($mode -eq 'preflight'){'preflight'}else{'all'}),
  '--review='+$(if($mode -eq 'preflight'){'interactive'}else{'approved'}))
 # Native R runs via the project's CMD bridge. Never suppress its interactive review.
 & $runner @flags
 if($LASTEXITCODE -ne 0){throw ('Core pipeline stopped (exit '+$LASTEXITCODE+'). Review approvals may still be pending.')}
 $organizer=Join-Path $repo 'scripts\Workspace-Organize.ps1'
 if(Test-Path -LiteralPath $organizer -PathType Leaf){RunPS $organizer @('-RunName',$name,'-PipelineExitCode','0')}
}
function Publish([string]$name,[string]$source,[string]$mode,[bool]$demo){
 $args=@('-RepositoryRoot',$repo,'-RunName',$name,'-SourceFolder',$source,'-Mode',$mode)
 if($demo){$args+='-Synthetic'}
 if(-not $NoOpen){$args+='-OpenFolder'}
 RunPS $pub $args
}
function MakeComplete([string]$name,[bool]$demo){
 $suite=Join-Path $repo 'RunCompleteOutput.ps1';Need $suite
 if($demo){RunPS $suite @('-Demo')}
 else{
  $args=@('-RunName',$name)
  if($ReportZip){$args+=@('-ReportZip',$ReportZip)}
  RunPS $suite $args
 }
 $path=Join-Path $repo ('outputs\_complete\'+$name+'\LATEST_COMPLETE.txt')
 Need $path
 $source=(Get-Content -LiteralPath $path -Raw).Trim()
 $base=[IO.Path]::GetFullPath((Join-Path $repo ('outputs\_complete\'+$name)))
 if(-not([IO.Path]::GetFullPath($source).StartsWith($base+[IO.Path]::DirectorySeparatorChar,[StringComparison]::OrdinalIgnoreCase))){throw 'Complete output pointer is outside the expected study folder'}
 Publish $name $source 'Enhanced' $demo
}
function Report([string]$name){
 $s=State $name
 $private=Join-Path $repo ('outputs\_reports\'+$name+'\Private_Report')
 $required=@('03_Processed\Primary_Participant_Summaries.csv',
  '01_Verification\00_Verification_Master.xlsx',
  '04_Analysis\red_minus_gray\Primary\Outcome_Results.csv',
  '04_Analysis\Exploratory\Demographic_Associations.csv')
 $hasSpecialized=$true
 foreach($file in $required){if(-not(Test-Path -LiteralPath (Join-Path $private $file) -PathType Leaf)){$hasSpecialized=$false}}
 $sens=@(Get-ChildItem -LiteralPath (Join-Path $private '03_Processed') -File -Filter 'Sensitivity_*_Participant_Summaries.csv' -ErrorAction SilentlyContinue)
 if($sens.Count -ne 1){$hasSpecialized=$false}else{
  $cohort=$sens[0].BaseName -replace '_Participant_Summaries$',''
  if($cohort -cnotmatch '^Sensitivity_[A-Za-z0-9_-]+$' -or -not(Test-Path -LiteralPath (Join-Path $private ('04_Analysis/red_minus_gray/'+$cohort+'/Outcome_Results.csv')) -PathType Leaf)){$hasSpecialized=$false}
 }
 if($ReportZip -or $hasSpecialized){MakeComplete $name $false}
 else{
  $out=Join-Path $repo ('outputs\'+$name)
  if(-not(Test-Path -LiteralPath (Join-Path $out '00_RESULTS') -PathType Container)){
   throw 'No analyzed results found. Finish Review, then Analyze. Complete reporting needs its verified source.'
  }
  Write-Warning 'This study has only the generic core outputs. paired-schema extended reports cannot be inferred.'
  Publish $name $out 'Generic' $false
 }
}
function OpenResult([string]$name){
 $path=Join-Path $repo ('outputs\_results\'+$name+'\LATEST.txt')
 if(-not(Test-Path -LiteralPath $path -PathType Leaf)){
  $old=Join-Path $repo ('results\'+$name+'\LATEST.txt')
  if(Test-Path -LiteralPath $old -PathType Leaf){$path=$old}
 }
 Need $path
 $folder=(Get-Content -LiteralPath $path -Raw).Trim()
 $root=[IO.Path]::GetFullPath((Split-Path -Parent $path))
 if(-not([IO.Path]::GetFullPath($folder).StartsWith($root+[IO.Path]::DirectorySeparatorChar,[StringComparison]::OrdinalIgnoreCase))){throw 'Latest results pointer outside expected folder'}
 if(-not(Test-Path -LiteralPath $folder -PathType Container)){throw 'Latest report folder was moved or deleted'}
 # Resolve only fixed section paths in this published run; never guess or fall back to another run.
 $sections=@{Root='';Tables='01_Results';Figures='02_Figures';Manuscript='02_Figures\Manuscript';Poster='02_Figures\Poster';ExploratoryFigures='02_Figures\Exploratory';Data='03_Data';Verification='04_Verification';Technical='99_Technical'}
 $selected=[IO.Path]::GetFullPath($folder)
 if($sections[$ResultSection]){$selected=Join-Path $selected $sections[$ResultSection]}
 if(-not(Test-Path -LiteralPath $selected -PathType Container)){throw ('Requested section not generated: '+$ResultSection+'. Use Open -ResultSection Root to inspect available results.')}
 # Reject linked paths within the repository, including links in a result section.
 $repoFull=[IO.Path]::GetFullPath($repo).TrimEnd([IO.Path]::DirectorySeparatorChar)
 $check=$selected
 while($check -ine $repoFull){
  if(-not $check.StartsWith($repoFull+[IO.Path]::DirectorySeparatorChar,[StringComparison]::OrdinalIgnoreCase)){throw 'Results path outside installation.'}
  if((Get-Item -LiteralPath $check -Force).Attributes -band [IO.FileAttributes]::ReparsePoint){throw 'Linked results path; refusing to open.'}
  $check=Split-Path -Parent $check
 }
 Write-Host ('RESULTS FOLDER: '+$selected)
 if(-not $NoOpen){Start-Process -FilePath explorer.exe -ArgumentList ('"'+$selected+'"')}
}
function Doctor {
 Write-Host 'BART v59 ENVIRONMENT CHECK'
 $pass=$true
 foreach($path in @($pub,(Join-Path $repo 'RunCompleteOutput.ps1'),(Join-Path $repo 'scripts\Run-Interactive-R.bat'),(Join-Path $repo 'scripts\Workspace-Configure.R'))){
  if(Test-Path -LiteralPath $path -PathType Leaf){Write-Host ('OK    '+$path)}else{Write-Host ('FAIL  '+$path);$pass=$false}
 }
 try{
  $r=GetR;Write-Host ('Rscript: '+$r)
  & $r --vanilla (Join-Path $repo 'scripts\v59\Doctor-R.R')
  if($LASTEXITCODE -ne 0){$pass=$false}
 }catch{Write-Host ('R setup: '+$_.Exception.Message);$pass=$false}
 if($pass){Write-Host 'DOCTOR PASS: required launchers and packages found.'}
 else{Write-Host 'DOCTOR FAILED: run BART.bat -Action Setup and review missing files.';throw 'Preflight failed'}
}
function ShowStatus {
 $root=Join-Path $repo 'workspace\runs'
 $reports=Join-Path $repo 'outputs\_results'
 Write-Host 'BART STUDIES'
 if(Test-Path -LiteralPath $root){
  foreach($dir in @(Get-ChildItem -LiteralPath $root -Directory|Sort-Object LastWriteTimeUtc -Descending)){
   if(-not(Test-Path -LiteralPath (Join-Path $dir.FullName 'state.json') -PathType Leaf)){continue}
   $published=Test-Path -LiteralPath (Join-Path $reports ($dir.Name+'\LATEST.txt')) -PathType Leaf
   Write-Host ('  '+$dir.Name+' | readable results: '+$(if($published){'yes'}else{'not generated'}))
  }
 }
 if(Test-Path -LiteralPath (Join-Path $reports 'SYNTHETIC_COMPLETE_DEMO\LATEST.txt')){Write-Host '  SYNTHETIC_COMPLETE_DEMO | example results: ready'}
 Write-Host 'Use Open to browse a report, or Report to produce a fresh one.'
}
function ShowMenu {
 while($true){
  Write-Host '';Write-Host 'BART v59 | ONE WORKSPACE';Write-Host '--------------------------'
  Write-Host '  1) Run synthetic example (full configurable figure report)'
  Write-Host '  2) Start new study: choose config and data, then review'
  Write-Host '  3) Continue participant review'
  Write-Host '  4) Analyze a reviewed study and build results'
  Write-Host '  5) Rebuild a study report (no rescoring)'
  Write-Host '  6) Open existing results in File Explorer'
  Write-Host '  7) List studies'
  Write-Host '  8) Check R/dependencies'
  Write-Host '  9) Open study templates'
  Write-Host '  10) Run all three public raw-data examples'
  Write-Host '  11) Build private-data-safe GitHub release ZIP'
  Write-Host '  Q) Quit'
  $choice=(Read-Host 'Choose').Trim().ToUpperInvariant()
  if($choice -eq 'Q'){return}
  $action2=switch($choice){'1'{'Example'}'2'{'New'}'3'{'Review'}'4'{'Analyze'}'5'{'Report'}'6'{'Open'}'7'{'Status'}'8'{'Doctor'}'9'{'Config'}'10'{'Examples'}'11'{'Release'}default{''}}
  if(-not $action2){Write-Host 'Choose a displayed option.';continue}
  try{Dispatch $action2}catch{Write-Host ('STOPPED: '+$_.Exception.Message) -ForegroundColor Yellow}
 }
}
function Dispatch([string]$choice){
 Set-Location -LiteralPath $repo
 switch($choice){
 'Menu' {ShowMenu;break}
 'Doctor' {Doctor;break}
 'Status' {ShowStatus;break}
 'Config' {Start-Process explorer.exe -ArgumentList ('"'+(Join-Path $repo 'configs\examples')+'"');break}
 'Example' {MakeComplete 'SYNTHETIC_COMPLETE_DEMO' $true;break}
 'Examples' {
  $r=GetR
  $args=@('-RepositoryRoot',$repo,'-RscriptPath',$r)
  if(-not $NoOpen){$args+='-OpenFolder'}
  RunPS (Join-Path $repo 'scripts\v59\Test-PublicExamples.ps1') $args
  break
 }
 'Release' {
  $args=@('-RepositoryRoot',$repo)
  if(-not $NoOpen){$args+='-OpenFolder'}
  RunPS (Join-Path $repo 'scripts\v59\Build-PublicRelease.ps1') $args
  break
 }
 'New' {$new=NewStudy;if(-not $SkipReview){RunCore $new 'preflight'};break}
 'Review' {$name=ChooseRun;RunCore $name 'preflight';break}
 'Analyze' {$name=ChooseRun;RunCore $name 'all';Report $name;break}
 'Report' {$name=ChooseRun;Report $name;break}
 'Open' {
  $name=$RunName
  if(-not $name){
   $folders=@(Get-ChildItem -LiteralPath (Join-Path $repo 'outputs\_results') -Directory -ErrorAction SilentlyContinue|Where-Object {Test-Path -LiteralPath (Join-Path $_.FullName 'LATEST.txt')}|Sort-Object LastWriteTimeUtc -Descending)
   if($folders.Count -eq 0){
    $folders=@(Get-ChildItem -LiteralPath (Join-Path $repo 'results') -Directory -ErrorAction SilentlyContinue|Where-Object {Test-Path -LiteralPath (Join-Path $_.FullName 'LATEST.txt')}|Sort-Object LastWriteTimeUtc -Descending)
   }
   if($folders.Count -eq 0){throw 'No published results yet; use Example or Report'}
   if($folders.Count -eq 1){$name=$folders[0].Name}else{
    Write-Host 'CHOOSE RESULTS:'
    for($i=0;$i -lt $folders.Count;$i++){Write-Host ('  '+($i+1)+') '+$folders[$i].Name)}
    $n=0;$picked=(Read-Host 'Number').Trim();if(-not([int]::TryParse($picked,[ref]$n)) -or $n -lt 1 -or $n -gt $folders.Count){throw 'Invalid selection'}
    $name=$folders[$n-1].Name
   }
  }
  if(-not(ValidName $name)){throw 'Invalid report name'}
  OpenResult $name;break
 }
 default{throw ('Unknown command: '+$choice)}
 }
}
try {Dispatch $Action;exit 0}
catch{Write-Host ('BART STOPPED: '+$_.Exception.Message) -ForegroundColor Red;exit 1}
