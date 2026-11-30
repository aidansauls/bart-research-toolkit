# BART v58: choose an existing profile and data source, then stage one immutable run snapshot.
# Windows PowerShell 5.1. Does NOT run R interactively: Workspace.bat does that directly.
param([switch]$SelfTest)

$ErrorActionPreference = 'Stop'
$repo = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).ProviderPath
$workspaceRoot = Join-Path $repo 'workspace\runs'
$outputRoot = Join-Path $repo 'outputs'
$studyDataRoot = Join-Path $repo 'data\studies'
$selection = Join-Path $repo 'workspace\selection.txt'
$script:BACK = '__BART_WORKSPACE_BACK__'
$script:MockMode = $false
function Ask-Workspace([string]$prompt) {
  if($script:MockMode) {
    if($null -eq $script:MockAnswers -or $script:MockAnswers.Count -eq 0) {
      throw "Self-test ran out of scripted answers at: $prompt"
    }
    $answer = $script:MockAnswers.Dequeue()
    Write-Host ('  [test input] '+$answer)
    return [string]$answer
  }
  return [string](Read-Host $prompt)
}
function Stop-Workspace {throw 'BART_WORKSPACE_USER_QUIT'}
function Is-Back([string]$value){return ($value.ToUpperInvariant() -in @('B','0'))}



function Select-FromList([string]$heading,[object[]]$items,[string]$question='Number') {
  if($items.Count -eq 0) {Write-Host "No items available for $heading";return $null}
  while($true){
    Write-Host ("`n"+$heading)
    for($i=0;$i -lt $items.Count;$i++) {Write-Host ('  '+($i+1)+') '+$items[$i])}
    Write-Host '  B) Back   Q) Quit workspace'
    $choice=(Ask-Workspace $question).Trim().ToUpperInvariant()
    if($choice -eq 'Q'){Stop-Workspace}
    if(Is-Back $choice){return $null}
    $n=0
    if([int]::TryParse($choice,[ref]$n) -and $n -ge 1 -and $n -le $items.Count){return [int]($n-1)}
    Write-Host 'Invalid choice. Select a displayed number, B or Q.'
  }
}
function Config-File-Roles {
  return @(
    'experiment.yml', 'survey.yml', 'processing.yml', 'analysis.yml',
    'figures_tables.yml', 'identity.yml', 'preflight.yml', 'review_flow.yml',
    'free_text.yml', 'pvalue_display.yml', 'sensitivity_review.yml'
  )
}
function Explain-Config-File([string]$name) {
  $help=@{
    'experiment.yml'='Required. What was done: wide/long layout, conditions, balloon count, targets, threshold and reward rules.'
    'survey.yml'='Required. Questionnaire column names, eligibility responses and demographic coding.'
    'processing.yml'='Required. Data cleaning, response reconstruction, exclusions, and output mapping.'
    'analysis.yml'='Required. Primary/secondary outcomes, tests, test direction, inference permissions.'
    'figures_tables.yml'='Required. Graph/table choices, formats, ordering, and style.'
    'identity.yml'='Optional. Participant/researcher ID matching and external assignment roster.'
    'preflight.yml'='Optional. Review rules, flags, approvals and safety checks.'
    'review_flow.yml'='Optional. Guided terminal workflow and exclusion review requirements.'
    'free_text.yml'='Optional. Grouping rules for open-text questionnaire answers.'
    'pvalue_display.yml'='Optional. Which one- and two-sided p-value views to show; not a new hypothesis.'
    'sensitivity_review.yml'='Optional. Sensitivity-only inclusion/holdout rules.'
  }
  if($help.ContainsKey($name)){return $help[$name]}
  return 'YAML settings for a study-specific component.'
}
function Get-Config-Field([string]$experiment,[string]$key) {
  if(-not(Test-Path -LiteralPath $experiment -PathType Leaf)){return '?'}
  $txt=[IO.File]::ReadAllText($experiment)
  $pattern='(?m)^\s*'+[regex]::Escape($key)+'\s*:\s*([^#\r\n]+)'
  $m=[regex]::Match($txt,$pattern)
  if($m.Success){return $m.Groups[1].Value.Trim().Trim("'").Trim('"')}
  return '?'
}
function Get-Config-Summary([string]$folder) {
  $experiment=Join-Path $folder 'experiment.yml'
  if(-not(Test-Path -LiteralPath $experiment -PathType Leaf)) {return 'Not a complete profile (no experiment.yml)'}
  $name=Split-Path -Leaf $folder
  $label=switch -Regex ($name.ToLowerInvariant()) {
    '^fictional_wide$' {'Example: wide export (one row per person)';break}
    '^fictional_long$' {'Example: long format (one row per balloon; intended pumps)';break}
    '^fictional_actual$' {'Example: manually entered actual pumps, long format';break}
    default {'User-defined / custom study configuration'}
  }
  $format=Get-Config-Field $experiment 'format'
  $design=Get-Config-Field $experiment 'type'
  $response=Get-Config-Field $experiment 'response_type'
  $trials=Get-Config-Field $experiment 'trials_per_condition'
  return ("{0} | layout={1}, design={2}, response={3}, balloons/condition={4}" -f $label,$format,$design,$response,$trials)
}
function Test-CompleteProfile([string]$folder) {
  foreach($name in @('experiment.yml','survey.yml','processing.yml','analysis.yml','figures_tables.yml')) {
    if(-not(Test-Path -LiteralPath (Join-Path $folder $name) -PathType Leaf)){return $false}
  }
  return $true
}
function Show-Config-Help {
  Write-Host ''
  Write-Host 'WHAT IS A CONFIGURATION?'
  Write-Host '  It is a FOLDER of YAML files describing your study, NOT the actual data.'
  Write-Host '  The data source is selected separately, after you choose the configuration.'
  Write-Host '  Select a configured study or fictional example.'
  Write-Host ''
  Write-Host 'FOLDER TYPES'
  Write-Host '  configs/studies/ = local-only study profiles.'
  Write-Host '  configs/examples/fictional_wide = fictional wide export.'
  Write-Host '  configs/examples/fictional_long = synthetic long-format intended pumps, separate groups.'
  Write-Host '  configs/examples/fictional_actual = synthetic long-format actual pumps, separate groups.'
  Write-Host '  configs/studies/ is Git-ignored; configs/examples/ is shareable.'
  Write-Host '  Each example has DIFFERENT assumed columns and/or design; do not interchange them.'
  Write-Host ''
  Write-Host 'YAML FILES (needed in a complete profile)'
  foreach($file in (Config-File-Roles)){Write-Host ('  '+$file+' - '+(Explain-Config-File $file))}
  Write-Host ''
  Write-Host 'The file-by-file option starts with a working base profile and overrides'
  Write-Host 'individual YAML files in a temporary RUN COPY, not your original.'
}
function Resolve-Profile-Path([string]$text) {
  $candidate=$text.Trim().Trim('"')
  if(-not $candidate){throw 'No profile path supplied'}
  if(Test-Path -LiteralPath $candidate -PathType Leaf) {
    if([IO.Path]::GetExtension($candidate).ToLowerInvariant() -notin @('.yml','.yaml')) {
      throw 'A config file path must end in .yml or .yaml.'
    }
    $candidate=Split-Path -Parent $candidate
    Write-Host 'Recognized a YAML file path: selecting its parent PROFILE folder.'
  }
  if(-not(Test-Path -LiteralPath $candidate -PathType Container)) {throw "No such profile folder: $candidate"}
  $candidate=(Resolve-Path -LiteralPath $candidate).ProviderPath
  if(-not(Test-CompleteProfile $candidate)) {
    throw "This folder lacks one or more required YAML files: experiment, survey, processing, analysis, figures_tables. Use an existing profile as the base, then choose file-by-file overrides. Folder: $candidate"
  }
  return $candidate
}

function Browse-Config-Tree([string]$start,[string]$title) {
  if(-not(Test-Path -LiteralPath $start -PathType Container)){
    Write-Host "No configuration directory: $start";return $null
  }
  $root=(Resolve-Path -LiteralPath $start).ProviderPath
  $current=$root
  while($true){
    Write-Host ''
    Write-Host ('CONFIG BROWSER: '+$title)
    Write-Host ('  CURRENT: '+$current)
    if(Test-CompleteProfile $current){
      Write-Host ('  PROFILE: '+(Get-Config-Summary $current))
      Write-Host '  U) USE this profile'
    }
    $children=@(Get-ChildItem -LiteralPath $current -Directory | Sort-Object Name)
    for($i=0;$i -lt $children.Count;$i++){
      $d=$children[$i]
      $type=if(Test-CompleteProfile $d.FullName){'[PROFILE] '+(Get-Config-Summary $d.FullName)}else{'[FOLDER]'}
      Write-Host ('  '+($i+1)+') '+$d.Name+' '+$type)
    }
    Write-Host '  B) Back one folder (or menu at root)   Q) Quit   H) Help'
    $choice=(Ask-Workspace 'Folder number / U / B / Q / H').Trim().ToUpperInvariant()
    if($choice -eq 'Q'){Stop-Workspace}
    if($choice -eq 'H'){Show-Config-Help;continue}
    if(Is-Back $choice){
      if($current -eq $root){return $null}
      $current=Split-Path -Parent $current
      continue
    }
    if($choice -eq 'U'){
      if(Test-CompleteProfile $current){return $current}
      Write-Host 'This folder does not contain a complete profile. Select a [PROFILE] folder.'
      continue
    }
    $n=0
    if([int]::TryParse($choice,[ref]$n) -and $n -ge 1 -and $n -le $children.Count){
      $current=$children[$n-1].FullName
    } else {Write-Host 'Invalid choice; current folder unchanged.'}
  }
}

function Select-Base-Profile {
  while($true){
    Write-Host ''
    Write-Host 'SELECT A COMPLETE BASE PROFILE'
    Write-Host '  1) Browse configs/ (private studies and shareable examples)'
    Write-Host '  2) Enter a full path to a profile folder or YAML inside it'
    Write-Host '  H) Explain profiles   B) Back   Q) Quit'
    $choice=(Ask-Workspace 'Select 1/2/H/B/Q').Trim().ToUpperInvariant()
    if($choice -eq 'Q'){Stop-Workspace}
    if(Is-Back $choice){return $null}
    if($choice -eq 'H'){Show-Config-Help;continue}
    if($choice -eq '1'){
      $pick=Browse-Config-Tree (Join-Path $repo 'configs') 'All profiles'
      if($pick){return $pick}
    } elseif($choice -eq '2'){
      $typed=(Ask-Workspace 'Profile folder or YAML path (B=back, Q=quit)').Trim()
      if($typed.ToUpperInvariant() -eq 'Q'){Stop-Workspace}
      if(Is-Back $typed){continue}
      try {return (Resolve-Profile-Path $typed)}
      catch {Write-Host ('Invalid config path: '+$_.Exception.Message)}
    } else {Write-Host 'Choose a displayed menu option.'}
  }
}

function Select-Config-File([string]$name) {
  $results=@()
  $folder=Join-Path $repo 'configs'
  if(Test-Path -LiteralPath $folder -PathType Container){
    $results=@(Get-ChildItem -LiteralPath $folder -Recurse -File | Where-Object {
      $_.Name -ieq $name -or $_.Name -ieq ($name -replace '\.yml$','.yaml')
    } | Sort-Object FullName)
  }
  while($true){
    Write-Host ("`nCHOOSE "+$name)
    for($i=0;$i -lt $results.Count;$i++){
      Write-Host ('  '+($i+1)+') '+$results[$i].FullName)
    }
    Write-Host '  P) Full file path   B) Back to YAML step   Q) Quit'
    $choice=(Ask-Workspace 'Number / P / B / Q').Trim().ToUpperInvariant()
    if($choice -eq 'Q'){Stop-Workspace}
    if(Is-Back $choice){return $null}
    if($choice -eq 'P'){
      $typed=(Ask-Workspace ('Path for '+$name+' (B=back, Q=quit)')).Trim()
      if($typed.ToUpperInvariant() -eq 'Q'){Stop-Workspace}
      if(Is-Back $typed){continue}
      try {return (Resolve-Yaml-FilePath $typed)}
      catch {Write-Host ('Invalid YAML path: '+$_.Exception.Message);continue}
    }
    $n=0
    if([int]::TryParse($choice,[ref]$n) -and $n -ge 1 -and $n -le $results.Count){
      return [string]$results[$n-1].FullName
    }
    Write-Host 'Invalid selection. Nothing has changed.'
  }
}
function Resolve-Yaml-FilePath([string]$inputPath) {
  $candidate=$inputPath.Trim().Trim('"')
  if(-not(Test-Path -LiteralPath $candidate -PathType Leaf)){throw "YAML file not found: $candidate"}
  if([IO.Path]::GetExtension($candidate).ToLowerInvariant() -notin @('.yml','.yaml')) {
    throw 'Only .yml or .yaml files are accepted for a configuration override.'
  }
  return (Resolve-Path -LiteralPath $candidate).ProviderPath
}

function Build-File-Overrides([string]$base) {
  $overrides=@{}
  $roles=@(Config-File-Roles)
  $i=0
  Write-Host ("`nFILE-BY-FILE CONFIG BUILDER - base: "+$base)
  Write-Host 'K=keep, L=list matching YAMLs, P=full path, A=keep all remaining, B=previous, 0=back, Q=quit.'
  while($true){
  while($i -lt $roles.Count){
    $name=$roles[$i]
    Write-Host ''
    Write-Host ('  YAML '+($i+1)+'/'+$roles.Count+': '+$name)
    Write-Host ('  '+(Explain-Config-File $name))
    if($overrides.ContainsKey($name)){Write-Host ('  Current choice: '+$overrides[$name])}
    elseif(Test-Path -LiteralPath (Join-Path $base $name)){Write-Host '  Current choice: base file'}
    else{Write-Host '  Current choice: absent (optional)'}
    $choice=(Ask-Workspace 'K/L/P/A/B/0/Q/H').Trim().ToUpperInvariant()
    if($choice -eq 'Q'){Stop-Workspace}
    if($choice -eq '0'){return $null}
    if($choice -eq 'B'){$i=[Math]::Max(0,$i-1);continue}
    if($choice -eq 'H'){Show-Config-Help;continue}
    if($choice -eq 'A'){break}
    if($choice -eq 'K' -or $choice -eq ''){
      if($overrides.ContainsKey($name)){$overrides.Remove($name)}
      $i++;continue
    }
    $picked=$null
    if($choice -eq 'L'){$picked=Select-Config-File $name}
    elseif($choice -eq 'P'){
      $typed=(Ask-Workspace ('Path to '+$name+' (B=back, Q=quit)')).Trim()
      if($typed.ToUpperInvariant() -eq 'Q'){Stop-Workspace}
      if(Is-Back $typed){continue}
      try {$picked=Resolve-Yaml-FilePath $typed}
      catch{Write-Host ('Invalid YAML path: '+$_.Exception.Message);continue}
    } else {Write-Host 'Unknown choice. This YAML selection is unchanged.';continue}
    if($picked){$overrides[$name]=$picked;$i++}
  }
  while($true){
    Write-Host "`nREVIEW CONFIGURATION"
    Write-Host ('  Base: '+$base)
    foreach($name in $roles){
      if($overrides.ContainsKey($name)){Write-Host ('  OVERRIDE '+$name+' <- '+$overrides[$name])}
      elseif(Test-Path -LiteralPath (Join-Path $base $name)){Write-Host ('  KEEP '+$name)}
      else{Write-Host ('  Optional absent '+$name)}
    }
    Write-Host '  U) Use selected YAML set   B) Edit previous YAML   0) Config menu   Q) Quit'
    $answer=(Ask-Workspace 'U/B/0/Q').Trim().ToUpperInvariant()
    if($answer -eq 'Q'){Stop-Workspace}
    if($answer -eq '0'){return $null}
    if($answer -eq 'B'){$i=[Math]::Max(0,$roles.Count-1);break}
    if($answer -eq 'U'){return $overrides}
    Write-Host 'Invalid choice. No settings discarded.'
  }
  }
}

# v58.5: one list of profiles. Standard selection is one number, no nested U prompts.
function Get-Workspace-Profiles {
  $root=Join-Path $repo 'configs'
  if(-not(Test-Path -LiteralPath $root -PathType Container)){return @()}
  $all=@(Get-ChildItem -LiteralPath $root -Filter 'experiment.yml' -File -Recurse -ErrorAction Stop | ForEach-Object {
    $folder=$_.DirectoryName
    if(Test-CompleteProfile $folder){
      $relative=$folder.Substring($root.Length) -replace '^[\\/]+',''
      $priority=if($relative -match '^(?i)studies[\\/]'){0}else{1}
      [pscustomobject]@{path=$folder;relative=$relative;priority=$priority;description=(Get-Config-Summary $folder)}
    }
  } | Sort-Object priority,relative)
  return $all
}
function Profile-Select {
  while($true){
    $profiles=@(Get-Workspace-Profiles)
    Write-Host "`nSTUDY RULES - SELECT ONE PROFILE"
    if(-not $profiles.Count){Write-Host '  No complete profiles found under configs/. Use F to enter a profile folder.'}
    for($i=0;$i -lt $profiles.Count;$i++){
      Write-Host ('  '+($i+1)+') '+$profiles[$i].relative+' - '+$profiles[$i].description)
    }
    Write-Host '  F) Full path to a profile folder or YAML file'
    Write-Host '  A) Advanced: choose individual YAML replacements'
    Write-Host '  H) Explain profile differences    B) Main menu    Q) Quit'
    $choice=(Ask-Workspace 'Profile number / F / A / H / B / Q').Trim().ToUpperInvariant()
    if($choice -eq 'Q'){Stop-Workspace}
    if(Is-Back $choice){return $null}
    if($choice -eq 'H'){Show-Config-Help;continue}
    $base=$null;$overrides=@{}
    $n=0
    if([int]::TryParse($choice,[ref]$n) -and $n -ge 1 -and $n -le $profiles.Count){
      $base=$profiles[$n-1].path
    } elseif($choice -eq 'F'){
      $typed=(Ask-Workspace 'Full profile folder/YAML path (B=back, Q=quit)').Trim()
      if($typed.ToUpperInvariant() -eq 'Q'){Stop-Workspace}
      if(Is-Back $typed){continue}
      try{$base=Resolve-Profile-Path $typed}
      catch{Write-Host ('Not a usable profile: '+$_.Exception.Message);continue}
    } elseif($choice -eq 'A'){
      $base=Select-Base-Profile
      if(-not $base){continue}
      $overrides=Build-File-Overrides $base
      if($null -eq $overrides){continue}
    } else {Write-Host 'Unknown choice. Type a listed number, F, A, H, B or Q.';continue}
    if($base){
      Write-Host ('  Using study rules: '+$base)
      return [pscustomobject]@{path=$base;overrides=$overrides}
    }
  }
}

# Data discovery: look INSIDE nested study folders, outside CurrentData, and legacy study_data.
# Never treat an experimenter roster as the primary measurement file.
function Test-Workspace-ExcludedDataPath([string]$path) {
  return ($path -match '(?i)(^|[\\/])(optional_rosters|team_roster|roster|add_ons|\.bart_patch_backups|__MACOSX)([\\/]|$)' -or
     [IO.Path]::GetFileName($path) -match '(?i)^(EXPERIMENT[ _-]*LOG|Normalized_Experimenter_Roster|~\$)')
}
function Get-Workspace-DataSources([string]$start,[string]$prefix) {
  if(-not(Test-Path -LiteralPath $start -PathType Container)){return @()}
  $root=(Resolve-Path -LiteralPath $start).ProviderPath.TrimEnd('\')
  $choices=New-Object System.Collections.ArrayList
  $folders=@(Get-ChildItem -LiteralPath $root -Directory -Recurse -ErrorAction Stop)
  $folders=@((Get-Item -LiteralPath $root))+$folders
  $validExportFolders=@()
  foreach($dir in $folders){
    $folder=$dir.FullName
    if(Test-Workspace-ExcludedDataPath $folder){continue}
    if(Test-Path -LiteralPath (Join-Path $folder 'data.csv') -PathType Leaf){
      $validExportFolders+= $folder
      $relative=$folder.Substring($root.Length) -replace '^[\\/]+',''
      if(-not $relative){$relative='[this folder]'}
      $hasLog=(Test-Path -LiteralPath (Join-Path $folder 'experiment_data') -PathType Container)
      $logPart=if($hasLog){' + event logs'}else{' (CSV; logs not found)'}
      [void]$choices.Add([pscustomobject]@{kind='folder';path=$folder;
        label=($prefix+': '+$relative+' [PsyToolkit export'+$logPart+']')})
    }
  }
  $allowed=@('.zip','.csv','.xlsx')
  $files=@(Get-ChildItem -LiteralPath $root -File -Recurse -ErrorAction Stop | Sort-Object FullName)
  foreach($file in $files){
    if($file.Extension.ToLowerInvariant() -notin $allowed){continue}
    if(Test-Workspace-ExcludedDataPath $file.FullName){continue}
    if($file.Name.StartsWith('.')){continue}
    $insideExport=$false
    foreach($folder in $validExportFolders){
      if($file.FullName.StartsWith(($folder+'\'),[StringComparison]::OrdinalIgnoreCase)){$insideExport=$true;break}
    }
    if($insideExport){continue}
    # data.xlsx duplicates data.csv, so only show the actual export once.
    if($file.Name -ieq 'data.xlsx' -and
       (Test-Path -LiteralPath (Join-Path $file.DirectoryName 'data.csv') -PathType Leaf)){continue}
    $relative=$file.FullName.Substring($root.Length) -replace '^[\\/]+',''
    [void]$choices.Add([pscustomobject]@{kind='file';path=$file.FullName;
      label=($prefix+': '+$relative+' ['+$file.Extension.ToUpperInvariant().TrimStart('.')+']')})
  }
  return @($choices.ToArray())
}
function Resolve-Workspace-Input([string]$typed) {
  $candidate=$typed.Trim().Trim('"')
  if(-not $candidate){throw 'No path was supplied.'}
  if(Test-Path -LiteralPath $candidate -PathType Leaf){
    $path=(Resolve-Path -LiteralPath $candidate).ProviderPath
    if([IO.Path]::GetExtension($path).ToLowerInvariant() -notin @('.zip','.csv','.xlsx')){
      throw 'The primary input file must be ZIP, CSV or XLSX.'
    }
    if(Test-Workspace-ExcludedDataPath $path){throw 'This looks like a roster or add-on, not the primary dataset. Use the optional roster step.'}
    return [pscustomobject]@{kind='file';path=$path}
  }
  if(-not(Test-Path -LiteralPath $candidate -PathType Container)){throw ('Path does not exist: '+$candidate)}
  $folder=(Resolve-Path -LiteralPath $candidate).ProviderPath
  if(Test-Workspace-ExcludedDataPath $folder){throw 'Selected folder is reserved for rosters/add-ons.'}
  if(Test-Path -LiteralPath (Join-Path $folder 'data.csv') -PathType Leaf){
    return [pscustomobject]@{kind='folder';path=$folder}
  }
  $found=@(Get-Workspace-DataSources $folder 'in folder')
  if($found.Count -eq 1){
    Write-Host ('  Found one usable dataset: '+$found[0].label)
    return [pscustomobject]@{kind=$found[0].kind;path=$found[0].path}
  }
  if($found.Count -gt 1){
    Write-Host ('  The selected folder contains '+$found.Count+' possible datasets. Choose one from the list.')
    $ix=Select-FromList 'Datasets in that folder' @($found | ForEach-Object {$_.label}) 'Dataset number / B / Q'
    if($null -eq $ix){return $null}
    return [pscustomobject]@{kind=$found[$ix].kind;path=$found[$ix].path}
  }
  throw ('Folder exists but no ZIP, CSV, XLSX or PsyToolkit data.csv was found under it: '+$folder)
}
function Select-Input {
  $parentData=Join-Path (Split-Path -Parent $repo) 'CurrentData'
  $legacyData=Join-Path $repo 'study_data'
  $roots=@(
    [pscustomobject]@{path=$legacyData;label='study_data'},
    [pscustomobject]@{path=$studyDataRoot;label='data/studies'},
    [pscustomobject]@{path=$parentData;label='BART/CurrentData'}
  )
  $page=0
  while($true){
    $sources=New-Object System.Collections.ArrayList
    $seen=@{}
    foreach($r in $roots){
      $found=@(Get-Workspace-DataSources $r.path $r.label)
      foreach($item in $found){
        $k=$item.path.ToLowerInvariant()
        if(-not $seen.ContainsKey($k)){$seen[$k]=$true;[void]$sources.Add($item)}
      }
    }
    $all=@($sources.ToArray())
    # The project's current ZIP appears first when present, even if older exports share the folder.
    $all=@($all | Sort-Object @{Expression={if($_.path -match '(?i)[\\/]study_data[\\/]CurrentData\.zip$'){0}else{1}}}, @{Expression={$_.label}})
    $pageSize=12
    $lastPage=[int][Math]::Floor([Math]::Max(0,$all.Count-1)/$pageSize)
    $page=[Math]::Min($page,$lastPage)
    Write-Host "`nDATASET - SELECT ONE SOURCE"
    Write-Host ('  Found '+$all.Count+' dataset(s) under study_data, data/studies and BART/CurrentData.')
    $start=$page*$pageSize
    $stop=[Math]::Min($all.Count,$start+$pageSize)
    for($i=$start;$i -lt $stop;$i++){
      Write-Host ('  '+($i+1)+') '+$all[$i].label)
    }
    if(-not $all.Count){
      Write-Host '  Nothing recognized in the default locations. Use F to enter the actual file or folder path.'
      foreach($r in $roots){
        $status=if(Test-Path -LiteralPath $r.path -PathType Container){'exists; no recognized primary dataset'}else{'not found'}
        Write-Host ('    '+$r.label+': '+$r.path+' ['+$status+']')
      }
    }
    if($all.Count -gt $pageSize){Write-Host ('  Page '+($page+1)+'/'+($lastPage+1)+'; N) next   V) previous')}
    Write-Host '  F) Enter any full file/folder path   E) Synthetic example data'
    Write-Host '  R) Refresh after adding files    B) Back to study rules    Q) Quit'
    $choice=(Ask-Workspace 'Dataset number / F / E / R / B / Q').Trim().ToUpperInvariant()
    if($choice -eq 'Q'){Stop-Workspace}
    if(Is-Back $choice){return $null}
    if($choice -eq 'R'){continue}
    if($choice -eq 'N' -and $page -lt $lastPage){$page++;continue}
    if($choice -eq 'V' -and $page -gt 0){$page--;continue}
    $n=0
    if([int]::TryParse($choice,[ref]$n) -and $n -ge 1 -and $n -le $all.Count){
      $item=$all[$n-1]
      return [pscustomobject]@{kind=$item.kind;path=$item.path}
    }
    if($choice -eq 'F'){
      $typed=(Ask-Workspace 'Full path to ZIP/CSV/XLSX or folder (B=back, Q=quit)').Trim()
      if($typed.ToUpperInvariant() -eq 'Q'){Stop-Workspace}
      if(Is-Back $typed){continue}
      try{
        $resolved=Resolve-Workspace-Input $typed
        if($null -ne $resolved){return $resolved}
      } catch {Write-Host ('Cannot use this source: '+$_.Exception.Message)}
      continue
    }
    if($choice -eq 'E'){
      $examples=@(
        (Join-Path $repo 'example_data\fictional_wide.csv'),
        (Join-Path $repo 'example_data\fictional_long.csv'),
        (Join-Path $repo 'example_data\fictional_actual.csv'))
      $ix=Select-FromList 'Synthetic examples (must match the chosen study rules)' $examples
      if($null -eq $ix){continue}
      return [pscustomobject]@{kind='file';path=$examples[$ix]}
    }
    Write-Host 'Invalid selection. Use a listed number, F, E, R, B or Q.'
  }
}

function Select-Roster {
  while($true){
    Write-Host "`nOPTIONAL EXPERIMENTER ROSTER"
    Write-Host '  N) None - completely optional'
    Write-Host '  A) Detect EXPERIMENT LOG.xlsx at repository root'
    Write-Host '  F) Browse optional_rosters under data/studies/'
    Write-Host '  P) Enter any full XLSX/XLS/CSV path'
    Write-Host '  B) Back to data source   Q) Quit'
    $mode=(Ask-Workspace 'N/A/F/P/B/Q [N]').Trim().ToUpperInvariant()
    if($mode -eq 'Q'){Stop-Workspace}
    if(Is-Back $mode){return $script:BACK}
    if($mode -eq '' -or $mode -eq 'N'){return ''}
    $p=$null
    if($mode -eq 'A'){$p=Join-Path $repo 'EXPERIMENT LOG.xlsx'}
    elseif($mode -eq 'P'){
      $p=(Ask-Workspace 'Full roster path (B=back, Q=quit)').Trim().Trim('"')
      if($p.ToUpperInvariant() -eq 'Q'){Stop-Workspace}
      if(Is-Back $p){continue}
    } elseif($mode -eq 'F'){
      $candidates=@(Get-ChildItem -LiteralPath $studyDataRoot -File -Recurse | Where-Object {
        $_.Extension.ToLowerInvariant() -in @('.xlsx','.xls','.csv') -and
        $_.FullName -match '(?i)(optional_rosters|team_roster|roster)'
      } | Sort-Object FullName)
      if(-not $candidates.Count){Write-Host 'No optional roster files found. Try a full path.';continue}
      $ix=Select-FromList 'Roster files' @($candidates | ForEach-Object {$_.FullName})
      if($null -eq $ix){continue}
      $p=$candidates[$ix].FullName
    } else {Write-Host 'Invalid choice. Select N/A/F/P/B/Q.';continue}
    if(-not(Test-Path -LiteralPath $p -PathType Leaf)){
      Write-Host ('Roster file not found: '+$p);continue
    }
    $p=(Resolve-Path -LiteralPath $p).ProviderPath
    if([IO.Path]::GetExtension($p).ToLowerInvariant() -notin @('.xlsx','.xls','.csv')){
      Write-Host 'Roster must be XLSX, XLS or CSV.';continue
    }
    return $p
  }
}
function Get-RExecutable {
  $result=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File (Join-Path $PSScriptRoot 'Resolve-Interactive-R.ps1'))
  if($LASTEXITCODE -ne 0) {throw 'R could not be resolved; run Setup.bat'}
  $r=@($result | Where-Object {$_ -like 'R_PATH=*'} | Select-Object -First 1)
  $lib=@($result | Where-Object {$_ -like 'LIB_PATH=*'} | Select-Object -First 1)
  if($r.Count -ne 1 -or $lib.Count -ne 1){throw 'R resolver did not supply path and user library'}
  $env:R_LIBS_USER=[string]$lib[0].Substring(9)
  return [string]$r[0].Substring(7)
}
function Write-Selection([string]$run,[string]$mode,[string]$profile,[string]$dataSource) {
  $folder=Split-Path -Parent $selection
  if(-not(Test-Path -LiteralPath $folder)){New-Item -ItemType Directory -Path $folder -Force|Out-Null}
  $lines=@('RUN='+$run,'MODE='+$mode,'PROFILE='+$profile,'INPUT='+$dataSource)
  [IO.File]::WriteAllLines($selection,$lines,(New-Object Text.UTF8Encoding($false)))
}
function Inspect-Run([string]$id) {
  $st=Join-Path (Join-Path $workspaceRoot $id) 'state.json'
  if(-not(Test-Path -LiteralPath $st -PathType Leaf)){throw "Run state missing: $st"}
  return (Get-Content -LiteralPath $st -Raw | ConvertFrom-Json)
}

function Ask-RunName {
  while($true){
    Write-Host "`nNAME THIS ANALYSIS RUN"
    Write-Host '  Use letters, numbers, _ or -. A unique run creates a separate snapshot.'
    Write-Host '  B) Back to roster selection   Q) Quit'
    $run=(Ask-Workspace 'Run name (e.g. DEMO_Run_01)').Trim()
    if($run.ToUpperInvariant() -eq 'Q'){Stop-Workspace}
    if(Is-Back $run){return $script:BACK}
    if($run -cnotmatch '^[A-Za-z][A-Za-z0-9_-]{1,63}$'){
      Write-Host 'Invalid name. Use 2-64 letters/numbers/_/-, starting with a letter.';continue
    }
    if((Test-Path -LiteralPath (Join-Path $workspaceRoot $run)) -or
       (Test-Path -LiteralPath (Join-Path $outputRoot $run))){
      Write-Host 'That run name exists. Choose another or return to the main menu to resume it.';continue
    }
    return $run
  }
}
function Confirm-NewRun($config,$dataSource,[string]$roster,[string]$run){
  while($true){
    Write-Host "`nREVIEW NEW RUN"
    Write-Host ('  Run: '+$run)
    Write-Host ('  Config: '+$config.path)
    Write-Host ('  Individual overrides: '+$config.overrides.Count)
    Write-Host ('  Input: '+$dataSource.path+' ('+$dataSource.kind+')')
    Write-Host ('  Roster: '+$(if($roster){$roster}else{'none'}))
    Write-Host ('  Output: '+(Join-Path $outputRoot $run))
    Write-Host '  CREATE) Save source/config snapshots and start preflight'
    Write-Host '  B) Back to rename this run   Q) Quit'
    $answer=(Ask-Workspace 'CREATE/B/Q').Trim().ToUpperInvariant()
    if($answer -eq 'Q'){Stop-Workspace}
    if(Is-Back $answer){return $false}
    if($answer -eq 'CREATE'){return $true}
    Write-Host 'Invalid choice. Nothing created.'
  }
}

# Quick-run screen: advanced selectors are available only on request.
function Get-Quick-Default-Profile {
  if($env:BART_PRIVATE_PROFILE -and (Test-CompleteProfile $env:BART_PRIVATE_PROFILE)){return [pscustomobject]@{path=$env:BART_PRIVATE_PROFILE;overrides=@{}}}
  $private=@(Get-Workspace-Profiles | Where-Object {$_.priority -eq 0})
  if($private.Count -eq 1){
    return [pscustomobject]@{path=$private[0].path;overrides=@{}}
  }
  return $null
}
function Get-Quick-Default-Data {
  $preferred=Join-Path $repo 'study_data\CurrentData.zip'
  if(Test-Path -LiteralPath $preferred -PathType Leaf){
    return [pscustomobject]@{kind='file';path=(Resolve-Path -LiteralPath $preferred).ProviderPath}
  }
  return $null
}
function Get-Short-Label([string]$value) {
  if([string]::IsNullOrWhiteSpace($value)){return '[not selected]'}
  $full=[string]$value
  $start=$repo.TrimEnd('\')+'\'
  if($full.StartsWith($start,[StringComparison]::OrdinalIgnoreCase)){
    return $full.Substring($start.Length).Replace('\','/')
  }
  return $full
}
function Get-Quick-RunName($profile) {
  $prefix='BART'
  if($null -ne $profile -and -not [string]::IsNullOrWhiteSpace($profile.path)){
    $prefix=Split-Path -Leaf ([string]$profile.path)
    $prefix=[regex]::Replace($prefix,'[^A-Za-z0-9_-]','_')
    if($prefix -cnotmatch '^[A-Za-z]'){$prefix='BART'}
  }
  $stamp=Get-Date -Format 'yyyyMMdd_HHmmss'
  $base=($prefix+'_'+$stamp)
  if($base.Length -gt 55){$base=$base.Substring(0,55)}
  $name=$base;$i=2
  while((Test-Path -LiteralPath (Join-Path $workspaceRoot $name)) -or
        (Test-Path -LiteralPath (Join-Path $outputRoot $name))){
    $name=($base+'_'+$i);$i++
  }
  return $name
}
function Assert-Run-Selection($config,$dataSource,[string]$roster,[string]$run) {
  if($null -eq $config -or [string]::IsNullOrWhiteSpace([string]$config.path)){
    throw 'No study profile was selected. Press C to choose one.'
  }
  if(-not(Test-CompleteProfile ([string]$config.path))){
    throw ('The study profile is incomplete or missing: '+[string]$config.path)
  }
  if($null -eq $dataSource -or
     [string]::IsNullOrWhiteSpace([string]$dataSource.path) -or
     [string]::IsNullOrWhiteSpace([string]$dataSource.kind)){
    throw 'No usable dataset was selected. Press D to choose one.'
  }
  $kind=[string]$dataSource.kind
  $path=[string]$dataSource.path
  if($kind -notin @('file','folder')){throw ('Unrecognized dataset type: '+$kind)}
  if(-not(Test-Path -LiteralPath $path -PathType $(if($kind -eq 'file'){'Leaf'}else{'Container'}))){
    throw ('Selected dataset is missing: '+$path)
  }
  if(Test-Workspace-ExcludedDataPath $path){throw 'A roster/add-on was selected as primary data. Choose a primary experiment export instead.'}
  if($kind -eq 'file'){
    $extension=[IO.Path]::GetExtension($path).ToLowerInvariant()
    if($extension -notin @('.zip','.csv','.xlsx')){throw ('Unsupported dataset type: '+$extension)}
    if((Get-Item -LiteralPath $path).Length -le 0){throw 'Selected data file is empty.'}
    if($extension -eq '.zip'){
      try {
        Add-Type -AssemblyName System.IO.Compression.FileSystem
        $archive=[IO.Compression.ZipFile]::OpenRead($path)
        try {if($archive.Entries.Count -eq 0){throw 'ZIP has no entries'}}
        finally {$archive.Dispose()}
      } catch {throw ('Dataset ZIP is unreadable: '+$_.Exception.Message)}
    }
  } elseif(-not(Test-Path -LiteralPath (Join-Path $path 'data.csv') -PathType Leaf)){
    throw 'A PsyToolkit export directory must contain data.csv.'
  }
  if($roster -and -not(Test-Path -LiteralPath $roster -PathType Leaf)){
    throw ('Optional experimenter workbook is missing: '+$roster)
  }
  if($run -cnotmatch '^[A-Za-z][A-Za-z0-9_-]{1,63}$'){
    throw 'Run name must be 2-64 letters/numbers/_/-, beginning with a letter.'
  }
  if((Test-Path -LiteralPath (Join-Path $workspaceRoot $run)) -or
     (Test-Path -LiteralPath (Join-Path $outputRoot $run))){
    throw ('Run already exists: '+$run+'; rename with N or resume it from the main menu.')
  }
}

function New-Run {
  $config=Get-Quick-Default-Profile
  $dataSource=Get-Quick-Default-Data
  $roster=''
  $rosterCandidate=Join-Path $repo 'EXPERIMENT LOG.xlsx'
  if(Test-Path -LiteralPath $rosterCandidate -PathType Leaf){$roster=$rosterCandidate}
  $run=Get-Quick-RunName $config
  while($true){
    Write-Host "`nNEW ANALYSIS"
    Write-Host ('  Study:  '+$(if($null -ne $config){Get-Short-Label ([string]$config.path)}else{'[choose study with C]'}))
    Write-Host ('  Data:   '+$(if($null -ne $dataSource){Get-Short-Label ([string]$dataSource.path)}else{'[choose data with D]'}))
    Write-Host ('  Roster: '+$(if($roster){Get-Short-Label $roster}else{'none (optional)'}))
    Write-Host ('  Run:    '+$run)
    Write-Host '  S) START preflight   C) Change study   D) Change data   N) Rename'
    Write-Host '  L) Toggle roster    P) Roster path    F) Data path'
    Write-Host '  B) Main menu        Q) Quit'
    $choice=(Ask-Workspace 'S/C/D/N/L/P/F/B/Q').Trim().ToUpperInvariant()
    if($choice -eq 'Q'){Stop-Workspace}
    if(Is-Back $choice){return}
    if($choice -eq 'S'){
      try {
        Assert-Run-Selection $config $dataSource $roster $run
        Write-Host ('  Starting: '+$run+' | '+(Get-Short-Label ([string]$dataSource.path)))
        Prepare-Run $config $dataSource $roster $run
        return
      } catch {
        # The selected ZIP is not guilty just because the OPTIONAL roster failed.
        # Prepare-Run already rolls back any newly created run folders on failure.
        $reason=[string]$_.Exception.Message
        Write-Host ('NOT STARTED: '+$reason) -ForegroundColor Yellow
        if($roster -and $reason -match '(?i)(roster|workbook|worksheet|header)') {
          Write-Host 'The optional roster could not be imported; the dataset was NOT analyzed.'
          Write-Host 'Press L to disable that roster, P to choose another roster, or Q to quit.'
          Write-Host 'The ORIGINAL roster and dataset were not changed.'
        }
        continue
      }
    }
    if($choice -eq 'C'){
      $chosen=Profile-Select
      if($null -ne $chosen){$config=$chosen}
      continue
    }
    if($choice -eq 'D'){
      $chosen=Select-Input
      if($null -ne $chosen){$dataSource=$chosen}
      continue
    }
    if($choice -eq 'F'){
      $typed=(Ask-Workspace 'Data ZIP/CSV/XLSX or export folder path (B=back)').Trim()
      if($typed.ToUpperInvariant() -eq 'Q'){Stop-Workspace}
      if(Is-Back $typed){continue}
      try {$chosen=Resolve-Workspace-Input $typed; if($null -ne $chosen){$dataSource=$chosen}}
      catch {Write-Host ('Cannot use data path: '+$_.Exception.Message)}
      continue
    }
    if($choice -eq 'L'){
      if($roster){$roster=''}
      elseif(Test-Path -LiteralPath $rosterCandidate -PathType Leaf){$roster=$rosterCandidate}
      else{Write-Host 'No EXPERIMENT LOG.xlsx at repository root. Use P to set a roster path.'}
      continue
    }
    if($choice -eq 'P'){
      $typed=(Ask-Workspace 'Optional roster XLSX/XLS/CSV path (B=back, N=none)').Trim().Trim('"')
      if($typed.ToUpperInvariant() -eq 'Q'){Stop-Workspace}
      if(Is-Back $typed){continue}
      if($typed.ToUpperInvariant() -eq 'N'){$roster='';continue}
      if(-not(Test-Path -LiteralPath $typed -PathType Leaf)){
        Write-Host 'Roster file not found; previous choice kept.';continue
      }
      if([IO.Path]::GetExtension($typed).ToLowerInvariant() -notin @('.xlsx','.xls','.csv')){
        Write-Host 'Roster must be XLSX/XLS/CSV.';continue
      }
      $roster=(Resolve-Path -LiteralPath $typed).ProviderPath
      continue
    }
    if($choice -eq 'N'){
      $typed=(Ask-Workspace 'Run name (B=back)').Trim()
      if($typed.ToUpperInvariant() -eq 'Q'){Stop-Workspace}
      if(Is-Back $typed){continue}
      if($typed -cnotmatch '^[A-Za-z][A-Za-z0-9_-]{1,63}$'){
        Write-Host 'Use 2-64 letters/numbers/_/-, beginning with a letter.';continue
      }
      $run=$typed
      continue
    }
    Write-Host 'Choose S, C, D, N, L, P, F, B or Q.'
  }
}

function Prepare-Run($config,$dataSource,[string]$roster,[string]$run) {
  Assert-Run-Selection $config $dataSource $roster $run
  $profile=[string]$config.path
  $wd=Join-Path $workspaceRoot $run
  $od=Join-Path $outputRoot $run
  if((Test-Path -LiteralPath $wd) -or (Test-Path -LiteralPath $od)) {
    throw "Run already exists: $run; choose a different name or resume it."
  }
  $made=$false
  try {
    $sourceDir=Join-Path $wd 'input';$profileDir=Join-Path $wd 'profile'
    $originalDir=Join-Path $od 'originals'
    New-Item -ItemType Directory -Path $sourceDir,$originalDir,$profileDir -Force | Out-Null
    $made=$true
    # Copy each file literally; never rewrite the original profile.
    foreach($f in @(Get-ChildItem -LiteralPath $profile -Force)) { Copy-Item -LiteralPath $f.FullName -Destination $profileDir -Recurse -Force }
    Copy-Item -LiteralPath $profile -Destination (Join-Path $originalDir 'requested_config') -Recurse -Force
    foreach($key in $config.overrides.Keys) {
      # Overrides are applied to the COPIED run profile, never to the original config.
      Copy-Item -LiteralPath $config.overrides[$key] -Destination (Join-Path $profileDir $key) -Force
      $overrideEvidence=Join-Path $originalDir ('config_override_'+$key)
      Copy-Item -LiteralPath $config.overrides[$key] -Destination $overrideEvidence -Force
    }
    if($dataSource.kind -eq 'file') {
      $ext=[IO.Path]::GetExtension($dataSource.path).ToLowerInvariant()
      $staged=Join-Path $sourceDir ($run+$ext)
      Copy-Item -LiteralPath $dataSource.path -Destination $staged -ErrorAction Stop
      Copy-Item -LiteralPath $dataSource.path -Destination (Join-Path $originalDir ([IO.Path]::GetFileName($dataSource.path))) -ErrorAction Stop
    } else {
      Add-Type -AssemblyName System.IO.Compression.FileSystem
      $staged=Join-Path $sourceDir ($run+'.zip')
      [IO.Compression.ZipFile]::CreateFromDirectory($dataSource.path,$staged,[IO.Compression.CompressionLevel]::Optimal,$false)
      Copy-Item -LiteralPath $dataSource.path -Destination (Join-Path $originalDir 'unpacked_original_export') -Recurse -Force
    }
    $rosterNorm='NONE';$rosterOriginal=''
    $rpath=Get-RExecutable
    if($roster) {
      $rosterDir=Join-Path $wd 'roster';New-Item -ItemType Directory -Path $rosterDir -Force|Out-Null
      $rosterOriginal=Join-Path $originalDir ('team_roster_original'+[IO.Path]::GetExtension($roster).ToLowerInvariant())
      Copy-Item -LiteralPath $roster -Destination $rosterOriginal -Force
      $rosterNorm=Join-Path $rosterDir 'Normalized_Experimenter_Roster.csv'
      $converter=Join-Path $PSScriptRoot 'Normalize-TeamRoster.R'
      if(-not(Test-Path -LiteralPath $converter -PathType Leaf)) {throw 'Optional roster converter missing; install v57.5 first'}
      & $rpath $converter $rosterOriginal $rosterNorm
      if($LASTEXITCODE -ne 0){throw 'Roster conversion failed; original data preserved. No analysis performed.'}
    }
    & $rpath (Join-Path $PSScriptRoot 'Workspace-Configure.R') $profileDir $rosterNorm
    if($LASTEXITCODE -ne 0){throw 'Run-specific config construction failed; no analysis performed'}
    $hash=(Get-FileHash -LiteralPath $staged -Algorithm SHA256).Hash.ToLowerInvariant()
    $state=[pscustomobject]@{version='58';name=$run;created_utc=[DateTime]::UtcNow.ToString('o');
       profile_original=$profile;input_original=$dataSource.path;input_kind=$dataSource.kind;input_snapshot=$staged;
       input_sha256=$hash;profile_snapshot=$profileDir;roster_original=$roster;
       roster_normalized=if($rosterNorm -eq 'NONE') {''} else {$rosterNorm};output_folder=$od}
    $state|ConvertTo-Json -Depth 6|Set-Content -LiteralPath (Join-Path $wd 'state.json') -Encoding UTF8
    Write-Selection $run 'preflight' $profileDir $staged
    Write-Host "PREPARED: $run; immutable input snapshot and profile copied."
  } catch {
    # Remove only the run directories newly created by this attempt.
    if($made) {
      if(Test-Path -LiteralPath $wd){Remove-Item -LiteralPath $wd -Recurse -Force}
      if(Test-Path -LiteralPath $od){Remove-Item -LiteralPath $od -Recurse -Force}
    }
    throw
  }
}

function Resume-Run {
  if(-not(Test-Path -LiteralPath $workspaceRoot -PathType Container)) {
    Write-Host 'No saved runs yet; create a new run first.';return
  }
  $dirs=@(Get-ChildItem -LiteralPath $workspaceRoot -Directory | Where-Object {
    Test-Path -LiteralPath (Join-Path $_.FullName 'state.json')
  } | Sort-Object Name)
  if(-not $dirs.Count){Write-Host 'No named runs to resume.';return}
  $ix=Select-FromList 'Previously prepared runs' @($dirs | ForEach-Object {$_.Name})
  if($null -eq $ix){return}
  $state=Inspect-Run $dirs[$ix].Name
  $snap=[string]$state.input_snapshot
  if(-not(Test-Path -LiteralPath $snap -PathType Leaf)){
    Write-Host 'Input snapshot missing. Cannot resume safely.';return
  }
  $actual=(Get-FileHash -LiteralPath $snap -Algorithm SHA256).Hash.ToLowerInvariant()
  if($actual -ne [string]$state.input_sha256){
    Write-Host 'Snapshot differs from recorded hash. Refusing to reuse approvals.';return
  }
  while($true){
    Write-Host ("`nRESUME: "+$state.name)
    Write-Host '  P) Guided preflight / cohort review'
    Write-Host '  A) Approved-cohort analysis'
    Write-Host '  B) Back to saved runs   Q) Quit'
    $choice=(Ask-Workspace 'P/A/B/Q').Trim().ToUpperInvariant()
    if($choice -eq 'Q'){Stop-Workspace}
    if(Is-Back $choice){return}
    if($choice -notin @('P','A')){Write-Host 'Invalid choice; choose P, A, B or Q.';continue}
    $mode=if($choice -eq 'P'){'preflight'}else{'approved'}
    if($mode -eq 'approved' -and -not((Test-Path -LiteralPath (Join-Path $state.output_folder 'verification\_state\APPROVED_DECISIONS.csv') -PathType Leaf) -or (Test-Path -LiteralPath (Join-Path $state.output_folder 'verification\APPROVED_DECISIONS.csv') -PathType Leaf))){
      Write-Host 'No approved cohort for this run. Choose P first.';continue
    }
    Write-Selection ([string]$state.name) $mode ([string]$state.profile_snapshot) $snap
    return
  }
}

function SelfTest-Answers([string[]]$answers){
  $script:MockMode=$true
  $script:MockAnswers=New-Object 'System.Collections.Generic.Queue[string]'
  foreach($a in $answers){$script:MockAnswers.Enqueue($a)}
}
function Invoke-SelectorSelfTest {
  $private=Join-Path $repo 'configs\examples\fictional_wide'
  if(-not(Test-CompleteProfile $private)){throw 'Fictional example profile is missing.'}
  $profiles=@(Get-Workspace-Profiles)
  $j=-1
  for($i=0;$i -lt $profiles.Count;$i++){
    if($profiles[$i].path -eq $private){$j=$i+1;break}
  }
  if($j -lt 1){throw 'Private profile was not listed in quick-pick menu.'}
  SelfTest-Answers @('WRONG',[string]$j)
  $chosen=Profile-Select
  if($null -eq $chosen -or $chosen.path -ne $private){throw 'One-number profile selection/invalid-key loop failed.'}
  if($script:MockAnswers.Count){throw 'Profile test left unexpected answers.'}
  SelfTest-Answers @('F',$private)
  $chosen=Profile-Select
  if($null -eq $chosen -or $chosen.path -ne $private){throw 'Direct profile path failed.'}
  SelfTest-Answers @('B')
  if($null -ne (Profile-Select)){throw 'Profile back failed.'}
  # Independent input-discovery fixture outside repo. Does not alter real datasets.
  $temp=Join-Path $env:TEMP ('BART_v585_test_'+[guid]::NewGuid().ToString('N'))
  try {
    $nested=Join-Path $temp 'study\psytoolkit\exports'
    $roster=Join-Path $temp 'study\optional_rosters'
    $unpacked=Join-Path $temp 'study\raw_export'
    New-Item -ItemType Directory -Path $nested,$roster,$unpacked -Force|Out-Null
    [IO.File]::WriteAllText((Join-Path $nested 'fresh_export.zip'),'synthetic fixture - not a valid zip')
    [IO.File]::WriteAllText((Join-Path $roster 'EXPERIMENT LOG.xlsx'),'synthetic fixture - not xlsx')
    [IO.File]::WriteAllText((Join-Path $unpacked 'data.csv'),'id`n1')
    [IO.File]::WriteAllText((Join-Path $unpacked 'data.xlsx'),'synthetic fixture - not xlsx')
    $found=@(Get-Workspace-DataSources $temp 'TEST')
    if($found.Count -ne 2){throw ('Nested dataset scan expected 2 (ZIP and CSV folder), got '+$found.Count)}
    if(@($found | Where-Object {$_.kind -eq 'folder'}).Count -ne 1){throw 'PsyToolkit unpacked folder not recognized.'}
    if(@($found | Where-Object {$_.path -match 'EXPERIMENT LOG'}).Count){throw 'Roster incorrectly selected as primary input.'}
    $single=Join-Path $temp 'single';New-Item -ItemType Directory -Path $single|Out-Null
    [IO.File]::WriteAllText((Join-Path $single 'one.csv'),'participant,condition`n1,red')
    $resolved=Resolve-Workspace-Input $single
    if($resolved.kind -ne 'file' -or $resolved.path -notlike '*one.csv'){throw 'One-file folder was not resolved.'}
  # Critical regression: a selected data object must carry a real path and kind.
  $fixtureData=[pscustomobject]@{kind='file';path=(Join-Path $single 'one.csv')}
  Assert-Run-Selection ([pscustomobject]@{path=$private;overrides=@{}}) $fixtureData '' ('BART_v586_selftest_'+[guid]::NewGuid().ToString('N'))
  $badAccepted=$false
  try {Assert-Run-Selection ([pscustomobject]@{path=$private;overrides=@{}}) ([pscustomobject]@{kind='';path=''}) '' 'BART_v586_missing_input'}
  catch {$badAccepted=$true}
  if(-not $badAccepted){throw 'Missing dataset was incorrectly accepted.'}
  $defaultData=Get-Quick-Default-Data
  if((Test-Path -LiteralPath (Join-Path $repo 'study_data\CurrentData.zip') -PathType Leaf) -and
     ($null -eq $defaultData -or $defaultData.path -notmatch '(?i)CurrentData\.zip$')){
    throw 'Quick-run default did not select study_data/CurrentData.zip.'
  }
  } finally {
    if(Test-Path -LiteralPath $temp){Remove-Item -LiteralPath $temp -Recurse -Force}
  }
  $actualCurrent = Join-Path $repo 'study_data\CurrentData.zip'
  if(Test-Path -LiteralPath $actualCurrent -PathType Leaf){
    $realFound=@(Get-Workspace-DataSources (Join-Path $repo 'study_data') 'study_data')
    if(-not @($realFound | Where-Object {$_.path -ieq $actualCurrent}).Count){throw 'Actual study_data/CurrentData.zip is not discoverable.'}
  }
  SelfTest-Answers @('INVALID','F','B','B')
  if($null -ne (Select-Input)){throw 'Invalid-key/back navigation failed.'}
  if($script:MockAnswers.Count){throw 'Input navigation left unexpected answers.'}
  SelfTest-Answers @('Q')
  $stopped=$false
  try{Select-Input|Out-Null}catch{if($_.Exception.Message -eq 'BART_WORKSPACE_USER_QUIT'){$stopped=$true}else{throw}}
  if(-not $stopped){throw 'Quit was not handled.'}
  $script:MockMode=$false
  $script:MockAnswers=$null
  Write-Host 'WORKSPACE NAVIGATION/DISCOVERY SELFTEST PASS: one-step profile, nested datasets, roster exclusion, B/Q.' -ForegroundColor Green
}

try {
  Set-Location $repo
  if($SelfTest){Invoke-SelectorSelfTest 6>$null; Write-Host 'WORKSPACE SELFTEST PASS (selection, paths, navigation and missing-input guard).';exit 0}
  if(-not(Test-Path -LiteralPath $workspaceRoot)){New-Item -ItemType Directory -Path $workspaceRoot -Force|Out-Null}
  # No stale selection survives an aborted run, even if the batch wrapper is changed.
  if(Test-Path -LiteralPath $selection){Remove-Item -LiteralPath $selection -Force}
  while($true){
    Write-Host "`nBART RESEARCH WORKSPACE - v58.7"
    Write-Host '  N) New run (defaults ready; change only what you need)'
    Write-Host '  R) Resume saved run'
    Write-Host '  Q) Quit without running analysis'
    $choice=(Ask-Workspace 'N/R/Q').Trim().ToUpperInvariant()
    if($choice -eq 'Q' -or $choice -eq '0'){Stop-Workspace}
    if($choice -eq 'N'){New-Run}
    elseif($choice -eq 'R'){Resume-Run}
    else{Write-Host 'Invalid key. Choose N, R or Q.';continue}
    if(Test-Path -LiteralPath $selection -PathType Leaf){exit 0}
    # Back from a child menu returns to this main menu without running anything.
  }
} catch {
  if($_.Exception.Message -eq 'BART_WORKSPACE_USER_QUIT'){
    Write-Host 'WORKSPACE CLOSED. No analysis started.'
    exit 2
  }
  Write-Host ('WORKSPACE ERROR: '+$_.Exception.Message) -ForegroundColor Red
  exit 1
}
