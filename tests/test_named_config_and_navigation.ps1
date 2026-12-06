# Fictional-only launcher checks in a disposable non-Git directory.
$ErrorActionPreference='Stop'
$repo=(Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).ProviderPath
$tmp=Join-Path ([IO.Path]::GetTempPath()) ('bart-nav-'+[guid]::NewGuid().ToString('N').Substring(0,12))
function Assert([bool]$ok,[string]$message){if(-not $ok){throw ('CONFIG/NAVIGATION TEST: '+$message)}}
function Child([string[]]$a,[int]$expected=0){
 $old=$ErrorActionPreference
 try{$ErrorActionPreference='Continue';$lines=@(& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $launcher @a 2>&1|ForEach-Object {$_.ToString()});$rc=$LASTEXITCODE}finally{$ErrorActionPreference=$old}
 Assert ($rc -eq $expected) ('Unexpected exit '+$rc+': '+($lines -join ' '));return $lines
}
try{
 foreach($d in @('scripts\v60','scripts\config','configs\examples')){New-Item -ItemType Directory -Path (Join-Path $tmp $d) -Force|Out-Null}
 foreach($f in @('BART.ps1','scripts\v60\BART.ps1','scripts\config\New-StudyConfig.ps1')){Copy-Item -LiteralPath (Join-Path $repo $f) -Destination (Join-Path $tmp $f)}
 $launcher=Join-Path $tmp 'scripts\v60\BART.ps1'
 foreach($case in @(@('WideIntended','fictional_wide'),@('LongIntended','fictional_long'),@('LongActual','fictional_actual'))){
  $source=Join-Path $tmp ('configs\examples\'+$case[1]);Copy-Item -LiteralPath (Join-Path $repo ('configs\examples\'+$case[1])) -Destination $source -Recurse
  $before=@(Get-ChildItem -LiteralPath $source -File|Sort-Object Name|Get-FileHash|ForEach-Object {$_.Hash})
  $name='Study_'+$case[0];$input="study_data/fictional O'Brien.csv"
  $null=Child @('-Action','NewConfig','-RunName',$name,'-Template',$case[0],'-DataPath',$input)
  $profile=Join-Path $tmp ('study_configs\'+$name)
  foreach($file in @(Get-ChildItem -LiteralPath $source -File)){
   $copy=Join-Path $profile $file.Name
   if($file.Name -eq 'experiment.yml'){
    $expected=[IO.File]::ReadAllText($file.FullName) -replace '(?m)^  path:[^\r\n]*',"  path: 'study_data/fictional O''Brien.csv'"
    Assert ([IO.File]::ReadAllText($copy) -ceq $expected) 'Unexpected experiment change'
   }else{Assert ((Get-FileHash -LiteralPath $copy).Hash -eq (Get-FileHash -LiteralPath $file.FullName).Hash) 'Unexpected template change'}
  }
  $null=Child @('-Action','NewConfig','-RunName',$name,'-Template',$case[0]) 1
  $after=@(Get-ChildItem -LiteralPath $source -File|Sort-Object Name|Get-FileHash|ForEach-Object {$_.Hash});Assert (@(Compare-Object $before $after).Count -eq 0) 'Template modified'
 }
 $null=Child @('-Action','NewConfig','-RunName','MissingTemplate') 1
 $null=Child @('-Action','NewConfig','-RunName','..\escape','-Template','LongActual') 1
 $null=Child @('-Action','NewConfig','-RunName','DefaultPath','-Template','LongActual')
 Assert ([IO.File]::ReadAllText((Join-Path $tmp 'study_configs\DefaultPath\experiment.yml')) -match "(?m)^  path: 'study_data/DefaultPath.csv'\r?$") 'Default path is not study-specific'
 Write-Host 'NAMED CONFIG COPY TESTS PASS'
 $pub=Join-Path $tmp 'outputs\_results\Fictional_Run\R_Example'
 foreach($sub in @('01_Results','02_Figures\Manuscript','02_Figures\Poster','04_Verification')){New-Item -ItemType Directory -Path (Join-Path $pub $sub) -Force|Out-Null}
 Set-Content -LiteralPath (Join-Path (Split-Path -Parent $pub) 'LATEST.txt') -Value $pub
 foreach($pair in @(@('Root',''),@('Tables','01_Results'),@('Figures','02_Figures'),@('Manuscript','02_Figures\Manuscript'),@('Poster','02_Figures\Poster'),@('Verification','04_Verification'))){
  $expected=if($pair[1]){Join-Path $pub $pair[1]}else{$pub}
  $lines=@(Child @('-Action','Open','-RunName','Fictional_Run','-ResultSection',$pair[0],'-NoOpen'))
  Assert (@($lines|Where-Object {$_ -ceq ('RESULTS FOLDER: '+$expected)}).Count -eq 1) 'Wrong results section'
 }
 $null=Child @('-Action','Open','-RunName','Fictional_Run','-ResultSection','ExploratoryFigures','-NoOpen') 1
 Set-Content -LiteralPath (Join-Path (Split-Path -Parent $pub) 'LATEST.txt') -Value $tmp
 $null=Child @('-Action','Open','-RunName','Fictional_Run','-NoOpen') 1
 Write-Host 'RESULTS SECTION NAVIGATION TESTS PASS'
}finally{if(Test-Path -LiteralPath $tmp){Remove-Item -LiteralPath $tmp -Recurse -Force}}
