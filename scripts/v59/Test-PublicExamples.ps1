# Public synthetic INPUT tests, not the specialized complete-report demo.
# All artifacts (including temporary synthetic-only preflight profiles) live under outputs/.
[CmdletBinding()]
param(
 [Parameter(Mandatory=$true)][string]$RepositoryRoot,
 [Parameter(Mandatory=$true)][string]$RscriptPath,
 [switch]$OpenFolder
)
$ErrorActionPreference='Stop'
$repo=(Resolve-Path -LiteralPath $RepositoryRoot).ProviderPath
if(-not(Test-Path -LiteralPath $RscriptPath -PathType Leaf)){throw ('Rscript not found: '+$RscriptPath)}
$runner=Join-Path $repo 'run_pipeline.R'
if(-not(Test-Path -LiteralPath $runner -PathType Leaf)){throw 'Core R runner missing'}
$testRoot=Join-Path $repo ('outputs\_example_tests\E_'+(Get-Date -Format 'yyyyMMdd_HHmmss_fff'))
$profiles=Join-Path $testRoot 'profiles'
New-Item -ItemType Directory -Path $profiles -Force|Out-Null
$cases=@(
 [pscustomobject]@{name='Wide_Paired_Intended';profile='fictional_wide';data='fictional_wide.csv';participants=14;rows=14},
 [pscustomobject]@{name='Long_Independent_Intended';profile='fictional_long';data='fictional_long.csv';participants=20;rows=140},
 [pscustomobject]@{name='Long_Independent_Actual';profile='fictional_actual';data='fictional_actual.csv';participants=22;rows=176}
)
$receipt=New-Object System.Collections.Generic.List[object]
$passed=$false
Push-Location $repo
try{
 Write-Host 'PUBLIC SYNTHETIC RAW-INPUT TESTS (THREE DISTINCT DESIGNS)'
 Write-Host ('Test receipt folder: '+$testRoot)
 foreach($case in $cases){
  $input=Join-Path $repo ('example_data\'+$case.data)
  $template=Join-Path $repo ('configs\examples\'+$case.profile)
  $profile=Join-Path $profiles $case.profile
  if(-not(Test-Path -LiteralPath $input -PathType Leaf)){throw ('Missing synthetic file: '+$input)}
  if(-not(Test-Path -LiteralPath $template -PathType Container)){throw ('Missing public config: '+$template)}
  $raw=@(Import-Csv -LiteralPath $input)
  if($raw.Count -ne $case.rows){throw ('Source row count mismatch for '+$case.data)}
  New-Item -ItemType Directory -Path $profile -Force|Out-Null
  Get-ChildItem -LiteralPath $template -File | Copy-Item -Destination $profile -Force
  $processing=Join-Path $profile 'processing.yml'
  $processingText=[IO.File]::ReadAllText($processing)
  if($processingText -notmatch '(?m)^output_directory: outputs\s*$'){throw 'Unexpected example output root'}
  $isolatedRoot=(Join-Path $testRoot 'results').Replace('\','/')
  $processingText=[regex]::Replace($processingText,'(?m)^output_directory: outputs[ \t]*$',('output_directory: "'+$isolatedRoot+'"'))
  [IO.File]::WriteAllText($processing,$processingText,([System.Text.UTF8Encoding]::new($false)))
  $preflight=Join-Path $profile 'preflight.yml' 
  if(-not(Test-Path -LiteralPath $preflight)){throw ('Example profile has no preflight.yml: '+$case.profile)}
  $before=[IO.File]::ReadAllText($preflight)
  if($before -match '(?m)^allow_automatic:\s*(true|false)\s*(?:#.*)?$'){
   $after=[regex]::Replace($before,'(?m)^allow_automatic:\s*(true|false)\s*(?:#.*)?$','allow_automatic: true # synthetic test profile ONLY')
  }else{throw ('Cannot identify preflight automatic approval flag: '+$preflight)}
  [IO.File]::WriteAllText($preflight,$after,([System.Text.UTF8Encoding]::new($false)))
  Write-Host '';Write-Host ('TEST '+$case.name+' | '+$case.participants+' fictional participants')
  Write-Host ('Input: '+$case.data+' | Config copy under outputs/_example_tests (original stays interactive)')
  & $RscriptPath --vanilla $runner ('--profile='+$profile) ('--input='+$input) '--mode=all' '--review=automatic' | Out-Host
  if($LASTEXITCODE -ne 0){throw ('R pipeline failed for '+$case.name+' (exit '+$LASTEXITCODE+')')}
  $stem=[IO.Path]::GetFileNameWithoutExtension($input)
  $out=Join-Path $testRoot ('results\'+$stem)
  $processed=Join-Path $out ('data\Processed_'+$stem+'.csv')
  $source=Join-Path $out ('data\Original_'+$stem+'.csv')
  if(-not(Test-Path -LiteralPath $processed -PathType Leaf)){throw ('Processed output missing: '+$processed)}
  if(-not(Test-Path -LiteralPath $source -PathType Leaf)){throw ('Original data record missing: '+$source)}
  if(-not(Test-Path -LiteralPath (Join-Path $out '00_RESULTS') -PathType Container)){throw ('Results folder missing: '+$out)}
  $d=@(Import-Csv -LiteralPath $processed)
  $n=@($d | Select-Object -ExpandProperty participant_number -Unique).Count
  if($n -ne $case.participants -or $d.Count -ne $case.participants){throw ('Participant count mismatch after processing '+$case.name+': '+$n)}
  $receipt.Add([pscustomobject]@{example=$case.name;status='PASS';input=$case.data;source_rows=$raw.Count;participants=$n;output_relative=($out.Substring($repo.Length+1).Replace('\','/'));input_sha256=(Get-FileHash -LiteralPath $input -Algorithm SHA256).Hash.ToLowerInvariant()})
  Write-Host ('PASS: '+$case.name+'; '+$n+' participants; '+$out)
 }
 $receipt | Export-Csv -LiteralPath (Join-Path $testRoot 'EXAMPLE_TEST_RESULTS.csv') -NoTypeInformation -Encoding UTF8
 Set-Content -LiteralPath (Join-Path $testRoot 'READ_ME.txt') -Encoding UTF8 -Value @(
  'This is a SYNTHETIC raw-input integration test, not research inference.',
  'All three tests used generated fictional participant data.',
  'Automatic preflight is enabled ONLY in the copied test profiles inside this folder.',
  'Consult the results subfolder of this test receipt for generated core-engine reports.',
  'The specialized enhanced figure demo is a separate command: BART.bat -Action Example.'
 )
 $passed=$true
 Write-Host '';Write-Host 'ALL THREE PUBLIC SYNTHETIC RAW-INPUT TESTS PASSED.'
 Write-Host ('Receipt: '+(Join-Path $testRoot 'EXAMPLE_TEST_RESULTS.csv'))
 if($OpenFolder){Start-Process -FilePath 'explorer.exe' -ArgumentList ('"'+$testRoot+'"')}
}catch{
 $why=$_.Exception.Message
 Set-Content -LiteralPath (Join-Path $testRoot 'FAILED.txt') -Value $why -Encoding UTF8
 Write-Host ('PUBLIC EXAMPLE TEST STOPPED: '+$why) -ForegroundColor Red
 throw
}finally{Pop-Location}
