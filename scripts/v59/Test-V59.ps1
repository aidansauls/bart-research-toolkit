# No R needed: tests publisher contract and source isolation using fake fixture files.
[CmdletBinding()]
param([Parameter(Mandatory=$true)][string]$PublisherPath)
$ErrorActionPreference='Stop'
function Assert([bool]$yes,[string]$why){if(-not $yes){throw ('V59 TEST FAILED: '+$why)}}
$root=Join-Path $env:TEMP ('BART_v59_Test_'+[guid]::NewGuid().ToString('N'))
function MakeCsv([string]$file,[object[]]$rows){
 New-Item -ItemType Directory -Path (Split-Path -Parent $file) -Force|Out-Null
 $rows|Export-Csv -LiteralPath $file -NoTypeInformation -Encoding UTF8
}
function File([string]$rel,[string]$content){
 $path=Join-Path $source $rel
 New-Item -ItemType Directory -Path (Split-Path -Parent $path) -Force|Out-Null
 Set-Content -LiteralPath $path -Value $content -Encoding UTF8
}
try{
 $source=Join-Path $root 'enhanced';New-Item -ItemType Directory -Path $source -Force|Out-Null
 $outcomes=1..5|ForEach-Object {[pscustomobject]@{outcome=('Outcome '+$_);n=12;p_two_sided='0.5'}}
 MakeCsv (Join-Path $source '02_Results\Primary_Outcome_Tests.csv') $outcomes
 MakeCsv (Join-Path $source '02_Results\Sensitivity_Outcome_Tests.csv') $outcomes
 MakeCsv (Join-Path $source '99_Build_Info\BUILD_VALIDATION.csv') @([pscustomobject]@{validation='PASS';is_synthetic_demo='True';primary_n=12;sensitivity_n=14;figure_count=44})
 $figures=New-Object System.Collections.Generic.List[object]
 foreach($cohort in @('Excluded','Included','Overlay')){
  foreach($type in @('Primary','Secondary')){
   foreach($style in @('Advanced','Bar')){
    $file=('01_Figures/'+$type+'/'+$cohort+'/'+$type+'_'+$cohort+'_'+$style+'.png')
    $path=Join-Path $source ($file.Replace('/','\'))
    New-Item -ItemType Directory -Path (Split-Path -Parent $path) -Force|Out-Null
    [IO.File]::WriteAllBytes($path,(New-Object byte[] 2048))
    $figures.Add([pscustomobject]@{figure_id=$type+'_'+$cohort+'_'+$style;relative_to_build_root=$file})
   }
  }
 }
 foreach($cohort in @('Excluded','Included','Overlay')){
  foreach($style in @('Advanced','Bar')){
   foreach($variant in @('earnings','explosions','actual_pumps','intended_sd','1x4')){
    $group=if($variant -eq '1x4'){'Other_Unselected/Secondary'}else{'Secondary'}
    $file=('01_Figures/'+$group+'/'+$cohort+'/Secondary_'+$cohort+'_'+$style+'_'+$variant+'.png')
    $path=Join-Path $source ($file.Replace('/','\'))
    New-Item -ItemType Directory -Path (Split-Path -Parent $path) -Force|Out-Null
    [IO.File]::WriteAllBytes($path,(New-Object byte[] 2048))
    $figures.Add([pscustomobject]@{figure_id='Secondary_'+$cohort+'_'+$style+'_'+$variant;relative_to_build_root=$file})
   }
  }
 }
 foreach($preset in @('Manuscript','Poster')){
  $file=('01_Figures/'+$preset+'/Primary/Example.png');$path=Join-Path $source ($file.Replace('/','\'))
  New-Item -ItemType Directory -Path (Split-Path -Parent $path) -Force|Out-Null
  [IO.File]::WriteAllBytes($path,(New-Object byte[] 2048))
  $figures.Add([pscustomobject]@{figure_id=$preset+'_fixture';relative_to_build_root=$file})
 }
 MakeCsv (Join-Path $source '01_Figures\Figure_Index.csv') ($figures.ToArray())
 MakeCsv (Join-Path $source '04_Demographics\00_Subgroup_Paired_Results.csv') @([pscustomobject]@{predictor='gender';category='A';n=8;gray_mean=30;red_mean=27;p_two_sided='.4'})
 File '07_Verification\Native_vs_Recomputed.csv' "kind,check`nscore,ok"
 $origin=(Get-FileHash -LiteralPath (Join-Path $source '02_Results\Primary_Outcome_Tests.csv') -Algorithm SHA256).Hash
 $args=@('-NoProfile','-ExecutionPolicy','Bypass','-File',$PublisherPath,'-RepositoryRoot',$root,'-OutputRoot',(Join-Path $root 'results'),'-RunName','SYNTHETIC_COMPLETE_DEMO','-SourceFolder',$source,'-Mode','Enhanced','-Synthetic')
 & powershell.exe @args
 Assert ($LASTEXITCODE -eq 0) 'Enhanced fixture publisher failed'
 $latest=Join-Path $root 'results\SYNTHETIC_COMPLETE_DEMO\LATEST.txt'
 Assert (Test-Path -LiteralPath $latest -PathType Leaf) 'Missing latest pointer'
 $final=(Get-Content -LiteralPath $latest -Raw).Trim()
 Assert (Test-Path -LiteralPath (Join-Path $final 'START_HERE.txt') -PathType Leaf) 'Missing text front page'
 Assert (-not(Test-Path -LiteralPath (Join-Path $final '00_READ_THIS_FIRST.html'))) 'HTML still dominant'
 Assert (@(Get-ChildItem -LiteralPath (Join-Path $final '02_Figures') -Filter '*.png' -Recurse -File).Count -eq 44) 'Wrong number of figures'
 Assert (Test-Path -LiteralPath (Join-Path $final '01_Results\02_Demographics\Subgroup_Means_SDs_Pvalues.csv')) 'No subgroup stats'
 Assert (Test-Path -LiteralPath (Join-Path $final '99_Technical\Underlying_Complete_Report.zip')) 'No preservation archive'
 Assert ((Get-FileHash -LiteralPath (Join-Path $source '02_Results\Primary_Outcome_Tests.csv') -Algorithm SHA256).Hash -eq $origin) 'Source data changed'
 $index=@(Import-Csv -LiteralPath (Join-Path $final '00_FILE_INDEX.csv'))
 Assert ($index.Count -ge 20) 'Inadequate file index'
 foreach($entry in $index){Assert (Test-Path -LiteralPath (Join-Path $final $entry.file) -PathType Leaf) ('Broken index path '+$entry.file)}
 # No fabricated 12-figure promise for an unrelated, generic dataset.
 $generic=Join-Path $root 'generic';New-Item -ItemType Directory -Path $generic -Force|Out-Null
 $source=$generic
 File '00_RESULTS\Main_Results.csv' "outcome,p_value`nscore,0.07"
 File 'data\Processed_General.csv' "id,score`n1,3"
 & powershell.exe -NoProfile -ExecutionPolicy Bypass -File $PublisherPath -RepositoryRoot $root -OutputRoot (Join-Path $root 'results') -RunName 'GENERIC_TEST' -SourceFolder $generic -Mode Generic
 Assert ($LASTEXITCODE -eq 0) 'Generic fixture publisher failed'
 $gLatest=(Get-Content -LiteralPath (Join-Path $root 'results\GENERIC_TEST\LATEST.txt') -Raw).Trim()
 Assert (Test-Path -LiteralPath (Join-Path $gLatest '01_Results\READ_ME_GENERIC.txt')) 'Generic limitations not documented'
 Assert (-not(Test-Path -LiteralPath (Join-Path $gLatest '02_Figures\Primary'))) 'Fabricated manuscript figures'
 # Default publication path must be inside outputs (not repository root results/).
 & powershell.exe -NoProfile -ExecutionPolicy Bypass -File $PublisherPath -RepositoryRoot $root -RunName 'GENERIC_DEFAULT' -SourceFolder $generic -Mode Generic
 Assert ($LASTEXITCODE -eq 0) 'Default outputs/_results publisher failed'
 Assert (Test-Path -LiteralPath (Join-Path $root 'outputs\_results\GENERIC_DEFAULT\LATEST.txt')) 'Default publication incorrectly located outside outputs/'
 Write-Host 'V59 PUBLISHER TEST PASS: 44 enhanced figures, schema, index, source immutability, generic fallback.'
}finally{
 if(Test-Path -LiteralPath $root){Remove-Item -LiteralPath $root -Recurse -Force -ErrorAction SilentlyContinue}
}
