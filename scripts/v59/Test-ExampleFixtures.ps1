# Pure PowerShell checks: no R required. Protects known schema/counts and synthetic-only provenance.
[CmdletBinding()]
param([Parameter(Mandatory=$true)][string]$PayloadRoot)
$ErrorActionPreference='Stop'
function Assert([bool]$ok,[string]$message){if(-not $ok){throw ('EXAMPLE FIXTURE FAILED: '+$message)}}
$root=(Resolve-Path -LiteralPath $PayloadRoot).ProviderPath
$wide=Join-Path $root 'tests\fixtures\compatibility_paired\FICTIONAL_COMPATIBILITY.csv'
Assert (Test-Path -LiteralPath $wide -PathType Leaf) ('Missing '+$wide)
$w=@(Import-Csv -LiteralPath $wide)
Assert ($w.Count -eq 18) 'compatibility wide input must have 18 participants'
Assert (@($w|Select-Object -ExpandProperty participant_number -Unique).Count -eq 18) 'wide IDs must be unique'
foreach($r in $w){
 Assert ($r.screen_pass -ceq 'yes') 'wide eligibility invalid'
 Assert ($r.color_recognition -match '(?i)amber') 'wide color recall invalid'
 foreach($t in 1..17){
  $k1='G'+$t.ToString('00')+'_intended_pumps';$k2='R'+$t.ToString('00')+'_intended_pumps'
  Assert (($r.PSObject.Properties.Name -contains $k1) -and ($r.PSObject.Properties.Name -contains $k2)) 'Missing wide target columns'
  Assert ([int]$r.$k1 -ge 1 -and [int]$r.$k1 -le 96 -and [int]$r.$k2 -ge 1 -and [int]$r.$k2 -le 96) 'Invalid wide target'
 }
}
Assert (@($w|Where-Object {$_.driving_status -eq '9'}).Count -gt 0) 'Wide refusal coverage missing'
# The public source test fixture must never contain real participant IDs or paths.
foreach($r in $w){Assert ($r.participant -like 'FICTION-LEGACY-*') 'Wide synthetic ID marker missing'}
Write-Host 'FICTIONAL LEGACY INTERFACE FIXTURE PASS: 18x34.'

# Independently authored user-facing examples: exact identity, coverage and mechanics.
foreach($case in @(@{name='fictional_wide';n=14;k=9;cap=72;rate=7;wide=$true},@{name='fictional_long';n=20;k=7;cap=56;rate=3;wide=$false},@{name='fictional_actual';n=22;k=8;cap=64;rate=9;wide=$false})){
 $rows=@(Import-Csv -LiteralPath (Join-Path $root ('example_data/'+$case.name+'.csv')))
 $groups=@($rows|Group-Object session_key)
 Assert ($groups.Count -eq $case.n) ('Incorrect participant count: '+$case.name)
 foreach($g in $groups){
  Assert ($g.Name -like ('FICTION-'+$case.name+'-*')) 'Missing fictional identity marker'
  Assert (@($g.Group|Where-Object {$_.understood -cne 'pass' -or $_.allocation -cnotin @('A','B')}).Count -eq 0) 'Invalid comprehension/allocation'
  if($case.wide){
   Assert ($g.Count -eq 1) 'Duplicate wide participant'
   foreach($cond in @('steady','variable')){foreach($j in 1..$case.k){$col=$cond+'_choice_'+$j.ToString('00');$v=[int]$g.Group[0].$col;Assert ($v -ge 1 -and $v -le $case.cap) 'Wide target out of range'}}
  }else{
   Assert ($g.Count -eq $case.k -and @($g.Group|Select-Object -ExpandProperty round_index -Unique).Count -eq $case.k) 'Incomplete long participant'
   foreach($r in $g.Group){
    $arm=if($r.allocation -ceq 'A'){'steady'}else{'variable'}
    $v=[int]$r.response_count;$t=[int]$r.burst_at;$b=[int]$r.burst_flag;$reward=[int]$r.reward_minor
    Assert ($r.arm -ceq $arm -and [int]$r.visit_block -eq 1 -and [int]$r.round_index -ge 1 -and [int]$r.round_index -le $case.k) 'Invalid allocation or exposure'
    Assert ($v -ge 1 -and $v -le $case.cap -and $t -ge 1 -and $t -le $case.cap -and $b -eq [int]($v -ge $t)) 'Invalid mechanics'
    Assert ($reward -eq $(if($b){0}else{$v*$case.rate})) 'Invalid reward'
    if($case.name -eq 'fictional_actual'){Assert ($v -le $t) 'Actual pumps exceed breakpoint'}
   }
  }
 }
}
Write-Host 'INDEPENDENT RAW EXAMPLE FIXTURES PASS: 14 paired, 20 independent intended, 22 independent actual.'
