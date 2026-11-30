# PowerShell 5.1 compatible. Starter-profile wizard, NOT an arbitrary-task code generator.
$ErrorActionPreference = 'Stop'
$repo = (Resolve-Path (Join-Path $PSScriptRoot '..')).Path
Set-Location $repo

function Ask-Default([string]$label,[string]$fallback) {
  $answer = Read-Host "$label [$fallback]"
  if ([string]::IsNullOrWhiteSpace($answer)) { return $fallback }
  return $answer.Trim()
}
function Quote-Yaml([string]$s) {
  return "'" + ($s -replace "'", "''") + "'"
}
function Replace-Config-Line([string]$path,[string]$pattern,[string]$replacement) {
  $text = [System.IO.File]::ReadAllText($path)
  if (-not [regex]::IsMatch($text,$pattern)) { throw "Config key not found: $pattern in $path" }
  $text = [regex]::Replace($text,$pattern,[System.Text.RegularExpressions.MatchEvaluator]{param($m) $replacement})
  [System.IO.File]::WriteAllText($path,$text,(New-Object System.Text.UTF8Encoding($false)))
}

Write-Host ''
Write-Host 'Copy a validated example configuration and change a few study settings.'
Write-Host 'This does NOT generate PsyToolkit scripts or guess your data-column mapping.'
Write-Host ''
$name = Ask-Default 'New profile name (letters/numbers/underscore/hyphen)' 'My_BART_Study'
if ($name -notmatch '^[A-Za-z][A-Za-z0-9_-]{1,39}$') {
  throw 'Profile name must be 2-40 safe characters, starting with a letter.'
}
$destination = Join-Path $repo (Join-Path 'study_configs' $name)
if (Test-Path -LiteralPath $destination) { throw "Profile already exists; refusing to overwrite: $destination" }

Write-Host ''
Write-Host 'Choose a starting point:'
Write-Host '  1 = Wide export, intended pumps, steady/variable within-person (9 each)'
Write-Host '  2 = Long-form file, intended pumps, threshold column'
Write-Host '  3 = Long-form file, actual pumps, threshold column'
$choice = Ask-Default 'Template (1/2/3)' '1'
$sourceName = switch ($choice) {
 '1' { 'fictional_wide' }
 '2' { 'fictional_long' }
 '3' { 'fictional_actual' }
 default { throw 'Choose 1, 2 or 3.' }
}
$source = Join-Path $repo (Join-Path 'configs\examples' $sourceName)
if (-not (Test-Path $source)) {throw "Missing template $source"}
$trialDefault = switch ($choice) { '1' { 9 }; '2' { 7 }; '3' { 8 } }
$trialText = Ask-Default 'Balloon trials PER condition' ([string]$trialDefault)
$trialCount = 0
if (-not [int]::TryParse($trialText, [ref]$trialCount) -or $trialCount -lt 1 -or $trialCount -gt 1000) {
  throw 'Trial count must be a whole number between 1 and 1000.'
}
if ($choice -eq '1' -and $trialCount -ne $trialDefault) {
  throw 'The wide template assumes 9 trial columns and 9 fixed thresholds per condition. For another trial count, use the long-format template or manually rebuild the source mapping and thresholds.'
}

Write-Host ''
Write-Host 'Primary test direction: TWO-SIDED is the default for a new study.'
Write-Host '  two.sided = no preselected direction; less = configured treatment lower than control; greater = configured treatment higher.'
$direction = Ask-Default 'Primary test alternative (two.sided/less/greater)' 'two.sided'
if ($direction -notin @('two.sided','less','greater')) {throw 'Invalid test direction.'}

$sample = Ask-Default 'Sample status (testing/research)' 'testing'
if ($sample -notin @('testing','research')) {throw 'Choose testing or research.'}
$inputDefault = 'example_data/'+$sourceName+'.csv'
$inputPath = Ask-Default 'Input path (relative to repository; check actual column names later)' $inputDefault

Write-Host ''
Write-Host "Create profile: $destination"
Write-Host "Template: $sourceName | Primary: $direction | Status: $sample"
$confirmation = Read-Host 'Type CREATE to proceed (anything else cancels)'
if ($confirmation -cne 'CREATE') {Write-Host 'Cancelled, no files changed.';exit 0}

try {
  New-Item -ItemType Directory -Path (Split-Path -Parent $destination) -Force | Out-Null
  Copy-Item -LiteralPath $source -Destination $destination -Recurse -Force
  $analysis = Join-Path $destination 'analysis.yml'
  $experiment = Join-Path $destination 'experiment.yml'
  Replace-Config-Line $analysis '(?m)^primary_alternative:.*$' "primary_alternative: $direction"
  $present = [regex]::Escape('sample_status:')
  $analysisText = [System.IO.File]::ReadAllText($analysis)
  if ([regex]::IsMatch($analysisText,'(?m)^sample_status:')) {
    Replace-Config-Line $analysis '(?m)^sample_status:.*$' "sample_status: $sample"
  } else {
    $analysisText = "sample_status: $sample`n" + $analysisText
    [System.IO.File]::WriteAllText($analysis,$analysisText,(New-Object System.Text.UTF8Encoding($false)))
  }
  # Never enable formal inference automatically, including for research-labeled profiles.
  if ([regex]::IsMatch([System.IO.File]::ReadAllText($analysis),'(?m)^enable_inference:')) {
    Replace-Config-Line $analysis '(?m)^enable_inference:.*$' 'enable_inference: false'
  } else {
    $raw=[System.IO.File]::ReadAllText($analysis)
    [System.IO.File]::WriteAllText($analysis,"enable_inference: false`n"+$raw,(New-Object System.Text.UTF8Encoding($false)))
  }
  Replace-Config-Line $experiment '(?m)^  path:.*$' ('  path: ' + (Quote-Yaml $inputPath))
  Replace-Config-Line $experiment '(?m)^  trials_per_condition:.*$' ('  trials_per_condition: ' + $trialCount)
  $preflight = Join-Path $destination 'preflight.yml'
  if (Test-Path -LiteralPath $preflight) {
    Replace-Config-Line $preflight '(?m)^allow_automatic:.*$' 'allow_automatic: false'
  }
  $pfile = Join-Path $destination 'pvalue_display.yml'
  @'
# Show multiple tails of the SAME t statistic; only the configured alternative is confirmatory.
enabled: true
two_sided_first: true
show_one_sided: true
show_both_directions: true
'@ | Set-Content -LiteralPath $pfile -Encoding UTF8
  $readme = Join-Path $destination 'START_HERE.txt'
  @(
    "Profile: $name",
    "Based on template: $sourceName",
    "Input file: $inputPath",
    "Configured balloon trials per condition: $trialCount",
    "Registered primary test direction in analysis.yml: $direction",
    "Sample status: $sample; formal inference intentionally disabled until explicitly configured",
    '',
    'THIS IS A STARTER, NOT A VALIDATED CUSTOM TASK.',
    'CHECK experiment.yml: number of balloons, condition names, sequence mapping, thresholds, payout rules.',
    'CHECK survey.yml and processing.yml: actual variable names, eligibility, demographics, participant ID.',
    'CHECK analysis.yml: treatment/control direction, outcomes, tests, research/provisional inference gate.',
    'Optional researcher roster: create/update identity.yml; not required.',
    'Optional guided review: configure review_flow.yml explicitly for your study if needed.',
    'Run synthetic smoke tests before analyzing new real data. Do not copy private participant data to GitHub.'
  ) | Set-Content -LiteralPath $readme -Encoding UTF8
  Write-Host ''
  Write-Host "CREATED: $destination"
  Write-Host 'Open START_HERE.txt. Verify your data mappings and experiment design before running it.'
} catch {
  Write-Host "Wizard could not complete: $($_.Exception.Message)"
  if (Test-Path -LiteralPath $destination) {
    Remove-Item -LiteralPath $destination -Recurse -Force
    Write-Host 'Removed only the newly created incomplete profile.'
  }
  exit 1
}
