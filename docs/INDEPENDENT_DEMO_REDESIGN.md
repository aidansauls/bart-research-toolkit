# Independent demonstration redesign

The demonstration generator reads no existing profile, data, or workbook. It creates fresh profiles, inputs and trial-level arithmetic references in a new directory. It does not overwrite an existing directory.

| Profile | Participants | Trials per observed condition | Cap | Cents per successful pump | Primary |
|---|---:|---:|---:|---:|---|
| fictional_wide | 14 paired | 9 | 72 | 7 | Explosion rate |
| fictional_long | 20 independent | 7 | 56 | 3 | Explosion rate |
| fictional_actual | 22 independent | 8 | 64 | 9 | Earnings |

All three use steady/variable condition labels and A/B allocation, a comprehension gate, practice frequency and session time. The wide demo uses separate fictional fixed threshold arrays; long examples use a threshold column. No researcher assignment or color-recall policy is required. Testing mode suppresses inference. The release ships exact copies of the three validated fictional input CSVs and equivalent YAML profiles; only portable paths and the default automatic-review flag differ. The generator still writes disposable copies.

The optional runtime runner invokes all three raw pipelines and verifies the exported trial keys, thresholds, executed and intended pumps (absent in actual-only mode), burst, payout, period, exposure, participant means and structural missingness against independently generated references. It also checks cohort counts and the existence of reports and figures. It records per-case exit status. A generated-only receipt is not runtime acceptance.

The three raw demonstration pipelines and all 568 trial references passed local runtime validation. The optional survey layout supports omitted free-text fields.

Complete-report compatibility example: 21 fictional sessions, 17 base, 11 trials per arm, eight cents per successful pump, independent deterministic threshold/target/timing formulas. Red/Gray column names and the five paired-report outcome slots are legacy interface contracts, not a new generic report engine. The sensitivity cohort is `protocol_review`, selected independently. The original `color_recognition` path is still supported when that is the actual supplied cohort.

A separate fictional generator specifies a legacy-interface test contract (18 sessions, 17 trials per arm, 96 maximum pumps, 11 cents). It retains the Red/Gray adapter names and legacy age refusal compatibility intentionally, changes screening, recall, response-code, reporting and simulation settings, and moves review rules into test-only fixtures. Updated fixed arithmetic assertions preserve historical test coverage.
