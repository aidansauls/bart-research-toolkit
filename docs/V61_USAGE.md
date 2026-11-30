# v61 quick start

v61.1 is a cumulative overlay containing all v60 and v61 source files. It installs directly onto the v59.1.x workspace with the public example workflow installed, or onto a known v60/v61 installation. No separate v60 installation is required. All usual commands remain available. No extra top-level BAT.

- `BART.bat -Action TestStats -NoOpen`: statistical reference checks plus synthetic summary/config, prospective planning and within-factorial contrast CLI tests. Outputs under outputs/_smoke.
- `BART.bat -Action Plan`: hypothetical paired-study power grid, required N and minimum detectable effect; opens outputs/Study_Planning. To customize, copy configs/examples/statistical_expansion/power_plan.yml and use `-ConfigPath <file>`.
- `BART.bat -Action Stats -RunName <saved-run>`: compute supplementary tables from that run's processed report. If auto-discovery fails, supply `-DataPath <private report ZIP or 03_Processed directory>`. Explicitly supplied input is descriptive-only. Source must contain Primary_Participant_Summaries.csv, optionally named sensitivity summary files. A custom column mapping can be supplied with `-ConfigPath <file>`, or stored as statistical_expansion.yml in the saved run profile. The default mapping is the existing gray/red paired report schema, not a generic raw-data schema.
- `BART.bat -Action Report -RunName <saved-run>`: existing v60 report and trial dynamics, then new paired-report expansion. Other design schemas may require a custom mapping; do not infer support from the core report succeeding.
- `BART.bat -Action Smoke -StrictReal -RunName <saved-run> -DataPath <raw ZIP> -ConfigPath <study profile folder> -NoOpen`: existing full integration test plus v61 unit/workflow and actual processed-report checks. Raw study profile is distinct from the v61 mapping YAML. For public-only smoke use `-PublicOnly`.

Platform-independent R entry: `Rscript scripts/v61/Run.R --mode=plan --config=configs/examples/statistical_expansion/power_plan.yml --output=outputs/Study_Planning/MyPlan`.

Within-factorial planned contrasts: `Rscript scripts/v61/Run.R --mode=contrast --config=configs/examples/statistical_expansion/factorial_within.yml --input=<verified participant-cell CSV> --output=outputs/MyContrasts`. This consumes one participant-cell aggregate; it is not yet a raw-input factorial pipeline. Default is descriptive. `--status=provisional` is for synthetic testing or explicitly authorized exploratory use, not cohort approval.

BayesFactor is optional; enable `analysis.bayesian` in the paired mapping only if desired. It calculates a two-sided JZS BF10 if the package is installed and inference is enabled. The module does not install packages automatically.

Statistical reference tables use numeric NA for undefined/inapplicable results and a status/notes column. For paired tables, Cohen_d_av is the marginal-SD-standardized d, Cohen_dz is paired-difference-standardized. Independent groups use pooled d, g and Welch inference. Both cohort reports use their own correction family. All new output is supplementary, not a change to confirmatory results.

See V61_DEVELOPMENT_LOG.md for actual validation status and deferred functionality.

## v62 planning expansion

The same `BART.bat -Action Plan` now runs the original basic paired demonstration and a separate optional Extended_Planning suite. No additional launchers or R package dependencies. Copy `configs/examples/statistical_expansion/power_plan.yml` to a local private profile, edit its assumptions, and call `BART.bat -Action Plan -ConfigPath <your-yml>`. The config is snapshotted with the results. Use `extended_planning.enabled: false` to retain the original report alone, or omit the `planning` section to run only the extended scenarios. Delete individual example scenarios or whole sections you do not need. Do not use the fictional demonstration parameters as empirical estimates.

Extended planning sections:

- `power`: one_way_anova (balanced independent groups, Cohen f), chi_square (df and Cohen w), regression_f2 (tested and total predictors, incremental f2, conditional lambda=N*f2), pearson_correlation (Fisher-z approximation), one_proportion_exact (p0, p1, direction, equal-tail exact test), two_proportion_z (p1, p2, reference/treatment allocation ratio, approximate score-z).
- `precision`: one_sample_t, paired_t (sd of differences), one_sample_z (known population SD), independent_welch (two SDs and allocation ratio). Specify a desired confidence level and target_half_width in outcome units.
- `trial_count`: assumed between-participant difference SD, trial-difference noise SD, signed raw difference, n_grid and trial_grid. Independent trial noise only; this is not a full BART behavioral simulator.
- `welch_simulation`: two population SDs, signed nonzero raw_difference, allocation_ratio, replications, seed, n_grid. Each N runs null calibration and alternative power under independent normal sampling.

`n_grid` counts independent participants except balanced ANOVA (per group) and independent two-group designs (treatment group). The tables always include total N. `max_n` is the search limit in the same unit as n_grid. Power targets and loss fraction are optional; only the appropriate scenario fields are required. Each power scenario may specify alpha, alternative, and bonferroni_family. Omnibus F and chi-square tests use upper-tail rejection and require the default two.sided label (nondirectional hypothesis). Two-proportion normal approximations warn at small expected counts. No exact random-X regression, clustered proportions, generalized mixed model, or repeated-measures factorial power is claimed. The original basic planning MDE remains available; MDE inversion for the new test types is not implemented in v62.

`Extended_Planning/00_READ_ME.txt` defines the approximations and uncertainty. `01_Power_Grid.csv`, `02_Required_Sample_Size.csv`, `03_Precision_Grid.csv`, `04_Required_N_for_Precision.csv`, `05_Trial_Count_Sensitivity.csv`, `06_Welch_Monte_Carlo.csv`, and a multi-panel power plot are produced only for the relevant configured sections. Run `BART.bat -Action TestStats -NoOpen` for numerical tests and both old/new CLI scenarios. Full Smoke remains the release gate.


## v63 reader-facing evidence

Use the existing Report or Stats action. For the bundled paired report mapping, each cohort's Statistical_Expansion folder contains `00_READ_FIRST.txt`, the existing comparison tables with effect-size confidence intervals, `05_Paired_Diagnostics.csv`, `06_Summary_Integrity.csv` and the effective report config. The existing main results are unchanged. The checks evaluate participant summaries only; open the normal source verification for raw-data checks. N/A reasons distinguish absent fields, incomplete comparisons, undefined bootstrap effects and inference disabled. Set `quality_report.enabled: false` or omit the section to restore the earlier report schema. Configure check fields/expected counts/ranges for the actual design; do not copy red/gray assumptions into another task. `difference` and `sum` fields are [stored, treatment, reference], `equal_count_mean` adds [treatment_count, reference_count], `le` uses [smaller, larger], `expected` uses one field and value, and `range` one field with lower/upper. All comparisons use the specified absolute tolerance (default 1e-8). No exclusions are made. Bootstrap CIs are pointwise, approximate and conditional on the observed sample; sensitivity to small samples remains.
