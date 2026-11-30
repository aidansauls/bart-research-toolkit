# Factorial analysis (v64)

Use the existing `BART.bat -Action Factorial` to run the synthetic 2 x 2 mixed-design demonstration. Menu option 12 does the same. No additional launcher or packages. Results are in `outputs/Factorial_Analysis` and the output folder opens unless `-NoOpen` is specified.

## Examples and custom data

Eight profiles in `configs/examples/statistical_expansion/` cover 1 x 2 paired and independent, 2 x 2 and 3 x 3 fully between, fully within and mixed designs. For example:

```powershell
.\BART.bat -Action Factorial -ConfigPath .\configs\examples\statistical_expansion\factorial_3x3_mixed.yml
```

With no data path this explicitly generates a hypothetical synthetic participant-cell data set using a fixed seed. With custom data, supply both the CSV and YAML:

```powershell
.\BART.bat -Action Factorial -DataPath .\my_verified_cell_summaries.csv -ConfigPath .\my_factorial.yml
```

Custom input defaults to descriptive mode. If you have checked source, scoring, missingness, and analysis plan and want exploratory/provisional inference, add `-Provisional`. This does NOT certify an approved run or automatically perform review. The existing BART raw preprocessing and approval workflow is unaffected; v64 takes verified participant-cell aggregates, not raw trial data. Do not supply a CSV containing one row per balloon. Choose the estimand and aggregate by participant and cell first (e.g., mean intended pumps, not sum unless that is the intended estimand). Use one outcome per profile; use a separately justified multiplicity policy across profiles/outcomes. IDs and factor labels are read as strings, and leading zeros are retained.

Example CSV for a mixed design (only two participants here to illustrate layout; too small for inference):

```csv
participant_id,color,reward,mean_intended_pumps
001,gray,low,40
001,gray,high,43
002,red,low,34
002,red,high,39
```

The factor `color` is between participants, `reward` is within participants. No participant may have conflicting between-factor assignments. Each participant must have exactly one row for each observed within-cell; incomplete rows or missing numeric outcomes are counted, and participants lacking any required within-cell are excluded from all models for this outcome, not from other reports. Duplicate participant/cell records, unknown levels and unrecognized numeric text cause a failure. Factor names must be distinct simple names; levels must be explicit strings. Supports one to three factors with two to four levels and at most 36 cells. More complex or incomplete-case models are not implemented here.

Configuration defines factors, levels and type (within or between), ID/outcome column, confidence, minimum complete N per between cell, corrections, planned contrasts, and figure switch. Copy the closest example. A contrast can assign named weights to every level of a factor; omitted factors average equally. For example `color: {gray: -1, red: 1}` is red minus gray. Multiplying this by `reward: {low: -1, high: 1}` gives the difference of differences. Three-level endpoints can use zero weight for the middle level. Weights sum to zero for contrast factors, one for averaging factors. Every planned contrast has an explicit family. Omnibus effects are a separate family; all planned tests (including nonestimable) count for adjustment. No automatic test selection by p-value.

## What to read

- `00_READ_FIRST.txt`: method, sample coverage and limitations.
- `00_Complete_Case_Audit.csv`: assigned and complete N for each between cell.
- `01_Cell_Summaries.csv`: cell observed counts, complete-case mean, SD and pointwise mean CI.
- `02_Omnibus_Effects.csv`: all factorial main and interaction hypotheses, Pillai trace, F, dfs, upper-tail p and adjustments, partial eta squared only for scalar responses.
- `03_Planned_Contrasts.csv`: raw contrast estimates, separate-variance SE, CIs, t, Satterthwaite df, p and adjustments, applicable dz or d and small-sample g.
- `Cell_Means.png`: cell means and pointwise CIs (not contrast intervals).
- `Effective_Factorial_Config.yml`, `RUN_LOG.txt`, `SOURCE_RECEIPT.txt` (custom input) or `Synthetic_Input.csv` (demo).

Omnibus effects use equally weighted cell marginal hypotheses in a complete-case multivariate linear model. Participants are independent; within factors are transformed into multivariate contrast scores. The pooled covariance assumption across between cells matters; this is NOT a heteroskedastic omnibus procedure. Pillai's F uses the standard approximation, reducing to an ordinary exact F under the relevant univariate/one-hypothesis normal model. No sphericity assumption is needed, but sufficient residual rank and complete observations are necessary. This approach can lose efficiency or be biased with missing observations. The planned contrasts use participant-level weighted scores and separate between-cell variances; scalar Welch-Satterthwaite p values and pooled omnibus tests need not coincide. No denominator df approximation for mixed-effects models is implied. Standardized effects for arbitrary multi-group contrasts and their CIs are deliberately not manufactured. Missing or undefined estimates are NA with status. Tests do not establish absence of bias or measurement validity.

## Validation and future work

`BART.bat -Action TestStats -NoOpen` includes reference and eight synthetic design CLI tests, including unequal cell sizes, rank failures, missing records and custom input substitution. Full strict smoke also exercises the unchanged normal research reports and clean public extraction. v64 does not implement raw-trial generalized factorial scoring, maximum likelihood for missing repeated measures, model-based Tukey/Dunnett/Games-Howell, factorial prospective power, Bayesian hierarchical models, or SEM. These remain subsequent phases. The existing report's inference gate and main figures are unchanged.
