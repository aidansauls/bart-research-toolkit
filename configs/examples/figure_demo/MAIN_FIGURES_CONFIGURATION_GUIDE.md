# Main figures

The fictional example selects 12 paired-cohort figure variants. Change `selected`, `render`, `cohort_labels`, `y_axis`, `ci_method`, `ci_level`, sizes and names to suit a separately configured study. These settings control figures only, not approval or scoring. Explicitly pass the intended private config directory for research reports.

## Manuscript presentation

`main_figures.appearance` controls `x_axis_label` (default `Condition`), `font_size` (17 pt), `bar_width` (0.76 on a one-unit category spacing), and `gridlines` (false). The same settings apply to standalone and complete-suite manuscript figures. Set `x_axis_label` to the name of the manipulated factor.

Bar charts use only the displayed cohort mean and CI endpoints, including both cohorts for overlays. The upper bound is the next configured tick strictly above the largest positive displayed endpoint (zero is retained for all-negative charts); the lower bound includes zero and any negative intervals. Advanced plots retain the full observed distribution range and the existing `primary_axis` option. `Figure_Settings.csv` records bounds for each cohort and overlay. Neither confidence intervals nor statistical calculations change.

`render_only_selected: true` is an optional figure-only mode; the default remains false, generating other enabled figures in `Other_Figures`. For an isolated four-figure manuscript rerender, use a new output directory.
