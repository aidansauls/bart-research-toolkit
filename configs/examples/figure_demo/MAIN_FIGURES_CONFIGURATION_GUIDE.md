# Main figures

The fictional example selects the 12 original paired-cohort figures and promotes 30 additional secondary variants. Change `selected`, `render`, `cohort_labels`, `y_axis`, `ci_method`, `ci_level`, sizes and names to suit a separately configured study. These settings control figures only, not approval or scoring. Explicitly pass the intended private config directory for research reports.

## Manuscript presentation

`main_figures.appearance` controls `x_axis_label` (default `Condition`), `font_size` (17 pt), `bar_width` (0.76 on a one-unit category spacing), and `gridlines` (false). The same settings apply to standalone and complete-suite manuscript figures. Set `x_axis_label` to the name of the manipulated factor.

Bar charts use only the displayed cohort mean and CI endpoints, including both cohorts for overlays. The upper bound is the next configured tick strictly above the largest positive displayed endpoint (zero is retained for all-negative charts); the lower bound includes zero and any negative intervals. Advanced plots retain the full observed distribution range and the existing `primary_axis` option. `Figure_Settings.csv` records bounds for each cohort and overlay. Neither confidence intervals nor statistical calculations change.

`render_only_selected: true` is an optional figure-only mode; the default remains false, generating other enabled figures in `Other_Figures`. For an isolated four-figure manuscript rerender, use a new output directory.

## Secondary output layouts

All three layouts default to enabled, including in older configurations. For each of the primary, expanded sensitivity and overlay cohorts, both advanced paired distribution and 95% CI bar styles generate four individual figures, a 2×2 grid and a 1×4 row. With all styles enabled this yields 42 canonical figures (6 primary and 36 secondary). Set any layout to `false` to omit it. Existing style switches still apply. Individual figures use `primary_size`; rows use `secondary_layouts.row_size` (default `[24, 6.5]` inches); grids use `secondary_size`. Individual figures are independently rendered, not cropped.

```yaml
main_figures:
  secondary_layouts:
    individual: true
    grid_2x2: true
    row_1x4: true
    row_size: [24, 6.5]
```

Selecting an original secondary family automatically selects its enabled variants; explicitly selecting a variant such as `secondary_bar_95ci_earnings` also works. The four suffixes are `earnings`, `explosions`, `actual_pumps`, `intended_sd`; row suffix is `1x4`. Use `render_only_selected: true` and select just a variant ID to render only that figure. Custom `names` may override default variant filenames. Indexes include layout and outcome; individual rows report the actual outcome difference, multi-outcome rows leave scalar differences blank (use Figure_Values_And_CIs.csv). No scoring, CI or cohort changes.

Panel headings are centered over the plotting area by default, with additional title and axis spacing. `appearance.panel_spacing_pt` (14, range 4–36) controls outer plot padding; `center_panel_titles` and `shared_panel_legend` default to `true`. A multi-panel figure uses one centered native legend when its panels have the same cohort/style legend; individual plots retain their own legends. Set the switches to `false` to left-align headings or repeat legends. The settings affect presentation only.

## Manuscript and poster presentations

New examples enable both. An older config without `presentations` continues to render manuscript-only at its original paths. Add this block to your own copied config to enable both, or disable either one. Base `appearance` settings apply to both; preset overrides apply only to the corresponding output. The poster preset defaults to larger text, bold axis labels/ticks, slightly thicker strokes and a wrapped legend; its statistical calculations are identical. DPI changes resolution, not the relative size of text.

```yaml
main_figures:
  appearance:
    x_axis_label: Condition
    font_size: 17
    bar_width: 0.76
    gridlines: false
  presentations:
    manuscript:
      enabled: true
    poster:
      enabled: true
      appearance:
        font_size: 26
        bold_axis_text: true
        stroke_scale: 1.25
        legend_font_size: 18
        legend_wrap_width: 18
```

Within each preset you may override `primary_size`, `secondary_size`, `row_size` (width, height in inches) or `dpi` as siblings of `appearance`. All presentation-specific appearance keys are optional. `font_size` is 8–48 pt; `stroke_scale` is 0.5–3; `legend_font_size` is 6–40 pt; `legend_wrap_width` is 10–60 characters. Enabling only one preset saves time/disk space. A config with neither enabled is rejected. Keep the same CI and axis settings for both. Very large fonts on a small canvas can crowd labels; inspect the finished figure at its intended insertion size.

Selected figures appear in `00_MAIN_FIGURES/Manuscript` and `00_MAIN_FIGURES/Poster`; the complete report has equivalent `01_Figures` folders, and the readable published results use `02_Figures`. Each has primary and secondary cohorts. `Figure_Index.csv` identifies the preset and base ID; poster IDs have the `poster__` prefix to remain unique. `Figure_Values_And_CIs.csv` remains a single common scientific table; `Figure_Settings.csv` records effective settings for each preset. The generic and exploratory diagnostic plot engines are separate; this preset feature applies to the canonical paired-summary library.
