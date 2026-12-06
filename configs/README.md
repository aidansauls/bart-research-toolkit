# Configurations: copy, then customize

Keep `configs/examples/` pristine. In a separate extracted installation (not Git), run `BART.bat -Action NewConfig` or copy the whole matching example folder into `study_configs/MyStudy`. Do not copy a single YAML file in place of a full profile. Put actual data in `study_data/`, then pass its explicit path and your copied config directory to `BART.bat -Action New`. The saved run snapshots the input and configuration. For an already approved run, keep its signed files unchanged; use a new profile/run for scientific changes.

## Quick named copy

`BART.bat -Action NewConfig -RunName MyStudy -Template LongIntended -DataPath .\study_data\my_export.csv` copies the complete starter. Available templates are `WideIntended`, `LongIntended`, and `LongActual`. Omit `-DataPath` for a study-specific placeholder. The example directory remains untouched, existing names are rejected, and testing mode / disabled inference / disabled automatic approval are retained. Review the generated `START_HERE.txt`; the selected template is not validation of your actual experiment. The interactive wizard is still available without arguments.

## Required, optional, and advanced settings

1. Required: `experiment.yml`, `survey.yml`, `processing.yml`, `analysis.yml`, `figures_tables.yml`, and `preflight.yml`. Check the actual mappings, trial mechanics, analysis plan and review rules.
2. Optional: `identity.yml`, `methods.yml`, `reporting.yml` and `publication.yml`. Check whether the selected features suit the design. Keep all files in the copied profile even when a feature is disabled.
3. Advanced: separate enhanced paired-summary report settings, factorial/power examples, category review, and custom contrasts. Do not change a signed profile to revise an analysis.

## File map

| File or folder | Purpose |
|---|---|
| `experiment.yml` | Data columns, format, condition names/order, trial mechanics, thresholds, rewards |
| `survey.yml` | Demographic inputs and validation |
| `processing.yml`, `identity.yml` | Scoring/input and participant identity rules |
| `analysis.yml`, `methods.yml` | Outcomes, contrasts, sample status, inference and additional methods |
| `preflight.yml` | Review gates and exclusions |
| `reporting.yml`, `figures_tables.yml`, `publication.yml` | Generic analysis output, figures, tables, reports |
| `examples/figure_demo/main_figures.yml` | Enhanced paired-summary manuscript/poster figure settings |
| `examples/figure_demo/report_view.yml` | Enhanced readable report settings |
| `examples/association_demo/association_audit.yml` | Enhanced association/researcher audit settings |
| `examples/statistical_expansion/` | Factorial and power examples |

## Enhanced paired reports

The enhanced suite requires its supported paired-summary schema. Run `BART.bat -Action NewReportConfig -RunName MyStudy_Report` to copy the coherent complete-suite example bundle. Edit the copied settings to match your supported summary schema; use a **copy** of the report configs, including `main_figures.yml`, `report_view.yml`, and `association_audit.yml`. Pass `-ReportConfigDir .\study_configs\MyStudy_Report` to `Analyze` or `Report` (equivalent to the existing process-local `BART_REPORT_CONFIG_DIR` setting). Figure-only generation accepts `-ConfigPath` pointing to `main_figures.yml`. `main_figures.yml` controls visual presentation only. See [figure settings](examples/figure_demo/MAIN_FIGURES_CONFIGURATION_GUIDE.md).

Generic raw adapter examples deliberately keep their smaller smoke-test outputs and do not imply arbitrary designs support this enhanced renderer. Review actual output and scientific assumptions before enabling research inference. Private data and configs remain outside Git.
