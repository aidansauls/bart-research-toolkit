# BART Research Toolkit

**v0.1.4 — named configuration copies and direct results navigation (Windows/R).**

A configuration-driven R toolkit for Balloon Analogue Risk Task (BART) data verification, scoring, analysis, reproducible reporting, prospective power and participant-cell factorial analysis. Supports PsyToolkit wide exports and generic long intended/actual formats. Bundled raw example data and the verification workbook are newly generated fictional data; no output from them constitutes research inference.

## Windows quick start

Use Windows PowerShell 5.1 and R (4.5.x is the baseline; other platforms are not yet validated). Install R separately, then from a fresh extracted source folder:

```powershell
.\BART.bat -Action Setup
.\BART.bat -Action Doctor -NoOpen
.\BART.bat -Action Smoke -PublicOnly -SkipRelease -NoOpen
```

Double-click `BART.bat` (or run `.\BART.bat -Action Menu`) for a numbered study workflow, or use the commands below. Use `BART.bat` for the normal workflow. The other root-level scripts are compatibility entry points, not setup steps. See [configuration and file locations](configs/README.md) and the [internal script map](scripts/README.md).

### Start your own study

Use a **separate extracted release**, outside Git. Run the fictional examples first. Create `study_data` in that installation and put your source export there. Use `NewConfig` to copy an example into `study_configs`; edit the new copy, not the example. Choose the template that matches the actual trial mechanics and columns. The wizard is a starter, not an automatic validator of experimental design.

```powershell
.\BART.bat -Action NewConfig
.\BART.bat -Action New -RunName MyStudy -DataPath .\study_data\my_export.csv -ConfigPath .\study_configs\MyStudy
.\BART.bat -Action Review -RunName MyStudy
.\BART.bat -Action Analyze -RunName MyStudy -CoreOnly
.\BART.bat -Action Open -RunName MyStudy
```

For a noninteractive starter copy, specify a name and a template. This writes only an editable configuration, never imports data or enables inference:

```powershell
.\BART.bat -Action NewConfig -RunName MyStudy -Template LongIntended -DataPath .\study_data\my_export.csv
```

Choose `WideIntended`, `LongIntended`, or `LongActual` to match your actual export. If `-DataPath` is omitted the placeholder is `study_data/MyStudy.csv`, not the fictional dataset. The interactive wizard remains available with no arguments. Follow the generated `START_HERE.txt`; actual column mappings and mechanics must be checked manually.

Open specific sections of the latest published run without searching through folders:

```powershell
.\BART.bat -Action Open -RunName MyStudy -ResultSection Manuscript
.\BART.bat -Action Open -RunName MyStudy -ResultSection Poster
.\BART.bat -Action Open -RunName MyStudy -ResultSection Tables -NoOpen
```

Sections: Root, Tables, Figures, Manuscript, Poster, ExploratoryFigures, Data, Verification, Technical. Missing sections stop with an explanation (for example, generic reports may not have poster figures). This is local navigation, not a new analysis or export.

Review and certify only correct decisions. `New` may already open review. `Analyze` already builds a report; use `Report` to regenerate one without scoring again. `-CoreOnly` suppresses separate trial/statistical appendices, not the core analysis or configured enhanced report. For compatible paired-summary enhanced reports, copy a separate editable template bundle and check all labels, predictors and outcome settings:

```powershell
.\BART.bat -Action NewReportConfig -RunName MyStudy_Report
.\BART.bat -Action Report -RunName MyStudy -CoreOnly -ReportConfigDir .\study_configs\MyStudy_Report
```

This bundle is not a general raw-factorial reporting template. For optional roster input, add `-RosterPath` to `New`. For direct results paths without opening Explorer use `Open -RunName MyStudy -NoOpen`. For figure-only regeneration from an approved paired run use `BART.bat -Action Figures -RunName MyStudy -ConfigPath <path-to-main_figures.yml>`; no statistical rerun is needed. Generic designs retain their supported generic outputs; the enhanced figure renderer is not a general arbitrary-factor renderer.

### Optional demonstrations and statistical tools

`Examples` runs the three raw adapters. `Example` builds the enhanced fictional paired report and trial dynamics. `Plan`, `Factorial`, and `TestStats` exercise power and participant-cell models. `Explore` requires a saved run or explicit trial input and name.

```powershell
.\BART.bat -Action Examples -NoOpen
.\BART.bat -Action Example -NoOpen
.\BART.bat -Action Plan -NoOpen
.\BART.bat -Action Factorial -NoOpen
.\BART.bat -Action TestStats -NoOpen
```

See [release and development workflow](docs/PUBLIC_RELEASE_GUIDE.md), [factorial guide](docs/V64_FACTORIAL_GUIDE.md), [statistical expansion](docs/V61_USAGE.md) and [fixture provenance](example_data/README.md). Enhanced reporting is limited to the supported paired-summary schema and explicit report configs. Generic raw designs have generic output. The factorial engine accepts verified participant-cell aggregates, not arbitrary raw factorial trials. Optional inference is gated by config and approval; no automatic scientific certification.

## Fictional demonstrations and independent reference checks

`python tools/independent_demo.py --output <new-folder> --rscript <Rscript-path>` generates three new fictional protocols and runs raw adapters with independent per-trial and participant scoring oracles. Use only in a clean source checkout. Omit `--rscript` for generation only. The standard `Examples` command now uses the new fictional profiles and CSVs, with outputs scoped to each test run. Configuration helpers use the fictional examples. A newly authored legacy-interface fixture (18 sessions, 17 trials per condition) is isolated under `tests/fixtures/compatibility_paired`. Independently authored review contracts live under `tests/fixtures/review_contract`. These are test-only profiles and do not prescribe a research design. Explicit raw input now requires an explicit profile. See [redesign guide](docs/INDEPENDENT_DEMO_REDESIGN.md).

## Presentation settings

The optional publication templates and generic canonical report defaults use independently selected colors, axis steps and panels. To reproduce prior research presentation, explicitly specify its original presentation policy in the private profile; defaults are not a reproducibility guarantee. Statistical settings and scoring are unaffected. The paired-summary renderer defaults to individual secondary figures, 2×2 grids and 1×4 rows for all three cohort views and both styles. New paired-report example profiles enable both manuscript (17 pt) and poster (26 pt) presentations, yielding 84 canonical PNGs when all layouts/styles are enabled. Older profiles without `presentations` keep their existing manuscript-only paths. Disable presentations and layouts independently in `main_figures.presentations` and `main_figures.secondary_layouts`; see the [figure configuration guide](configs/examples/figure_demo/MAIN_FIGURES_CONFIGURATION_GUIDE.md).

## Category review

Category suggestions are driven by explicit profile `category_review.yml` mappings. Unmapped responses retain their original category. Existing certified ledgers must not be edited to change historical decisions. For migration, document former effective mappings in a separate prospective profile and verify approved replay before applying source changes.

## Cite this software

If you use the toolkit to collect, process, score, analyze, visualize, or report research, please cite the software in any resulting publication, thesis, presentation, or research report. Specify the exact release or commit used, and cite the original BART literature separately when applicable. For modified versions, identify the upstream release and the modifications.

Suggested citation (current release):

> Sauls, A. BART Research Toolkit (Version 0.1.4) [Computer software]. GitHub. https://github.com/aidansauls/bart-research-toolkit/releases/tag/v0.1.4

Use GitHub’s **Cite this repository** control or [CITATION.cff](CITATION.cff) for citation metadata. The academic citation request is separate from the MIT license conditions. Do not imply that the author endorses a particular study or its conclusions.

## Validation and limitations

The initial software release is based on a locally validated Windows PowerShell 5.1 / R 4.5.2 runtime baseline, including public smoke, historical regression, independent trial arithmetic, and deep-path PNG delivery tests. The final source corrections passed affected regression and release-boundary tests. This is not independent scientific certification, and other platforms and arbitrary study protocols have not been comprehensively validated. Check the results against your own design and preserve exact configuration, software version, and approval provenance. Do not automatically overwrite an existing research installation; verify compatibility in isolation.

## License

[MIT](LICENSE). Copyright (c) 2026 Aidan Sauls. External dependencies are separately licensed; they are installed independently and not redistributed in this source archive.
