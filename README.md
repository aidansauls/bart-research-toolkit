# BART Research Toolkit

**v0.1.0 — initial public software release (Windows/R).**

A configuration-driven R toolkit for Balloon Analogue Risk Task (BART) data verification, scoring, analysis, reproducible reporting, prospective power and participant-cell factorial analysis. Supports PsyToolkit wide exports and generic long intended/actual formats. Bundled raw example data and the verification workbook are newly generated fictional data; no output from them constitutes research inference.

## Windows quick start

Use Windows PowerShell 5.1 and R (4.5.x is the baseline; other platforms are not yet validated). Install R separately, then from a fresh extracted source folder:

```powershell
.\BART.bat -Action Setup
.\BART.bat -Action Doctor -NoOpen
.\BART.bat -Action Smoke -PublicOnly -SkipRelease -NoOpen
```

One user-facing launcher, `BART.bat`. `Examples` runs all three raw adapters; `Example` builds an enhanced fictional report and trial dynamics. `Plan`, `Factorial`, `TestStats` exercise prospective calculations and participant-cell models. `New -DataPath ... -ConfigPath ... -RunName ...` snapshots explicitly selected data/config; `Review`, `Analyze`, and `Report` use saved run names. `Explore` requires a saved run or explicit trial input and name. Keep private data/config and runs in a separate installation, not a Git checkout.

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

The optional publication templates and generic canonical report defaults use independently selected colors, axis steps and panels. To reproduce prior research presentation, explicitly specify its original presentation policy in the private profile; defaults are not a reproducibility guarantee. Statistical settings and scoring are unaffected.

## Category review

Category suggestions are driven by explicit profile `category_review.yml` mappings. Unmapped responses retain their original category. Existing certified ledgers must not be edited to change historical decisions. For migration, document former effective mappings in a separate prospective profile and verify approved replay before applying source changes.

## Cite this software

If you use the toolkit to collect, process, score, analyze, visualize, or report research, please cite the software in any resulting publication, thesis, presentation, or research report. Specify the exact release or commit used, and cite the original BART literature separately when applicable. For modified versions, identify the upstream release and the modifications.

Suggested citation (initial release):

> Sauls, A. BART Research Toolkit (Version 0.1.0) [Computer software]. GitHub. https://github.com/aidansauls/bart-research-toolkit/releases/tag/v0.1.0

Use GitHub’s **Cite this repository** control or [CITATION.cff](CITATION.cff) for citation metadata. The academic citation request is separate from the MIT license conditions. Do not imply that the author endorses a particular study or its conclusions.

## Validation and limitations

The initial software release is based on a locally validated Windows PowerShell 5.1 / R 4.5.2 runtime baseline, including public smoke, historical regression, independent trial arithmetic, and deep-path PNG delivery tests. The final source corrections passed affected regression and release-boundary tests. This is not independent scientific certification, and other platforms and arbitrary study protocols have not been comprehensively validated. Check the results against your own design and preserve exact configuration, software version, and approval provenance. Do not automatically overwrite an existing research installation; verify compatibility in isolation.

## License

[MIT](LICENSE). Copyright (c) 2026 Aidan Sauls. External dependencies are separately licensed; they are installed independently and not redistributed in this source archive.
