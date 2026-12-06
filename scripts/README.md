# Internal scripts

Normal users should start at the root README and use `BART.bat`. Do not run every PowerShell file in this directory.

| Area | Role |
|---|---|
| Root `BART.bat` | Supported user-facing launcher (setup, examples, new configuration, study, review, analysis, report, figures) |
| Root `BART.ps1`, `RunStudy.ps1`, `RunFigures.ps1`, `RunCompleteOutput.ps1` | Existing compatibility entry points; keep paths intact until a tested migration |
| `scripts/v60/` | Main launcher, smoke and release orchestration, trial dynamics |
| `scripts/v59/` | Result delivery, publishing and release boundary checks |
| `scripts/v61/` | Statistical expansion, factorial and power |
| `scripts/runtime/` | Canonical shared R discovery, setup, execution, simulation, and regression helpers |
| `scripts/config/` | Named study starter and enhanced-report configuration copiers |
| Other `scripts/` | Compatibility forwarding entry points, raw config creation, rendering and workspace helpers |
| `R/` | Shared scientific engine |
| `complete_suite/` | Enhanced paired reporting and its own regression fixtures |
| `tests/`, `tools/` | Development-only tests and source validation |

Seven runtime implementations now live in `scripts/runtime/`. The former paths forward to the new implementations, including the dot-sourced R resolver. Historical internal names are preserved because saved launchers and private source updates refer to exact paths. A later tested directory migration can consolidate them into role-based folders and retain compatibility adapters. Do not manually move files or edit the source allowlist in a research installation.
