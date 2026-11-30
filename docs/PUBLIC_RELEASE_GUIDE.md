# Source release and contribution workflow

Only develop in a separate source checkout, with fictional fixtures. Keep actual study inputs, configs, roster, approvals, reports, personal settings and all private development records outside Git. Never initialize a repository inside a research installation.

The authoritative `PUBLIC_SOURCE_PATHS.txt` lists exact approved paths. `PUBLIC_SOURCE_MANIFEST.csv` pins each approved file by SHA-256 and byte length (excluding itself). `.gitignore` defaults to excluding all files except the exact source inventory and manifest. `.gitattributes` disables automatic line-ending conversions to preserve reviewed hashes. This is a guard against accidents, not proof of privacy or a security sandbox. Never use `git add -f` or broaden the allowlist indiscriminately. Review changes manually, particularly fixtures, source strings and configuration examples. A changed approved path must be re-reviewed and its hash refreshed before the release gate passes.

Local developer workflow:

1. Review the diff and the source inventory. Regenerate the compatibility workbook/paired fixture with `tools/generate_fictional_fixtures.py` (Python 3 + openpyxl); regenerate the independent raw cases with `tools/independent_demo.py`, review changes and update hash pins if the workbook changed.
2. Run `python tools/verify_public_source.py --refresh` only after reviewing changed approved source. This refreshes hashes for the existing reviewed list, not new paths. Run without `--refresh` for a check.
3. Run `BART.bat -Action Smoke -PublicOnly -SkipRelease -NoOpen`. Run `BART.bat -Action Smoke -PublicOnly -NoOpen` to exercise release generation plus fresh extraction. The latter performs additional tests; do not run continuously for every change. No GitHub Actions workflows are bundled.
4. Inspect the smoke receipts under `outputs/_smoke`, confirm no failed or unexpected skipped public checks, and inspect the archive independently. Private input substitution and approved replay must be tested locally, separately. Never publish private smoke receipts.
5. Only when rights and tests are approved, create a fresh repository named `bart-research-toolkit`; commit only the reviewed source archive contents. Start with a private source-only repository if desired, then make it public after approval. Tag `v0.1.0` only for the accepted commit.

For private installations: use explicit paths for study configuration, report configuration and statistical report mapping. `BART_PRIVATE_PROFILE`, `BART_REPORT_CONFIG_DIR`, `BART_STATISTICAL_CONFIG`, and `BART_REQUIRE_TRIAL_DYNAMICS` can be set in a local shell. These are not tracked config values. Do not copy fictional examples over a study profile or modify an approved run's snapshot. The private sync workflow must compare expected installed hashes, back up source, and validate on a staged source tree before any application.
