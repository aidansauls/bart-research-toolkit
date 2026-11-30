# Trial dynamics and smoke workflow

`BART.bat -Action Example -NoOpen` generates fictional report and trial dynamics. `BART.bat -Action Explore -RunName YOUR_RUN -NoOpen` uses the selected run's verified long trial data, or explicit `-TrialsPath`. Prior explosion and trial trends are observational, not causal.

Public testing: `BART.bat -Action Smoke -PublicOnly -SkipRelease -NoOpen`. Private testing: explicitly supply `-RunName`, `-DataPath`, `-ConfigPath`, and `-StrictReal -SkipRelease -NoOpen`. Private report config and statistical mapping must be set separately. Never put the resulting real smoke logs in the source repository.
