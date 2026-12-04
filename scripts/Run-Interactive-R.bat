@echo off
setlocal EnableExtensions DisableDelayedExpansion
cd /d "%~dp0.."
set "BART_RSCRIPT="
set "R_LIBS_USER="
for /f "tokens=1,* delims==" %%A in ('powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0Resolve-Interactive-R.ps1"') do (
    if /I "%%A"=="R_PATH" set "BART_RSCRIPT=%%B"
    if /I "%%A"=="LIB_PATH" set "R_LIBS_USER=%%B"
)
if not defined BART_RSCRIPT (
    echo ERROR: R could not be located. Run Setup.bat only if R is missing.
    exit /b 2
)
if not defined R_LIBS_USER (
    echo ERROR: R package library could not be located.
    exit /b 3
)
echo Using R: %BART_RSCRIPT%
echo R package library: %R_LIBS_USER%
if /I "%~1"=="--probe" (
    "%BART_RSCRIPT%" "tests\terminal_input_probe.R"
    exit /b %ERRORLEVEL%
)
rem Direct CMD-to-R launch is essential; PowerShell 5.1 does not forward
rem keyboard input to native programs reliably from a PS script.
"%BART_RSCRIPT%" "run_pipeline.R" %*
exit /b %ERRORLEVEL%
