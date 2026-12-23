@echo off
setlocal EnableExtensions
cd /d "%~dp0\.."
rem Repairs "Checked-out branch is 'fatal: ambiguous argument HEAD'" in Settings > Update.
rem Only if git cannot read a valid HEAD on a branch, the .git folder is RENAMED (not deleted). Data and program files are not touched.
rem Afterwards restart the Wet Hub service; the next update check uses the GitHub download.
where git >nul 2>&1
if errorlevel 1 goto broken
git rev-parse --verify --quiet HEAD >nul 2>&1
if errorlevel 1 goto broken
git symbolic-ref --quiet HEAD >nul 2>&1
if errorlevel 1 goto broken
echo Git looks healthy here. Nothing changed.
goto end
:broken
if not exist ".git" echo No .git folder; nothing to repair. & goto end
for /f %%T in ('powershell -NoProfile -Command "Get-Date -Format yyyyMMdd_HHmmss"') do set "TS=%%T"
ren ".git" ".git_broken_%TS%"
if errorlevel 1 (echo Could not rename .git - stop the Wet Hub service and run again.) else (echo Done: .git renamed to .git_broken_%TS%. Now restart the Wet Hub service.)
:end
pause
