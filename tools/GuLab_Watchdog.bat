@echo off
setlocal EnableExtensions DisableDelayedExpansion
REM GuLab watchdog. Scheduled every 5 minutes. Starts GuLab when it is not running and
REM restarts it when it has not answered for 4 checks in a row (about 15-20 minutes,
REM long enough for a slow ERP sync). Log: logs\watchdog.log
for %%I in ("%~dp0..") do set "APP=%%~fI"
cd /d "%APP%"
if "%GULAB_PORT%"=="" set "GULAB_PORT=80"
set "LOGDIR=%APP%\logs"
if not exist "%LOGDIR%" mkdir "%LOGDIR%"
set "FAILF=%LOGDIR%\watchdog.fail"
REM HTTPS 443 companion (tools\https_bridge.ps1): start it if port 443 is not listening. GULAB_HTTPS=0 disables.
if not "%GULAB_HTTPS%"=="0" if exist "%~dp0https_bridge.ps1" powershell -NoProfile -ExecutionPolicy Bypass -File "%~dp0https_bridge.ps1" -Ensure >nul 2>&1
set "CODE=0"
for /f "usebackq delims=" %%i in (`powershell -NoProfile -Command "try{$r=[Net.WebRequest]::Create('http://127.0.0.1:%GULAB_PORT%/');$r.Proxy=$null;$r.Timeout=10000;$s=$r.GetResponse();[int]$s.StatusCode;$s.Close()}catch{0}"`) do set "CODE=%%i"
if "%CODE%"=="200" (
  if exist "%FAILF%" del "%FAILF%" >nul 2>&1
  exit /b 0
)
set "RUNNING=0"
for /f "usebackq delims=" %%p in (`powershell -NoProfile -Command "(Get-CimInstance Win32_Process | Where-Object { $_.Name -eq 'Rscript.exe' -and $_.CommandLine -like '*run_server.R*' } | Measure-Object).Count"`) do set "RUNNING=%%p"
if "%RUNNING%"=="0" (
  >>"%LOGDIR%\watchdog.log" echo %DATE% %TIME% GuLab was not running. Starting it.
  if exist "%FAILF%" del "%FAILF%" >nul 2>&1
  wscript.exe "%~dp0Start_GuLab_Hidden.vbs"
  exit /b 0
)
set "N=0"
if exist "%FAILF%" set /p N=<"%FAILF%"
set /a N=N+1
>"%FAILF%" echo %N%
if %N% LSS 4 (
  >>"%LOGDIR%\watchdog.log" echo %DATE% %TIME% GuLab is running but did not answer ^(check %N% of 4^).
  exit /b 0
)
>>"%LOGDIR%\watchdog.log" echo %DATE% %TIME% GuLab did not answer for 4 checks. Restarting it.
del "%FAILF%" >nul 2>&1
powershell -NoProfile -Command "Get-CimInstance Win32_Process | Where-Object { $_.Name -eq 'Rscript.exe' -and $_.CommandLine -like '*run_server.R*' } | ForEach-Object { Stop-Process -Id $_.ProcessId -Force }" >nul 2>&1
timeout /t 5 /nobreak >nul
wscript.exe "%~dp0Start_GuLab_Hidden.vbs"
exit /b 0
