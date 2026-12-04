@echo off
setlocal EnableExtensions DisableDelayedExpansion
cd /d "%~dp0"
set "GVER=1.0"
if exist "%~dp0VERSION" set /p GVER=<"%~dp0VERSION"

rem Double-click for normal lab sharing. Optional arguments: local, address.
set "GULAB_AUTH_MODE=app_login"
set "GULAB_HOST=0.0.0.0"
set "GULAB_PORT=80"
set "PSUF=:%GULAB_PORT%"
if "%GULAB_PORT%"=="80" set "PSUF="
set "GULAB_SHARE_URL=http://%COMPUTERNAME%"
set "GULAB_LAUNCH_BROWSER=true"
set "GULAB_MODE=SHARED NETWORK"

if "%~1"=="" goto launch
if /i "%~1"=="address" goto address
if /i "%~1"=="local" goto local
echo Usage: "%~nx0" [local ^| address]
pause
endlocal & exit /b 2

:local
set "GULAB_HOST=127.0.0.1"
set "GULAB_MODE=LOCAL TEST ONLY"

:launch
if not exist "%~dp0run_server.R" goto missing_app
set "RSCRIPT=Rscript.exe"
where Rscript.exe >nul 2>&1 && goto have_r
if defined GULAB_RSCRIPT if exist "%GULAB_RSCRIPT%" set "RSCRIPT=%GULAB_RSCRIPT%" & goto have_r
for /d %%D in ("C:\Program Files\R\R-*" "C:\Program Files (x86)\R\R-*" "%LOCALAPPDATA%\Programs\R\R-*") do if exist "%%D\bin\Rscript.exe" set "RSCRIPT=%%D\bin\Rscript.exe"
if /i "%RSCRIPT%"=="Rscript.exe" goto missing_r
:have_r
"%RSCRIPT%" -e "u<-Sys.getenv('R_LIBS_USER');dir.create(u,recursive=TRUE,showWarnings=FALSE);.libPaths(c(u,.libPaths()));p<-c('shiny','bslib','DT','readxl','openxlsx','dplyr','stringr','lubridate','htmltools','htmlwidgets','jsonlite','httpuv','later','digest','zip');m<-p[!vapply(p,requireNamespace,logical(1),quietly=TRUE)];if(length(m)){cat('Installing missing R packages:',m,'\n');options(repos=c(CRAN='https://cloud.r-project.org'));install.packages(m,lib=u)}"

echo ============================================================
echo   Gu Lab Wet Lab Hub v%GVER% - %GULAB_MODE%
echo ============================================================
echo.
echo On this computer: http://127.0.0.1%PSUF%
if "%GULAB_HOST%"=="127.0.0.1" goto local_message
echo Colleagues can open either address:
echo     http://%COMPUTERNAME%%PSUF%
for /f "usebackq delims=" %%I in (`powershell -NoProfile -Command "Get-NetIPAddress -AddressFamily IPv4 | Where-Object {$_.IPAddress -notlike '127.*' -and $_.IPAddress -notlike '169.254.*'} | Select-Object -ExpandProperty IPAddress"`) do echo     http://%%I%PSUF%
rem gulab_urls
goto start_server

:local_message
echo Colleagues cannot connect in local test mode.

:start_server
echo.
echo Keep this window open while the application is in use.
echo.
net session >nul 2>&1 && (netsh advfirewall firewall show rule name="GuLab Port %GULAB_PORT%" >nul 2>&1 || netsh advfirewall firewall add rule name="GuLab Port %GULAB_PORT%" dir=in action=allow protocol=TCP localport=%GULAB_PORT% profile=any >nul)
net session >nul 2>&1 || echo NOTE: if colleagues cannot connect, close this window and run this launcher once with right-click, Run as administrator (it opens port %GULAB_PORT% in Windows Firewall).
"%RSCRIPT%" "%~dp0run_server.R"
set "GULAB_EXIT_CODE=%ERRORLEVEL%"
echo.
echo Gu Lab Wet Lab Hub has stopped. Exit code: %GULAB_EXIT_CODE%
pause
endlocal & exit /b %GULAB_EXIT_CODE%

:address
echo Computer name: %COMPUTERNAME%
echo Colleagues can open either address:
echo     http://%COMPUTERNAME%%PSUF%
for /f "usebackq delims=" %%I in (`powershell -NoProfile -Command "Get-NetIPAddress -AddressFamily IPv4 | Where-Object {$_.IPAddress -notlike '127.*' -and $_.IPAddress -notlike '169.254.*'} | Select-Object -ExpandProperty IPAddress"`) do echo     http://%%I%PSUF%
rem gulab_urls
pause
endlocal & exit /b 0

:missing_app
echo Cannot find run_server.R beside this launcher.
echo Place this BAT in the GuLab app folder, beside app.R and run_server.R.
pause
endlocal & exit /b 1

:missing_r
echo Rscript.exe was not found on PATH.
echo R was not found in C:\Program Files\R either. Install R, or set GULAB_RSCRIPT to the full path of Rscript.exe.
pause
endlocal & exit /b 1
