@echo off
setlocal EnableExtensions
cd /d "%~dp0\.."
rem Usage: tools\Profile_Startup.bat ["C:\GuLab\data"]
rem Starts a TEMPORARY copy of the app on port 8099 with GULAB_PROFILE_BOOT=1, prints the startup time table
rem (after you open http://127.0.0.1:8099 once and sign in), and writes it to boot_profile.csv. Close the window to stop it.
rem The normal service on port 80 is not touched. Run it while nobody is saving data.
set "DATA=%~1"& if "%DATA%"=="" set "DATA=C:\GuLab\data"
set "GULAB_DATA_ROOT=%DATA:\=/%"
set "GULAB_PROFILE_BOOT=1"
set "GULAB_PROFILE_BOOT_FILE=%CD%\boot_profile.csv"
set "GULAB_PORT=8099"
set "GULAB_HOST=127.0.0.1"
set "RSCRIPT=Rscript.exe"
where Rscript.exe >nul 2>&1 && goto run
for /d %%D in ("C:\Program Files\R\R-*" "C:\Program Files (x86)\R\R-*" "%LOCALAPPDATA%\Programs\R\R-*") do if exist "%%D\bin\Rscript.exe" set "RSCRIPT=%%D\bin\Rscript.exe"
:run
echo Open http://127.0.0.1:8099 in your browser and sign in; the table appears here.
"%RSCRIPT%" run_server.R
pause
