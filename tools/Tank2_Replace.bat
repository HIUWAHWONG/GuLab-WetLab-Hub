@echo off
setlocal EnableExtensions
cd /d "%~dp0\.."
rem Usage: tools\Tank2_Replace.bat "C:\GuLab\data" "C:\path\to\folder_with_tank2_json" [apply]
rem First run WITHOUT "apply" = dry run (prints counts only).
set "DATA=%~1"& if "%DATA%"=="" set "DATA=C:\GuLab\data"
set "JSON=%~2"& if "%JSON%"=="" set "JSON=%~dp0tank2_json"
set "FLAG="& if /i "%~3"=="apply" set "FLAG=--apply"
set "RSCRIPT=Rscript.exe"
where Rscript.exe >nul 2>&1 && goto run
for /d %%D in ("C:\Program Files\R\R-*" "C:\Program Files (x86)\R\R-*" "%LOCALAPPDATA%\Programs\R\R-*") do if exist "%%D\bin\Rscript.exe" set "RSCRIPT=%%D\bin\Rscript.exe"
:run
"%RSCRIPT%" tools\Tank2_Replace.R --data "%DATA:\=/%" --json "%JSON:\=/%" %FLAG%
pause
