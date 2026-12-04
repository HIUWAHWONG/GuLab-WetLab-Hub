@echo off
setlocal EnableExtensions
cd /d "%~dp0"
rem Gu Lab Wet Lab Hub - administrator menu. Everything an administrator needs is here.
set "APP=%~dp0"
if "%APP:~-1%"=="\" set "APP=%APP:~0,-1%"
set "GULAB_APP=%APP%"
set "GVER=?"
if exist "%APP%\VERSION" set /p GVER=<"%APP%\VERSION"

:menu
cls
echo ==============================================================
echo   Gu Lab Wet Lab Hub - Administrator menu          version %GVER%
echo ==============================================================
echo.
echo   EVERYDAY
echo     1   Status               is GuLab running, tasks, last backup
echo     2   Start                open GuLab for the lab in this window
echo     3   Stop                 stop GuLab and pause the watchdog
echo     4   Repair               clear a stuck copy and start again
echo     5   Back up now          copy data to the NAS
echo.
echo   VERSIONS
echo     6   Release a new version   version number, update history, Git
echo     7   Save a checkpoint       Git snapshot, no version change
echo     E   Roll back            emergency: put back the version before the last update
echo.
echo   SETUP ON THIS PC  (run again after moving or renaming the folder)
echo     8   Keep GuLab running   auto-start, watchdog, daily backup, no sleep
echo     9   ERP auto-login       save the ERP account
echo.
echo   TOOLS
echo     A   Check this installation (self test)
echo     B   Show the addresses colleagues can open
echo     C   Open the app folder
echo     D   Folder links         let the Open folder button work on this PC
echo     0   Exit
echo.
choice /c 123456789ABCDE0 /n /m "Choose: "
if errorlevel 15 goto done
if errorlevel 14 goto rollback
if errorlevel 13 goto folderlinks
if errorlevel 12 goto folder
if errorlevel 11 goto address
if errorlevel 10 goto selftest
if errorlevel 9 goto erp
if errorlevel 8 goto keep
if errorlevel 7 goto checkpoint
if errorlevel 6 goto release
if errorlevel 5 goto backup
if errorlevel 4 goto repair
if errorlevel 3 goto stop
if errorlevel 2 goto start
goto status

:back
echo.
pause
goto menu

:status
set "GULAB_ACT=status"
call :ps
goto back

:stop
set "GULAB_ACT=stop"
call :ps
goto back

:repair
set "GULAB_ACT=repair"
call :ps
goto back

:start
call "%APP%\START_HERE_GuLab_Inventory.bat"
goto menu

:address
call "%APP%\START_HERE_GuLab_Inventory.bat" address
goto menu

:backup
call "%APP%\tools\Backup_GuLab_Online.bat"
if errorlevel 1 (echo Backup FAILED. See the backup log.) else (echo Backup finished.)
goto back

:release
call :findr
call :gitready
cd /d "%APP%"
set "CUR=?"
if exist VERSION set /p CUR=<VERSION
echo Current version: %CUR%
echo.
echo   1   Fix or small change   1.2.3 to 1.2.4
echo   2   New feature           1.2.3 to 1.3.0
echo   3   Major release         1.2.3 to 2.0.0
echo.
choice /c 123 /n /m "Type of release: "
set "KIND=patch"
if errorlevel 2 set "KIND=minor"
if errorlevel 3 set "KIND=major"
set "GULAB_REL_NOTE="
echo.
set /p GULAB_REL_NOTE=What changed? One line, it appears in Settings - Update history:
if not defined GULAB_REL_NOTE goto release_cancel
"%RSCRIPT%" "%APP%\tools\release.R" %KIND%
set /p GVER=<"%APP%\VERSION"
set "GULAB_REL_NOTE="
goto back
:release_cancel
echo No note entered - cancelled.
goto back

:checkpoint
where git >nul 2>&1
if errorlevel 1 goto nogit
call :gitready
cd /d "%APP%"
git status --short
set "MSG="
set /p MSG=What changed?
if "%MSG%"=="" goto checkpoint_cancel
git add -A
git commit -m "%MSG%"
git remote | findstr /b /c:"nas" >nul && git push nas main --tags
goto back
:checkpoint_cancel
echo No message - cancelled.
goto back
:nogit
echo Git is not installed. Install it with:  winget install --id Git.Git -e
echo Then choose this option again.
goto back

:keep
cd /d "%APP%"
echo.
echo [1/5] Data folder
if defined GULAB_DATA_ROOT goto data_ok
if "%GULAB_ROOT%"=="" set "GULAB_ROOT=C:\GuLab"
if not exist "%GULAB_ROOT%\data" mkdir "%GULAB_ROOT%\data"
if not exist "%GULAB_ROOT%\backups" mkdir "%GULAB_ROOT%\backups"
if not exist "%GULAB_ROOT%\logs" mkdir "%GULAB_ROOT%\logs"
dir /b "%GULAB_ROOT%\data" 2>nul | findstr "^" >nul
if errorlevel 1 if exist "%APP%\data" robocopy "%APP%\data" "%GULAB_ROOT%\data" /E /R:2 /W:2 /NFL /NDL /NJH /NJS >nul
setx GULAB_DATA_ROOT "%GULAB_ROOT%\data" >nul
setx GULAB_BACKUP_ROOT "%GULAB_ROOT%\backups" >nul
echo Data folder set to %GULAB_ROOT%\data. Sign out and in again so every program uses it.
goto data_done
:data_ok
echo Data folder: %GULAB_DATA_ROOT%  (unchanged)
:data_done
echo.
echo [2/5] Start GuLab at sign-in
if "%GULAB_PORT%"=="" set "GULAB_PORT=80"
schtasks /Create /F /TN "GuLab Inventory" /SC ONLOGON /TR "wscript.exe \"%APP%\tools\Start_GuLab_Hidden.vbs\"" >nul 2>&1
if errorlevel 1 (echo Needs administrator rights, skipped. The watchdog below starts GuLab instead.) else (echo Done.)
net session >nul 2>&1
if not errorlevel 1 netsh advfirewall firewall show rule name="GuLab Port %GULAB_PORT%" >nul 2>&1 || netsh advfirewall firewall add rule name="GuLab Port %GULAB_PORT%" dir=in action=allow protocol=TCP localport=%GULAB_PORT% profile=any >nul
echo.
echo [3/5] Watchdog: every 5 minutes start or restart GuLab if it does not answer
schtasks /Create /F /TN "GuLab Watchdog" /SC MINUTE /MO 5 /TR "wscript.exe \"%APP%\tools\Start_GuLab_Watchdog.vbs\"" >nul
if errorlevel 1 (echo FAILED: could not create the watchdog task.) else (echo Done.)
echo.
echo [4/5] Daily online backup at 20:00
schtasks /Create /F /TN "GuLab Online Backup" /SC DAILY /ST 20:00 /TR "\"%APP%\tools\Backup_GuLab_Online.bat\"" >nul
if errorlevel 1 (echo FAILED: could not create the backup task.) else (echo Done.)
echo.
echo [5/5] Never sleep or hibernate while plugged in
powercfg /change standby-timeout-ac 0 >nul 2>&1
powercfg /change hibernate-timeout-ac 0 >nul 2>&1
echo Done.
schtasks /Run /TN "GuLab Watchdog" >nul 2>&1
echo.
echo Keep this PC signed in; lock the screen instead of signing out.
echo Check the result with option 1 (Status).
goto back

:erp
call :findr
"%RSCRIPT%" "%APP%\tools\Set_ERP_Credentials.R"
goto back

:selftest
call :findr
"%RSCRIPT%" -e "setwd('%APP:\=/%'); source('tools/SELF_TEST.R', encoding='UTF-8')"
goto back

:folder
start "" "%APP%"
goto menu

:folderlinks
call "%APP%\tools\Enable_Folder_Links.bat"
goto back

:rollback
call "%APP%\GuLab_Rollback.bat"
goto menu

:done
endlocal
exit /b 0

rem ---------------- helpers ----------------

:ps
powershell -NoProfile -ExecutionPolicy Bypass -Command "iex (Get-Content -LiteralPath '%APP%\tools\gulab_ctl.ps1' -Raw)"
exit /b 0

:findr
set "RSCRIPT=Rscript.exe"
where Rscript.exe >nul 2>&1 && exit /b 0
if defined GULAB_RSCRIPT if exist "%GULAB_RSCRIPT%" set "RSCRIPT=%GULAB_RSCRIPT%" & exit /b 0
for /d %%D in ("C:\Program Files\R\R-*" "C:\Program Files (x86)\R\R-*" "%LOCALAPPDATA%\Programs\R\R-*") do if exist "%%D\bin\Rscript.exe" set "RSCRIPT=%%D\bin\Rscript.exe"
exit /b 0

:gitready
where git >nul 2>&1
if errorlevel 1 exit /b 0
if exist "%APP%\.git" exit /b 0
echo Setting up Git for the first time...
cd /d "%APP%"
git init -b main
set "GN="
for /f "delims=" %%a in ('git config user.name') do set "GN=%%a"
if not "%GN%"=="" goto git_name_ok
set /p GN=Your name for commits:
git config user.name "%GN%"
:git_name_ok
set "GE="
for /f "delims=" %%a in ('git config user.email') do set "GE=%%a"
if not "%GE%"=="" goto git_mail_ok
set /p GE=Your email for commits:
git config user.email "%GE%"
:git_mail_ok
git add -A
git commit -m "GuLab Inventory baseline"
exit /b 0
