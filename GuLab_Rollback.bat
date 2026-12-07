@echo off
setlocal EnableExtensions
rem Gu Lab Wet Lab Hub - emergency Roll back. Puts back the program files saved before the last update.
rem Works even when GuLab will not start. Your data, logs and backups are never touched.
set "GULAB_APP=%~dp0"
if "%GULAB_APP:~-1%"=="\" set "GULAB_APP=%GULAB_APP:~0,-1%"
powershell -NoProfile -ExecutionPolicy Bypass -Command "$m='::'+'PSCODE'; $t=[IO.File]::ReadAllText('%~f0'); iex ($t.Split([string[]]@($m),[StringSplitOptions]::None)[1])"
echo.
pause
exit /b 0
::PSCODE
$app = $env:GULAB_APP
$port = 80; if ($env:GULAB_PORT) { $port = [int]$env:GULAB_PORT }
function Say($m) { Write-Host $m }
$ver = ''; if (Test-Path -LiteralPath "$app\VERSION") { $ver = (Get-Content -LiteralPath "$app\VERSION" -TotalCount 1).Trim() }
$bdir = Join-Path $app 'backups\app_versions'
$cand = @()
if (Test-Path -LiteralPath $bdir) { $cand = @(Get-ChildItem -LiteralPath $bdir -Directory | Where-Object { Test-Path -LiteralPath (Join-Path $_.FullName '_version.txt') } | Sort-Object { $_.Name.Substring($_.Name.Length - 15) } -Descending) }
Say ''
Say 'Gu Lab Wet Lab Hub - Roll back'
Say ('  Installed version : ' + $ver)
if ($cand.Count -eq 0) { Say '  No saved earlier version was found (backups\app_versions is empty). Nothing was changed.'; return }
$bk = $cand[0].FullName
$bver = (Get-Content -LiteralPath (Join-Path $bk '_version.txt') -TotalCount 1).Trim()
Say ('  Roll back to      : version ' + $bver + '  (saved ' + $cand[0].Name + ')')
Say ''
$a = Read-Host 'Type Y and press Enter to roll back, anything else cancels'
if ($a -notmatch '^[Yy]') { Say 'Cancelled. Nothing was changed.'; return }
Say 'Stopping GuLab...'
schtasks /end /tn 'GuLab Watchdog' 2>$null | Out-Null
foreach ($p in @(Get-CimInstance Win32_Process -Filter "name='Rscript.exe' or name='R.exe'" | Where-Object { [string]$_.CommandLine -match 'run_server' })) { Stop-Process -Id $p.ProcessId -Force -ErrorAction SilentlyContinue }
Start-Sleep -Seconds 2
$prot = @('data','logs','backups','.git','_old_files')
function Is-Protected($rel) { $top = ($rel -split '[\\/]')[0]; return ($prot -contains $top) }
$meta = @('_added.txt','_version.txt','_removed.txt')
$bkFull = (Resolve-Path -LiteralPath $bk).Path.TrimEnd('\')
$n = 0
foreach ($f in Get-ChildItem -LiteralPath $bk -Recurse -File -Force) {
  $rel = $f.FullName.Substring($bkFull.Length + 1)
  if ($meta -contains $rel) { continue }
  if (Is-Protected $rel) { continue }
  $dest = Join-Path $app $rel
  New-Item -ItemType Directory -Force -Path (Split-Path -Parent $dest) | Out-Null
  Copy-Item -LiteralPath $f.FullName -Destination $dest -Force
  $n++
}
$af = Join-Path $bk '_added.txt'
if (Test-Path -LiteralPath $af) { foreach ($rel in (Get-Content -LiteralPath $af)) { $rel = $rel.Trim(); if ($rel -and -not (Is-Protected $rel)) { Remove-Item -LiteralPath (Join-Path $app $rel) -Force -ErrorAction SilentlyContinue } } }
Say ('Put back ' + $n + ' files of version ' + $bver + '.')
try { New-Item -ItemType Directory -Force -Path "$app\logs" | Out-Null; Add-Content -LiteralPath "$app\logs\upgrade.log" -Value ((Get-Date -Format 'yyyy-MM-dd HH:mm:ss') + ' rolled back ' + $ver + ' -> ' + $bver + ' (' + $n + ' files)') } catch {}
Say 'Starting GuLab...'
$started = $false
schtasks /change /tn 'GuLab Watchdog' /enable 2>$null | Out-Null
schtasks /run /tn 'GuLab Watchdog' 2>$null | Out-Null
if ($LASTEXITCODE -eq 0) { $started = $true }
if (-not $started -and (Test-Path -LiteralPath "$app\tools\Start_GuLab_Hidden.vbs")) { Start-Process wscript.exe -ArgumentList ('"' + $app + '\tools\Start_GuLab_Hidden.vbs"') }
$ok = $false
for ($i = 0; $i -lt 12; $i++) { Start-Sleep -Seconds 5; try { $r = Invoke-WebRequest -UseBasicParsing -Uri ('http://127.0.0.1:' + $port) -TimeoutSec 5; if ($r.StatusCode -eq 200) { $ok = $true; break } } catch {} }
if ($ok) { Say ('RESULT: GuLab is running again (version ' + $bver + ').') } else { Say 'RESULT: files are back, but GuLab is not answering yet. Wait a minute and open the page again, or use the Administrator menu - Repair.' }
