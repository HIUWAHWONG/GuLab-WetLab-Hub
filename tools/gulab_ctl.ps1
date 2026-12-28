# GuLab control script. Called by GuLab_Admin.bat (status / stop / repair). No administrator rights needed.
$act = $env:GULAB_ACT
$app = $env:GULAB_APP
if (-not $app) { $app = (Get-Location).Path }
$port = 80
if ($env:GULAB_PORT) { $port = [int]$env:GULAB_PORT }

function Say($m) { Write-Host $m }

function Get-AppProcs {
  Get-CimInstance Win32_Process -Filter "name='Rscript.exe' or name='R.exe'" |
    Where-Object { [string]$_.CommandLine -match 'run_server' }
}
function Get-PortOwner {
  $c = Get-NetTCPConnection -LocalPort $port -State Listen -ErrorAction SilentlyContinue | Select-Object -First 1
  if ($c) { Get-CimInstance Win32_Process -Filter ("ProcessId=" + $c.OwningProcess) }
}
function Test-App {
  try { $r = Invoke-WebRequest -UseBasicParsing -Uri ("http://127.0.0.1:" + $port) -TimeoutSec 5; return ($r.StatusCode -eq 200) } catch { return $false }
}
function Wait-App($seconds) {
  for ($i = 0; $i -lt [math]::Ceiling($seconds / 5); $i++) { Start-Sleep -Seconds 5; if (Test-App) { return $true } }
  return $false
}
function Stop-App {
  foreach ($p in @(Get-AppProcs)) { Stop-Process -Id $p.ProcessId -Force -ErrorAction SilentlyContinue }
  $o = Get-PortOwner
  if ($o -and $o.Name -match '^(Rscript|R)\.exe$') { Stop-Process -Id $o.ProcessId -Force -ErrorAction SilentlyContinue }
  Start-Sleep -Seconds 2
}
function Show-Task($name) {
  $t = Get-ScheduledTask -TaskName $name -ErrorAction SilentlyContinue
  if (-not $t) { Say ("  {0,-18}: MISSING - run option 8 (Keep GuLab running)" -f $name); return }
  $cmd = ""
  foreach ($a in $t.Actions) { $cmd = ($a.Execute + " " + $a.Arguments).Trim() }
  $where = "OK"
  if ($cmd -notlike ("*" + $app + "*")) { $where = "WRONG FOLDER - run option 8" }
  Say ("  {0,-18}: {1}, {2}" -f $name, $t.State, $where)
  Say ("  {0,-18}  {1}" -f "", $cmd)
}
function Show-Log($title, $paths) {
  foreach ($p in $paths) {
    if (Test-Path -LiteralPath $p) {
      Say ("  {0}:" -f $title)
      Get-Content -LiteralPath $p -Tail 2 | ForEach-Object { Say ("    " + $_) }
      return
    }
  }
  Say ("  {0}: no log yet" -f $title)
}

if ($act -eq 'status') {
  $ver = ""
  if (Test-Path -LiteralPath "$app\VERSION") { $ver = (Get-Content -LiteralPath "$app\VERSION" -TotalCount 1) }
  $data = $env:GULAB_DATA_ROOT
  if (-not $data) { $data = "$app\data" }
  Say ""
  Say "Gu Lab Wet Lab Hub status"
  Say ("  Version           : {0}" -f $ver)
  Say ("  App folder        : {0}" -f $app)
  Say ("  Data folder       : {0}" -f $data)
  if (Test-App) { Say ("  Answering         : YES at http://127.0.0.1 (colleagues: http://{0})" -f $env:COMPUTERNAME) } else { Say "  Answering         : NO" }
  $o = Get-PortOwner
  if ($o) { Say ("  Port {0} owner     : PID {1} {2}" -f $port, $o.ProcessId, $o.Name) } else { Say ("  Port {0} owner     : nothing" -f $port) }
  Say ""
  Say "Scheduled tasks"
  Show-Task 'GuLab Watchdog'
  Show-Task 'GuLab Online Backup'
  Say ""
  Say "Logs"
  Show-Log 'Watchdog' @("$app\logs\watchdog.log")
  $parent = Split-Path -Parent $data
  Show-Log 'Backup' @("$parent\logs\backup.log", "$app\logs\backup.log")
  Say ""
  if (Test-App) { Say "RESULT: GuLab is running." } else { Say "RESULT: GuLab is not answering. Choose option 4 (Repair)." }
} elseif ($act -eq 'stop') {
  Say "Pausing the watchdog..."
  schtasks /end /tn 'GuLab Watchdog' 2>$null | Out-Null
  schtasks /change /tn 'GuLab Watchdog' /disable 2>$null | Out-Null
  Say "Stopping GuLab..."
  Stop-App
  if (Get-NetTCPConnection -LocalPort $port -State Listen -ErrorAction SilentlyContinue) {
    Say ("Port {0} is still used by another program." -f $port)
  } else {
    Say "STOPPED. Data was not touched."
    Say "To start again choose option 4 (Repair) or 2 (Start)."
  }
} elseif ($act -eq 'repair') {
  Say "Stopping any running copy..."
  Stop-App
  if (Get-NetTCPConnection -LocalPort $port -State Listen -ErrorAction SilentlyContinue) {
    $o = Get-PortOwner
    Say ("Port {0} is used by PID {1} {2}. It is not GuLab, so it was left alone." -f $port, $o.ProcessId, $o.Name)
  } else {
    Say "Starting GuLab through the watchdog..."
    schtasks /change /tn 'GuLab Watchdog' /enable 2>$null | Out-Null
    schtasks /run /tn 'GuLab Watchdog' 2>$null | Out-Null
    if (-not (Get-ScheduledTask -TaskName 'GuLab Watchdog' -ErrorAction SilentlyContinue)) {
      Say "No watchdog task found; starting GuLab directly (choose option 8 to install the watchdog)."
      Start-Process wscript.exe -ArgumentList ('"' + $app + '\tools\Start_GuLab_Hidden.vbs"')
    }
    Say "Waiting for GuLab (up to 60 seconds)..."
    if (Wait-App 60) { Say ("RESULT: running. Colleagues: http://{0}" -f $env:COMPUTERNAME)
      Say "Checking the HTTPS (443) companion, firewall and certificate..."
      try { & powershell -NoProfile -ExecutionPolicy Bypass -File "$app\tools\https_bridge.ps1" -Check } catch { Say "HTTPS check skipped: $($_.Exception.Message)" } } else { Say "RESULT: not answering yet. Check logs\watchdog.log, then choose option 1." }
  }
} else {
  Say "Unknown action."
}
