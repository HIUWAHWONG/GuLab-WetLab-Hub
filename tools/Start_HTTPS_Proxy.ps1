<#
  Optional: serve GuLab over HTTPS inside the lab network with Caddy (a single-file reverse proxy).
  Not required - the app keeps working on plain http://. See tools\HTTPS_LAN.md for the one-time setup.

  Usage (PowerShell, on the host PC, while GuLab is running):
    powershell -ExecutionPolicy Bypass -File tools\Start_HTTPS_Proxy.ps1
    powershell -ExecutionPolicy Bypass -File tools\Start_HTTPS_Proxy.ps1 -HostName gulab-pc -AppPort 80 -HttpsPort 443

  Caddy is NOT bundled. Download caddy_windows_amd64.exe from https://caddyserver.com/download (or the GitHub release page of caddyserver/caddy),
  rename it to caddy.exe and put it in tools\caddy\ (or anywhere on PATH).
#>
param(
  [string]$HostName = $env:COMPUTERNAME,     # the name lab members type in the browser (must resolve on your LAN)
  [int]$AppPort = 80,                        # GULAB_PORT of the running app
  [int]$HttpsPort = 443
)
$ErrorActionPreference = 'Stop'
$here  = Split-Path -Parent $MyInvocation.MyCommand.Path
$caddy = Join-Path $here 'caddy\caddy.exe'
if (-not (Test-Path $caddy)) { $cmd = Get-Command caddy.exe -ErrorAction SilentlyContinue; if ($cmd) { $caddy = $cmd.Source } else { $caddy = $null } }
if (-not $caddy) {
  Write-Host 'Caddy was not found.' -ForegroundColor Yellow
  Write-Host '  1. Download caddy_windows_amd64.exe from https://caddyserver.com/download'
  Write-Host '  2. Rename it to caddy.exe and put it in:' (Join-Path $here 'caddy')
  Write-Host '  3. Run this script again. Details: tools\HTTPS_LAN.md'
  exit 1
}
# GuLab must already be listening; otherwise browsers would just see a bad gateway.
$up = Test-NetConnection -ComputerName 127.0.0.1 -Port $AppPort -WarningAction SilentlyContinue
if (-not $up.TcpTestSucceeded) { Write-Host "GuLab is not answering on port $AppPort. Start it first (START_HERE_GuLab_Inventory.bat)." -ForegroundColor Yellow; exit 1 }

$dir = Join-Path $here 'caddy'; New-Item -ItemType Directory -Force -Path $dir | Out-Null
$cfg = Join-Path $dir 'Caddyfile'
$site = if ($HttpsPort -eq 443) { $HostName } else { "${HostName}:$HttpsPort" }
@"
{
  # No automatic public certificates: this is a private LAN name. Caddy's own local CA signs the certificate (tls internal).
  auto_https disable_redirects
}
$site {
  tls internal
  reverse_proxy 127.0.0.1:$AppPort
}
"@ | Set-Content -Encoding ASCII $cfg

Write-Host "Starting HTTPS proxy: https://$site  ->  http://127.0.0.1:$AppPort" -ForegroundColor Green
Write-Host 'First run: run "caddy trust" once (as Administrator) on this PC, and import Caddy''s root certificate on each lab PC (tools\HTTPS_LAN.md).'
Write-Host 'Press Ctrl+C to stop. The plain http:// address keeps working.'
& $caddy run --config $cfg --adapter caddyfile
