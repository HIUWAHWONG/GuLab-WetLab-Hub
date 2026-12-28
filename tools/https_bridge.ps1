<#
  GuLab HTTPS companion: listens on 0.0.0.0:443 (TLS, self-signed) and pipes every connection to http://127.0.0.1:80.
  The R app (run_server.R, port 80) is not touched. No downloads: Windows PowerShell 5.1 + .NET only.
  Because it is a plain byte pipe behind TLS, paths, query strings and WebSockets pass through unchanged.

    -Ensure   start the bridge hidden if 443 is not listening, then exit (used by the watchdog)
    -Check    certificate + firewall + port report (used by the admin Repair); skips firewall changes without Administrator
    (none)    run the bridge in this window
  Env: GULAB_HTTPS=0 disables the bridge. GULAB_PORT = app port (default 80). GULAB_HTTPS_PORT (default 443).
  Log: logs\https_bridge.log. Certificate: certs\gulab_https.pfx (valid 5 years; delete it to regenerate).
  Browsers warn once about a self-signed certificate: click Advanced > Continue (or import certs\gulab_https.cer as a trusted root).
#>
param([switch]$Ensure, [switch]$Check)
$ErrorActionPreference = 'Stop'
$here = Split-Path -Parent $MyInvocation.MyCommand.Path
$app  = Split-Path -Parent $here
$appPort   = 80;  if ($env:GULAB_PORT)       { $appPort   = [int]$env:GULAB_PORT }
$httpsPort = 443; if ($env:GULAB_HTTPS_PORT) { $httpsPort = [int]$env:GULAB_HTTPS_PORT }
$logDir = Join-Path $app 'logs'; New-Item -ItemType Directory -Force -Path $logDir | Out-Null
$log = Join-Path $logDir 'https_bridge.log'
function Log($m) { try { Add-Content -Path $log -Value ("{0} {1}" -f (Get-Date -Format 'yyyy-MM-dd HH:mm:ss'), $m) } catch {} }
function Say($m) { Write-Host $m }
function Test-Listen { [bool](Get-NetTCPConnection -LocalPort $httpsPort -State Listen -ErrorAction SilentlyContinue) }
if ($env:GULAB_HTTPS -eq '0' -and -not $Check) { exit 0 }

$certDir = Join-Path $app 'certs'
$pfx = Join-Path $certDir 'gulab_https.pfx'
$cer = Join-Path $certDir 'gulab_https.cer'
$pw  = 'gulab-lan-selfsigned'   # protects only a LAN self-signed key; not a secret

function Get-Names {
  $n = New-Object System.Collections.Generic.List[string]
  foreach ($x in @($env:COMPUTERNAME.ToLower(), 'localhost')) { $n.Add($x) }
  try { $fq = [System.Net.Dns]::GetHostEntry($env:COMPUTERNAME).HostName.ToLower(); if ($fq -and -not $n.Contains($fq)) { $n.Add($fq) } } catch {}
  if ($env:COMPUTERNAME -ieq 'coh32167' -and -not $n.Contains('coh32167.coh.org')) { $n.Add('coh32167.coh.org') }
  return ,$n.ToArray()
}
function Ensure-Cert {
  if (Test-Path $pfx) {
    try {
      $c = New-Object System.Security.Cryptography.X509Certificates.X509Certificate2($pfx, $pw)
      if ($c.NotAfter -gt (Get-Date).AddDays(30)) { return $c }
      Log 'certificate expires soon; regenerating'
    } catch { Log "certificate unreadable ($($_.Exception.Message)); regenerating" }
  }
  New-Item -ItemType Directory -Force -Path $certDir | Out-Null
  $names = Get-Names
  $c = New-SelfSignedCertificate -DnsName $names -FriendlyName 'GuLab Wet Lab Hub (LAN)' -CertStoreLocation 'Cert:\CurrentUser\My' `
        -KeyExportPolicy Exportable -NotAfter (Get-Date).AddYears(5) -KeyAlgorithm RSA -KeyLength 2048 -HashAlgorithm SHA256
  $sec = ConvertTo-SecureString $pw -AsPlainText -Force
  Export-PfxCertificate -Cert $c -FilePath $pfx -Password $sec | Out-Null
  Export-Certificate -Cert $c -FilePath $cer | Out-Null
  Remove-Item ("Cert:\CurrentUser\My\" + $c.Thumbprint) -ErrorAction SilentlyContinue
  Log ("certificate created for: " + ($names -join ', '))
  return (New-Object System.Security.Cryptography.X509Certificates.X509Certificate2($pfx, $pw))
}
function Test-Admin { ([Security.Principal.WindowsPrincipal][Security.Principal.WindowsIdentity]::GetCurrent()).IsInRole([Security.Principal.WindowsBuiltInRole]::Administrator) }
function Ensure-Firewall {
  $rule = 'GuLab HTTPS 443'
  try {
    if (Get-NetFirewallRule -DisplayName $rule -ErrorAction SilentlyContinue) { return 'firewall rule present' }
    if (-not (Test-Admin)) { return 'firewall rule MISSING (needs Administrator; right-click GuLab_Admin.bat > Run as administrator, otherwise colleagues may be blocked)' }
    New-NetFirewallRule -DisplayName $rule -Direction Inbound -Protocol TCP -LocalPort $httpsPort -Action Allow -Profile Any | Out-Null
    return 'firewall rule created'
  } catch { return "firewall check skipped ($($_.Exception.Message))" }
}

if ($Check) {
  Say "HTTPS bridge check (port $httpsPort -> 127.0.0.1:$appPort)"
  try { $c = Ensure-Cert; Say ("  Certificate : OK, expires {0:yyyy-MM-dd}, names: {1}" -f $c.NotAfter, (($c.DnsNameList | ForEach-Object { $_.Unicode }) -join ', ')) } catch { Say "  Certificate : could not create ($($_.Exception.Message))" }
  Say ("  Firewall    : " + (Ensure-Firewall))
  if (Test-Listen) { Say "  Port ${httpsPort}    : listening" }
  else {
    Say "  Port ${httpsPort}    : not listening - starting bridge"
    & $PSCommandPath -Ensure; Start-Sleep -Seconds 5
    if (Test-Listen) { Say "  Port ${httpsPort}    : listening now" } else { Say "  Port ${httpsPort}    : still not listening - see logs\https_bridge.log (another program may use it)" }
  }
  exit 0
}
if ($Ensure) {
  if (Test-Listen) { exit 0 }
  Log 'port not listening; starting bridge'
  Start-Process powershell.exe -WindowStyle Hidden -ArgumentList @('-NoProfile','-ExecutionPolicy','Bypass','-File',('"' + $PSCommandPath + '"'))
  exit 0
}

# ---- run the bridge ----
if (Test-Listen) { Log 'already listening; exiting'; exit 0 }
$cert = Ensure-Cert
Log (Ensure-Firewall)
Add-Type -TypeDefinition @"
using System; using System.Net; using System.Net.Sockets; using System.Net.Security; using System.Security.Authentication;
using System.Security.Cryptography.X509Certificates; using System.Threading; using System.Threading.Tasks;
public static class GulabBridge {
  public static void Start(int port, int appPort, X509Certificate2 cert) {
    TcpListener l = new TcpListener(IPAddress.Any, port); l.Start();
    while (true) {
      TcpClient c = l.AcceptTcpClient();
      ThreadPool.QueueUserWorkItem(delegate { Handle(c, appPort, cert); });
    }
  }
  static void Handle(TcpClient c, int appPort, X509Certificate2 cert) {
    TcpClient u = null;
    try {
      c.NoDelay = true;
      SslStream s = new SslStream(c.GetStream(), false);
      s.AuthenticateAsServer(cert, false, SslProtocols.Tls12, false);
      u = new TcpClient(); u.NoDelay = true; u.Connect(IPAddress.Loopback, appPort);
      NetworkStream n = u.GetStream();
      Task a = s.CopyToAsync(n).ContinueWith(t => { try { u.Client.Shutdown(SocketShutdown.Send); } catch {} });
      Task b = n.CopyToAsync(s).ContinueWith(t => { try { s.Flush(); c.Client.Shutdown(SocketShutdown.Send); } catch {} });
      Task.WaitAll(new Task[] { a, b });
    } catch {} finally {
      try { c.Close(); } catch {}
      try { if (u != null) u.Close(); } catch {}
    }
  }
}
"@
Log "bridge starting: 0.0.0.0:$httpsPort -> 127.0.0.1:$appPort"
try { [GulabBridge]::Start($httpsPort, $appPort, $cert) } catch { Log ("bridge stopped: " + $_.Exception.Message); exit 1 }
