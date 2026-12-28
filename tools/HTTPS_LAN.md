# Optional: HTTPS inside the lab network

GuLab works on plain `http://` and nothing here is required. If you want the browser-to-server hop encrypted
(for example before you type ERP credentials from another PC), put Caddy in front of the app.

**Important: HTTPS only works without browser warnings if each PC trusts the certificate.** Caddy signs a
local certificate with its own private CA, so you must install that CA once on the host and on every lab PC
(steps below). Without that, browsers show a "not secure" warning. This is a limitation of private LAN names, not a bug.

## One-time setup (host PC)

1. Download Caddy yourself from <https://caddyserver.com/download> (Windows amd64). GuLab does not ship the binary.
2. Rename the file to `caddy.exe` and place it in `tools\caddy\` (or anywhere on `PATH`).
3. Start GuLab as usual (it listens on its normal port, 80 by default).
4. In PowerShell: `powershell -ExecutionPolicy Bypass -File tools\Start_HTTPS_Proxy.ps1`
   (optional: `-HostName gulab-pc` = the name people type in the browser, `-AppPort`, `-HttpsPort`).
5. Open an **Administrator** PowerShell once and run `tools\caddy\caddy.exe trust` so the host trusts the certificate.

## Every other lab PC

Copy Caddy's root certificate from the host (`%AppData%\Caddy\pki\authorities\local\root.crt`, or
`C:\Windows\System32\config\systemprofile\AppData\Roaming\Caddy\...` when run as a service) and install it as a
**Trusted Root Certification Authority** (double-click, Install Certificate, Local Machine, Trusted Root). Then open
`https://<HostName>`. The `HostName` must resolve on your network (the PC name usually does).

## Notes

- The proxy only forwards to `127.0.0.1:<AppPort>`; no data or credentials are stored by Caddy.
- The old `http://` address keeps working. To force HTTPS, bind GuLab to localhost only with `GULAB_HOST=127.0.0.1`.
- Stop the proxy with Ctrl+C. Delete `tools\caddy\` to remove all traces.
- Even without HTTPS, you can avoid sending the ERP password over the network: set the credentials once on the
  host PC at `http://localhost`, and let others click **Sync via host**.

## Built-in HTTPS companion (v1.11.7, no Caddy needed)

`tools\https_bridge.ps1` forwards `https://<this PC>/...` (port 443) to the app on port 80, so browsers that
auto-upgrade `http://coh32167/xook/` to https no longer get "connection refused". It starts from the watchdog
(every 5 minutes if 443 is not listening) and from Admin > Repair. The certificate is self-signed
(`certs\gulab_https.pfx`); each browser shows a one-time warning, or import `certs\gulab_https.cer` as a trusted root.
Open the firewall once: run `GuLab_Admin.bat` as Administrator and choose Repair (adds rule "GuLab HTTPS 443").
Disable with the environment variable `GULAB_HTTPS=0`. Log: `logs\https_bridge.log`.
