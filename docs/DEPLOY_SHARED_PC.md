# Gu Lab Wet Lab Hub v1.0 - shared PC deployment checklist

Colleagues need only a browser. The shared PC runs the app.

## Ask IT first
- [ ] Local administrator rights on the shared PC
- [ ] Inbound TCP port 80 allowed on the lab network (and CRAN reachable once for R packages)
- [ ] Fixed machine name or IP; PC never sleeps; the PC user stays logged in

## Windows settings
- [ ] Power: screen and sleep = Never. Log in with the dedicated account and stay logged in
- [ ] Note the device name (Settings > System > About)
- [ ] The account can write to V:\Requisitions_Inventory\APP_backup (NAS)

## Install
- [ ] R for Windows (r-project.org), then check `Rscript --version` in a NEW command prompt
- [ ] Edge or Chrome (only needed if ERP sync is run on this PC)
- [ ] Git for Windows (optional): `winget install --id Git.Git -e`

## Put the files in place
- [ ] Unzip this package to `C:\GuLab\app`  (NOT inside OneDrive or Documents)
- [ ] Create `C:\GuLab\data`, `C:\GuLab\backups`, `C:\GuLab\logs`
- [ ] Copy your LIVE data folder to `C:\GuLab\data` (the data inside this zip is only a snapshot)
- [ ] `cd C:\GuLab\app` then `Rscript tools\Install_Dependencies.R`
- [ ] Optional self test: `Rscript -e "source('SELF_TEST.R', encoding='UTF-8')"`

## First run
- [ ] Double-click START_HERE_GuLab_Inventory.bat; sign in at http://localhost; check Dashboard and Inventory; close it

## One-click setup
- [ ] `GuLab_Admin.bat`, option 8 (Keep GuLab running): data folder, auto-start, watchdog, daily NAS backup (20:00), no sleep
- [ ] Check `C:\GuLab\logs\backup.log` ends with OK and `GuLab_Live` appears on the NAS
- [ ] Restart and log in again; wait 1-2 minutes

## Verify from another computer
- [ ] Open http://MACHINE-NAME and sign in; new request works; activation shows the desktop-shortcut prompt
- [ ] Give the Inventory_Manager role to purchasing/inventory staff in Settings

## Version control (optional)
- [ ] `GuLab_Admin.bat`, option 6 or 7 sets Git up the first time; see GIT_WORKFLOW.md

## Troubleshooting
| Symptom | Likely cause |
|---|---|
| Others cannot open the address | firewall, name not resolved (use the IP), app not running |
| App not running after restart | PC did not log in automatically; scheduled task missing |
| Backup log says FAILED | NAS path or write permission |
| Data empty or old | variables not active yet (restart), app reading `app\data` |


## Keep it running (recommended)

Run `GuLab_Admin.bat`, option 8, once on the shared PC while signed in. Run it again after moving or renaming the app folder so the scheduled tasks point to the new folder. It starts GuLab at logon, adds a watchdog that checks every 5 minutes and restarts GuLab when it stops answering, makes sure the daily 20:00 online backup is scheduled, and stops the PC from sleeping. Logs are in `logs\watchdog.log` and `logs\backup.log`. Keep the PC signed in (lock the screen, do not sign out).
