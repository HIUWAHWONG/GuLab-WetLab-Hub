# Gu Lab Wet Lab Hub

One app for the wet lab: inventory, protocols and purchasing. Version: see VERSION. History: CHANGELOG.md.

- `GuLab_Admin.bat` - administrator menu (status, start/stop, repair, backup, setup on the shared PC).
- `START_HERE_GuLab_Inventory.bat` - start the app for the lab.
- `tools\` - helper scripts. `docs\` - help and deployment notes. `data\` - demo data only; the live data folder is set by GULAB_DATA_ROOT (C:\GuLab\data on the shared PC).

Updates: Settings > System > Update installs an update package (.zip). Your data files are never replaced. A new version may add columns or list entries on first start; a backup copy of every changed file is kept in the backup folder.

## Site settings and updates from GitHub

This repository holds code only. Everything that belongs to one lab (ERP host, network share, contacts, tank identity cards) is read at start-up from `<data folder>/system/site_config.R` on the lab PC; see `docs/site_config.example.R`. Lab data, backups and that file are never committed.

Settings > System > Update has an **Update from GitHub** button that installs the version published on the `main` branch of this repository, keeping data, logs and backups, and saving the old program files so you can roll back.
