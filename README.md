# Gu Lab Wet Lab Hub

**A self-hosted web app for running a research wet lab: inventory, liquid nitrogen tank storage, purchasing, equipment and protocols in one place.**

Wet Lab Hub replaces the spreadsheets and paper logs a typical academic lab depends on. One PC in the lab runs it; everyone else just opens a browser. Data stays on that PC as plain Excel files you can always open yourself, and nothing is sent to a cloud service.

It is developed in the Gu Lab at City of Hope and has been used there every day since November 2026.

> **Status:** in active use and active development. The public demo data set and the first tagged public release are being prepared; see [Roadmap](#roadmap).

---

## Why

Small and mid-sized labs usually manage samples, reagents and orders in scattered spreadsheets: nobody knows how much antibody is left, where the cell line vials are, or whether an order went through. Commercial LIMS and inventory platforms are priced per user per month and are often more than a lab needs. Wet Lab Hub aims at the everyday questions lab members actually ask:

- **Where is it?** Freezer, shelf, tank, rack, box and slot.
- **How much is left?** Stock levels, stock counts, expiry warnings.
- **Has it been ordered?** Requests from lab members, approval status and delivery follow-up.

## Features

**Inventory**
- Categories: primers and oligos, plasmids, antibodies, cell lines, PDX models, reagents, kits, consumables, equipment and computers
- One search box across all inventory ("PAX5 CST" finds the record that contains both terms)
- Storage locations, stock counts, usage and disposal records, expiry alerts
- Stable item IDs (`GULAB-{CATEGORY}-00000001`) and a field dictionary

**Liquid nitrogen tanks**
- Visual tank map: racks, boxes and a clickable slot grid
- Each vial linked to its inventory record (cell line, PDX, passage, QC)
- Tank identity card: asset tag, location, monitoring, emergency contacts and photos; printable alarmed-equipment form

**Purchasing**
- Lab members submit requests in the app; managers follow them through approval, ordering and delivery
- Optional sync with the institution's ERP purchasing system (built for PeopleSoft eProcurement; only the host you configure is ever contacted)
- Funding projects with totals per project; reports

**Lab procedures and equipment**
- Protocols with document numbers, versions, owners and a review/approval record
- Shared and lab equipment directory with responsible person and maintenance information

**Built for a shared lab PC**
- Roles: Lab User, Inventory Editor, Inventory Manager, Super Admin; sign-in with an account name and a 6-digit PIN
- Several people can work at the same time; a change made by someone else is detected before you save, so nobody overwrites another person's work
- Audit log, automatic backups, one-click **Update from GitHub** and **Roll back**
- Help pages written for each role (`docs/help/`)

## Screenshots

*Screenshots with the demo data set are coming with the first public release.*

## Quick start

**Requirements:** [R](https://cran.r-project.org/) 4.2 or newer. Windows is the main target (the administrator menu and auto-start scripts are `.bat` files); the app itself also runs on Linux and macOS.

```bash
git clone https://github.com/HIUWAHWONG/GuLab-WetLab-Hub.git
cd GuLab-WetLab-Hub
Rscript tools/install_packages.R
```

Then put a data folder in place (see below) and start the app:

- **Windows:** double-click `START_HERE_GuLab_Inventory.bat`, or use `GuLab_Admin.bat` for the full administrator menu (start/stop, keep running, backup, update, roll back).
- **Any system:** `GULAB_PORT=8080 GULAB_LAUNCH_BROWSER=true Rscript run_server.R`, then open http://localhost:8080.

### Data folder

Lab data is never part of this repository. The app reads its data folder from the `GULAB_DATA_ROOT` environment variable (default: `data/` inside the app folder). It holds one Excel workbook per module, grouped in `inventory/`, `workflow/`, `system/` and `reference/`.

A ready-to-use **demo data set** with fictional items, users and tanks is in preparation and will ship with the first public release, so you can try every page without entering anything.

## Configuration for your lab

Everything that belongs to one particular lab or institution lives in a single file on the lab PC, `<data folder>/system/site_config.R`. It is never committed. Copy [`docs/site_config.example.R`](docs/site_config.example.R) and fill in what you need:

| Setting | Used for |
|---|---|
| `account_label`, `inst_short`, `inst_name` | Wording on the sign-in page and tank identity cards (e.g. "account name", "Institution") |
| `erp_host`, `erp_site` | ERP purchasing sync (leave the defaults to switch it off) |
| `nas_unc` | Network share for protocol files and requisition folders |
| `ship_to`, `default_operator`, `known_users` | Defaults on purchase requests |
| `site_building`, `site_department`, `site_pi`, `alarm_*`, `ln2_ident_seeds` | Equipment alarm forms and tank identity cards |

Any key you leave out falls back to a neutral default, and the matching feature stays empty or switched off.

## Deployment on a shared lab PC

See [`docs/DEPLOY_SHARED_PC.md`](docs/DEPLOY_SHARED_PC.md) for the checklist: IT requests, folder layout, keeping the app running after a restart, and backups to a network share.

## Updating

Administrators update from **System > Update**: the app checks this repository, installs the newer version, keeps all data, saves the previous program files and restarts. **Roll back** restores the previous version. Every release is described in [`CHANGELOG.md`](CHANGELOG.md).

## Privacy and data protection

- All data stays on the lab PC (and the backup location you choose). The app has no telemetry.
- The repository contains code only. Institution-specific details (server names, network paths, people, phone numbers) live in the local `site_config.R`.
- Wet Lab Hub is a wet-lab operations tool. Do **not** store identifiable patient information in it; use de-identified sample codes.

## Roadmap

- [ ] Demo data set and screenshots
- [ ] Open-source license (being confirmed with the institution)
- [ ] Automated tests and continuous integration
- [ ] Core data layer packaged as an R package
- [ ] Link with the lab's sample and sequencing data portal (sample intake, storage and sequencing in one record)
- [ ] Docker image

## Contributing

Bug reports, questions and ideas are welcome. Please open an [issue](https://github.com/HIUWAHWONG/GuLab-WetLab-Hub/issues); see [`CONTRIBUTING.md`](CONTRIBUTING.md).

## Citation

If Wet Lab Hub helps your lab, please cite it; see [`CITATION.cff`](CITATION.cff) (GitHub shows a "Cite this repository" button).

## License

The license is being confirmed with City of Hope's Office of Technology Licensing and will be added before the first public release. Until then, all rights are reserved.
