# Gu Lab Wet Lab Hub changelog

## v1.19.0 (2026-12-29)
- Xook UpSet plot: the input is now an editable multi-column Table (default) with a Lists switch. Each column is a set (first row = set name, with a colour dot); click any cell to edit, press Ctrl/Cmd+V to paste several columns from Excel (extra columns add sets, up to 8), open or drop a .csv/.tsv/.txt file, and use + Add row, + Add set and Download CSV. Repeated names are counted once and flagged under the table. Lists mode keeps the original accordion, and the two stay in sync both ways.
- UpSet plot style fixes: the left input boxes have 12 px left padding, and the result summary line (Hypoxia n = 15; ...) sits on its own row with Pin baseline, + Log and Copy grouped underneath.
- Added through the /xook mount only (www/upset-table.css + upset-table.js); Xook files are not modified.

## v1.18.0 (2026-12-29)
- Xook home: the category tab bar no longer shows the native horizontal scrollbar or the clipped grey stub at its right end (scrolling by touch/wheel still works). On wide desktop screens (1500 px and up) the page is a little wider and the tabs a little tighter, so All ... Reference tables (20) fit on one row; between 1100 and 1500 px the sidebar leaves less room, so the row can still scroll sideways, without a scrollbar.
- The text arrows on the Xook home (quick-start cards, "Open tool", the Recipes / Guides / Reference tables tab links) are now 12-14 px line SVG icons.
- Done by adding `www/xook-home.css/js` to served /xook pages only; nothing inside the Xook folder is changed.

## v1.17.0 (2026-12-29)
- Xook two-column workbenches (Western blot panel composer etc.): the right-hand preview/result column is now sticky (top 20 px, scrolls internally if taller than the window) at 900 px and wider, so it stays in view while the long parameter list on the left is scrolled.
- Strip cards: Strip name and Ladder markers are bottom-aligned, Ladder markers gets a full-width row so kDa@y coordinates are not cut off, and Move up / Move down / Remove share the full width equally with Remove in a restrained red outline.
- Added through the /xook mount only (www/workbench.css + workbench.js); Xook files are not modified.

## v1.16.0 (2026-12-29)
- Every native "Choose file / No file chosen" input is replaced by one minimal dashed dropzone (upload icon, Select files / Browse images button, drag highlight, "Processed locally in browser"), 14 px above the next field. Applies to Wet Hub pages and, via the /xook mount, to Xook pages (Western blot panel composer, Chromatogram viewer).
- Western blot panel composer (as served by Wet Hub): Load demo blots becomes a quiet blue-outline button next to a red-outline Clear all; the INPUTS card header can no longer overflow the card.
- Xook folder files are not modified: the CSS/JS is added to the served HTML only.

## v1.15.1 (2026-12-28)
- Requisitions table: the operator column now reads the stored Order Operator field (the same one as the Edit request dropdown), header "Order Operator", login suffix removed, "\u2014" when empty; it no longer shows the unrelated Request Operator value.
- The "Merged: N reqs" badge shows only for 2 or more requests and sits at the right of the second line, so the Supplier stays visible.
- Modal bodies scroll (max-height 78vh) so the bottom date and delivery fields of Edit request / New lab request are reachable.

## v1.15.0 (2026-12-28)
- Requisitions table rebuilt as six two-line columns: Item & Supplier | Requester & Date | Total & Project (right aligned) | Status | ERP & PO Tracking | Priority (about 940 px in total). No field was removed: Supplier, Request Date, Quantity and Project are shown on the second line of the stacked cells, and More > Columns still lets you show every raw column on its own (a second line is not repeated once its raw column is shown).
- Fixed table layout (`table-layout: fixed`), no wrapping or vertical letters, fixed 50 px rows; below 1100 px the table container scrolls sideways instead of squeezing columns. The ERP second line (`0/1 received`, ETA) is no longer clipped; "Awaiting ERP" is soft violet.
- Requester shows the full name on one line (login suffix only in the hover text).
- Top bar: status chips and the two funding capsules share row 1 (capsules shorten to whole dollars); the sidebar can no longer be clipped at the left edge.
- Tests: SELF_TEST parse check and PHASE4_TEST pass; page checked in a browser at 1366 and 1000 px (V160/V1100/SELF_TEST data checks need real cell-line files and fail on main in the sandbox too).

## v1.14.0 (2026-12-28)
- Idle-time warm-up after sign-in: once the first screen is ready, the data tables are read and the Inventory, Requisitions, LN2 and Physical count pages are started one at a time in the background, so the first visit to them no longer waits.
- Switches: `GULAB_PRELOAD_DATA=0` turns off the table preload, `GULAB_PREWARM_MODULES=0` turns off the page warm-up.

## v1.13.0 (2026-12-28)
- Faster sign-in: the first sign-in after a restart took about 9.7 s on the sandbox (7.8 s inside the session itself); it now takes about 2.1 s, and later sign-ins are as fast.
- Cause found with the new profiler: R compiled every observer/render closure of each new session on the spot (about 5 s), and all 15+ page modules started at sign-in. Page modules now start the first time their page is opened, and the compiler is paused until the first screen is sent (`R/startup_tuning.R`; `GULAB_JIT_PAUSE=0` turns the pause off).
- The page theme (Sass) is pre-rendered in the background right after the port opens, so the first visitor no longer waits about 0.8 s for it (`GULAB_PREWARM_UI=0` turns it off).
- Start-up dependency check looks at the installed library instead of loading 18 packages (about 0.4 s less).
- The administrator "new version on GitHub" check no longer runs during sign-in (waits 20 s; timeout 4 s), so a blocked internet route cannot stall the first screen.
- No external CDN, font or update URL is used by the pages (checked: all assets are served locally). Dashboard tables are server-side; the other tables are not computed until their page is opened.
- New optional profiler: set `GULAB_PROFILE_BOOT=1` (see `tools\Profile_Startup.bat`) to print a per-phase startup table; off by default.
- Tests: DEPS_TEST, V176_TEST, PHASE4_TEST pass; every sidebar page was opened in a browser before and after with identical results (V1100_TEST fails on main in the sandbox as well).

## v1.12.0 (2026-12-28)
- New "precision instrument" theme: cool grey canvas, white cards with 1px slate borders (6px), 5px controls and badges, deep cobalt primary buttons, white secondary buttons.
- Requisitions: Status and Priority are white nameplates with a status-colour left bar (no pastel fills); Priority is wide enough for "Medium" and Status for the longest value.
- ERP order, PO and project numbers use a monospace face; PO numbers are slate nameplates.
- Supplier / Vendor and Item Description show at most two lines (full text on hover).
- Budget plates: white with a left status bar; amber from 80% and red from 90% (was 70% and above 90%).

## v1.11.7 (2026-12-28)
- New optional HTTPS companion `tools\https_bridge.ps1`: listens on port 443 with a self-signed certificate (auto-created in `certs\` for the PC name, its FQDN e.g. coh32167.coh.org, and localhost) and pipes everything (paths, query strings, WebSockets) to http://127.0.0.1:80. Fixes Edge/Chrome auto-upgrading `http://coh32167/xook/` to https and getting "connection refused". `run_server.R` and port 80 are unchanged; plain http keeps working. Needs only Windows PowerShell 5.1 (no downloads). Browsers show a one-time certificate warning (or import `certs\gulab_https.cer`).
- `GuLab_Watchdog.bat` starts the bridge whenever 443 is not listening (set `GULAB_HTTPS=0` to disable). Admin > Repair now also checks the certificate, the firewall rule (created when run as Administrator, otherwise just reported) and port 443. Log: `logs\https_bridge.log`.

## v1.11.6 (2026-12-24)
- Year rollover: audited the app for hard-coded years (none in logic; IDs/periods are date-derived). Sessions left open past midnight/New Year now refresh the current date every minute, so the dashboard budget panel and Funding "Annual/Monthly/Quarterly" periods switch to 2027 automatically without a restart.

## v1.11.5 (2026-12-23)
- Xook: static assets are served with `Cache-Control: no-cache, must-revalidate`, so a refresh always shows files newly synced into the Xook folder. (Clean-URL `.html` fallback was already in v1.11.2.)

## v1.11.4 (2026-12-23)
- Sidebar regrouped by workflow: Dashboard / Find, STORAGE & CRYO, PURCHASING, ASSETS & STOCK, PROCEDURES & TOOLS, ADMIN. Uniform group-title spacing (18px/6px, 10.5px, #64748B).
- "Xook" is now "Xook Calculators ↗", styled like every other nav item (36px, 8px radius, no blue/underline, small muted arrow, same glass hover).

## v1.11.3 (2026-12-23)
- Auto-update no longer stops with "Checked-out branch is 'fatal: ambiguous argument HEAD...'". A folder whose git repo has no valid HEAD, or a detached HEAD, is now treated as a non-git folder and updates through the verified GitHub download (data untouched, backup + roll back as before). Branch is read with `symbolic-ref`, never parsed from error text.
- New `tools\Repair_Update.bat`: sets a broken `.git` aside (renamed `.git_broken_<time>`, nothing deleted) so the updater can run.

## v1.11.2 (2026-12-23)
- Xook: clean URLs now work on refresh. If `/xook/<path>` (or the root-relative fallback) has no exact file and does not end in `.html`, `<path>.html` is served (e.g. `/xook/fcs-viewer-calculator` -> `fcs-viewer-calculator.html`) before returning 404.

## v1.11.1 (2026-12-23)
- Xook: removed the wide dashboard banner card; added a sidebar item "Xook" under LAB PROCEDURES (below Protocols), opening `/xook/` in a new tab.

## v1.11.0 (2026-12-23)
Xook Lab mounted inside Wet Hub (read-only; nothing in the Xook folder is changed).
- `/xook/` serves `C:\INV\Xook\index.html` and `/xook/<path>` serves `C:\INV\Xook\<path>` on Wet Hub's own port, so remote users reach it too. Folder is configurable with `GULAB_XOOK_DIR`; if it does not exist the mount and the card are off.
- Low-priority fallback after all Wet Hub routes and assets: Xook's root-relative links (`/js/...`, `/css/...`, `/seo/...`, `/guides.html`, `/fcs-viewer-calculator.html`) resolve to files in the Xook folder. Wet Hub's `/` is untouched. Dot-folders (`.git`) and `..` paths are blocked.
- `/sw.js` and `/xook/sw.js` return a no-op worker so Xook's PWA never takes over Wet Hub or caches pages.
- Dashboard entry card "Xook Lab Calculators & Data Tube" (opens `/xook/` in a new tab).
- Note: `/xook` has no Wet Hub login, same as the port itself.

## v1.10.0 (2026-12-22)
Inventory policy and restock loop.
- **Replenishment policy columns** (idempotent, backed up to `backups/phase3_columns/` first): `Replenishment Mode` (Critical / Scheduled / On-Demand), `Target Max Stock`, `Pack Multiplier`, `Storage Temp` on every INV_* table with a stock quantity (not INV_PC / INV_Equipment). First-time defaults: Minimum Stock > 0 -> Critical; Consumables without a minimum -> Scheduled; otherwise On-Demand. Target = max(2 x Minimum, stock, 1); Pack Multiplier = 1; Storage Temp guessed from the location code. Mode and Temp are double-click dropdowns and appear in the detail drawer and forms.
- **Warnings**: Low Stock now fires only for Critical items (or old rows with a blank mode and Minimum Stock > 0) at or below the minimum. Scheduled items go to the periodic restock list only; On-Demand never warns. Expiry warnings are unchanged. Tables without the new column keep the old rule.
- **Batch Classify & Policy** (Inventory > More): filter by category, mode, temperature and keyword, tick rows, set Mode / Minimum / Target / Pack Multiplier / Temp in one save (Audit Log). A second tab merges duplicate Catalog # rows (quantities added to the first row; the table is copied to `backups/inv_merge/` and removed rows are archived as CSV first).
- **On Order**: a soft blue `On Order: +N (ETA ...)` pill next to the stock in All categories and in every category view, from open requisitions with the same linked Stock Item ID or the same Catalog # (Requested through Partially Received). `Re-order` first shows the open order(s) and asks before opening the request form.
- **Periodic Restock**: `Periodic Restock (N)` chip on the Requisitions overview row for Scheduled items where stock + on order < Target Max Stock. Suggested order qty = (Target - Current - On Order) / Pack Multiplier, editable, one funding project, creates `Requested` orders pre-linked to the inventory item.
- **Receiving**: the Add to inventory dialog finds the item by the linked Stock Item ID, then by Catalog #; quantity x Pack Multiplier (shown as `1 BX x 10 = +10`); optional new Lot # and Expiration Date (an earlier expiry replaces the old one); Latest Inventory Date set to today. The batch dialog also applies the Pack Multiplier.
- **Fast store (completes v1.7.6)**: every workbook was already tracked; now also flushed to .xlsx on service stop and before the split-data ZIP export; the background exporter waits 2 s so quick edits are written once; a small grey `Synced to Excel` / `Syncing .xlsx...` dot in the top bar.
- Tests: `Rscript tools/V1100_TEST.R <test data dir>` (42 checks).

## v1.9.2 (2026-12-22)
- Requisitions: the yellow "received orders not in inventory" banner is now a compact green `N to stock →` pill on the overview row (same action: Link & add to inventory). New `Needs Info` stage chip. Removed the unused `output$metrics` block.
- Already in place and unchanged: two-layer toolbar, vertical status checklist, mandatory Canceled / Needs Info reasons, Sync with ERP pairing dialog, original request snapshots.

## v1.9.1 (2026-12-22)
- Requisitions: the ERP Order column is now "ERP & PO Tracking": purple `Awaiting ERP · Nd` pill, or bold ERP id + green PO pill with a small `x/y received · ETA` line. Request Date and Supplier replace the separate ERP Requisition / PO Number columns by default (still available under Columns). Double-click editing of the ERP requisition now works on the merged column.
- Dashboard "Requisitions still waiting": Item | Requester | Status | ERP / PO | Waiting | Total; items older than 7 days get a soft amber dot; hover shows the full item name.
- Inventory: new `+1` quick button next to `-1` (writes a Usage row, refreshes Last Updated, shows a "Stock updated" toast).
- LN2 safeguards (skip occupied slots, Overwrite existing, clear confirmation, Undo) were already in v1.8.x and are unchanged.

## v1.9.0 (2026-12-22)
Calm design layer. No schema, data or workflow changes.
- New `ui_gentle_hint()` (one slim line with a soft blue rule) replaces plain notes in the New request form; ERP fields note reads "Optional ERP & accounting fields".
- Friendlier empty states (`empty_state()` with icon, `ui_empty_card()` with one action).
- Bottom-right toast (`gulab_toast()`, `window.gulabToast`): every copy-to-clipboard shows "Copied to clipboard"; Shiny notifications now use the same light pill style instead of black blocks.
- Dashboard: 380px action column; new Lab Pulse card (new requests, LN2 used, to stock in 7 days, plus 4 latest activity rows); project budgets use a Spent / Committed / Available segmented bar with a remaining-% pill; zero counts fade to light grey.
- CSS: canvas/card tokens, tabular numbers, selectize height fix, light buttons.

## v1.8.3 (2026-12-22)
- New lab request form rebuilt as a clean 12-column grid (no more patching the old layout): one Quantity and one Unit box, the Requester dropdown no longer covers the item field (selectize height is auto), and the Product link "Open" button stays inside the dialog.
- Removed duplicate `metrics` / `stock_banner` code in the requisitions module.
- Plain wording: "Unit (e.g. EA, BX)", simpler Purchase category names, ERP-only fields grouped under "For Buyer / Admin use only".
- Request drawer and list show the stage line "1. Lab Requested -> 2. ERP Ordered [ID / PO] -> 3. Received"; unlinked requests read "Awaiting ERP order".
- One final design layer in gulab-core.css: 34px controls, danger buttons, modal widths 860 / 1240 / 460, status badges; removed conflicting old input/button rules.
- One-line hint above each core workspace; dates shown and saved as YYYY-MM-DD (MM/DD/YYYY is still accepted when typed).

## v1.8.2 (2026-12-22)
New lab request form rebuilt on a 12-column grid sized to field content (several short fields per row). No schema or data changes.
- Row 1 Requester / Request type / Item type (4:5:3); row 2 Item description / Product link (7:5) with a light `Open` button that opens the link in a new tab (greyed out until the box holds a valid http/https URL); row 3 Quantity, Unit, Unit price and a live `Estimated total` on the same line (2:2:3:5); row 4 Suggested supplier / Catalog # / Package size (5:4:3); row 5 Operator / Request date / Delivery location (3:3:6); row 6 Category / Funding project / Quote PDF (3:4:5); row 7 Priority, Physical state, Purpose.
- Row gap 10px, column gap 12px; narrow windows fall back to 2 columns, then 1. Delivery contact, Ship to, other notes and the rarely used supplier fields moved into `More`.

## v1.8.1 (2026-12-22)
Softer buttons and a more compact New lab request form. CSS only; no schema or data changes.
- Primary buttons (`Submit request`, `New request`, Save, etc.) are now light blue (`#EEF4FF`, text `#1E40AF`, border `#BFDBFE`, slightly darker on hover) instead of solid black. Secondary buttons are light grey-white with a thin border, 6px radius, 32px height.
- New lab request dialog: 860px wide, tighter row/label spacing, 34px inputs, slimmer intro bar.

## v1.8.0 (2026-12-21)
LN2 Box map: simpler top bar, no Batch mode, direct click / drag selection, and safety nets against slips. No schema or data changes.
- **No more Batch button.** Click a slot to select it; drag a rectangle (or Ctrl/Cmd-click to add, Shift-click for a range) to select several. Esc or a click on empty space clears the selection. A selection bar under the top bar shows `N selected (K empty / M filled)` and only the actions that make sense: one filled slot = Details / Edit, **Copy to...**, Take out, Print; one empty slot = Put in; several = Fill K empty, Copy to empties, Clear, Print. The bar has a fixed height so the grid never jumps while dragging.
- **One tidy top bar**, same width as the 9x9 grid: left `Rack 1 / Box 1`, `68 / 81`, clickable `Owner: Unassigned`; right `Undo`, `Note` (dot when the box has a note), `Copy`, `Move`, `Print` (same height and border, no text links).
- **Undo** keeps the last 3 changes of the session (put in, take out, clear, copy, box move) and puts the slots and stock back in one click; greyed out when there is nothing to undo. The 5-second toast Undo uses the same stack.
- **Copy**: pick a source vial (Copy button or `Copy to...`), then click or drag over targets and press Paste. The source may be in another box (switch box while copy mode is on). Logged as one Put-in entry ("Copied from ..."), stock updated, undoable.
- **Safety**: copying or filling only fills empty slots and skips occupied ones (the message says how many were filled and skipped); replacing needs the `Overwrite existing` tick, and replaced vials are logged as taken out. Clearing one vial is immediate; clearing two or more asks first ("About to clear M vials from Rack X / Box Y (incl. ...)"). Names are trimmed and an empty name is refused, so no ghost tubes. Print with nothing selected prints a label for every vial in the box.
- Freezer layouts are unchanged (they still use their own toolbar).
- Test: `tools/V180_UI_TEST.js` (drag select, copy skip/overwrite, clear confirm, undo) against a sandbox data folder.

## v1.7.6 (2026-12-21)
Faster saves and page loads: a fast local copy of every data sheet, with the Excel files written silently in the background. No schema changes; the `.xlsx` files keep their names, folders and layout.
- **Where the time went** (3,000 rows x 25 columns, same machine): a save spent 0.5 s writing the xlsx (1.5 s for Requisitions / Funding / Settings, which also read it back to verify) and 2.9-4.6 s at 10,000 rows; reading an xlsx took 0.2 s (0.8 s at 10,000 rows). The tank CSV files read in ~80 ms even at 20,000 rows, so they are unchanged.
- **Now**: each sheet also lives in `<data>\.fast\` (binary, safe to delete). Reads come from it (about 10x faster) and a save writes it and returns (about 30 ms instead of 0.5-4.6 s). A separate background process (`tools/fast_export.R`) then writes the `.xlsx` right after, normally within a second or two, so the folder always ends up with the latest Excel files.
- **Safety**: the fast copy is used only while the `.xlsx` is the file the app last saw. If anyone edits or replaces an `.xlsx` (Excel, another tool, an import), the `.xlsx` wins and the fast copy is rebuilt from it; a save that had not been exported yet is kept in `backups\fast_conflicts\`. The exporter writes to a temp file and renames it over the `.xlsx` under the same `.lock` the saves use, so a crash or kill leaves the old `.xlsx` intact and the export is simply redone (also after a restart). If an `.xlsx` is open in Excel the rename waits and retries.
- **First start**: one timestamped copy of every `.xlsx` is taken to `backups\fast_store_migration_<time>\` (marker `.fast\MIGRATED.json`; never repeated). Snapshots flush pending exports first.
- **Switch off** any time: set `GULAB_FAST_STORE=false` and restart; pending exports are flushed to the `.xlsx` first and everything works as before. `GULAB_FAST_EXPORT=sync` exports inside the app instead of a background process.
- Tests: `tools/V176_TEST.R` (parity with xlsx, edit-outside-the-app, hard kill of the exporter mid-write, lock, off switch).

## v1.7.5 (2026-12-21)
LN2 Tank 1 / Tank 2 top bar. UI only; no data or schema changes.
- The tank page now opens on **All boxes** (My boxes is one click away; the choice is still remembered while the page is open).
- The rack row and the box row have `Rack` / `Box` labels on the left and share a light tinted container; their right edge lines up exactly with the Slots Layout card below (the tools stay above Recent activity).

## v1.7.4 (2026-12-21)
Quote PDFs are filed into the ERP order folder. No schema changes.
- A quote uploaded in New lab request is held in `data/quotes/_pending/`. As soon as the request has an ERP Business Unit + Requisition ID (any save path), the existing order folder logic (`<root>\\<BU><ERP ID>`, root = `GULAB_REQ_FOLDER_ROOT`, default `...\\Requisitions_Inventory\\00_Requisitions`) is used: the folder is created if needed, the PDF is copied in, the size is verified, the pending file is removed, and `Quote / Document Link` becomes `00_Requisitions/<BU><ID>/<file>.pdf` with a history entry.
- Failures (lab drive unreachable, etc.) never block saving: the pending file stays. The request drawer shows `Quote not filed yet` with a Retry button (managers); `More > File quotes now` retries all pending quotes. Everything is idempotent.
- The drawer download link works for pending and filed quotes. Tests: `tools/V174_TEST.R`.

## v1.7.3 (2026-12-21)
New lab request form and Quote PDF upload. No schema changes; ERP field names are unchanged.
- **Form order**: item description, quantity / UOM, unit price (with live `Unit price x Quantity` subtotal), supplier, catalog # and product link come first; "Supplier, priority and delivery" is now open by default. Item label is just `Item / service description`.
- **Unit price**: the form asks for `Unit price (USD)`; the existing `Total Price` is saved as unit price x quantity (services = 1 EA) and `Price Per UOM` as the unit price.
- **Defaults / Optional labels**: delivery location is pre-filled with `1218 S 5th Ave, Monrovia, CA 91016, City of Hope/BRC, Room1160 Bench 15-18` (override with `default_delivery_location` in site config); `Funding project (Optional)`, `Priority (Optional)` with an internal-reference note, and `Physical state (Optional)` moved to the end.
- **Quote PDF**: the quote link box became a PDF upload (Optional). Files are saved as `data/quotes/<Record ID>_<YYYYMMDD>_<item>.pdf`; the record's `Quote / Document Link` keeps the relative path (`quotes/...`). The request drawer shows a download link; replacing a quote moves the old file to `quotes/_replaced/`. Existing links stay untouched. Tests: `tools/V172_TEST.R`.

## v1.7.2 (2026-12-21)
LN2 moves are logged and undoable.
- Single-slot moves (slot editor) now appear in Recent activity as a Move row with `old -> new` position and have one-click Undo.
- Box Move / swap records Undo data; undo now works when a swap re-uses its own old slot keys.
- Box owners (not only inventory managers) can see and use Box Move on their own boxes.

## v1.7.1 (2026-12-21)
UI only; no data or schema changes.
- **Sidebar**: restored the deep navy (#0F172A) sidebar with sky-blue active item (replaces the v1.7.0 off-white sidebar).
- **Requested tag**: `Requested` status now renders as a violet badge, clearly distinct from the amber Open/Pending and the blue/green later states.
- **Request vs ERP order**: new `ERP Order` column in Requisitions (shown by default, next to Status): `Not ordered` (violet, italic) for requests with no ERP number / PO / link, otherwise a green `ERP <BU/ID>` with status, received/ordered quantity and PO underneath. The drawer shows a matching card on plain requests ("Request - not ordered in ERP yet" or "Request linked to an ERP order" with order status, received / ordered and PO).

## v1.7.0 (2026-12-21)
Dashboard redesign, Requisitions actionability, unified minimalist theme. No data or schema changes.
- **Theme**: sidebar is now warm off-white (#F8F7F4) with a 1px hairline (#E6E4DF), slate text (#1F2937) and a soft active pill (#EFECE6) on the white canvas.
- **Dashboard** (`R/module_dashboard.R`): 4-card quick-action strip (+ New Request, LN2 Tanks, Quick Inventory, Protocols) under the search bar; 40/60 role-based body. Lab users see My Active Requests + My LN2 Boxes on the left; admins see Action Items on the left and Project Budgets (spent / remaining) over "Requisitions still waiting" on the right. Date and Status columns have fixed widths so Expected Delivery is not clipped.
- **Requisitions**: Status column is 170px (full "PO(s) Dispatched"). Merged / linked requests appear as clickable sub-chips under Item Description (e.g. `↳ GULAB-REQ-00000120 (Yi Zhang)`) that open the drawer on that record. With **Requests pool** active, rows get checkboxes and a bar with **Merge Selected / Needs Info / Cancel Selected** (reasons required, results reported per request). With **ERP orders** active, unlinked ERP rows get a **+ Link Request** chip.

## v1.6.15 (2026-12-21)
Merged-request visibility in Requisitions (single sheet, no new tabs).
- New top chips **Requests pool** (Requested / Needs Info / Merged) and **ERP orders** (rows with an ERP Requisition ID), with counts.
- Table badges: Merged rows show `↳ <ERP id>` next to Status; ERP-linked rows with linked requests show `Merged: N reqs` next to ERP Requisition. Hover shows the target order's live status and ETA, or each included request.
- Drawer: always-visible relationship card above Purchasing and delivery (Open ERP Order / Included Requests with View jump links) replaces the one-line "Linked requests".
- Relations come from shared ERP Business Unit + Requisition ID, Linked Orders and Merged Group. No data or schema changes.

## v1.6.14 (2026-12-18)
Undo on every Recent activity row (LN2 Tanks and Freezer Layouts).
- New **Undo** link on each Take out / Put in / Move row (Batch operations included; one row per item). Opens a small confirm; undone rows show **Undone** and cannot be undone twice.
- Undo puts the vial slot(s) back (take-out) or removes them (put-in), then restores Stock Quantity and location summary through the existing stock/sync paths. The original row is never deleted: a new "Tank Void" ledger row and an "LN2 undo" audit entry are added.
- **Conflict check**: if a slot was refilled, emptied, moved or edited since, the undo is refused with a clear message and nothing is changed.
- **Permissions**: the person who made the entry (same day) or an inventory manager, same as Void.
- Slots are remembered per entry in a new sidecar `tanks/tank_undo.csv`; `tank_slots.csv` and Usage columns are unchanged. Entries made before this version have no recorded slots, so their undo fixes stock only (the dialog says so). A timestamped copy of `tank_slots.csv` goes to `backups/ln2_undo/` before every slot restore.
- Not covered: Box Owner changes and slot edits are not Recent activity rows. Undoing a put-in does not reopen an earlier "Will return" take-out.
- Test: `Rscript tools/V1614_TEST.R`.

## v1.6.13 (2026-12-18)
Box toolbar is now a mode switch (LN2 Tanks and Freezer Layouts). Display only; no data logic changed.
- Normal bar: Rack/Box, 0/81, Box Owner, Note, Move, **Batch** toggle, **Print** (Take out / Put in appear only when the selection fits).
- Batch bar replaces the row: **N selected** pill (slot list on hover), one **Select ▾** menu (Empty / Occupied / Clear), **Put In (N)** / **Take Out (N)** only when relevant, **Exit Batch**.

## v1.6.12 (2026-12-18)
Batch put in / take out for 81-slot boxes (LN2 Tanks and Freezer Layouts share the grid).
- New **Batch Select** toggle in the box toolbar. Off = unchanged single-click behaviour. On = clicks toggle several slots; **Select Empty**, **Select Occupied** and **Clear** shortcuts appear.
- **Batch Put In (N)** (N = selected empty slots): one form (name, passage/type, owner, date, notes), one write for all slots.
- **Batch Take Out (N)** (N = selected filled slots): confirm list of names + slot positions with an optional note, one write for all slots.
- Reuses the existing slot write paths: `tank_slots.csv` fields, Usage ledger and audit log formats unchanged; inventory Stock Quantity stays in sync. Files: `R/module_ln2.R`, `R/phase3.R`, `R/comp_grid.R` (shared grid helpers `grid_click_js`, `grid_batch_js`, `grid_batch_bar`), `www/gulab-core.css`.

## v1.6.11 (2026-12-17)
Refactor only: Shiny-free requisition capture parsers moved to `R/domain_requisitions.R`.
- `requisition_capture_word_boxes`, `requisition_capture_layout_text`, `requisition_capture_pdf_words`, `requisition_capture_web_text` moved verbatim (names, signatures, behaviour unchanged). Status filtering, funding, lead-time, category and stock-in logic live in other files and were left in place.

## v1.6.10 (2026-12-17)
Midnight blue sidebar (CSS only).
- `--bg-sidebar` is now `#0F172A`; group headings `#94A3B8`, nav text `#CBD5E1`, hover `rgba(255,255,255,.08)`, active `rgba(56,189,248,.16)` with `#38BDF8` indicator and white text; GL badge and bottom status card adapted. Main canvas stays white.

## v1.6.9 (2026-12-17)
Unified minimalist design tokens (CSS only).
- `www/gulab-core.css` defines `--bg-sidebar #F9F9F8`, `--bg-canvas #FFFFFF`, `--bg-subtle #F3F4F6`, `--border-hairline #E5E7EB`, `--text-primary #111827`, `--text-muted #6B7280`, `--btn-primary #111827`; older `--gc-*` / `--gl-*` variables now alias them.
- Sidebar (warm gray), top bar, table rows/headers, filter capsules, progress tracks and all modals use the tokens with 1px hairlines instead of shadows; primary buttons are black; tabular-nums everywhere.
- `www/ln2.css` no longer exists (it was merged into `gulab-core.css` in v1.5.0), so there was nothing to de-duplicate there.

## v1.6.8 (2026-12-17)
Requisition Category, equipment stock-in, wrapping toolbar.
- New `Category` column on Requisitions (Reagents, Consumables, Antibodies, Primers & Oligos, Cell Lines & PDXs, Equipment, Non-inventory / Service) with a dropdown in `+ New request` and Request details. Old workbooks gain the column automatically.
- One-time idempotent startup backfill of empty Category by Item Description keywords (freezer/centrifuge, antibody/hrp, primer/oligo, proteomics/sequencing, else Reagents); `workflow/Requisitions.xlsx` is backed up to `backups/requisition_category/` first.
- Batch stock-in modal: action preset from Category (Equipment -> Add to Equipment, writes Lab equipment; Non-inventory / Service -> Not for inventory; catalog/name match -> Link to existing; else Create new item). The searchable item picker (ID | name | Cat#) shows only for Link to existing; category-for-new only for Create new.
- Requisitions toolbar wraps on narrow windows.

## v1.6.7 (2026-12-17)
Linked orders dropdown reformat; batch stock-in modal width.
- `Mark handled / merge` > `Linked orders` options now start with the Item Description, e.g. `UCLA Proteomics | 30000/9300317998 · Project 2014233 · PO(s) Dispatched`. Saving the link copies the request's `Requester` and `Request Operator` onto the target order rows.
- Batch stock-in table keeps a readable width (Order column no longer wraps per letter) at half-screen.

## v1.6.6 (2026-12-17)
Batch stock-in table, Request Operator, wrapping Requisitions toolbar.
- `Link & add to inventory` now opens one scrollable table of all unstocked Received orders: checkbox (all selected), order info, action (Link to existing / Create new item / Not for inventory; auto-matched by Catalog # then exact name), category for new items (keyword guess), quantity. `Apply Selected (N items)` applies every ticked row; each row is idempotent (ledger-based) and saved atomically with the existing per-save backup, a failing row does not block the others (R/module_stock_link.R, `requisition_stock_apply_batch`).
- New `Request Operator` column (added to old workbooks automatically, available in `Columns`): `Sync with ERP` new/updated rows = Xiaohua Huang (an existing value on a matched request is kept; empty Requester/Operator are inherited from the matched request); web `+ New request`, `Order again`, edits and reviewed imports = Zhilian Jia.
- CSS: Requisitions top bars wrap with flex gap on half-width windows.

## v1.6.5 (2026-12-17)
Supplier ID is now a Requisitions column, and orders that already have a PO Number but no supplier are finally read.
- Cause of the missed orders: `gulab_erp_flow_select` (scope "active") dropped any ERP order whose local row already had a PO Number unless the status was active, and `gulab_erp_supplier_candidates` only looked at the ERP record's own PO (never the local PO Number) and treated Supplier ID + Supplier Name as "complete" without checking Supplier / Vendor. Now any local row with a PO Number and an empty Supplier ID or Supplier / Vendor is selected and queued regardless of status or PO change (still capped at 15 per run).
- Requisitions `Columns` menu: `Supplier ID` and `Supplier Name` appear right after `Supplier / Vendor` (off by default). The request detail shows both.
- Extractor: added Fluid fallbacks for `.ps_box-edit` / `.ps_box-control` label/value pairs and an `innerText` line reader scoped to the `PO information` block (label line followed by its value line). Mock DOM tests cover both.

## v1.6.4 (2026-12-17)
PO Inquiry (`PV_PO_LINE_INQ_FL`) extraction now handles both real page forms, and a real PO Date drives PO Dispatched At.
- Extractor (`gulab_erp_po_extract_js`, now async and run with `awaitPromise`): walks the page and all same-origin iframes (nested too). Form A (opens on the `PO information` block): PO Number, PO Date, Supplier ID, Supplier Name by PeopleSoft element id, else by label-adjacent cell; Line Number from `Requisition Lines` (default 1). Form B (list with `Request Line` + `Supplier Name` headers): PO Number and Supplier Name read per row, then `img[src*="PT_NUI_CHEVRON"]` is clicked once per distinct PO to read Supplier ID + PO Date from the detail block, and Back restores the list. Output carries `@@LINE` JSON rows read by the new `gulab_erp_parse_po_lines()`; plain-text parsing is still the fallback.
- Inactive tab: a "tab is inactive" page (or CDP error) makes the reader activate the background tab just for the read and re-activate the signed-in tab afterwards.
- A supplier name alone (no Supplier ID) now counts as found, so Supplier / Vendor autofill works from the list. Orders with several suppliers keep each distinct one (comma-joined, as PO numbers already are).
- PO Dispatched At (`requisition_stamp_lifecycle`): a PO Date, when present, is used as the stamp at the first Dispatched transition (fallback: that time, as before). An existing stamp is replaced only if it has a time of day (i.e. it was the "now" fallback), the order has reached a dispatched/received status, and its date differs from PO Date; date-only stamps (PO Date or hand-entered) are never changed, so this is idempotent.
- Tests: `tools/V162_DOM_TEST.js` (mock form A with ids, form A plain cells, form B list + chevron + Back, inactive page), `tools/V162_TEST.R` (25 checks).

## v1.6.3 (2026-12-17)
Bulk Rack / Box owner assignment for LN2 Tank 1, Tank 2 and every Freezer layout, wired into My boxes.
- Spec vs code: there was no stored Rack/Box owner before. `ln2_box_owners()` already read an `Owner` column from `tanks/tank_boxes.csv`, but `ln2_box_cols` did not include it, so it could never be saved and "My boxes" only fell back to the person who put most vials in. There is no `comp_grid.R`-level owner code and Freezer layouts (`R/phase3.R`, `freezer_layout_server`) had no My boxes filter or top bar at all; they are not part of the two-row LN2 bar.
- `tank_boxes.csv` gains an `Owner` column (legacy files are upgraded in memory on read; Box Note saves keep the owner; box move/swap carries it). A rack owner is derived: all boxes of the rack share one owner (shown as "Mixed" otherwise). Assigning a rack writes every box of it, empty ones too.
- `R/spatial_service.R`: `spatial_assign_owner`, `spatial_rack_owner`, `spatial_owner_of`, `spatial_member_names` (User_Access names + `site_config` `known_users`), the shared modal `spatial_owner_modal` and `spatial_owner_server`. Admin only (`inventory.add`: Super_Admin / Inventory_Manager). Audit log entry "Box owner assigned".
- LN2 pages: `👤 Owner: <rack owner / Assign>` button (28 px) in top-bar row 1, left of `items - Out`; `Box Owner: <name / Unassigned>` tag in the box header (click, admin only, opens the modal on By Boxes for that box). Freezer layouts: the same button and tag, plus new My boxes / All boxes toggle that hides other people's boxes.
- Modal: Assign to (members + Unassigned), By Racks (Bulk) with Select all Racks (current rack ticked), By Boxes in Current Rack with Select all Boxes (current box ticked), Save Assignment refreshes the bar and My boxes immediately.
- Tests: `tools/V163_TEST.R` (14 logic checks), `tools/V163_UI_TEST.js` (Tank 1, Tank 2, Freezer layout; bulk racks, multi boxes, tag, My boxes, two-row bar kept).

## v1.6.2 (2026-12-17)
Supplier ID / Name from the PO Inquiry page during Sync with ERP, Supplier / Vendor autofill, keyring-compatible credential saving. Most of the requested spec already existed (v1.6.0 columns, lifecycle stamps, Supplier Lead Time tab); only the gaps below were added.
- `R/erp_suppliers.R`: `gulab_erp_sync_suppliers(browser, records, df, limit = 15)` runs inside `gulab_erp_sync_read` right after `gulab_erp_sync_projects`. For orders with a PO (or status PO(s) Created / Dispatched / Partially Dispatched / Partially Received / Received / PO(s) Completed) and no Supplier ID + Name stored yet, it opens `PV_PO_LINE_INQ_FL` for that BU / requisition in a background tab of the signed-in session (same origin and `/psc/<site>/` as the open ERP tab, tab closed straight away), reads PO Number, PO Date, PO Status, Buyer, Supplier ID and Supplier Name from the page and its same-origin iframes, and merges them into the records. At most 15 orders per sync; a failure never blocks the sync. The page extractor is shared with `gulab_erp_read_pos` (`gulab_erp_po_extract_js`).
- `Supplier / Vendor` is filled from the supplier name: only when blank in the PO auto-fill (`gulab_erp_apply_pos`), and offered as a normal reviewed field in Sync with ERP when it differs. `Original *` snapshots, Ship To, notes and Merged Group are not touched.
- Credentials: `erp_cred_save` also mirrors to the Windows Credential Manager (keyring service `GuLab_ERP`, which `gulab_erp_cred()` reads first). Saving succeeds with either the vault or keyring, so a missing `sodium` no longer blocks it on a host that has keyring. The browser-to-host path (sealed box) still needs `sodium` on the host.
- Tests: `tools/V162_TEST.R` (16), `tools/V162_DOM_TEST.js` (mock PV_PO_LINE_INQ_FL DOM with iframe).

## v1.6.1 (2026-12-17)
ERP sync compliance guardrails (avoid SSO anomaly alerts). No multi-account "All accounts (Sequential sync)" feature exists in this codebase; the sync uses the single credential stored on the host, and a test now guards against a sequential multi-account option ever being added.
- 5-minute sign-in cooldown (`R/erp_queue.R`): an automatic ERP sign-in is attempted at most once per account per 5 minutes (state in `system/erp_autologin_last.json`); during the cooldown the sync waits for a manual sign-in instead of re-submitting the form.
- Session reuse: the host ERP browser now keeps a persistent profile (`erp_browser_profile/`, gitignored, falls back to a temporary profile if in use), and the sign-in form is only filled when ERP actually shows a sign-in page, so a still-valid session is read directly.
- Credentials dialog: light-gray notice "Only store credentials you are authorized to use on this workstation."
- Test: `tools/ERP_QUEUE_TEST.R`.

## v1.6.0 (2026-12-17)
Requisitions: funding capsule with a usage fill and a compact status filter. New: supplier columns, first-dispatch / first-receipt timestamps, Reports > Supplier Lead Time.
- Funding capsule (top right of Requisitions): the pill fills left to right with the project's usage; under 70% light blue, 70-90% light amber, over 90% light red. Text stays on top in tabular monospace digits.
- Status filter: a 34 px button (`Status: All` / `Status: 4 selected`) opens a white popover with every status and view as a vertical checkbox list plus `Active`, `All` and `Clear`. The old selectize is kept hidden as the single source of truth, so chips, defaults and Dashboard shortcuts behave as before.
- New request columns, added to old workbooks automatically and idempotently: `Supplier ID`, `Supplier Name`, `PO Dispatched At`, `Received At`. Supplier ID / Name are read in the same ERP purchase-order step as `PO Number` (the existing `PO Supplier *` columns are still filled) and shown in the ERP review list and the request detail.
- `PO Dispatched At` is stamped the first time a request reaches `PO(s) Dispatched`, `Received At` the first time it reaches `Received` or `PO(s) Completed`; any path (Sync with ERP, status dropdown, editor) because the stamp is applied in the single Requisitions save. An existing stamp is never overwritten. Older completed orders are backfilled from PO Date / Order Date, Received Date or Status Updated At (blank cells only).
- `Lead Time (Days)` = `as.numeric(difftime(Received At, PO Dispatched At, units = "days"))`, derived (not stored), shown in the request detail.
- Reports > `Supplier Lead Time`: Last 30 / 90 days / All time + supplier search, CSV and Excel export, a by-supplier table (Orders, Avg, Median, Min / Max Days, Last Received) and an order table (PO Number, Supplier, Item, PO Dispatched At, Received At, Lead Time).
- Test: `tools/V160_TEST.R`.

## v1.5.7 (2026-12-17)
LN2 top bar rebuilt as a 4-column grid for Tank 1 and Tank 2 (replaces the v1.5.6 wrapping approach). CSS only.
- Columns: 64 px radar | 68 px stack with `My boxes` over `All boxes` (28 px each, 4 px gap) | racks row over boxes row (`1fr`, `min-width: 0`, scrolls inside only if the screen is extremely narrow) | right tools (status + Quick guide, Box map | List | Tank care + Find a vial) with a 10 px gap, so they can never cover the last box.
- Racks and boxes are single `nowrap` rows on one shared left edge; box pills are compact (`B1 25%`) with the bottom progress bar. All 13 boxes of Tank 1 and all 12 racks / 12 boxes of the sandbox Tank 2 fit on one row at 1366 px and 1920 px without scrolling.
- Test: `tools/V156_UI_TEST.js` measures bounding boxes (one row, shared left edge, 68 x 28 stacked buttons, gap >= 10 px, no overlap, no scroll). The sandbox Tank 2 config has 12 boxes per rack, not 10.

## v1.5.6 (2026-12-16)
LN2 top bar: slim toggle, every box visible. CSS only.
- `My boxes | All boxes` is now a compact 26 px segmented control (light selected state instead of a big dark pill), vertically centered with the rack pills.
- The box row wraps onto extra lines instead of hiding boxes: all 13 boxes of Tank 1 and all of Tank 2 are visible at 1366 and 1920 px, and the row no longer runs under `Box map | List | Tank care`. Header height limit in `PHASE4_UI_TEST` is now 130 px (was 110) because the row may wrap.
- Test: `tools/V156_UI_TEST.js` (both tanks, 1366 and 1920 px).

## v1.5.5 (2026-12-16)
R packages are checked and installed at start, and the Sync with ERP dialog is two layers. No data migration; the ERP reading code (`R/module_erp_flow.R`) is untouched.
- Dependencies: new `R/deps.R` (`gulab_ensure_dependencies()`), used at the top of `app.R` and by the new `tools/Install_Dependencies.R` (`tools/install_packages.R` now forwards to it). Missing required packages are installed silently with `install.packages(quiet = TRUE)` from `https://cloud.r-project.org` (override with `GULAB_CRAN_REPO`; `GULAB_AUTO_INSTALL=0` turns installing off). Offline or read-only library: one clear `[deps]` log line and the app still starts. Required list comes from a scan of `app.R`, `R/*.R`, `tools/*.R`; optional packages (`chromote`, `pdftools`, `tesseract`, `keyring`) are only reported, never auto-installed (each has its own on-demand setup). Credentials keep their existing Windows DPAPI / sodium storage (there was no `openssl` path and no `erp_vault.R`; the real file is `R/erp_credentials.R`). Test: `tools/DEPS_TEST.R`.
- Sync with ERP: main bar = one solid `Auto Sync ERP` (left; reads through the host when you may use it, otherwise opens ERP and reads) and `Credentials` + `Manual / Fallback` toggle (right, collapsed by default). The panel holds Open ERP, Read ERP updates, Paste / PDF, ERP window, Orders page, Reconnect, Clear, Disconnect and Auto-save PO numbers (on by default). Idle: one guide line. Running: Connecting host -> Reading ERP -> Comparing. After 15 s on login / MFA a hint offers manual mode.
- Tests: `tools/V150_UI_TEST.js` checks the new dialog layout.

## v1.5.4 (2026-12-16)
Polish release: Find / Funding / Freezer layouts / LN2 fixes, one search-box style, optional LAN HTTPS. No data migration.
- Tests: `tools/PHASE4_UI_TEST.js` is green for admin and normal user on fresh synthetic data. The one real failure found was a stale test selector (member "live" check took the box number from the pill text `B5 (12)` and used a box not owned by that member); the test now works in one of the member's own boxes. New browser test `tools/V154_UI_TEST.js`.
- Find: a search with no match no longer throws "arguments imply differing number of rows: 1, 0"; it shows a quiet empty-state card. Available / Location headers no longer overlap, Location is wider, long Location and Key Specs text is clipped to one line (full text on hover), and `-1` + `Re-order` sit side by side (inline-flex) in a compact one-line row.
- Freezer layouts: admin-only `+ Configure Freezer Layout` (empty state and top right). Pick the freezer from Lab equipment, levels / racks, boxes per rack and a 9 x 9 or 10 x 10 grid; it saves to the equipment record (`Enable Spatial Layout`, `Layout Racks`, `Layout Boxes per Rack`, `Layout Grid`) and opens the grid at once. Re-running is idempotent and shrinking below occupied slots is refused (`freezer_configure()` in `R/spatial_service.R`, checked server-side).
- Funding Projects: the `Unassigned` row is gone from the Usage table; a small amber badge `N unassigned requests -> Assign` opens those requests.
- LN2: the Find-a-vial search now covers Tank 1 and Tank 2 together, results show the full path (`Tank 1 · Rack D · Box 3 · Slot C4`, at most 6 per tank so one tank never hides the other); clicking a vial in the other tank switches tank, opens its box and pulses the slot. `All Lab` is now `All boxes`. Rack pills and box pills share one left edge; box pills show their progress bar and percentage again.
- All search inputs share one style (`#F1F5F9` fill, `1px #CBD5E1` border, magnifier; white fill and a blue ring on hover/focus) in `www/gulab-core.css`.
- Tests: new `tools/ERP_MOCK_RUNNER.R` (mock ERP host with correctly shaped records) so `tools/V150_UI_TEST.js` passes fully.
- ERP credentials: one-line tip to set them first on the host via `http://localhost` (credentials dialog and Settings help). Optional LAN HTTPS helper `tools/Start_HTTPS_Proxy.ps1` (Caddy, not bundled) with `tools/HTTPS_LAN.md`; it needs a locally trusted certificate on each PC.

## v1.5.3 (2026-12-16)
Set the host's ERP credentials from the web (no more command-line script).
- Sync with ERP now has a Super_Admin-only `Credentials` button next to Close, with a small dot: amber = no credentials on the host, green = set. When a "Sync via host" job fails with "No ERP credentials are stored on the host", the status line carries a `Set credentials now ->` link that opens the same dialog.
- The dialog is a minimal 380 px window: status line (set / not set, last-updated time, never any password), ERP Username, ERP Password (password input, cleared after Save), Save to Host Vault, Cancel.
- A session on the host PC itself (loopback address) saves directly with the existing encrypted vault (`erp_cred_save`: Windows DPAPI, otherwise sodium + owner-only key file) and shows "Saved to host vault".
- A session in a remote browser sends a one-time `SET_CREDENTIALS` command: the password is encrypted with a libsodium sealed box to a public key the host generated (`.gulab_erp_cmd.pub`); the private key (`.gulab_erp_cmd.key`, owner-only) never leaves the host and is not in the shared data folder. Only ciphertext is written to `data/system/erp_cred_cmd/cmd_<id>.json`; the host timer (2 s) decrypts it, saves it to the vault, overwrites and deletes the command file at once and leaves a secret-free DONE / ERROR status file that the browser reads and removes. The remote dialog closes on DONE; if the host does not answer within 30 s the browser deletes its waiting command and says nothing was saved; commands older than 10 min are refused.
- Server-side permission: new policy action `erp.credentials` (Super_Admin only), checked again on every save, not only when the button is drawn. The password is never stored in a reactive value or log. `R/module_erp_flow.R` (scraping / login / field mapping) is untouched.
- New: `R/erp_cred_command.R`; tests `tools/ERP_CRED_WEB_TEST.R` (20 checks incl. no plaintext on disk) and `tools/ERP_CRED_WEB_UI_TEST.js` (browser, 21 checks). Test hook `GULAB_ERP_CRED_FORCE_QUEUE=1` makes a session use the remote path (can only select the safer path).
- Residual risk: the browser-to-server hop is plain HTTP unless the lab serves the app over HTTPS, and the password is briefly in the Shiny server's memory before it is encrypted for the queue. Use HTTPS or do the one-time setup at the host PC if that matters. Not testable in the sandbox: the real COH ERP login, Windows DPAPI.

## v1.5.2 (2026-12-16)
LN2 page: a Find a vial box you can't miss, and a Recent activity list that opens on *your* latest entries. No data migration.
- Find a vial: magnifier icon, light-gray border, deep-blue focus glow, `x` clear button (also Esc). Typing shows a white result card under the box: hit count for the whole tank, name + `P` number, `Rack - Box - Slot`. Click a hit to jump to that box and pulse the slot (Box map tab opens if needed). Existing "Found" table and slot dimming unchanged.
- Recent activity: always newest first (date + time, descending); new time range dropdown left of the person dropdown: Today / Last 7 days (default) / Last 30 days / All time. The person defaults to you; if you have no entries in the range it shows Everyone with a light notice (you can still pick anyone, an explicit pick is never overridden). Both copies (Box map side panel and List tab) stay in sync.
- The truncated "click a position..." hint next to the title is gone; title + two dropdowns sit on one line. Position coordinates stay blue links, now with a hover tooltip.
- Unchanged: localStorage rack/box memory, circular radar header, Dymo printing, Phase 2-4 behavior.
- Files: `R/comp_grid.R`, `R/module_ln2.R`, `www/ln2-find.js` (new), `www/gulab-core.css`; test `tools/V152_UI_TEST.js` (needs synthetic data, see its header).

## v1.5.1 (2026-12-16)
LN2 tank top bar: circular tank radar back at the left, aligned 3-column grid.
- Tank 1 (A-G) and Tank 2 (1-12): an 84 x 84 px circular top-view radar sits at the far left of the top bar, centred across both rows. Sector colour deepens with occupancy; clicking a sector picks that rack (same action as the rack pills, so the pill and the sector always highlight together, and clicking the picked sector keeps it).
- Top bar is a CSS grid `92px 1fr auto`, fixed at 88 px: centre row 1 = My boxes / All Lab + rack pills (30 px); centre row 2 = box buttons labelled `B1 (67)` (free slots, padding 3px 8px, 12 px font); right row 1 = status + Quick guide; right row 2 = Box map | List | Tank care + Find a vial (30 px), level with the box row. The box row never wraps: at 1366 px a tank with 12-13 boxes scrolls sideways inside its row and keeps the picked box in view.
- Unchanged: localStorage memory of rack / box, the 9 x 9 slot grid, hover bubbles, Dymo label printing, zero-confirm Take out with Undo.

## v1.5.0 (2026-12-16)
Architecture and minimalist HCI release: remote ERP sync queue, three-layer split, one stylesheet, keyboard shortcuts, zero-confirm actions with Undo. No data migration; every `.xlsx` / `tanks/` file is still read and written directly and immediately.
- Rollback baseline: git tag `v1.4.49-stable-baseline` marks the last v1.4.49 commit (`65a543d`); `tools/Snapshot_Version.R` saves a full program snapshot to `backups/app_versions/v<VERSION>_<stamp>/` (same layout the updater and `GuLab_Rollback.bat` use). Roll back with `GuLab_Rollback.bat` or `git checkout v1.4.49-stable-baseline`. (If the tag is missing on origin, run `git tag -a v1.4.49-stable-baseline 65a543d -m "..."` and `git push origin v1.4.49-stable-baseline`.)
- Remote "Sync via host": a Super_Admin / Inventory_Manager clicks it in any browser (Requisitions > Sync with ERP). The browser only writes a job to `data/system/erp_sync_queue.json` (PENDING, requester, time). A timer in the host's Shiny process starts `tools/ERP_Queue_Worker.R` as a separate process (the lab app stays responsive), which runs the existing, unchanged ERP reader and auto-login on the host, then marks the job DONE (or ERROR with the reason). The remote page polls (Queued -> Host reading ERP -> Finished) and then opens the normal review / claim-pairing window. Stale jobs time out (pending 60 min, running 40 min). One job at a time. `GULAB_ERP_QUEUE_HOST=0` switches the worker off on a PC; `GULAB_ERP_QUEUE_MODE=inline` runs it in-process.
- ERP credentials stay on the host: `tools/Set_ERP_Credentials.R` now stores them encrypted (Windows DPAPI, otherwise sodium with an owner-only key file); both files and the queue are git-ignored; nothing secret ever crosses the network. The existing Windows Credential Manager entry still works and is tried first. `R/module_erp_flow.R` (scraping, login parsing, field mapping) is untouched.
- Permissions: new declarative table `R/auth_policy.R` (`policy_allows(store, "<action>")`, `policy_matrix()`); about 150 scattered `has_permission(...)` checks now ask it. Same rules as before, plus `erp.remote_trigger` (admin roles only).
- Spatial engine: `R/spatial_service.R` (slot / tank / ledger / care-log data, Stock Quantity write-back to INV_Cell_Lines / INV_PDX_Models, owner filter, label text, freezer config) and `R/comp_grid.R` (rack map SVG, box grid, hover bubble, label sheet, page shells) were split out of `module_ln2.R` and `phase3.R`; the same functions serve -80 / -20 / 4 C freezers.
- Order engine: `R/order_service.R` (Original * snapshot, split, merge, Needs Info / Canceled checks, ERP match / commit, Received auto stock-in helpers, duplicates, attachments) and `R/comp_table.R` (display tables, forms, inputs, drawers) were split out of the 385 KB `module_requisitions.R`. The split is a pure move: all 878 functions and constants load byte-identical (except the intentionally rewired permission checks).
- One stylesheet: all `www/*.css` merged into `www/gulab-core.css` (same cascade order) plus a minimalist layer: white cards on #FAFAFA, 1px #EAEAEA hairlines, no shadows, tabular numbers, quiet dark corner toasts. New `www/gulab-core.js`: `/` focuses search (opens Find first on pages without one), `Esc` closes the open drawer or dialog.
- Zero-confirm: tank "Take out" no longer opens a dialog; -1 and micro-count confirm / correction were already one click. All three now show a 5 second corner toast with Undo (count Undo restores the touched cells).
- 80/20: item forms keep 6 core fields with "More details (Optional)"; ERP / requisition forms keep their folded sections.
- Tests: `tools/ERP_QUEUE_TEST.R` (queue, credentials, permission matrix), `tools/V150_UI_TEST.js` (remote queue end to end with a mock host, shortcuts, Undo, Super_Admin vs Lab_User); SELF_TEST and PHASE2/3/4 updated for the new files. Not testable in the sandbox: the real COH ERP login / MFA, Windows DPAPI and Task Scheduler, Dymo printing.

## v1.4.49 (2026-12-16)
Phase 4: one source of truth across every page, plus a compact, flat white/grey interface (xook.uk style).
- One data bus: every page reads the same per-session store. Every write (LN2 put in / take out / move, one-click -1, Received auto stock-in, edits) marks the overview dirty and, while the Dashboard is open, it is recalculated at once, so Dashboard counts, Find results, Inventory quantities and Requisitions to-stock counts follow without Refresh or a browser reload. LN2 also publishes `store$slots_rev` so "My LN2 Boxes" on the Dashboard tracks slot changes. New `R/phase4.R` holds the pure helpers.
- No duplicate page titles: `page_header()` no longer draws a second H1/subtitle (the top bar already names the page); only the page's action buttons remain, in one slim row.
- Dashboard, members (Lab_User / Inventory_Editor): only "My active requests" (count + link), "My LN2 Boxes" (name, occupancy, one-click Open to the exact rack/box) and "My Requisitions". Due / expiry, Missing locations and project budgets are hidden. Admins (Super_Admin / Inventory_Manager, or anyone who manages requisitions): one compact "Action Items" card (label + count badge, whole row clickable), single-line budget bars and the "Requisitions still waiting" list. Search, Browse locations and Refresh share one row.
- Find: one toolbar row (search with live record count | Category | Task filter | Locations | More with Export CSV / Reset). Columns: Item (bold, category pill) | Available | Location (code + detail merged, "View" jumps to the tank) | Key Specs (cells/PDX passage + subtype/OP9, antibodies dilution + catalog #, others catalog # + expiry) | Last Updated | Actions (-1 for stock-counted items, Re-order opens a New request with the item name) | Item ID (last, grey). The duplicate Identifier column is gone.
- LN2 Tank 1 / 2: header is two rows (about 100 px). Row 1: My boxes / All Lab, one pill per rack with occupancy % and a 3 px bar (letters A-G or numbers 1-12), "N items · Out: n", Quick guide. Row 2: Box buttons "Box 1 (81)" that wrap instead of being cut off, Box map / List / Tank care and "Find a vial...". Picking a rack opens its first used box. The last Rack / Box is remembered per user and tank in the browser (localStorage); a first visit opens the first rack and box that hold samples. The illustrated how-to moved into the Quick guide popup; the title, OCCUPANCY list and radar picture are gone and the 9 x 9 slot grid fills the screen.
- Requisitions: two slim layers. Layer 1: status chips (Active / Requested / In progress / All, members get My requests / All requests) with counts, a "38 to stock ->" badge that opens "Link & add to inventory" (replaces the yellow banner), and for admins a one-line budget strip. Layer 2: search + status filter | + New request, Order again, Sync with ERP (admins), More (Columns, Export CSV, Refresh, Delete). Default view: My requests for members, Active for admins. Default columns trimmed and widths fixed so Project, Total Price, Status, Priority, ERP Requisition, PO Number, Quantity and Requester fit at 1366 px; long descriptions are cut with the full text on hover.
- Design tokens: `www/00-design-tokens.css` (loaded first) holds the palette (#F8FAFC / #FFFFFF / #E2E8F0 / #0F172A / #64748B / accent #2563EB, hover #1D4ED8), 34 px / 6 px / 13 px controls, one table style (38 px rows, #F1F5F9 hover, 12 px grey header) and soft status badges (red / amber / green). `app.css` now reads these variables; `www/phase4.css` (loaded last) lays out the pages.
- Safety: no schema change, no data migration; file locks, permissions, Phase 3 features (admin-only add, Dymo labels, verify-on-touch, auto-update) are untouched.
- Tests: tools/PHASE4_TEST.R (21 checks), tools/PHASE4_UI_TEST.js (Playwright, Admin and Lab_User on Dashboard / Find / Tank 1-2 / Requisitions incl. live refresh), tools/make_test_tanks.R (synthetic tank slots); SELF_TEST.R, PHASE2_TEST.R and PHASE3_TEST.R still pass.

## v1.4.48 (2026-12-16)
Phase 3: admin-only adding, layout <-> inventory sync, Dymo labels, verify on touch, flat style, silent updates.
- Only Super_Admin / Inventory_Manager can add NEW items to any INV_* table (Add and Duplicate hidden for others; the editor, Computers add / bulk import and "Create a new item" in the requisition stock-in refuse them on the backend too). Optional Role_Permissions column "Add Inventory Items" (Yes / No) overrides the role rule. Take out, tank boxes, edits by Manage Inventory and requisitions are unchanged.
- LN2 layout is the single source of truth for Cell Line / PDX vials: after every put in, take out, move, box move, slot edit and undo, Stock Quantity, Location Code, Location Detail ("LN2-TANK-1: RA-B2 (4 vials)") and Latest Inventory Date are recomputed from the slot file; a take out also stamps Last Verified Date and keeps its Usage entry. "View in Layout" (list column + details drawer) opens the tank, rack and box and highlights the vials.
- Tank page: "My boxes / All Lab" owner filter (default: my boxes when I own any; owner = person who put in most vials of the box) and rack occupancy bars. Slot dialog folds secondary fields under "More details (Optional)".
- Generic box / grid engine (grid_box_ui, grid_bubble_html, shared hover card). Lab Equipment > "Freezer layouts": set Enable Spatial Layout = Yes, Layout Racks, Layout Boxes per Rack and Layout Grid (e.g. 9x9, 10x10) on an equipment record to get put in / take out / label on that freezer; occupancy shares tanks/tank_slots.csv (Tank column = equipment Item ID) so counts sync the same way.
- Dymo labels: Print label on the tank / freezer map (several slots, copies per tube) and in the details drawer. Presets 25 x 13 mm and 57 x 32 mm, width / height / font adjustable and remembered (system/label_presets.json). Four lines: name, "P5 | 2026-12-16", "T1-RA-B2 [A2]", "Owner: x | GuLab".
- Verify on touch: new columns Last Verified Date and Legacy Status. One-click -1 in lists (undo within 5 s, Usage entry "Quick Take Out"), tank take out and micro-count all stamp today and show a "Verified" badge. Cell lines / PDXs use View in Layout instead of -1 (their stock comes from the map).
- Stock Count: "This week's spot check", 5-8 items ordered low stock (<= 2), newly received, not verified for 90+ days; one-tap "Book matches shelf", "Correct" (with Usage trace) or "Legacy" (greyed, never asked again).
- Equipment: Next PM / Calibration Due (yellow within 30 days, red overdue), Service Vendor / Contract #, also on the alarm form; Computers: Connected Instrument, Static IP / MAC, Software Licenses.
- Style: flat white / light-grey (www/phase3.css over the old gradient theme); long forms show 6 fields and fold the rest into "More details (Optional)"; xook.uk calculators link in the details drawer.
- Silent auto-update (Settings > System > Update, Super Admin can switch it off): every few hours, only when this session has no open dialog / unsaved change and nobody else is signed in; fast-forward only from the configured remote main (git checkout, never with local changes or diverged history), otherwise the verified GitHub download; every R file must parse first, changed files are saved to backups/app_versions (Roll back works), a rolled-back version is never installed again by itself, and a boot guard restores the files and turns the feature off if the new version cannot start three times in a row.
- Schema changes (new columns) are idempotent and each changed workbook is copied to backups/phase3_columns first.
- Fix: a stay-signed-in message handler took no argument, which newer Shiny versions reject.
- Tests: tools/PHASE3_TEST.R (76 checks), SELF_TEST.R extended.

## v1.4.47 (2026-12-16)
Purchasing, end to end (Requisitions Phase 2).
- Minimal request: a researcher can submit with only an item description or a pasted product link (the description is then taken from the link). Requester, quantity, unit, priority and project are optional; Ship To is pre-filled with the signed-in user (drop-down to pick someone else). The product link and Ship To are now in the main part of the form.
- Original Request snapshot: new columns Original Item Description, Original Supplier Item, Original Quantity, Original Requester and Original Request Date are written once at submission and shown read-only in the details drawer ("Original Request"). Nothing (edits, Sync with ERP, splits) replaces them. Requests that were still Requested / Needs Info in an older workbook get a snapshot from their current text on first start; handled orders are left without one.
- Sync with ERP never writes Original *, Ship To, Status Note, Merged Group, Split From ID, Requester, Notes or the stock-link columns. Bound requests (same ERP Business Unit + Requisition ID + Line) are updated from ERP: Item Description (ERP name), supplier item #, supplier, quantity, unit, total, status, PO number / date / status, expected delivery, project and fund / department / activity codes.
- New ERP lines can be paired with a request: in the Sync review a "New ERP orders: pair with a request" box lists every unbound Requested / Needs Info request (searchable) next to each new line; the default is "Import as a new record". A paired request is updated from ERP and keeps its snapshot, Ship To and notes. Several requests paired with lines of the same ERP order are tied together in Merged Group, each keeping its own line amount. One request can be paired with one line only.
- Split Request (details drawer, and inside Edit main details): a Requested / Needs Info request that is not in ERP yet can be split into 2 to 8 independent requests by quantity or sub-item. Children inherit requester, project and snapshot, start as Requested and record the mother in Split From ID; prices are shared by quantity (or typed, and must add up). The mother is closed as Canceled with "Split into ...", so project totals do not change.
- Needs Info status: the buyer returns a request with a question (required). The requester opens Update my request, saves, and it returns to Requested. Canceled, Denied and Needs Info always need a typed reason / question, from the status drop-down, the details drawer, Cancel request and the editor; Sync cancel reasons were already required. In the table Canceled shows a red "!" and Needs Info an amber "!", both with the note as tooltip.
- Status filter: one status per line, several can be ticked (Needs Info added).
- Received -> stock: new columns Stocked Flag, Stock Table, Stock Item ID. When an order becomes Received (status drop-down, editor, details drawer or ERP sync) and Stocked Flag is not TRUE, and the order is linked to an inventory item, its quantity is added to that item's Stock Quantity, Latest Inventory Date is set to today, a Receipt line is written to the stock ledger and the order history, and Stocked Flag becomes TRUE (a second run adds nothing). The link is set in Edit main details ("Inventory table / item") or in the banner. Orders without a link show a banner above the table; "Link & add to inventory" picks the table (Reagents, Consumables, Antibodies, Kits, Primers, Plasmids, Cell Lines, PDXs ...), an existing item or a new item, and stocks it. "Not for inventory" marks an order as intentionally not stocked.
- Cell Lines and PDXs can now receive stock like the other categories.
- tools/make_test_data.R builds a synthetic data folder; tools/PHASE2_TEST.R runs 46 checks on a copy of it; tools/SELF_TEST.R also checks the new columns and statuses.
- Includes v1.4.46 to v1.4.23.

## v1.4.46 (2026-12-16)
- The Cell Lines and PDX workbooks use the fixed names inventory/INV_Cell_Lines.xlsx and inventory/INV_PDX_Models.xlsx (v1.4.44 / v1.4.45 called them GULAB_Cell_Lines.xlsx / GULAB_PDX_Models.xlsx). If only the GULAB_* files exist, they are copied to the fixed names on start-up (the old files stay as they are); data bundles with the GULAB_* names are still imported. Backups of both workbooks keep the file names they have.
- Includes v1.4.45 to v1.4.23.

## v1.4.45 (2026-12-16)
- Cell Lines and PDXs are now 79 and 34 records. MXP2 and IAH8R move from Cell Lines to PDXs (new IDs GULAB-PDX-00000033 / 34; Xenograft = Y; the old ID is kept in History as "Previous ID"). Cell Line IDs are not renumbered. Tank slots that pointed at the old IDs are re-linked by name (anything unclear is listed in tanks/slot_relink_report_<date>.csv).
- This runs once at start-up (marker system/PDX_Rebalance_v1.done). Before anything is rewritten, both workbooks, ID_Counters, Workspace_Config, Inventory_Field_Definitions and tank_slots.csv are copied to backups/pdx_rebalance/<time>/. Running it again changes nothing.
- PDX fields in the right place: Disease Stage is now called Clinical Stage, Latency / Harvest Time is now Engraftment / Harvest Info, and the new column In Vitro Culture / OP9 Requirement (Requires OP9 / No OP9 needed) is filled from "grow with / without OP9" remarks in Subculture Protocol and Notes. A clinical stage found in Mutation and a "16w" style value found in Lot Number are moved to the proper column.
- The sidebar entry is called PDXs and sits next to Cell Lines (Workspace_Config gets a "pdx" row if it was missing).
- Passage is always visible: Freeze Passage (Cell Lines, PDXs) and PDX Passage (PDXs) are shown in the default table columns, highlighted in the form, and offer P0 (Original), P1-P20, Unknown (typing e.g. P5 still works). The tank slot dialog shows "Passage (P number)" first, right under the material.
- Order: tables and forms start with Item Name, passage, quantity / unit, location, freeze date; Item ID is the last column and a small read-only line at the bottom of the form. Item Name is bold.
- Includes v1.4.44 to v1.4.23.

## v1.4.44 (2026-12-16)
- Cell Lines and PDX Models are now two separate workbooks: inventory/GULAB_Cell_Lines.xlsx and inventory/GULAB_PDX_Models.xlsx (they used to share INV_Cell_Lines_and_PDXs.xlsx). PDX Models has its own columns (Patient Code, Donor Sex / Age, Disease Stage, Tissue Source, Cell Count / Dose, Mouse Strain, PDX Passage, Latency / Harvest Time) and its own ID counter (GULAB-PDX-########).
- First start: if a new workbook is missing, it is created from the old shared workbook (split by the Xenograft flag, IDs unchanged). The old workbook is never changed or deleted. Importing an older data bundle or workbook is split the same way.
- Renumbered records: when the new workbooks carry "Original ID: ..." in History, tank slots that still hold an old Item ID are re-linked to the new ID, but only if the slot's Material name matches that record. Anything that does not match is left as it is and listed in tanks/slot_relink_report_<date>.csv. tank_slots.csv is backed up first (backups/cell_pdx_split).
- The Material list, slot hover card, "In stock (tank maps)" line and the QC line in the slot dialog read both workbooks. Cell Lines and PDX Models stay out of the stock-link (usage) list as before.
- Includes v1.4.43 to v1.4.23.

## v1.4.43 (2026-12-15)
- Cell Lines: four new columns are added automatically on first start (Aliases, Morphology, Doubling Time, Subculture Protocol); existing data is kept and the file is backed up first. Existing columns (Species, Source, Mutation, Culture Medium, STR / Mycoplasma and so on) are reused, not duplicated.
- Cell Line details: new line "In stock (tank maps)" with the total tubes of that record and where they are.
- Tank slots: the Material box in the put-in and edit dialogs is now a searchable list of the Cell Line sheet (name, alias, species, Item ID). The slot is linked by Item ID; the name stays in Material. Typing a free name still works. New field Legacy status.
- Tank boxes: hovering a filled slot shows a card with name, passage and BSL, batch (frozen date, amount, owner, tubes in the batch), cell properties and QC badges (mycoplasma, STR, legacy). Old tubes without a linked record show only what the slot holds. Empty values are hidden.
- tank_slots.csv gets a new column Legacy Status (empty for old rows).
- Includes v1.4.42 to v1.4.23.

## v1.4.42 (2026-12-14)
- Requisitions: Ship to is now a drop-down of people (typing another name still works) and defaults to the person filling in the request.
- Requisitions: a request can be marked handled / merged into one or several orders (new status Merged + Linked Orders; the order shows its linked requests). Requests stay on record and are not counted twice in project totals.
- Requisitions: every Canceled / Denied status, including ones that come from Sync with ERP, needs a reason. The reason is saved in the Note and shown in a bubble on a red "!" beside the Status.
- Requisitions: the status filter is a multi-select with one status per line (no more "Requested / pending" style pairs); views such as My requests sit in their own group.
- Request details: a copy button beside every filled-in field.
- Inventory: material tables have a Latest Inventory Date column that is set automatically whenever a quantity changes.
- Includes the local fixes for the "session has been destroyed" error and an optional keep-alive (keepalive_host in site_config.R).
- Includes v1.4.41 to v1.4.23.

## v1.4.41 (2026-12-07)
- Liquid nitrogen tank boxes: slots are now named A1-I9 (letter = row, number = column; A1 is the top-left slot, I9 the bottom-right) instead of 1-81. Shown on the box map, dialogs, tables and the activity log. Stored data does not change; older log entries with numbers still work, and typing either A1 or a number is accepted.
- Includes v1.4.40 to v1.4.23.

## v1.4.40 (2026-12-07)
- New version notice: when an administrator signs in, GuLab checks GitHub by itself and shows a message with an Open System page button, plus a NEW badge on System in the sidebar.
- System > Update redesigned: one card shows "up to date" or "Version X is available" with a single Update button and what is new; installing from a .zip file is tucked under "Install from a package file instead".
- Fix: Roll back picked the wrong saved version (it sorted by version text, so 1.4.9 looked newer than 1.4.38). It now uses the save date.
- Includes v1.4.39 to v1.4.23.

## v1.4.39 (2026-12-04)
- Sidebar: the SYSTEM group is now called ADMIN, so it no longer shares its name with the System page.
- Includes v1.4.38 to v1.4.23.

## v1.4.38 (2026-12-04)
- New sidebar page System, next to Settings: Audit log, Update (GitHub / package, Roll back) and Update history moved here from the Settings tabs.
- Includes v1.4.37 to v1.4.23.

## v1.4.37 (2026-12-04)
- Fix: v1.4.36 did not start after installing (R/site_config.R was missing from the package). Now included.
- Administrator menu: new option E, Roll back. It puts back the program files saved before the last update and starts GuLab again, even when GuLab will not start. Also available as GuLab_Rollback.bat (double-click).
- Includes v1.4.36 to v1.4.23.

## v1.4.36 (2026-12-04)
- Settings > System > Update: new "Update from GitHub" button - checks the public repository for a newer released version, installs it and restarts, with the usual Roll back. Lab data never leaves this PC.
- The program code no longer contains anything specific to one institution (ERP host, network share, contacts, phone numbers, tank identity cards). These live in the lab PC's own data/system/site_config.R; docs/site_config.example.R shows the format.
- Includes v1.4.35 to v1.4.23.

## v1.4.35 (2026-12-04)
- Sync with ERP: the "n new records / n to update" summary and the Import / Update and Close buttons now sit in the title bar at the top-right (no longer at the bottom of the window).
- Includes v1.4.34 to v1.4.23.

## v1.4.34 (2026-12-02)
- All dialogs: Save / Cancel (and other window actions) now sit in the title bar at the top-right, on the same row as the dialog title, so they are always in view. The Sync with ERP window keeps its action bar right under the title.
- Includes v1.4.33 to v1.4.23.

## v1.4.33 (2026-12-02)
- Sync with ERP: the review window now fits the screen and its Import / Update button stays pinned at the bottom - no more scrolling to the bottom of a long list before you can click it. Only the middle part scrolls.
- Requisitions: Super Admin can double-click any row (any cell other than the inline-edit ones) to open Edit request and change anything.
- All dialogs: action buttons (Save / Cancel / Close, Import / Update) now sit at the top-left under the title; only the body scrolls, so nothing is hidden at the bottom of a long form.
- Includes v1.4.32 to v1.4.23.

## v1.4.32 (2026-11-30)
- Tank page: the Quick guide "Pick a box" icon is now drawn like the real numbered box buttons in the Rack panel.
- The top-right rack navigator is wider and one row (all box buttons spread evenly), no longer tied to the Recent activity width; it never covers the toolbar.
- Includes v1.4.31 to v1.4.23.

## v1.4.31 (2026-11-30)
- Tank box map: every control squeezed so the slot grid is as large as possible - the box title, note/move links, search, selected-slot message and Take out / Put in now share one toolbar row; tabs move up; slot rows resize to the window so all 81 slots show without scrolling.
- Fixed: empty boxes (e.g. Rack F box 12/13) could not be clicked because the tab strip overlapped the navigator's second row - the navigator now floats above everything, so any box, empty or not, opens its map and new vials can be put in.
- The rack navigator is flush right, same width as the Recent activity column, chips spread evenly in two rows.
- Includes v1.4.30 to v1.4.23.

## v1.4.29 (2026-11-30)
- Tank page: the top-right navigator is compacted to the height the header had before (small tank picture, two rows of box chips), so the page frame is the same size as before and no space is lost.
- Includes v1.4.28 to v1.4.23.

## v1.4.28 (2026-11-30)
- Tank page: the visual menu is now a fixed panel at the top right instead of a pop-over. It holds the tank picture (click a rack) and the boxes of that rack (click a box) with their fill bars, so switching view is always two clicks away. The old rack/box row above the map is gone; "Show all racks" is in the panel. The start-up guide card is kept.
- Includes v1.4.27 to v1.4.23.

## v1.4.27 (2026-11-30)
- Tank page: the tank picture is now a visual menu. The empty Box map page shows it large; from any view, "Tank layout" under the small picture opens a pop-over with the tank on the left and the boxes of the chosen rack on the right (rack, then box, two clicks to the map).
- Recent activity: filter by person; each entry shows its position (for example "Rack B, Box 1, Slot 12"), and clicking it opens that box and highlights the slot.
- New "Move / swap box" (next to Box note, managers): moves a whole box, with its note, to another rack and box position; if the target already holds a box, the two swap. It is logged in Recent activity and the Audit log.
- Includes v1.4.26 to v1.4.23.

## v1.4.26 (2026-11-30)
- Tank log: a Super Admin can now delete a Recent activity entry (double-click it > Delete entry), with the entry's void record. Stock and the Box map are not changed, and the deletion is written to the Audit log. Managers still edit or void as before.
- Rack colours: racks in the same column (Tank 1) or quarter (Tank 2) of the tank share a colour on the tank picture, the Rack label, the box chips and the Locations window, so what you click matches what you see.
- Box chips show a small fill meter (slots used of 81); the "Pick a box" icon now looks like a real 9 x 9 freezer box. The box row is more compact and stays on one line for 13 boxes.
- Includes v1.4.25, v1.4.24 and v1.4.23.

## v1.4.25 (2026-11-30)
- Tank box map: the vial search box and the Take out / Put in buttons now sit together in one toolbar directly above the map (they were at the top of the page and at the far right). The selected-slot message is in the same bar.
- Includes v1.4.24 (New request crash fix) and v1.4.23.

## v1.4.24 (2026-11-30)
- Fix: "New request" (and "Order again" / "Update my request") crashed the whole session, leaving a grey screen and a dead page, for every user. The form builder referred to sections that do not exist; it now builds from what the form really contains.
- Includes everything in v1.4.23 (cell line fields, STR / mycoplasma reminders, tank vial fields).

## v1.4.23 (2026-11-27)
- Cell lines: the record now holds identity (Cellosaurus ID, tissue, disease, donor, lot, MTA), QC (STR and mycoplasma test dates, STR result), culture (medium, additives, growth mode, split ratio, BSL, engineered traits), freezing (date, passage, medium, batch, frozen by) and PDX (patient code, mouse strain, PDX passage). New columns are added on first start (the original file is backed up first); existing data is unchanged.
- Notices: cell lines whose last STR test is older than 12 months, or last mycoplasma test older than 3 months, are listed under the bell.
- Tank boxes: each vial can now carry freezing medium, cells per vial, freeze batch and mycoplasma tested at freeze. The vial dialog shows the linked cell line's STR / mycoplasma status.

## v1.4.22 (2026-11-24)
- ERP sync: a new order that ERP lists without item details (list only) is no longer blocked with "Confirm item totals in New order settings". It is added as one item with the ERP order total and is ready to import; the hidden confirmation checkbox is gone (a short note explains that multi-item orders can be split by reading their item details).
- ERP sync: the reason an order is not imported is now shown in plain sight (under the New / updates / need review counts and in the footer), and New order settings opens by itself when a new order needs something from you.
- Location error messages now point to the real menu (Settings > Lab setup > Locations).

## v1.4.20 (2026-11-24)
- Requisitions: a request made in the Hub and not yet in ERP is now "Requested" (it was "Open", which is also an ERP status). Admins are notified of Requested items; ERP "Open" keeps its meaning. Existing Open requests without an ERP requisition number are renamed once on first start (backup in backups\status_requested). The queue filter and card are now "Requested / pending".

## v1.4.19 (2026-11-24)
- Tables: long text (for example a long Item Description) is shortened with an ellipsis to fit its column, and hovering the cell shows the full text in a small tooltip. Applies to every list.

## v1.4.18 (2026-11-24)
- Lab Equipment: new Alarm column (Yes where the equipment has an alarm system; linked to its alarm form by Item ID or tag, and to the tank forms), Alarm system status and an Alarm form button in the record details; Emergency power must now be chosen explicitly.

## v1.4.17 (2026-11-24)
- Tank care: new Tank identity card (COH name, asset tag, serial, building/room, department, PI, emergency power, setpoint, monitor and sensor, PM due, alarm-form details, 3 emergency contacts) and tank photos (whole tank + detail shots). Admins can edit the identity and add photos (audit-logged). Alarm forms: the COH "Alarmed Equipment Data" sheet is now a template. Tank care has an Alarm form download per tank; Lab Equipment has an Alarm form button, and a newly added equipment asks "Does it have an alarm system?" and fills the sheet; Settings > Lab setup > Alarm forms lists every alarmed device (the 9 sheets already posted are imported) with Node/Input, a status check (all fields, 3 contacts with phone, refresh every 6 months), a printable device list and a Rees quick reference. Tank 1 and Tank 2 come pre-filled from their Alarmed Equipment Data forms, each with 5 photos.

## v1.4.16 (2026-11-24)
- Find: the record summary is one short line ("3,220 records in 7 categories", full breakdown on hover) and the filter row stays on a single line.

## v1.4.15 (2026-11-24)
- Name library (new, Settings > Lab setup > Name library): approved material names and aliases, seeded from the calibrated cell line names; people can keep their own spelling, which then waits in a review list for an admin (add / make alias / dismiss).
- Tank Put in: live name check under Material - spellings that differ only by case, spaces or hyphens, and known aliases, are saved under the approved name; unknown names show "did you mean" suggestions.
- Admins can correct note, person and date of a history entry (double-click in Recent activity); edits are recorded in the Audit log.

## v1.4.14 (2026-11-24)
- Settings > Data & backup: Restore a snapshot and Import data now sit side by side in one compact row.

## v1.4.13 (2026-11-24)
- ERP sync: "Read ERP updates" now opens the ERP sign-in window by itself when it is not open; after you sign in the window hides (minimizes) and the orders are read automatically.
- Colored admin buttons (Sync with ERP, Open ERP, etc.) keep their tinted look under the new theme.

## v1.4.12 (2026-11-24)
- ERP sync: the new Total Price is now offered for every header-level (no ERP line) record whose ERP total changed, even if the stored ERP reference total had already been updated by an earlier read.

## v1.4.11 (2026-11-24)
- Wording aligned with the COH PeopleSoft ERP job aids and screens: Entered By, Total Amount, Budget Check Status, Web Suppliers (punchout). Stored data and column names are unchanged.

## v1.4.10 (2026-11-24)
- ERP sync: when the ERP total of a one-line requisition changes (e.g. PO increased after a final quote), the new Total Price is offered and selected by default. Multi-line requisitions are unchanged.
- New app-wide look (theme-tech.css): softer cards, gradient primary buttons, tabs, table headers, inputs, dialogs and sidebar share one style.
- Settings > System restyled: two equal-height cards (Audit log | Update + Update history), Update history scrolls inside its card, softer card/gradient look.

## v1.4.9 (2026-11-20)
- Box map: Take out / Put in now share the full width of the Recent activity column (each half, 50 px high) and line up with it on the right edge.

## v1.4.8 (2026-11-20)
- Liquid Nitrogen Tank: the Find box now sits in the top row next to the tank name, giving the slot grid more room.
- Settings > System is one tab again, laid out as two panels side by side: Audit log on the left, Update + Update history on the right.

## v1.4.7 (2026-11-20)
- Box map: Rack and box numbers moved up into the tab row.
- Take out / Put in buttons larger; the message now says whether the selected slot is filled (Take out) or empty (Put in), which is why the other button is greyed.
- Recent activity and Out now panel are back on the right of the Box map (also still in List).

## v1.4.6 (2026-11-20)
- Box map: one slot at a time. Clicking a slot selects it (and clears any other); click it again to deselect. Guide and protocol wording updated.

## v1.4.5 (2026-11-20)
- Quick guide on the tank pages and protocol GL-PRO-003 rewritten for the select-slots-then-button flow (no more "item row" / "click the vial" wording).

## v1.4.4 (2026-11-20)
- Box map: the selection message now lists the slot numbers ("Selected: slots 1, 2, 7, 9") instead of only a count, so it matches the numbers on the grid.
- Found list: clicking a row jumps to that box AND selects that slot (tick), so Take out is one click away.
- The page stylesheet is reloaded after every update (an older cached copy could hide the slot highlight).

## v1.4.3 (2026-11-20)
- Take out / Put in buttons are now level and the same size (a style clash with the "Out now" panel had pushed Take out up), on the Box map and in the List.

## v1.4.2 (2026-11-20)
- Liquid Nitrogen Tank page tidied: the header holds only the title, status and tank picture; rack, box and search are one navigation card above the map; the box heading and Take out / Put in sit on one row; the Found list shows only while searching. The Items tab is now called List.

## v1.4.1 (2026-11-20)
- Liquid Nitrogen Tank: the page opens on the Box map. Click slots to select them (several at once), then Take out (filled) or Put in (empty) at the top right. Double-click a slot for details. One Undo reverses a multi-vial entry.
- A picture guide (rack, box, slots, buttons) shows until a box is open; the tank picture pulses until a rack is chosen.
- Tank seed data: names of people no longer in the lab are not listed.

## v1.4.0 (2026-11-20)
- Liquid Nitrogen Tank: "Level" is gone. Every vial now has Rack - Box - Slot (81 slots per box). New Box map tab with a 9 x 9 grid per box, box update dates and notes, search for a vial across the tank, click a slot to see / edit / take out / put in. Both tanks are pre-filled from the lab's layout files (Tank 1: 4,706 vials, Tank 2: 355); original wording is kept per slot.
- Find: the sidebar Items and Locations are one page, "Find". The Locations button opens a popup; double-click a location to see everything in it. The Dashboard has the same search box. Search results stored in a tank have an Open in Tank button.
- Tank Items list: position shown under the item name, so the columns fit.
- Protocol GL-PRO-003 rewritten (Rack / Box / Slot, Find, figures); untouched drafts are refreshed on update.

## v1.3.11 (2026-11-19)
- Requisitions: new Cancel request button in the request details (reason required); protocol GL-PRO-004 updated for canceling and deleting.

## v1.3.10 (2026-11-19)
- New protocol GL-PRO-004 (draft): purchase request to ERP requisition, ordering, receiving and adding to inventory.

## v1.3.9 (2026-11-19)
- Identifier column no longer shows N/A or empty placeholders. Take out (amber) and Put in (green) buttons recoloured. Protocol review steps say who can review and approve.
- Requisitions: Rush Requested / Rush Reason removed from the form, details and export (old values stay in the Excel file). Write any urgency in the notes.

## v1.3.8 (2026-11-19)
- Restart after an update: the restart helper is now started outside the old process, so it is not stopped together with it. Details in logs\restart.log.

## v1.3.7 (2026-11-19)
- Stay signed in: after you sign in, this browser stays signed in for 30 days (renewed each time you use it). A page reload, a dropped connection or an update restart no longer asks for the PIN again. Sign out ends it.
- Liquid Nitrogen Tank pages redrawn: smaller tank picture, levels in one row with the number of tubes under each level, Quick guide as a small button beside the title, larger item list.
- Naming: sidebar section and location names use "Liquid Nitrogen"; "Go back" is now "Roll back".

## v1.3.6 (2026-11-19)
- Restart after an update is more reliable: a small helper waits until the old copy has released the port, then starts GuLab again, and writes logs\restart.log. If the page does not come back, it tells you what to do.

## v1.3.5 (2026-11-19)
- Liquid nitrogen tank pictures: racks are larger and fill the tank (Tank 1: A-G, 13 levels per rack; Tank 2: 1-12 in four areas of 3, 12 levels per rack).

## v1.3.4 (2026-11-19)
- Liquid nitrogen tank pictures now follow the real tanks: square racks standing in rows (Tank 1: A-G in columns of 2-3-2), and Tank 2 split by a cross into 4 areas of 3 racks (1-12). Click a rack to filter.
- The level buttons (with item counts) now sit in the page header beside the picture.

## v1.3.3 (2026-11-19)
- Liquid nitrogen tank pages: top-view rack picture in the page header (Tank 1: racks A-G, 13 levels; Tank 2: racks 1-12 in 4 groups of 3, 12 levels). Click a rack, then one of its levels, to filter the list (Box / slot is the box on that level).
- Page titles and dialogs say "Liquid Nitrogen Tank"; the sidebar list keeps the short "LN2".

## v1.3.2 (2026-11-19)
- Updates are one step: pick the zip in Settings > Data > Upgrade; it installs, restarts and the page reloads by itself (Roll back stays available).
- LN2 tanks: top Take out / Put in buttons removed (use the buttons at the end of each row; "Item not listed?" for other items); wider item table, narrower activity list; example top-view tank diagram with racks A-F - click a rack to filter; Tank care is visible to admins only.
- Items: Category and Task filter always share one row with enough width.

## v1.3.1 (2026-11-19)
- Sidebar renamed by one rule: sections say what you are doing (FIND, LN2 TANKS, LAB PROCEDURES, PURCHASING, ASSETS, STOCK & REPORTS); items are short nouns (Items, Locations). Daily lab work on top, upkeep below.
- LN2 tank pages: items on the left with Take out / Put in buttons at the end of each row (Item ID hidden), Out now + recent activity on the right, Undo message after each save, Tank care tab.
- Position is now Rack + Level + optional Box / slot (dropdowns that remember your last choice; Rack/Level counts set per tank). Stored in Location Detail as "Rack 3, Level 2, Box B". New Change position action.
- Tank care: anyone reports problems and logs level / refill; admins add maintenance, resolve alerts, set check interval. Alerts show as a banner and in the admin bell.

## v1.3.0 (2026-11-19)

- By Item: new **All categories** view (default) searches every category at once; double-click a row to open it in its category. By Location search also finds locations by the items stored in them.
- Every inventory sheet gets a **Category** column (filled automatically, Cell Lines and PDX Models told apart) and a **Location Detail** column. A backup of each changed file is kept in the backup folder (category_column).
- Storage Locations: the single LN2-TANK is replaced by **LN2-TANK-1** and **LN2-TANK-2**.
- New Find It pages **LN2 Tank 1** and **LN2 Tank 2**: Take out / Put in with who (captured), item (list or typed), quantity and note; stock quantity and the stock ledger are updated; items marked "will put back" wait in Out now; level / refill log; void for the same day or managers. The notification bell reminds people of items still out and managers of tank entries not yet in the inventory.
- New draft protocol GL-PRO-003 (LN2 tank access and logging) for review and approval.
- Protocols: lists every file in the protocol folder with a pop-up viewer (Word, PDF, images, text, Excel; previous / next); new reading layout with a side panel for review and approval; "To do" column and filter; review and approval dialogs show a summary; rarely used actions moved under More.

## v1.2.2 (2026-11-18)

- New "Location Detail" column shown right after Location Code in By Item lists: the exact spot inside the storage location (for example a box or slot in a fridge).

## v1.2.1 (2026-11-18)

- New notification bell in the top bar. "Needs your action" lists purchase requests waiting to be ordered and protocols to review or approve (by permission); "Recent updates" lists what other people did in the last 14 days (new requests, status changes, protocol changes). A red number shows what is new; it clears when you close the panel. Click an item to open its page.
- Protocols: administrators can edit the review and approval record (Edit record). People are chosen from a drop-down and dates from a date picker. Every change goes to the Audit log.
- Protocols: the record date is the Word file's own created date; the two first protocols show the lab manager as author.
- Protocol reference paths are shown as full network paths (\\your-nas\share\Protocols\...).
- Protocols: the date of a version is read from the created date of the Word file. Admins (Manage Users) get an "Edit record" button to correct dates, people and status of any version; every edit is written to the Audit log.
- The two first protocols now show the lab manager as author and the Word file created dates.
- Settings > System: the "Upgrade" tab is now called "Update".

## v1.2.0 (2026-11-17)

- New name: Gu Lab Wet Lab Hub. Inventory, protocols and purchasing are now tools of one wet lab app.
- New Protocols page (LAB PROCEDURES): lab procedures are shown as clean pages with a document number (GL-PRO-001...), category, owner, version and a review and approval record. Everyone can read them; inventory editors import Word files and record reviews; Super Admins approve. The Word files on the NAS stay untouched and the path is shown as a reference.
- Protocols that are not yet approved are marked DRAFT; each version is kept, older approved versions are marked as older, and every change is written to the Audit Log. Print / save as PDF is built in.
- First protocols added: P80R mouse bone marrow or spleen cell culture (GL-PRO-001) and ALL cell co-culture with OP9 (GL-PRO-002).
- Settings > System > Update (Super Admin): install a new version from an update package (.zip). Data, logs and backups are never changed, the current program files are saved first, and one click goes back to the previous version. Future updates will be delivered as update packages.
- Settings reorganised: Users & access, Lab setup (Locations, Controlled lists, Inventory Setup), ERP, Data & backup, and System (Audit log, Update history, Update). The sidebar section is now LAB PROCEDURES.
- The cumulative update script is retired; use update packages from now on.

## v1.1.0 (2026-11-12)

- Sync with ERP rebuilt as one step: Read ERP updates reads orders, project numbers and PO numbers; the result is one list to review (Add / Remove) and one Update button. Nothing is saved without review.
- PO numbers are read for every requisition that is past the PO stage and has none recorded, whether or not ERP lists it on the orders page; finished, cancelled and already-filled ones are skipped.
- Requisition details: Files panel for the request folder (list, download, upload) and a compact, aligned details layout.
- Every search box has a clear (x) button.
- Stable running on the shared PC: auto-start, watchdog, daily backup and no sleep, installed with one script.
- Version management: the version number comes from the VERSION file; GuLab_Admin.bat > Release a new version updates it, adds an entry to this history and saves to Git; Settings > Data > Update history shows it.
- Folder tidy-up: one administrator menu (GuLab_Admin.bat); setup and maintenance scripts are in tools\, documents in docs\.
- Read ERP updates: blank PO numbers are saved automatically (switch: Auto-save PO numbers, on by default). PO numbers that already exist are never changed, every automatic save is recorded in the Audit Log, and everything else still waits for Update.
- One administrator menu does status, start, stop, repair, backup, release, checkpoint and keep-running setup. The separate setup, Git, commit and auto-start scripts in tools\ are gone; running Keep GuLab running again always points the scheduled tasks at the current folder, so the app folder can be renamed or moved safely.
- The backup, watchdog and hidden-start helper scripts now live in tools\, and the server log is logs\server.log, so the app folder shows only the files people use. After updating, run GuLab_Admin.bat option 8 once so the scheduled tasks point to the new locations.
- Help page: the role introduction now sits beside the page title, and the "On this page" menu is numbered and highlights the section you are reading.
- Find by Location: double-clicking a location showed 0 items for lab members when the counts came from the shared summary. The item list now always loads the inventory first (view only for lab members).

## v1.0 - first lab release (2026-11-06)

- Requisition to Inventory link: received quantities can be added to stock from the request drawer (existing or new item); Physical Count now writes a stock ledger (receipts, consumption, count gains) in the Usage workbook.
- Roles: new Inventory_Manager (inventory + purchasing + count); Physical Count permission follows the role table.
- Requisitions: Sync with ERP is for managers only; lab users see Received / completed instead of project budgets.
- Compact Dashboard: settings live inside their cards; request progress and unfulfilled requests share one card with a friendly empty state.
- Account activation needs the PIN twice instead of three times; desktop shortcut after activation.
- Shared-PC deployment: auto-start, daily online backup with daily snapshots, Git version management.
