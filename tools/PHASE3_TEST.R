# Phase 3 logic test (v1.4.48): admin-only add, layout <-> inventory sync, quick take-out, micro-count, labels, grid engine, auto-update.
# Works on a COPY of a data folder, never on the original.
# Usage (from the app folder):  Rscript tools/PHASE3_TEST.R <data_folder_made_by_make_test_data.R>
suppressMessages({library(shiny); library(bslib); library(DT); library(readxl); library(openxlsx); library(dplyr); library(stringr); library(lubridate)})
args <- commandArgs(trailingOnly = TRUE)
src <- if (length(args)) args[[1]] else "data"
work <- file.path(tempdir(), "phase3_data"); unlink(work, recursive = TRUE); dir.create(work)
file.copy(list.files(src, full.names = TRUE), work, recursive = TRUE)
Sys.setenv(GULAB_DATA_ROOT = work, GULAB_APP_ROOT = getwd())
passed <- 0L
check <- function(name, expr) { ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE }); if (!ok) stop("FAILED: ", name, call. = FALSE); passed <<- passed + 1L; message("PASS: ", name) }
fails <- function(expr, pattern = "") tryCatch({ force(expr); FALSE }, error = function(e) grepl(pattern, conditionMessage(e), ignore.case = TRUE))

source("R/site_config.R", local = FALSE, encoding = "UTF-8")
for (f in c("data_store.R", "ui_helpers.R", "auth.R", "module_computers_import.R", "module_computers.R", "module_asset.R", "module_inventory.R", "module_count.R",
            "requisition_phase2.R", "module_stock_link.R", "order_service.R","comp_table.R","module_requisitions.R", "module_funding_projects.R", "module_erp_flow.R", "ln2_slots.R", "cell_line_qc.R", "ln2_cell_link.R", "module_ln2.R",
            "module_equipment_directory.R", "alarmform.R", "auth_policy.R","spatial_service.R","comp_grid.R","phase3.R", "phase4.R", "boot_guard.R", "module_upgrade.R"))
  tryCatch(source_site(file.path("R", f)), error = function(e) stop("could not load ", f, ": ", conditionMessage(e)))
tree <- parse("app.R")
for (name in c("DATA_FILES", "asset_definitions")) {
  found <- Filter(function(x) is.call(x) && identical(x[[1]], as.name("<-")) && identical(x[[2]], as.name(name)), as.list(tree)); eval(found[[1]], globalenv()) }
DATA_ROOT <- work; APP_ROOT <- getwd()
funding_initialize_registry(work)
store <- create_data_store(work, DATA_FILES, file.path(tempdir(), "phase3_backups"))
mk_profile <- function(role, perms) list(authorized = TRUE, username = "tester", display_name = "Tester", role = role, permissions = perms)
std <- list(`Manage Inventory` = TRUE, `View Inventory` = TRUE, `Manage Requisitions` = TRUE, `Manage Users` = FALSE)
set_profile <- function(role, perms = std) store$access_profile <- function() mk_profile(role, perms)
set_profile("Super_Admin"); isolate(ensure_all_data_loaded(store))

isolate({
# ---- 1. admin-only add ------------------------------------------------------------------------------------------
set_profile("Super_Admin");        check("Super_Admin can add", inventory_can_add(store))
set_profile("Super Admin");        check("'Super Admin' spelling can add", inventory_can_add(store))
set_profile("Inventory_Manager");  check("Inventory_Manager can add", inventory_can_add(store))
set_profile("Lab_User");           check("Lab_User cannot add", !inventory_can_add(store))
set_profile("Inventory_Editor");   check("Inventory_Editor cannot add", !inventory_can_add(store))
set_profile("Purchaser");          check("Purchaser (Manage Inventory only) cannot add", !inventory_can_add(store))
set_profile("Lab_User", c(std, list(`Add Inventory Items` = TRUE))); check("explicit Add Inventory Items = Yes grants it", inventory_can_add(store))
set_profile("Super_Admin", c(std, list(`Add Inventory Items` = FALSE))); check("explicit No withdraws it", !inventory_can_add(store))
set_profile("Super_Admin", list(`View Inventory` = TRUE)); check("an admin role without Manage Inventory cannot add", !inventory_can_add(store))
store$access_profile <- function() list(authorized = FALSE, role = "Super_Admin", permissions = list()); check("unauthorized cannot add", !inventory_can_add(store))
set_profile("Lab_User")
check("backend refuses new items from a normal user", fails(inventory_require_add(store), "administrator"))
req_df <- ensure_requisition_columns(get_sheet(store, "Requisitions")); rid <- req_df[["Record ID"]][1]
check("stock-in 'Create a new item' is admin-only on the backend", fails(requisition_stock_in(store, rid, "INV_Reagents", mode = "new", new_name = "Sneaky reagent", actor = "tester"), "administrator"))
check("... and nothing was created", !"Sneaky reagent" %in% get_sheet(store, "INV_Reagents")[["Item Name"]])
set_profile("Super_Admin")
ui_admin <- as.character(asset_module_ui("x", list(title = "Reagents", sheet = "INV_Reagents", subtitle = ""), TRUE, can_add = TRUE))
ui_user <- as.character(asset_module_ui("x", list(title = "Reagents", sheet = "INV_Reagents", subtitle = ""), TRUE, can_add = FALSE))
check("Add button shown to admins only", grepl('id="x-add"', ui_admin, fixed = TRUE) && !grepl('id="x-add"', ui_user, fixed = TRUE) && grepl('id="x-edit"', ui_user, fixed = TRUE))
pc_user <- as.character(pc_directory_ui("p", list(sheet = "INV_PC"), TRUE, TRUE, can_add = FALSE)); check("Computers: Add and bulk import hidden from non-admins", !grepl('id="p-add"', pc_user, fixed = TRUE) && !grepl("p-pc_bulk_open", pc_user, fixed = TRUE))

# ---- 2. schema is idempotent ------------------------------------------------------------------------------------
bk <- file.path(tempdir(), "p3_bk")
ch1 <- phase3_initialize_data(work, bk); ch2 <- phase3_initialize_data(work, bk)
check("columns are added once and backed up", length(ch1) >= 5 && length(ch2) == 0 && length(list.dirs(file.path(bk, "phase3_columns"), recursive = FALSE)) == length(ch1))
eq <- read_first_sheet(file.path(work, DATA_FILES[["INV_Equipment"]])); check("equipment gets PM / vendor / layout columns", all(p3_equipment_columns %in% names(eq)))
pcs <- read_first_sheet(file.path(work, DATA_FILES[["INV_PC"]])); check("computers get instrument / IP / licence columns", all(p3_pc_columns %in% names(pcs)))
for (s in c("INV_Cell_Lines", "INV_PDX_Models", "INV_Reagents")) check(paste(s, "gets Last Verified Date + Legacy Status"), all(p3_verify_columns %in% names(read_first_sheet(file.path(work, DATA_FILES[[s]])))))
reload_sheet_from_disk(store, "INV_Cell_Lines"); reload_sheet_from_disk(store, "INV_PDX_Models"); reload_sheet_from_disk(store, "INV_Reagents"); reload_sheet_from_disk(store, "INV_Equipment")

# ---- 3. LN2 layout <-> inventory sync ---------------------------------------------------------------------------
cl <- get_sheet(store, "INV_Cell_Lines"); id1 <- cl[["Item ID"]][1]; id2 <- cl[["Item ID"]][2]; nm1 <- cl[["Item Name"]][1]
mkslots <- function(tank, rack, box, slots, id, mat) ln2_fill_cols(data.frame(Tank = tank, Rack = rack, Box = box, Slot = as.character(slots), Material = mat, Passage = "5", Amount = "", Source = "", Person = "Admin User", Date = "2026-12-01", `Item ID` = id, Note = "", Original = "", Updated = "", `Updated By` = "admin", check.names = FALSE, stringsAsFactors = FALSE))
dir.create(file.path(work, "tanks"), showWarnings = FALSE)
ln2_csv_write(rbind(mkslots("LN2-TANK-1", "1", "2", 1:4, id1, nm1), mkslots("LN2-TANK-1", "1", "3", 10, id1, nm1), mkslots("LN2-TANK-2", "3", "1", 5:6, id2, "other")), ln2_slots_path())
r <- ln2_sync_inventory(store, c(id1, id2), verified = FALSE)
cl <- get_sheet(store, "INV_Cell_Lines"); row <- cl[cl[["Item ID"]] == id1, ]
check("Stock Quantity = vials counted in the layout", row[["Stock Quantity"]] == "5")
check("location summary reads 'LN2-TANK-1: R1-B2 (4 vials), R1-B3 (1 vial)'", identical(row[["Location Detail"]], "LN2-TANK-1: R1-B2 (4 vials), R1-B3 (1 vial)"))
check("Location Code follows the tank that holds the vials", row[["Location Code"]] == "LN2-TANK-1" && cl[["Location Code"]][cl[["Item ID"]] == id2] == "LN2-TANK-2")
check("Latest Inventory Date refreshed", !is.na(row[[gulab_inv_date_col]]) && nzchar(row[[gulab_inv_date_col]]))
check("sync alone does not claim verification", is.na(row[["Last Verified Date"]]) || !nzchar(row[["Last Verified Date"]]))
before <- get_sheet(store, "INV_Cell_Lines"); ln2_sync_inventory(store, id1); check("sync is idempotent", identical(before[, setdiff(names(before), gulab_inv_date_col)], get_sheet(store, "INV_Cell_Lines")[, setdiff(names(before), gulab_inv_date_col)]))
# take out one vial -> slot gone, sync verified
ln2_slots_edit(function(d) d[!(d$Rack == "1" & d$Box == "2" & d$Slot == "1" & d$Tank == "LN2-TANK-1"), ])
ln2_sync_inventory(store, id1, verified = TRUE); row <- get_sheet(store, "INV_Cell_Lines"); row <- row[row[["Item ID"]] == id1, ]
check("take out: stock 4, summary updated, Last Verified Date = today", row[["Stock Quantity"]] == "4" && grepl("R1-B2 (3 vials)", row[["Location Detail"]], fixed = TRUE) && identical(row[["Last Verified Date"]], format(Sys.Date())))
# move a vial between boxes
ln2_slots_edit(function(d) { i <- which(d$Tank == "LN2-TANK-1" & d$Box == "3"); d$Box[i] <- "2"; d$Slot[i] <- "20"; d }); ln2_sync_inventory(store, id1)
row <- get_sheet(store, "INV_Cell_Lines"); row <- row[row[["Item ID"]] == id1, ]; check("move: summary follows the vial, stock unchanged", row[["Stock Quantity"]] == "4" && identical(row[["Location Detail"]], "LN2-TANK-1: R1-B2 (4 vials)"))
ln2_slots_edit(function(d) d[d[["Item ID"]] != id1, ]); ln2_sync_inventory(store, id1); row <- get_sheet(store, "INV_Cell_Lines"); check("last vial out: stock 0", row[["Stock Quantity"]][row[["Item ID"]] == id1] == "0")
sl <- ln2_slots_read(); own <- ln2_box_owners(sl, ln2_boxes_read()); check("box owner = dominant person", own[["3|1"]] == "Admin User")
check("'my boxes' matches by name and id", ln2_is_mine("Admin User", c("admin", "admin user")) && !ln2_is_mine("Bob", c("admin")))
check("View in Layout finds the tank of an item", identical(ln2_first_slot_of(id2)$tank, "LN2-TANK-2") && is.null(ln2_first_slot_of(id1)))

# ---- 4. quick -1 with undo, verify on touch, micro-count --------------------------------------------------------
rg <- get_sheet(store, "INV_Reagents"); rid1 <- rg[["Item ID"]][1]; q0 <- stock_num(rg[["Stock Quantity"]][1])
res <- inventory_quick_take(store, "INV_Reagents", rid1, "tester"); rg <- get_sheet(store, "INV_Reagents")
check("-1 reduces stock and stamps Last Verified Date", stock_num(rg[["Stock Quantity"]][1]) == q0 - 1 && identical(rg[["Last Verified Date"]][1], format(Sys.Date())))
led <- stock_ledger_normalize(get_sheet(store, "Usage")); check("-1 writes a Usage record", any(led[["Usage ID"]] == res$usage_id & led[["Entry Type"]] == "Quick Take Out" & led[["Quantity"]] == "-1"))
inventory_quick_undo(store, "INV_Reagents", rid1, res$usage_id, "tester"); check("undo restores the quantity", stock_num(get_sheet(store, "INV_Reagents")[["Stock Quantity"]][1]) == q0)
check("undo twice is refused", fails(inventory_quick_undo(store, "INV_Reagents", rid1, res$usage_id, "tester"), "already"))
rg <- get_sheet(store, "INV_Reagents"); rg[["Stock Quantity"]][1] <- "0"; set_sheet(store, "INV_Reagents", rg); check("cannot go below zero", fails(inventory_quick_take(store, "INV_Reagents", rid1, "tester"), "already"))
rg[["Stock Quantity"]][1] <- as.character(q0); set_sheet(store, "INV_Reagents", rg)
defs <- asset_definitions
mc <- micro_count_candidates(store, defs, n = 8L); check("micro-count list has 1-8 items, riskiest first", nrow(mc) >= 1 && nrow(mc) <= 8 && !is.unsorted(mc$Priority))
check("low-stock items come before 'not verified' ones", { low <- which(mc$Reason == "Low stock"); old <- which(grepl("verified", mc$Reason, ignore.case = TRUE)); !length(low) || !length(old) || max(low) < min(old) })
check("same week = same list (stable)", identical(mc, micro_count_candidates(store, defs, n = 8L)))
rg <- get_sheet(store, "INV_Reagents"); rg[["Stock Quantity"]][2] <- "1"; set_sheet(store, "INV_Reagents", rg)
low_id <- rg[["Item ID"]][2]; check("stock <= 2 is flagged 'Low stock'", any(micro_count_candidates(store, defs, n = 50L)$Reason[micro_count_candidates(store, defs, n = 50L)[["Item ID"]] == low_id] == "Low stock"))
inventory_count_confirm(store, "INV_Reagents", low_id, NULL, "tester"); check("'book matches shelf' verifies without changing stock", get_sheet(store, "INV_Reagents")[["Stock Quantity"]][2] == "1" && !low_id %in% micro_count_candidates(store, defs, n = 50L)[["Item ID"]] [micro_count_candidates(store, defs, n = 50L)$Reason == "Not verified"])
inventory_count_confirm(store, "INV_Reagents", low_id, "7", "tester", "fixed"); led <- stock_ledger_normalize(get_sheet(store, "Usage"))
check("a correction changes stock and leaves a trace", get_sheet(store, "INV_Reagents")[["Stock Quantity"]][2] == "7" && any(led[["Item ID"]] == low_id & led[["Entry Type"]] == "Count Gain"))
check("a negative count is refused", fails(inventory_count_confirm(store, "INV_Reagents", low_id, "-3", "tester"), "valid"))
inventory_set_legacy(store, "INV_Reagents", rid1, TRUE); check("Legacy items are left out of the spot check and shown grey", !rid1 %in% micro_count_candidates(store, defs, n = 99L)[["Item ID"]] && grepl("Legacy", inventory_verified_badge("", "Legacy / Unverified")))
check("verified badge texts", grepl("^✓ Verified", inventory_verified_badge(format(Sys.Date()), "")) && grepl("^Verified 2020", inventory_verified_badge("2020-01-01", "")))
disp <- inventory_decorate_display(strip_internal_columns(get_sheet(store, "INV_Reagents")), "INV_Reagents"); check("list gets Take out + Verified columns, Item ID stays last", all(c("Verified", "Take out") %in% names(disp)) && which(names(disp) == "Take out") == which(names(disp) == "Stock Quantity") + 1L && grepl("inv-minus", disp[["Take out"]][2]))
dc <- inventory_decorate_display(safe_display_df(prioritize_inventory_columns(get_sheet(store, "INV_Cell_Lines")), Inf), "INV_Cell_Lines"); check("cell lines get View in Layout instead of -1", "Layout" %in% names(dc) && !"Take out" %in% names(dc) && match("Layout", names(dc)) == match("Location Code", names(dc)) + 1L)

# ---- 5. labels --------------------------------------------------------------------------------------------------
check("position text 'T1-R2-B3 [C4]'", label_position_text("LN2-TANK-1", "2", "3", "22") == "T1-R2-B3 [C4]")
l <- label_lines("Kasumi-1", "5", "2026-12-16", "T1-R2-B3 [C4]", "Admin User"); check("four lines in the agreed order", identical(l, c("Kasumi-1", "P5 | 2026-12-16", "T1-R2-B3 [C4]", "Owner: Admin User | GuLab")))
p <- label_presets(); check("presets 25x13 and 57x32 mm", p$tube$w == 25 && p$tube$h == 13 && p$vial$w == 57 && p$vial$h == 32)
html <- label_html_doc(list(l, l), p$tube, copies = 3); check("print page is sized to the label and repeats copies", grepl("@page{size:25.0mm 13.0mm", html, fixed = TRUE) && lengths(regmatches(html, gregexpr('class="lbl"', html))) == 6L && grepl("font-weight:800", html))
label_presets_save("tube", 30, 15, 7); check("label size can be tuned and is remembered", label_presets()$tube$w == 30 && label_presets()$vial$w == 57); check("silly label sizes refused", fails(label_presets_save("tube", 500, 1, 1), "mm"))
unlink(label_presets_path())

# ---- 6. generic grid + equipment --------------------------------------------------------------------------------
check("grid sizes", identical(grid_dims("10x10"), c(10L, 10L)) && identical(grid_dims("5 x 8"), c(5L, 8L)) && identical(grid_dims("nonsense"), c(9L, 9L)) && identical(grid_dims("0x4"), c(9L, 9L)))
check("slot names follow the grid width", grid_slot_name(1, 9) == "A1" && grid_slot_name(10, 9) == "B1" && grid_slot_name(13, 10) == "B3" && grid_slot_name(81, 9) == "I9")
html <- as.character(grid_box_ui(mkslots("X", "1", "1", c(1, 12), id1, "Antibody A")[, c("Slot", "Material", "Passage", "Date", "Person", "Note", "Item ID")], 5, 10, "sel", "dbl", c(`1` = "<b>tip</b>")))
check("grid renders rows x cols cells with hover cards", lengths(regmatches(html, gregexpr("<button", html))) == 50L && grepl("data-ln2tip", html, fixed = TRUE) && grepl("repeat(10,", html, fixed = TRUE))
check("bubble hides empty values", !grepl("Owner", grid_bubble_html("Ab", "1:1000", list(list("Owner", ""), list("Remaining", "3 vials")))) && grepl("1:1000", grid_bubble_html("Ab", "1:1000")))
eq <- get_sheet(store, "INV_Equipment"); eq[["Enable Spatial Layout"]][1] <- "Yes"; eq[["Layout Racks"]][1] <- "3"; eq[["Layout Boxes per Rack"]][1] <- "5"; eq[["Layout Grid"]][1] <- "10x10"; set_sheet(store, "INV_Equipment", eq)
fc <- freezer_containers(store); check("freezer config read from the equipment row", length(fc) == 1 && fc[[1]]$racks == 3 && fc[[1]]$boxes == 5 && identical(fc[[1]]$dims, c(10L, 10L)))
check("PM / calibration status: 30-day warning, overdue", identical(pm_due_status(c("", format(Sys.Date() + 10), format(Sys.Date() - 2), format(Sys.Date() + 90, "%m/%d/%Y"))), c("", "due soon", "overdue", "")))
check("alarm form carries PM + vendor", all(c("pm_due", "vendor") %in% names(af_blank())) && grepl("overdue", af_status(modifyList(af_blank(), list(pm_due = format(Sys.Date() - 3))))))
check("PC fields include instrument / IP / licences", all(c("Connected Instrument", "Static IP / MAC", "Software Licenses") %in% pc_directory_fields))
check("form folds into More details after 6 fields", { f <- as.character(row_form_ui(function(x) x, data.frame(a = "", b = "", c = "", d = "", e = "", f = "", g = "", h = "", i = ""), core_count = 6L)); grepl("More details (Optional)", f, fixed = TRUE) })
})

# ---- 7. automatic update (fast-forward only) ---------------------------------------------------------------------
g <- function(...) { r <- system2("git", c(...), stdout = TRUE, stderr = TRUE); r }
base <- file.path(tempdir(), "au"); unlink(base, recursive = TRUE); dir.create(base)
remote <- file.path(base, "remote.git"); g("init", "--bare", "-b", "main", remote)
mkapp <- function(dir, ver, body = "x <- 1\n") { dir.create(file.path(dir, "R"), recursive = TRUE, showWarnings = FALSE); writeLines(ver, file.path(dir, "VERSION")); writeLines("shinyApp(NULL, NULL)", file.path(dir, "app.R")); writeLines(body, file.path(dir, "R", "m.R")) }
dev <- file.path(base, "dev"); dir.create(dev); mkapp(dev, "1.0.0"); g("-C", dev, "init", "-b", "main"); g("-C", dev, "config", "user.email", "t@example.com"); g("-C", dev, "config", "user.name", "t")
g("-C", dev, "add", "-A"); g("-C", dev, "commit", "-qm", "v1"); g("-C", dev, "remote", "add", "origin", remote); g("-C", dev, "push", "-q", "origin", "main")
lab <- file.path(base, "lab"); g("clone", "-q", remote, lab); old_root <- APP_ROOT; APP_ROOT <- lab
check("a git clone is recognised", gulab_is_git_checkout(lab))
check("nothing to do when up to date", gulab_git_fast_forward(lab)$status == "uptodate")
mkapp(dev, "1.0.1", "x <- 2\n"); g("-C", dev, "add", "-A"); g("-C", dev, "commit", "-qm", "v2"); g("-C", dev, "push", "-q", "origin", "main")
check("an update is detected without applying it (dry run)", { r <- gulab_git_fast_forward(lab, apply = FALSE); r$status == "available" && r$version == "1.0.1" && readLines(file.path(lab, "VERSION")) == "1.0.0" })
writeLines("# local edit", file.path(lab, "R", "m.R")); check("never when tracked files were edited on this PC", gulab_git_fast_forward(lab)$status == "skipped"); g("-C", lab, "checkout", "--", "R/m.R")
check("rolled-back version is not installed again by itself", gulab_git_fast_forward(lab, skip_version = "1.0.1")$status == "skipped")
r <- gulab_git_fast_forward(lab); check("fast-forward installs the new version", r$status == "updated" && readLines(file.path(lab, "VERSION")) == "1.0.1" && file.exists(file.path(r$backup, "R", "m.R")) && file.exists(file.path(r$backup, "_version.txt")))
check("the saved files can be restored (Roll back)", { n <- gulab_upgrade_restore_from(r$backup); identical(readLines(file.path(lab, "R", "m.R"))[1], "x <- 1") }); g("-C", lab, "reset", "-q", "--hard", "HEAD~1")
mkapp(dev, "1.0.2", "x <- (\n"); g("-C", dev, "add", "-A"); g("-C", dev, "commit", "-qm", "broken"); g("-C", dev, "push", "-q", "origin", "main")
r <- gulab_git_fast_forward(lab); check("a version that does not parse is refused and nothing changes", r$status == "error" && grepl("damaged", r$message) && readLines(file.path(lab, "VERSION")) == "1.0.0")
g("-C", lab, "config", "user.email", "t@example.com"); g("-C", lab, "config", "user.name", "t"); writeLines("local", file.path(lab, "local.txt")); g("-C", lab, "add", "local.txt"); g("-C", lab, "commit", "-qm", "local-only")
check("diverged history is never merged or forced", gulab_git_fast_forward(lab)$status == "skipped")
# boot guard: marker with 3 start-ups and no confirmation restores the backup and switches updates off
bkd <- file.path(base, "bk"); dir.create(file.path(bkd, "R"), recursive = TRUE); writeLines("x <- 'restored'", file.path(bkd, "R", "m.R")); writeLines("", file.path(bkd, "_added.txt"))
dir.create(file.path(lab, "logs"), showWarnings = FALSE); writeLines(jsonlite::toJSON(list(from = "1.0.0", to = "1.0.9", backup = bkd, attempts = 0L), auto_unbox = TRUE), gulab_boot_marker(lab))
 dir.create(file.path(work, "system"), showWarnings = FALSE); writeLines(jsonlite::toJSON(list(enabled = TRUE), auto_unbox = TRUE), gulab_auto_cfg_path())
s1 <- gulab_boot_guard(lab, work); s2 <- gulab_boot_guard(lab, work); s3 <- gulab_boot_guard(lab, work)
check("boot guard: waits twice, restores on the third failed start, disables auto-update", identical(c(s1, s2, s3), c("waiting", "waiting", "restored")) && readLines(file.path(lab, "R", "m.R")) == "x <- 'restored'" && !gulab_auto_cfg()$enabled && gulab_auto_cfg()$skip_version == "1.0.9")
writeLines(jsonlite::toJSON(list(from = "a", to = "b", backup = bkd, attempts = 1L), auto_unbox = TRUE), gulab_boot_marker(lab)); gulab_boot_confirm(lab); check("a confirmed start clears the marker", !file.exists(gulab_boot_marker(lab)))
check("the switch is respected", { cfg <- gulab_auto_cfg(); cfg$enabled <- TRUE; gulab_auto_cfg_save(cfg); gulab_auto_cfg()$enabled })
APP_ROOT <- old_root
message("\nAll ", passed, " Phase 3 checks passed.")
