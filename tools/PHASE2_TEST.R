# Requisitions Phase 2 logic test (v1.4.47). Works on a COPY of a data folder, never on the original.
# Usage (from the app folder):  Rscript tools/PHASE2_TEST.R <data_folder_made_by_make_test_data.R>
suppressMessages({library(shiny); library(bslib); library(DT); library(readxl); library(openxlsx); library(dplyr); library(stringr); library(lubridate)})
args <- commandArgs(trailingOnly = TRUE)
src <- if (length(args)) args[[1]] else "data"
work <- file.path(tempdir(), "phase2_data"); unlink(work, recursive = TRUE); dir.create(work)
file.copy(list.files(src, full.names = TRUE), work, recursive = TRUE)
Sys.setenv(GULAB_DATA_ROOT = work, GULAB_APP_ROOT = getwd())
passed <- 0L
check <- function(name, expr) { ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE }); if (!ok && !is.null(attr(expr, "why"))) message(attr(expr, "why"))
  if (!ok) stop("FAILED: ", name, call. = FALSE); passed <<- passed + 1L; message("PASS: ", name) }
fails <- function(expr, pattern = "") tryCatch({ force(expr); FALSE }, error = function(e) { ok <- grepl(pattern, conditionMessage(e), ignore.case = TRUE); if (!ok) message("  unexpected error: ", conditionMessage(e)); ok })

source("R/site_config.R", local = FALSE, encoding = "UTF-8")
for (f in c("data_store.R", "ui_helpers.R", "auth.R", "module_computers_import.R", "module_computers.R", "module_asset.R", "module_inventory.R", "module_count.R",
            "requisition_phase2.R", "module_stock_link.R", "order_service.R","comp_table.R","module_requisitions.R", "module_funding_projects.R", "module_erp_flow.R", "auth_policy.R","spatial_service.R","comp_grid.R","phase3.R", "phase4.R"))
  tryCatch(source_site(file.path("R", f)), error = function(e) stop("could not load ", f, ": ", conditionMessage(e)))
tree <- parse("app.R")
for (name in c("DATA_FILES", "asset_definitions")) {
  found <- Filter(function(x) is.call(x) && identical(x[[1]], as.name("<-")) && identical(x[[2]], as.name(name)), as.list(tree)); eval(found[[1]], globalenv()) }
DATA_ROOT <- work; DATA_FILES <- DATA_FILES
funding_initialize_registry(work)
store <- create_data_store(work, DATA_FILES, file.path(tempdir(), "phase2_backups"))
all_perms <- list(`Manage Requisitions` = TRUE, `View Requisitions` = TRUE, `Manage Inventory` = TRUE, `View Inventory` = TRUE, `Manage Users` = TRUE, `View Funding Projects` = TRUE)
store$access_profile <- function() list(authorized = TRUE, username = "admin", display_name = "Admin User", role = "Super_Admin", permissions = all_perms)
isolate(ensure_all_data_loaded(store))
req_df <- function() ensure_requisition_columns(isolate(get_sheet(store, "Requisitions")))
row_of <- function(id) { d <- req_df(); d[which(d[["Record ID"]] == id), , drop = FALSE] }

shiny::isolate({  # the store is a reactiveValues object, so everything below runs inside isolate()
# ---- 1. snapshot ------------------------------------------------------------------------------------------
d <- req_df()
check("legacy Requested rows get a snapshot, handled rows do not",
  d[["Original Item Description"]][d[["Record ID"]] == "GULAB-REQ-00000001"] == "Anti-CD3 antibody" && !nzchar(d[["Original Item Description"]][d[["Record ID"]] == "GULAB-REQ-00000003"]))
check("backfill is idempotent", identical(requisition_snapshot_backfill(d), d))
r <- row_of("GULAB-REQ-00000001")
r2 <- requisition_set_fields(r, list(`Original Item Description` = "HACKED", `Item Description` = "Changed by admin"))
check("Original * cannot be overwritten, other fields can", r2[["Original Item Description"]] == "Anti-CD3 antibody" && r2[["Item Description"]] == "Changed by admin")
check("link-only description", grepl("falcon tubes 50ml", requisition_item_from_link("https://www.fishersci.com/shop/products/falcon-tubes-50ml/1234?x=1")))

# ---- 2. minimal submit ------------------------------------------------------------------------------------
f <- requisition_collect_request(list(request_link = "https://www.sigmaaldrich.com/US/en/product/sigma/d5796"), "request")
check("a product link alone is enough", grepl("d5796", f[["Item Description"]]) && f[["Quantity"]] == "" && f[["Item Link"]] != "")
f2 <- requisition_collect_request(list(request_item = "Sterile pipettes"), "request")
check("an item description alone is enough", f2[["Item Description"]] == "Sterile pipettes" && f2$Requester == "")
check("nothing at all is refused", fails(requisition_collect_request(list(), "request"), "description or paste"))

# ---- 3. Canceled / Needs Info reasons ---------------------------------------------------------------------
old <- row_of("GULAB-REQ-00000002")
check("Canceled without a reason is blocked", fails(requisition_prepare_status(store, old, "Canceled", note = ""), "cancel reason"))
check("Needs Info without a question is blocked", fails(requisition_prepare_status(store, old, "Needs Info", note = ""), "question"))
ok <- requisition_prepare_status(store, old, "Needs Info", note = "Which size?")
check("Needs Info with a question is accepted", ok$row$Status == "Needs Info" && ok$row[["Status Note"]] == "Which size?")
td <- req_df(); td$Status[2] <- "Needs Info"; td[["Status Note"]][2] <- "Which size?"; tips <- requisition_status_tips(td)
check("Needs Info tooltip carries the question", any(grepl("^Needs Info: Which size", unlist(tips))))
check("requester can edit a Needs Info request", { r6 <- row_of("GULAB-REQ-00000006"); r6$Requester <- "admin"; requisition_can_edit(r6, store) })

# ---- 4. split ---------------------------------------------------------------------------------------------
parts <- data.frame(desc = c("Falcon 50 mL tubes - box A", "Falcon 50 mL tubes - box B"), qty = c(4, 6), price = c(NA, NA))
b <- requisition_split_build(req_df(), "GULAB-REQ-00000002", parts, c("GULAB-REQ-00000101", "GULAB-REQ-00000102"), "admin")
kids <- b$df[b$df[["Split From ID"]] == "GULAB-REQ-00000002", ]
check("split makes two Requested children from the mother", nrow(kids) == 2 && all(kids$Status == "Requested") && all(kids$Requester == "bob"))
check("children inherit the Original * snapshot", all(kids[["Original Item Description"]] == "Falcon tubes 50 mL"))
check("prices are shared by quantity and add up", all(as.numeric(kids[["Total Price"]]) == c(40, 60)))
check("the mother is closed with a reason", b$df$Status[b$df[["Record ID"]] == "GULAB-REQ-00000002"] == "Canceled" && grepl("Split into", b$df[["Status Note"]][b$df[["Record ID"]] == "GULAB-REQ-00000002"]))
check("split keeps the project total unchanged",
  isTRUE(all.equal(sum(requisition_amounts(req_df())[req_df()$Status != "Canceled"]), sum(requisition_amounts(b$df)[b$df$Status != "Canceled"]))))
check("quantity that does not add up is refused", fails(requisition_split_parts(row_of("GULAB-REQ-00000002"), data.frame(desc = c("a", "b"), qty = c(4, 4), price = NA)), "add up"))
check("an ERP-bound request cannot be split", fails(requisition_split_parts(row_of("GULAB-REQ-00000005"), parts), "can be split"))

# ---- 5. claim pairing + merged group -----------------------------------------------------------------------
base <- req_df()
mk <- function(line, desc, amount, qty, status = "Pending") list(key = paste0("30000/9300315700/", line), erp = "30000/9300315700", kind = "line", line = as.character(line),
  status = status, name = "Lab order", description = desc, date = as.character(Sys.Date()), requester = "ERP Person", budget = "Valid", amount = amount, quantity = qty,
  unit = "EA", project = "2014364", entered_by = "buyer", vendor = "Fisher Scientific", part = paste0("P", line), priority = "Medium", type = "Standard",
  read_at = format(Sys.time()), project_conflict = FALSE)
records <- list(mk(1, "ANTI-CD3 CLONE OKT3 100UG", 410, 2), mk(2, "TUBE CENTRIFUGE 50ML CONICAL 25/PK", 105, 10), mk(3, "UNPAIRED ITEM", 30, 1))
names(records) <- vapply(records, function(x) x$key, "")
defaults <- list(project = "2014364", projects = list(), requester = "admin", operator = "buyer", single = TRUE)
plan <- gulab_erp_sync_plan(base, records, defaults, store)
check("all three ERP lines are new", all(vapply(plan$entries, function(e) e$kind, "") == "New"))
cand <- requisition_claim_candidates(base)
check("claim candidates are unbound Requested / Needs Info requests", all(c("GULAB-REQ-00000001", "GULAB-REQ-00000002", "GULAB-REQ-00000004") %in% cand) && !"GULAB-REQ-00000005" %in% cand)
review <- gulab_erp_review_plan(plan, gulab_erp_review_default_fields, TRUE)  # TRUE = repeat-purchase warning acknowledged (lines share one ERP order)
claims <- list(`30000/9300315700/1` = "GULAB-REQ-00000001", `30000/9300315700/2` = "GULAB-REQ-00000002")
check("one request cannot be paired with two lines", fails(gulab_erp_sync_prepare(base, review, names(records), gulab_erp_review_default_fields, FALSE,
  list(`30000/9300315700/1` = "GULAB-REQ-00000001", `30000/9300315700/2` = "GULAB-REQ-00000001")), "more than one"))
prep <- gulab_erp_sync_prepare(base, review, names(records), gulab_erp_review_default_fields, TRUE, claims)
message("  updates=", length(prep$updates), " new=", length(prep$new), " skipped=", paste(unlist(prep$skipped), collapse=" | "))
check("two claims become updates, the unpaired line stays a new record", length(prep$updates) == 2 && length(prep$new) == 1)
res <- gulab_erp_sync_commit(store, base, prep)
after <- req_df(); a1 <- after[after[["Record ID"]] == "GULAB-REQ-00000001", ]; a2 <- after[after[["Record ID"]] == "GULAB-REQ-00000002", ]
check("claimed requests are bound to their ERP lines", a1[["ERP Requisition ID"]] == "9300315700" && a1[["ERP Line"]] == "1" && a2[["ERP Line"]] == "2" && a1$Status == "Pending")
check("ERP name replaces Item Description but Original * is untouched", a1[["Item Description"]] == "ANTI-CD3 CLONE OKT3 100UG" && a1[["Original Item Description"]] == "Anti-CD3 antibody")
check("each claimed line keeps its own amount", as.numeric(a1[["Total Price"]]) == 410 && as.numeric(a2[["Total Price"]]) == 105)
check("claims on one ERP order share a Merged Group", nzchar(a1[["Merged Group"]]) && a1[["Merged Group"]] == a2[["Merged Group"]])
check("Requester, Ship To and Status Note are not touched by the sync", a1$Requester == "alice" && a2$Requester == "bob" && identical(a1[["Ship To"]], base[["Ship To"]][1]) && identical(a1[["Status Note"]], base[["Status Note"]][1]))
check("the unpaired line was added as a separate record", nrow(after) == nrow(base) + 1L && any(after[["Item Description"]] == "UNPAIRED ITEM"))

# a second sync of the same lines must find them bound (1-to-1 update) and must not re-claim
plan2 <- gulab_erp_sync_plan(after, records, defaults, store)
check("after pairing the lines are 'Existing' (bound by BU + ID + line)", all(vapply(plan2$entries, function(e) e$kind, "")[1:2] == "Existing"))
records[[1]]$description <- "ANTI-CD3 (RENAMED BY ERP)"; records[[1]]$status <- "Received"; records[[1]]$amount <- 420
plan3 <- gulab_erp_sync_plan(after, records, defaults, store); rev3 <- gulab_erp_review_plan(plan3, gulab_erp_review_default_fields)
p3 <- gulab_erp_sync_prepare(after, rev3, names(records), gulab_erp_review_default_fields, FALSE)
check("a bound record is updated from ERP (name, status, total)", length(p3$updates) >= 1 && p3$updates[[1]]$row[["Item Description"]] == "ANTI-CD3 (RENAMED BY ERP)" && p3$updates[[1]]$row$Status == "Received")
# the protected list never reaches a bound update, even when a field is forced in
forced <- requisition_import_apply(row_of("GULAB-REQ-00000001"), list(`Ship To` = "X", `Original Quantity` = "99", `Status Note` = "x", `Merged Group` = "x", `Item Description` = "ok"), "Item Description")
check("protected fields stay out of requisition_import_apply", forced[["Ship To"]] == row_of("GULAB-REQ-00000001")[["Ship To"]] && fails(requisition_import_apply(row_of("GULAB-REQ-00000001"), list(`Ship To` = "X"), "Ship To"), "Select one or more"))
res3 <- gulab_erp_sync_commit(store, after, p3)
check("Received through ERP sync is saved", row_of("GULAB-REQ-00000001")$Status == "Received")

# ---- 6. Received -> stock-in -------------------------------------------------------------------------------
stock_of <- function(sheet, id) { inv <- isolate(get_sheet(store, sheet)); as.numeric(inv[["Stock Quantity"]][inv[["Item ID"]] == id]) }
before <- stock_of("INV_Reagents", "GULAB-RG-00000001")
d <- req_df(); i <- which(d[["Record ID"]] == "GULAB-REQ-00000003")
d[["Stock Table"]][i] <- "INV_Reagents"; d[["Stock Item ID"]][i] <- "GULAB-RG-00000001"; d[["Requisition Originator"]][i] <- "buyer"
funding_save_requisitions(store, d, check_projects = FALSE)
st <- requisition_prepare_status(store, row_of("GULAB-REQ-00000003"), "Received")
d <- req_df(); i <- which(d[["Record ID"]] == "GULAB-REQ-00000003"); d[i, names(st$row)] <- st$row; funding_save_requisitions(store, d, check_projects = FALSE)
out <- requisition_stock_after_change(store, "GULAB-REQ-00000003", "Approved", notify = FALSE)
check("Received + linked: quantity is added to the item's Stock Quantity", stock_of("INV_Reagents", "GULAB-RG-00000001") == before + 6)
check("Stocked Flag is TRUE and the link is kept", row_of("GULAB-REQ-00000003")[["Stocked Flag"]] == "TRUE" && row_of("GULAB-REQ-00000003")[["Stock Item ID"]] == "GULAB-RG-00000001")
inv <- isolate(get_sheet(store, "INV_Reagents")); check("Latest Inventory Date is today", inv[["Latest Inventory Date"]][inv[["Item ID"]] == "GULAB-RG-00000001"] == format(Sys.Date()))
led <- isolate(get_sheet(store, "Usage")); check("an inventory ledger entry (Receipt) was written", any(led[["Entry Type"]] == "Receipt" & led[["Source ID"]] == "GULAB-REQ-00000003"))
check("history records the stock-in", grepl("Stocked 6", row_of("GULAB-REQ-00000003")[["Status History"]]))
requisition_stock_after_change(store, "GULAB-REQ-00000003", "Approved", notify = FALSE); requisition_stock_in(store, "GULAB-REQ-00000003", "INV_Reagents", "GULAB-RG-00000001", actor = "admin")
check("a second run does not add the quantity again", stock_of("INV_Reagents", "GULAB-RG-00000001") == before + 6)
check("a Received order without a link is left for the banner", {
  r <- requisition_stock_after_change(store, "GULAB-REQ-00000001", "Pending", notify = FALSE); length(r) == 1 && r[[1]]$status == "unlinked" })
check("the banner lists received, unstocked orders", "GULAB-REQ-00000001" %in% requisition_stock_pending(req_df())[["Record ID"]])
cl <- isolate(get_sheet(store, "INV_Cell_Lines")); cid <- cl[["Item ID"]][1]; c0 <- as.numeric(cl[["Stock Quantity"]][1]); if (is.na(c0)) c0 <- 0
rs <- requisition_stock_in(store, "GULAB-REQ-00000001", "INV_Cell_Lines", cid, actor = "admin")
check("a Received order can be stocked into INV_Cell_Lines", rs$status == "stocked" && stock_of("INV_Cell_Lines", cid) == c0 + 2)
check("... and the banner no longer lists it", !"GULAB-REQ-00000001" %in% requisition_stock_pending(req_df())[["Record ID"]])
px <- isolate(get_sheet(store, "INV_PDX_Models")); pid <- px[["Item ID"]][1]; p0 <- as.numeric(px[["Stock Quantity"]][1]); if (is.na(p0)) p0 <- 0
d <- req_df(); i <- which(d[["Record ID"]] == "GULAB-REQ-00000004"); d$Status[i] <- "Received"; d[["Requisition Originator"]][i] <- "buyer"; funding_save_requisitions(store, d, check_projects = FALSE)
rp <- requisition_stock_in(store, "GULAB-REQ-00000004", "INV_PDX_Models", pid, actor = "admin")
check("a Received order can be stocked into INV_PDX_Models", stock_of("INV_PDX_Models", pid) == p0 + 3)
d <- req_df(); i <- which(d[["Record ID"]] == "GULAB-REQ-00000006"); d$Status[i] <- "Received"; d[["Quantity"]][i] <- "2"; funding_save_requisitions(store, d, check_projects = FALSE)
rn <- requisition_stock_in(store, "GULAB-REQ-00000006", "INV_Cell_Lines", mode = "new", new_name = "NEW-LINE-1", actor = "admin")
check("a new Cell Line item can be created from the order", grepl("^GULAB-CL-", rn$item_id) && stock_of("INV_Cell_Lines", rn$item_id) == 2)
check("stock tables are unchanged elsewhere", stock_of("INV_Reagents", "GULAB-RG-00000002") == 4)

})
message("\nAll ", passed, " Phase 2 checks passed.")
