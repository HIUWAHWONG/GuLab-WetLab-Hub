# v1.10.0 logic test: inventory policy columns, restock mask, On Order, periodic restock, receipt matching, batch edit, duplicate merge.
# Usage (app folder):  Rscript tools/V1100_TEST.R <data_folder_made_by_make_test_data.R>
suppressMessages({library(shiny); library(bslib); library(DT); library(readxl); library(openxlsx); library(dplyr); library(stringr); library(lubridate)})
args <- commandArgs(trailingOnly = TRUE); src <- if (length(args)) args[[1]] else "data"
work <- file.path(tempdir(), "v1100_data"); unlink(work, recursive = TRUE); dir.create(work)
file.copy(list.files(src, full.names = TRUE), work, recursive = TRUE)
Sys.setenv(GULAB_DATA_ROOT = work, GULAB_APP_ROOT = getwd(), GULAB_FAST_EXPORT = "sync")
passed <- 0L
check <- function(name, expr) { ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE }); if (!ok) stop("FAILED: ", name, call. = FALSE); passed <<- passed + 1L; message("PASS: ", name) }
source("R/site_config.R", local = FALSE, encoding = "UTF-8")
for (f in c("data_store.R", "fast_store.R", "ui_helpers.R", "auth.R", "module_computers_import.R", "module_computers.R", "module_asset.R", "module_inventory.R", "module_count.R",
            "requisition_phase2.R", "module_stock_link.R", "order_service.R", "comp_table.R", "module_requisitions.R", "module_funding_projects.R", "module_erp_flow.R", "auth_policy.R", "spatial_service.R", "module_reports.R",
            "cell_line_qc.R", "phase3.R", "inventory_policy.R"))
  tryCatch(source_site(file.path("R", f)), error = function(e) stop("could not load ", f, ": ", conditionMessage(e)))
chr <- function(...) data.frame(..., check.names = FALSE, stringsAsFactors = FALSE)

# ---- 1 defaults ------------------------------------------------------------------------------------------------------------
cons <- chr(`Item ID` = paste0("C", 1:4), `Item Name` = c("tips", "gloves", "tubes", "wipes"), `Stock Quantity` = c("5", "0", "7", "3"), `Minimum Stock Level` = c("2", "", "", "10"), `Location Code` = c("FRZ-80-1", "Fridge-2", "4C shelf", "RM-1"), `Catalog Number` = c("A-1", "B 2", "b2", ""))
f <- inv_policy_fill(p3_ensure_cols(cons, inv_policy_cols), "INV_Consumables")
check("mode default: min>0 Critical, consumable without min Scheduled", identical(f[["Replenishment Mode"]], c("Critical", "Scheduled", "Scheduled", "Critical")))
rg <- inv_policy_fill(p3_ensure_cols(cons, inv_policy_cols), "INV_Reagents")
check("mode default: reagent without min On-Demand", identical(rg[["Replenishment Mode"]], c("Critical", "On-Demand", "On-Demand", "Critical")))
check("target default = max(2*min, stock, 1)", identical(f[["Target Max Stock"]], c("5", "1", "7", "20")))
check("pack multiplier default 1", all(f[["Pack Multiplier"]] == "1"))
check("storage temp from location", identical(f[["Storage Temp"]], c("-80\u00b0C", "4\u00b0C", "4\u00b0C", "RT")))
f2 <- f; f2[["Replenishment Mode"]][2] <- "Critical"; check("fill never overwrites", identical(inv_policy_fill(f2, "INV_Consumables")[["Replenishment Mode"]][2], "Critical"))

# ---- 2 restock mask --------------------------------------------------------------------------------------------------------
m <- chr(`Item ID` = paste0("M", 1:6), `Stock Quantity` = c("1", "1", "1", "0", "1", "9"), `Minimum Stock Level` = c("2", "2", "2", "", "", "2"),
         `Replenishment Mode` = c("Critical", "Scheduled", "On-Demand", "Critical", "", ""))
check("only Critical (or blank mode with min>0) warns at or below minimum", identical(inventory_restock_mask(m), c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE)))
check("blank mode with min>0 treated as Critical", inventory_restock_mask(chr(`Stock Quantity` = "1", `Minimum Stock Level` = "2", `Replenishment Mode` = ""))[1])
legacy <- chr(`Stock Quantity` = c("1", "5"), `Minimum Stock Level` = c("2", "2")); check("table without the column keeps the old rule", identical(inventory_restock_mask(legacy), c(TRUE, FALSE)))

# ---- 3 phase3 init: idempotent + backup -------------------------------------------------------------------------------------
bk <- file.path(work, "backups"); assign("DATA_FILES", c(INV_Consumables = "inventory/INV_Consumables.xlsx", INV_Equipment = "inventory/INV_Equipment.xlsx", INV_PC = "inventory/INV_PC.xlsx",
  INV_Reagents = "inventory/INV_Reagents.xlsx"), envir = globalenv())
phase3_initialize_data(work, bk)
d1 <- read_first_sheet(file.path(work, "inventory/INV_Consumables.xlsx"))
check("INV_Consumables gained the four columns", all(inv_policy_cols %in% names(d1)))
check("a backup was taken first", length(list.files(file.path(bk, "phase3_columns"), recursive = TRUE, pattern = "INV_Consumables")) >= 1)
check("Equipment / PC untouched", !any(inv_policy_cols %in% names(read_first_sheet(file.path(work, "inventory/INV_Equipment.xlsx")))) && !any(inv_policy_cols %in% names(read_first_sheet(file.path(work, "inventory/INV_PC.xlsx")))))
before <- unname(tools::md5sum(file.path(work, "inventory/INV_Consumables.xlsx"))); phase3_initialize_data(work, bk)
check("second run changes nothing", identical(before, unname(tools::md5sum(file.path(work, "inventory/INV_Consumables.xlsx")))))

# ---- 4 On Order ------------------------------------------------------------------------------------------------------------
req <- chr(`Record ID` = c("REQ-1", "REQ-2", "REQ-3", "REQ-4", "REQ-5"), Status = c("PO(s) Dispatched", "Partially Received", "Received", "Canceled", "Requested"),
           Quantity = c("2", "5", "3", "9", "1"), `Quantity Received` = c("", "2", "3", "", ""), `Expected Delivery` = c("2026-12-30", "2027-01-05", "", "", ""),
           `Stock Table` = c("INV_Consumables", "", "", "INV_Consumables", ""), `Stock Item ID` = c("C1", "", "", "C1", ""), `Supplier Item #` = c("", "B-2", "A-1", "A-1", ""), `Stocked Flag` = "")
inv <- f; inv[["Pack Multiplier"]][2] <- "10"
oo <- inv_on_order_info(req, inv, "INV_Consumables")
check("linked Stock Item ID order counts (+2, ETA)", oo$qty[1] == 2 && oo$eta[1] == "2026-12-30")
check("same Catalog # (punctuation/case blind) matches and uses Pack Multiplier: (5-2) x 10", oo$qty[2] == 30 && oo$qty[3] == 3)
check("received / canceled orders are not on order", oo$qty[4] == 0 && !grepl("REQ-3|REQ-4", paste(oo$ids, collapse = ",")))
check("pill text", grepl("On Order: \\+2 \\(ETA 2026-12-30\\)", inv_on_order_pill(oo$qty[1], oo$eta[1], oo$detail[1])))
defs <- list(consumables = list(sheet = "INV_Consumables", title = "Consumables", row_filter = NULL))
ln <- inv_on_order_lines(req, list(INV_Consumables = inv, Requisitions = req), defs, "C1")
check("re-order lines list the open order", nrow(ln) == 1 && ln$id == "REQ-1")
check("no lines when nothing on order", is.null(inv_on_order_lines(req, list(INV_Consumables = inv), defs, "C4")))

# ---- 5 periodic restock ----------------------------------------------------------------------------------------------------
inv[["Replenishment Mode"]] <- c("Critical", "Scheduled", "Scheduled", "Scheduled"); inv[["Target Max Stock"]] <- c("10", "50", "7", "20"); inv[["Unit"]] <- "BX"
cand <- inv_periodic_candidates(list(INV_Consumables = inv, Requisitions = req), defs)
# C2: stock 0 + on order 30 vs target 50 -> 20 -> ceil(20/10)=2 ; C3: 7+3 = 10 >= 7 -> none ; C4: 3 vs 20 -> 17
check("periodic list = Scheduled and stock+on order < target", identical(cand[["Item ID"]], c("C2", "C4")))
check("suggested qty = target - current - on order, in order units via Pack Multiplier", identical(cand$Suggest, c("20", "17")) && identical(as.numeric(cand$`Order Qty`), c(2, 17)))

# ---- 6 receipt matching + batch --------------------------------------------------------------------------------------------
invs <- list(INV_Consumables = inv)
mt <- inv_match_for_order(invs, "", "", "b-2"); check("matches by catalog when not linked", identical(mt$id, "C2") && mt$by == "catalog")
mt2 <- inv_match_for_order(invs, "INV_Consumables", "C4", "b-2"); check("linked item wins over catalog", mt2$id == "C4" && mt2$by == "link")
check("no match -> NULL", is.null(inv_match_for_order(invs, "", "", "zzz")))
check("pack multiplier lookup", inv_pack_multiplier(inv, "C2") == 10 && inv_pack_multiplier(inv, "C1") == 1)
check("conversion text", identical(inv_conversion_text(1, "BX", 10, 10), "1 BX \u00d7 10 = +10"))
inv[["Expiration Date"]] <- c("2027-06-01", "", "", ""); inv[["Latest Inventory Date"]] <- "2020-01-01"
r <- inv_apply_receipt_batch(inv, "C1", "L99", "2027-01-01", today = "2026-12-22")
check("earlier expiry replaces, lot saved, inventory date refreshed", r[["Expiration Date"]][1] == "2027-01-01" && r[["Lot #"]][1] == "L99" && r[["Latest Inventory Date"]][1] == "2026-12-22")
r2 <- inv_apply_receipt_batch(inv, "C1", "", "2028-01-01", today = "2026-12-22"); check("later expiry keeps the existing one", r2[["Expiration Date"]][1] == "2027-06-01")

# ---- 7 batch policy edit ---------------------------------------------------------------------------------------------------
e <- inv_policy_apply(inv, c("C1", "C3"), list(`Replenishment Mode` = "Scheduled", `Minimum Stock` = "4", `Target Max Stock` = "12", `Pack Multiplier` = "", `Storage Temp` = "-20\u00b0C"))
check("batch edit: mode applied to selected rows", identical(e[["Replenishment Mode"]], c("Scheduled", "Scheduled", "Scheduled", "Scheduled")) && e[["Minimum Stock Level"]][1] == "4" && e[["Storage Temp"]][3] == "-20\u00b0C")
check("batch edit: untouched rows and blank fields stay as they were", e[["Storage Temp"]][2] == "4\u00b0C" && e[["Pack Multiplier"]][1] == "1" && e[["Minimum Stock Level"]][2] %in% c("", NA) && e[["Target Max Stock"]][1] == "12")
check("invalid mode rejected", inherits(try(inv_policy_apply(inv, "C1", list(`Replenishment Mode` = "Weekly")), silent = TRUE), "try-error"))
check("pack multiplier must be > 0", inherits(try(inv_policy_apply(inv, "C1", list(`Pack Multiplier` = "0")), silent = TRUE), "try-error"))
check("empty change rejected", inherits(try(inv_policy_apply(inv, "C1", list(`Pack Multiplier` = "")), silent = TRUE), "try-error"))
d <- inv_policy_records(list(INV_Consumables = inv), defs)
check("records + filter", nrow(d) == 4 && nrow(inv_policy_filter(d, mode = "Scheduled")) == 3 && nrow(inv_policy_filter(d, temp = "-80\u00b0C")) == 1 && nrow(inv_policy_filter(d, query = "wipes")) == 1)

# ---- 8 duplicates ----------------------------------------------------------------------------------------------------------
inv$Notes <- ""; g <- inv_duplicate_groups(list(INV_Consumables = inv), defs)
check("duplicate Catalog # group found (B 2 / b2)", nrow(g) == 1 && g$Rows == 2 && g$`Total Qty` == "7")
mg <- inv_merge_duplicates(inv, g$.key)
check("quantities added to first row, duplicate archived", nrow(mg$df) == 3 && mg$df[["Stock Quantity"]][2] == "7" && mg$removed[["Item ID"]] == "C3" && grepl("C3", mg$df$Notes[2]))

# ---- 9 stock-in through the real service: Pack Multiplier, Lot #, Expiration Date, catalog match -------------------------
FM <- c(INV_Consumables = "inventory/INV_Consumables.xlsx", Requisitions = "workflow/Requisitions.xlsx", Usage = "workflow/Usage.xlsx", ID_Counters = "system/ID_Counters.xlsx", User_Access = "system/User_Access.xlsx",
        Role_Permissions = "system/Role_Permissions.xlsx")
FM <- FM[file.exists(file.path(work, FM)) | names(FM) == "Usage"]
unlink(file.path(work, ".fast"), recursive = TRUE)
for (rel in c("workflow/Usage.xlsx")) if (!file.exists(file.path(work, rel))) { dir.create(dirname(file.path(work, rel)), recursive = TRUE, showWarnings = FALSE); write_module_file(normalize_sheet(chr(`Usage ID` = "U0")), file.path(work, rel), "Usage") }
assign("DATA_FILES", FM, envir = globalenv())
st <- isolate(create_data_store(work, FM, bk, initial_modules = names(FM)))
cons2 <- isolate(get_sheet(st, "INV_Consumables")); cons2[["Catalog Number"]][1] <- "GL-100"; cons2[["Pack Multiplier"]][1] <- "10"; cons2[["Stock Quantity"]][1] <- "2"
isolate(set_sheet(st, "INV_Consumables", cons2))
rq2 <- ensure_requisition_columns(isolate(get_sheet(st, "Requisitions"))); n <- rq2[1, , drop = FALSE]; n[] <- ""
n[["Record ID"]] <- "GULAB-REQ-TEST1"; n[["Status"]] <- "Received"; n[["Quantity"]] <- "1"; n[["Quantity Received"]] <- "1"; n[["Supplier Item #"]] <- "gl 100"; n[["Item Description"]] <- "ERP long name gloves"
n[[".row_id"]] <- max(rq2$.row_id) + 1L; rq2 <- dplyr::bind_rows(rq2, n); isolate(set_sheet(st, "Requisitions", rq2))
inv_now <- list(INV_Consumables = isolate(get_sheet(st, "INV_Consumables")))
mt <- inv_match_for_order(inv_now, "", "", "gl 100"); check("order with no link finds the item by catalog", identical(mt$id, "GULAB-CS-00000001"))
res <- isolate(requisition_stock_in(st, "GULAB-REQ-TEST1", "INV_Consumables", mt$id, "existing", actor = "tester", lot = "LOT-7", expiry = "2027-03-01"))
after <- isolate(get_sheet(st, "INV_Consumables")); row <- after[after[["Item ID"]] == mt$id, ]
check("1 BX x Pack Multiplier 10 = +10 (2 -> 12)", res$added == 10 && row[["Stock Quantity"]] == "12")
check("Lot # and earlier Expiration Date saved, Latest Inventory Date refreshed", row[["Lot #"]] == "LOT-7" && row[["Expiration Date"]] == "2027-03-01" && row[["Latest Inventory Date"]] == format(Sys.Date(), "%Y-%m-%d"))
rq3 <- isolate(get_sheet(st, "Requisitions")); r3 <- rq3[rq3[["Record ID"]] == "GULAB-REQ-TEST1", ]
check("order linked + flagged stocked", r3[["Stock Item ID"]] == mt$id && toupper(r3[["Stocked Flag"]]) == "TRUE")
res2 <- isolate(requisition_stock_in(st, "GULAB-REQ-TEST1", "INV_Consumables", mt$id, "existing", actor = "tester"))
check("second call adds nothing (idempotent)", res2$status == "already" && isolate(get_sheet(st, "INV_Consumables"))[["Stock Quantity"]][1] == "12")
check("the .xlsx holds the stock-in", read_first_sheet_xlsx(file.path(work, FM[["INV_Consumables"]]))[["Stock Quantity"]][1] == "12")
cat("\nALL ", passed, " CHECKS PASSED\n")
