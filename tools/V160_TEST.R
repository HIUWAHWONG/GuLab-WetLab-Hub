# v1.6.0 logic test: supplier columns, lifecycle stamps, lead time, Supplier Lead Time report tables.
# Usage (app folder):  Rscript tools/V160_TEST.R <data_folder_made_by_make_test_data.R>
suppressMessages({library(shiny); library(bslib); library(DT); library(readxl); library(openxlsx); library(dplyr); library(stringr); library(lubridate)})
args <- commandArgs(trailingOnly = TRUE); src <- if (length(args)) args[[1]] else "data"
work <- file.path(tempdir(), "v160_data"); unlink(work, recursive = TRUE); dir.create(work)
file.copy(list.files(src, full.names = TRUE), work, recursive = TRUE)
Sys.setenv(GULAB_DATA_ROOT = work, GULAB_APP_ROOT = getwd())
passed <- 0L
check <- function(name, expr) { ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE }); if (!ok) stop("FAILED: ", name, call. = FALSE); passed <<- passed + 1L; message("PASS: ", name) }
source("R/site_config.R", local = FALSE, encoding = "UTF-8")
for (f in c("data_store.R", "ui_helpers.R", "auth.R", "module_computers_import.R", "module_computers.R", "module_asset.R", "module_inventory.R", "module_count.R",
            "requisition_phase2.R", "module_stock_link.R", "order_service.R", "comp_table.R", "module_requisitions.R", "module_funding_projects.R", "module_erp_flow.R", "auth_policy.R", "spatial_service.R", "module_reports.R"))
  tryCatch(source_site(file.path("R", f)), error = function(e) stop("could not load ", f, ": ", conditionMessage(e)))
tree <- parse("app.R")
for (name in c("DATA_FILES", "asset_definitions")) { found <- Filter(function(x) is.call(x) && identical(x[[1]], as.name("<-")) && identical(x[[2]], as.name(name)), as.list(tree)); eval(found[[1]], globalenv()) }
DATA_ROOT <- work
funding_initialize_registry(work)
store <- create_data_store(work, DATA_FILES, file.path(tempdir(), "v160_backups"))
all_perms <- list(`Manage Requisitions` = TRUE, `View Requisitions` = TRUE, `Manage Inventory` = TRUE, `View Inventory` = TRUE, `Manage Users` = TRUE, `View Funding Projects` = TRUE)
store$access_profile <- function() list(authorized = TRUE, username = "admin", display_name = "Admin", role = "Super_Admin", permissions = all_perms)
shiny::isolate({
  ensure_all_data_loaded(store)
  base <- ensure_requisition_columns(get_sheet(store, "Requisitions"))
  check("four new columns exist on an old workbook", all(c("Supplier ID", "Supplier Name", "PO Dispatched At", "Received At") %in% names(base)))
  check("ensure is idempotent", identical(names(ensure_requisition_columns(base)), names(base)))

  mk <- function(id, status, ...) { r <- base[0, ]; r[1, ] <- ""; r[["Record ID"]] <- id; r$Status <- status; r[["Item Description"]] <- paste("Item", id); r$.row_id <- 1L; extra <- list(...); for (n in names(extra)) r[[n]] <- extra[[n]]; r }
  # 1. same-source Supplier ID / Name from the PO page text
  po <- gulab_erp_parse_po("PO Number\n0000123456\nPO Date\n12/01/2026\nPO Status\nDispatched\nBuyer\nJSMITH\nSupplier ID\n40012\nSupplier Name\nFisher Scientific\nTerms\nNet 30")
  check("PO parse: supplier id + name", identical(po$supplier_id, "40012") && identical(po$supplier, "Fisher Scientific") && identical(po$po, "0000123456"))
  fields <- gulab_erp_sync_fields(list(kind = "po", po = po))
  check("sync fields carry Supplier ID / Name beside PO Number", identical(fields[["Supplier ID"]], "40012") && identical(fields[["Supplier Name"]], "Fisher Scientific") && identical(fields[["Purchase Order(s)"]], "0000123456"))
  ap <- gulab_erp_apply_pos(mk("R-1", "PO(s) Dispatched", `ERP Business Unit` = "COH01", `ERP Requisition ID` = "0000111"), list(`COH01/0000111` = po), "admin")
  check("apply_pos writes Supplier ID / Name", identical(ap$df[["Supplier ID"]][1], "40012") && identical(ap$df[["Supplier Name"]][1], "Fisher Scientific"))

  # 2. Dispatched -> Received stamps, first-time only
  t0 <- as.POSIXct("2026-12-01 09:00:00", tz = "UTC"); t1 <- as.POSIXct("2026-12-06 21:00:00", tz = "UTC")
  old <- mk("R-2", "Approved"); new <- mk("R-2", "PO(s) Dispatched")
  s1 <- requisition_stamp_lifecycle(new, old, now = t0)
  check("entering PO(s) Dispatched stamps PO Dispatched At", identical(s1[["PO Dispatched At"]], "2026-12-01 09:00:00") && !nzchar(s1[["Received At"]]))
  s2 <- requisition_stamp_lifecycle({x <- s1; x$Status <- "Received"; x}, s1, now = t1)
  check("entering Received stamps Received At, keeps dispatch", identical(s2[["Received At"]], "2026-12-06 21:00:00") && identical(s2[["PO Dispatched At"]], "2026-12-01 09:00:00"))
  check("Lead Time (Days) = 5.5", isTRUE(all.equal(requisition_lead_time_days(s2), 5.5)))
  s3 <- requisition_stamp_lifecycle({x <- s2; x$Status <- "PO(s) Dispatched"; x}, s2, now = t1 + 86400)
  s4 <- requisition_stamp_lifecycle({x <- s3; x$Status <- "Received"; x}, s3, now = t1 + 2 * 86400)
  check("re-entering a status never overwrites first stamps", identical(s4[["PO Dispatched At"]], "2026-12-01 09:00:00") && identical(s4[["Received At"]], "2026-12-06 21:00:00"))
  check("PO(s) Completed also stamps Received At", nzchar(requisition_stamp_lifecycle(mk("R-3", "PO(s) Completed"), mk("R-3", "PO(s) Dispatched"), now = t1)[["Received At"]]))
  check("missing dispatch stays blank (no invention)", !nzchar(requisition_stamp_lifecycle(mk("R-4", "Received"), mk("R-4", "Approved"), now = t1)[["PO Dispatched At"]]))

  # 3. through the real save path (store) -> status dropdown style change
  d <- ensure_requisition_columns(get_sheet(store, "Requisitions")); d <- dplyr::bind_rows(d, mk("R-9", "Approved", `Item Description` = "Save path"))
  d$.row_id <- seq_len(nrow(d)); funding_save_requisitions(store, d, check_projects = FALSE)
  d <- ensure_requisition_columns(get_sheet(store, "Requisitions")); d$Status[d[["Record ID"]] == "R-9"] <- "PO(s) Dispatched"; funding_save_requisitions(store, d, check_projects = FALSE)
  d <- ensure_requisition_columns(get_sheet(store, "Requisitions")); d$Status[d[["Record ID"]] == "R-9"] <- "Received"; funding_save_requisitions(store, d, check_projects = FALSE)
  r9 <- ensure_requisition_columns(get_sheet(store, "Requisitions")); r9 <- r9[r9[["Record ID"]] == "R-9", ]
  check("save path stamps both and lead time >= 0", nzchar(r9[["PO Dispatched At"]]) && nzchar(r9[["Received At"]]) && requisition_lead_time_days(r9) >= 0)

  # 4. legacy backfill + report tables
  leg <- dplyr::bind_rows(mk("L-1", "Received", `PO Date` = "2026-11-01", `Received Date` = "2026-11-08", `PO Supplier ID` = "7", `PO Supplier Name` = "Sigma", `Purchase Order(s)` = "P1"),
                          mk("L-2", "PO(s) Completed", `Order Date` = "2026-11-10", `Status Updated At` = "2026-11-13 10:00:00", `PO Supplier ID` = "7", `PO Supplier Name` = "Sigma", `Purchase Order(s)` = "P2"),
                          mk("L-3", "Received", `PO Dispatched At` = "2026-11-02 08:00:00", `Received At` = "2026-11-04 08:00:00", `Supplier ID` = "9", `Supplier Name` = "VWR", `Purchase Order(s)` = "P3"),
                          mk("L-4", "Approved", `Supplier Name` = "VWR"))
  bf <- requisition_lifecycle_backfill(leg)
  check("backfill: supplier from PO Supplier*, dates from legacy fields", identical(bf[["Supplier Name"]][1], "Sigma") && identical(bf[["PO Dispatched At"]][1], "2026-11-01") && identical(bf[["Received At"]][1], "2026-11-08") && identical(bf[["Received At"]][2], "2026-11-13 10:00:00"))
  check("backfill idempotent", identical(requisition_lifecycle_backfill(bf), bf))
  det <- supplier_lead_time_detail(bf, "All time", "")
  check("detail: only completed orders with both stamps", nrow(det) == 3 && all(c("PO Number", "Supplier Name", "Item Description", "PO Dispatched At", "Received At", "Lead Time (Days)") %in% names(det)))
  sm <- supplier_lead_time_summary(det)
  sg <- sm[sm[["Supplier Name"]] == "Sigma", ]
  check("summary: Sigma 2 orders avg 5.2 min 3.4 max 7", sg$Orders == 2 && sg[["Avg Days"]] == 5.2 && sg[["Median Days"]] == 5.2 && sg[["Min Days"]] == 3.4 && sg[["Max Days"]] == 7 && sg[["Last Received"]] == "2026-11-13")
  check("summary: VWR 1 order 2 days", sm[["Orders"]][sm[["Supplier Name"]] == "VWR"] == 1 && sm[["Avg Days"]][sm[["Supplier Name"]] == "VWR"] == 2)
  check("range filter excludes old", nrow(supplier_lead_time_detail(bf, "Last 30 days", "", today = as.Date("2026-12-30"))) == 0 && nrow(supplier_lead_time_detail(bf, "Last 30 days", "", today = as.Date("2026-11-20"))) == 3)
  check("supplier search", nrow(supplier_lead_time_detail(bf, "All time", "vwr")) == 1)
  check("empty input gives empty frames", nrow(supplier_lead_time_summary(supplier_lead_time_detail(bf[0, ], "All time", ""))) == 0)
})
message("V160 logic test passed: ", passed, " checks")
