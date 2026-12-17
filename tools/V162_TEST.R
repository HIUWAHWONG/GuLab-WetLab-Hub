# v1.6.2 logic test: PO Inquiry supplier scrape (candidates, URL, merge, sync fields, Supplier / Vendor autofill), keyring-compatible credential saving.
# Usage (app folder):  Rscript tools/V162_TEST.R <data_folder_made_by_make_test_data.R>
suppressMessages({library(shiny); library(bslib); library(DT); library(readxl); library(openxlsx); library(dplyr); library(stringr); library(lubridate)})
args <- commandArgs(trailingOnly = TRUE); src <- if (length(args)) args[[1]] else "data"
work <- file.path(tempdir(), "v162_data"); unlink(work, recursive = TRUE); dir.create(work)
file.copy(list.files(src, full.names = TRUE), work, recursive = TRUE)
Sys.setenv(GULAB_DATA_ROOT = work, GULAB_APP_ROOT = tempdir())
passed <- 0L
check <- function(name, expr) { ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE }); if (!ok) stop("FAILED: ", name, call. = FALSE); passed <<- passed + 1L; message("PASS: ", name) }
source("R/site_config.R", local = FALSE, encoding = "UTF-8")
for (f in c("data_store.R", "ui_helpers.R", "auth.R", "module_computers_import.R", "module_computers.R", "module_asset.R", "module_inventory.R", "module_count.R",
            "requisition_phase2.R", "module_stock_link.R", "order_service.R", "comp_table.R", "module_requisitions.R", "module_funding_projects.R", "module_erp_flow.R", "erp_suppliers.R", "auth_policy.R", "spatial_service.R", "module_reports.R"))
  tryCatch(source_site(file.path("R", f)), error = function(e) stop("could not load ", f, ": ", conditionMessage(e)))
source("R/erp_credentials.R", encoding = "UTF-8")
shiny::isolate({
  PO <- "PO Number\n0000123456\nPO Date\n12/17/2026\nPO Status\nDispatched\nBuyer\nJSMITH\nSupplier ID\n0000008352\nSupplier Name\nUNIVERSITY OF CALIFORNIA LOS ANG (UCLA)\nTerms\nNet 30"
  rec <- function(erp, status, kind = "header", po = NULL) { r <- list(key = paste0(erp, kind), erp = erp, kind = kind, status = status, description = "x", amount = 10); if (!is.null(po)) r$po <- po; r }
  recs <- list(rec("12345/0000111111", "PO(s) Dispatched"), rec("12345/0000222222", "Approved"), rec("12345/0000333333", "Received"),
               rec("12345/0000444444", "Approved", po = list(po = "9", supplier_id = character(), supplier = character())),
               rec("12345/0000555555", "Received", po = list(po = "8", supplier_id = "1", supplier = "VWR")),
               rec("12345/0000111111", "PO(s) Dispatched", kind = "line"))
  stored <- data.frame(`ERP Business Unit` = "12345", `ERP Requisition ID` = "0000333333", `Supplier ID` = "5", `Supplier Name` = "Sigma", check.names = FALSE)
  cand <- gulab_erp_supplier_candidates(recs, stored)
  check("candidates: PO status or PO number, not approved, not already stored/complete, no duplicates", identical(cand, c("12345/0000111111", "12345/0000444444")))
  check("candidates: limit 15 (and a smaller limit)", length(gulab_erp_supplier_candidates(lapply(1:30, function(i) rec(sprintf("12345/%010d", i), "Received")), NULL)) == 15L && length(gulab_erp_supplier_candidates(recs, NULL, 1L)) == 1L)
  u <- gulab_erp_supplier_url("https://erp.example.edu/psc/ERPPRD/EMPLOYEE/ERP/c/PV_MOB_MENU.PV_MOB_855_MNG.GBL?x=1", "12345", "0000111111")
  check("URL: same origin + site, PV_PO_LINE_INQ_FL, BU and REQ", identical(u, "https://erp.example.edu/psc/ERPPRD/EMPLOYEE/ERP/c/PV_MOB_MENU.PV_PO_LINE_INQ_FL.GBL?Page=PV_PO_LINE_INQ_FL&Action=U&BUSINESS_UNIT=12345&REQ_ID=0000111111"))
  check("URL: refuses non-digit ids and non-https", gulab_erp_supplier_url("https://erp.example.edu/psc/X/", "1;", "2") == "" && gulab_erp_supplier_url("http://erp.example.edu/psc/X/", "1", "2") == "")
  seen <- character()
  res <- gulab_erp_sync_suppliers(NULL, recs, df = stored, reader = function(url, key) { seen <<- c(seen, key); if (grepl("0000444444", key)) "Requisition Lines\nLine Number" else PO })
  check("reader called once per candidate order", identical(seen, c("12345/0000111111", "12345/0000444444")))
  check("found 1, unreadable one reported", res$found == 1L && identical(res$failed, "12345/0000444444"))
  m <- res$records
  check("both header and line records of the order get the PO info", all(vapply(m[c(1, 6)], function(r) identical(r$po$supplier_id, "0000008352") && identical(r$po$supplier, "UNIVERSITY OF CALIFORNIA LOS ANG (UCLA)") && identical(r$po$date, "12/17/2026"), logical(1))))
  check("other records untouched", is.null(m[[2]]$po) && identical(m[[5]]$po$supplier, "VWR"))
  f <- gulab_erp_sync_fields(m[[1]])
  check("sync fields: Supplier ID / Name / Vendor / PO Date", identical(f[["Supplier ID"]], "0000008352") && identical(f[["Supplier Name"]], "UNIVERSITY OF CALIFORNIA LOS ANG (UCLA)") && identical(f[["Supplier / Vendor"]], f[["Supplier Name"]]) && identical(f[["PO Date"]], "2026-12-17"))
  check("a failing reader never throws", gulab_erp_sync_suppliers(NULL, recs, reader = function(url, key) stop("boom"))$found == 0L)

  base <- ensure_requisition_columns(get_sheet(create_data_store(work, {t <- parse("app.R"); e <- new.env(); eval(Filter(function(x) is.call(x) && identical(x[[2]], as.name("DATA_FILES")), as.list(t))[[1]], e); e$DATA_FILES}, file.path(tempdir(), "bk")), "Requisitions"))
  mk <- function(id, vendor) { r <- base[0, ]; r[1, ] <- ""; r[["Record ID"]] <- id; r$Status <- "PO(s) Dispatched"; r[["ERP Business Unit"]] <- "12345"; r[["ERP Requisition ID"]] <- "0000111111"; r[["Supplier / Vendor"]] <- vendor; r$.row_id <- 1L; r }
  found <- list(`12345/0000111111` = gulab_erp_parse_po(PO))
  a <- gulab_erp_apply_pos(mk("A", ""), found, "admin")$df
  check("autofill: blank Supplier / Vendor gets the Supplier Name", identical(a[["Supplier / Vendor"]][1], "UNIVERSITY OF CALIFORNIA LOS ANG (UCLA)") && identical(a[["Supplier ID"]][1], "0000008352"))
  b <- gulab_erp_apply_pos(mk("B", "Fisher Scientific"), found, "admin")$df
  check("autofill: an existing Supplier / Vendor is never overwritten there", identical(b[["Supplier / Vendor"]][1], "Fisher Scientific") && identical(b[["Supplier Name"]][1], "UNIVERSITY OF CALIFORNIA LOS ANG (UCLA)"))
  check("supplier read does not touch Original * snapshot fields", !any(grepl("^Original", names(f))))

  # ---- v1.6.3: @@LINE rows (forms A / B), PO Date priority for PO Dispatched At ----
  txtB <- paste0("Request Line\nSupplier Name\n@@LINE\t", '{"line":"1","po":"3000111111","date":"12/10/2026","supplier_id":"0000011111","supplier":"MSE SUPPLIES LLC"}',
                 "\n@@LINE\t", '{"line":"2","po":"3000222222","date":"12/12/2026","supplier_id":"","supplier":"FISHER SCIENTIFIC CO"}')
  pl <- gulab_erp_parse_po_lines(txtB)
  check("parse lines: per-line PO / date / supplier kept as distinct values", identical(pl$po, c("3000111111", "3000222222")) && identical(pl$supplier, c("MSE SUPPLIES LLC", "FISHER SCIENTIFIC CO")) && identical(pl$supplier_id, "0000011111") && length(pl$lines) == 2L)
  check("parse lines: text without @@LINE falls back to the plain parser", identical(gulab_erp_parse_po_lines(PO)$supplier_id, "0000008352"))
  rb <- gulab_erp_sync_suppliers(NULL, recs[1], reader = function(url, key) txtB)
  check("sync: a supplier name without Supplier ID (form B list only) still counts as found", rb$found == 1L && identical(rb$records[[1]]$po$supplier, c("MSE SUPPLIES LLC", "FISHER SCIENTIFIC CO")))
  st <- function(df, old = NULL) requisition_stamp_lifecycle(df, old, now = as.POSIXct("2026-12-18 09:30:00", tz = "UTC"))[["PO Dispatched At"]]
  mk2 <- function(status, podate, stamp) data.frame(`Record ID` = "R1", Status = status, `PO Date` = podate, `PO Dispatched At` = stamp, `Received At` = "", check.names = FALSE, stringsAsFactors = FALSE)
  old0 <- mk2("Approved", "", "")
  check("stamp: first Dispatched uses the scraped PO Date", identical(st(mk2("PO(s) Dispatched", "2026-12-10", ""), old0), "2026-12-10"))
  check("stamp: no PO Date -> first-Dispatched time as before", identical(st(mk2("PO(s) Dispatched", "", ""), old0), "2026-12-18 09:30:00"))
  check("stamp: PO Date replaces an earlier 'now' fallback stamp (has a time)", identical(st(mk2("PO(s) Dispatched", "2026-12-10", "2026-12-17 22:00:00"), mk2("PO(s) Dispatched", "", "2026-12-17 22:00:00")), "2026-12-10"))
  check("stamp: a date-only (hand-entered or PO Date) stamp is kept", identical(st(mk2("PO(s) Dispatched", "2026-12-10", "2026-12-11"), mk2("PO(s) Dispatched", "", "2026-12-11")), "2026-12-11"))
  check("stamp: not-yet-dispatched orders are not stamped from PO Date", identical(st(mk2("PO(s) Created", "2026-12-10", ""), old0), ""))
  check("stamp: replacement is idempotent", identical(st(mk2("Received", "2026-12-10", "2026-12-10")), "2026-12-10"))
})

# credentials: the vault and the keyring mirror (stubbed) stay in step; sodium is not required when keyring works
Sys.setenv(GULAB_APP_ROOT = file.path(tempdir(), "credroot")); dir.create(Sys.getenv("GULAB_APP_ROOT"))
kr <- new.env(); kr$set <- NULL; kr$deleted <- character()
erp_cred_keyring_ok <- function() TRUE
erp_cred_keyring_save <- function(user, pass) { kr$set <- c(user, pass); TRUE }
erp_cred_is_windows <- function() FALSE
check("save writes the vault and mirrors to keyring", { erp_cred_save("lab.robot", "pw-123"); x <- erp_cred_load(); identical(x$user, "lab.robot") && identical(x$pass, "pw-123") && identical(kr$set, c("lab.robot", "pw-123")) })
unlink(c(erp_cred_file(), erp_cred_keyfile()))
real_sodium <- requireNamespace
requireNamespace <- function(package, ...) if (identical(package, "sodium")) FALSE else real_sodium(package, ...)
check("no sodium: save still succeeds through keyring, no half-written vault", { kr$set <- NULL; erp_cred_save("lab.robot", "pw-9"); identical(kr$set, c("lab.robot", "pw-9")) && !file.exists(erp_cred_file()) })
erp_cred_keyring_save <- function(user, pass) FALSE
check("no sodium and no keyring: save fails with a clear message", inherits(tryCatch(erp_cred_save("u", "p"), error = function(e) e), "error"))
message("V162 logic test passed: ", passed, " checks")
# v1.6.5: PO Number known locally + empty Supplier ID / Vendor is queued whatever the status; select keeps such rows
shiny::isolate({
  mk <- function(erp, st, po, sid, ven) list(erp = erp, kind = "header", status = st, key = erp)
  loc <- data.frame(`Record ID` = c("R1", "R2", "R3"), Status = c("PO(s) Created", "Received", "Received"), `ERP Business Unit` = "30000", `ERP Requisition ID` = c("9300317816", "9300317817", "9300317818"),
                    `Purchase Order(s)` = c("3000342474", "3000342475", "3000342476"), `Supplier ID` = c("", "0000001", "0000002"), `Supplier / Vendor` = c("", "", "VWR"), check.names = FALSE)
  rs <- lapply(c("30000/9300317816", "30000/9300317817", "30000/9300317818"), function(e) list(erp = e, kind = "header", status = "PO(s) Created", key = e))
  check("v165: PO + empty Supplier ID / Vendor queued regardless of status; complete one skipped", identical(gulab_erp_supplier_candidates(rs, loc), c("30000/9300317816", "30000/9300317817")))
  rs2 <- lapply(c("30000/9300317816", "30000/9300317818"), function(e) list(erp = e, kind = "header", status = "Closed", key = e))
  sel <- gulab_erp_flow_select(rs2, loc, "active")
  check("v165: scope-active select keeps PO order with empty supplier", length(sel) == 1L && sel[[1]]$erp == "30000/9300317816")
})
