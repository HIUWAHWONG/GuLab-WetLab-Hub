# v1.7.2 logic test: New lab request form (unit price -> total, defaults, Quote PDF storage).
# Usage (app folder):  Rscript tools/V172_TEST.R <data_folder_made_by_make_test_data.R>
suppressMessages({library(shiny); library(bslib); library(DT); library(readxl); library(openxlsx); library(dplyr); library(stringr); library(lubridate)})
args <- commandArgs(trailingOnly = TRUE); src <- if (length(args)) args[[1]] else "data"
work <- file.path(tempdir(), "v172_data"); unlink(work, recursive = TRUE); dir.create(work)
file.copy(list.files(src, full.names = TRUE), work, recursive = TRUE)
Sys.setenv(GULAB_DATA_ROOT = work, GULAB_APP_ROOT = getwd())
passed <- 0L
check <- function(name, expr) { ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE }); if (!ok) stop("FAILED: ", name, call. = FALSE); passed <<- passed + 1L; message("PASS: ", name) }
source("R/site_config.R", local = FALSE, encoding = "UTF-8")
for (f in c("data_store.R", "ui_helpers.R", "auth.R", "module_computers_import.R", "module_computers.R", "module_asset.R", "module_inventory.R", "module_count.R",
            "requisition_phase2.R", "module_stock_link.R", "order_service.R", "comp_table.R", "module_requisitions.R", "module_funding_projects.R", "module_erp_flow.R", "auth_policy.R", "spatial_service.R", "module_reports.R"))
  tryCatch(source_site(file.path("R", f)), error = function(e) stop("could not load ", f, ": ", conditionMessage(e)))
store <- list(data_root = work)
inp <- function(...) list(...)
f <- requisition_collect_request(inp(request_item = "Pipette tips", request_quantity = 10, request_unit = "EA", request_unit_price = 12.5, request_kind = "Goods"))
check("unit price x quantity -> Total Price", identical(f[["Total Price"]], "125"))
check("Price Per UOM keeps unit price", identical(f[["Price Per UOM"]], "12.5"))
f2 <- requisition_collect_request(inp(request_item = "Sequencing service", request_category = "Service Request", request_unit_price = 300))
check("service is 1 EA: total = unit price", identical(f2[["Total Price"]], "300") && identical(f2$Quantity, "1"))
f3 <- requisition_collect_request(inp(request_item = "x"))
check("blank price stays blank", f3[["Total Price"]] == "" && f3[["Price Per UOM"]] == "")
check("negative unit price rejected", inherits(try(requisition_collect_request(inp(request_item = "x", request_unit_price = -1)), silent = TRUE), "try-error"))
cols <- names(ensure_requisition_columns(data.frame(a = 1))); prev <- as.data.frame(as.list(setNames(rep("", length(cols)), cols)), check.names = FALSE, stringsAsFactors = FALSE)
prev[["Quote / Document Link"]] <- "quotes/R1_x.pdf"; prev[["Record ID"]] <- "R1"; prev[["Item Description"]] <- "Old"; prev[["Quantity"]] <- "2"; prev[["Unit of Measure (UOM)"]] <- "EA"; prev[["Item Type"]] <- "Goods"; prev[["Request Type"]] <- "Standard"; prev[["Purchase Channel"]] <- "Buyer to determine"; prev[["Requester"]] <- "a"; prev[["Priority"]] <- "Medium"
fe <- requisition_collect_request(inp(edit_item = "Old", edit_requester = "a", edit_quantity = 2, edit_unit = "EA", edit_kind = "Goods", edit_type = "Standard", edit_channel = "Buyer to determine", edit_category = "Buyer to determine", edit_priority = "Medium"), "edit", prev)
check("edit keeps existing Quote link when no document input", identical(fe[["Quote / Document Link"]], "quotes/R1_x.pdf"))
check("default delivery location", grepl("Room1160 Bench 15-18", requisition_default_delivery(), fixed = TRUE))
check("unit price prefill from Total / Qty", requisition_form_unit_price({r <- prev; r[["Total Price"]] <- "50"; r}) == 25)

pdf <- tempfile(fileext = ".pdf"); writeBin(c(charToRaw("%PDF-1.4\n"), as.raw(1:50)), pdf)
up <- data.frame(name = "Fisher quote.PDF", size = file.size(pdf), type = "application/pdf", datapath = pdf, stringsAsFactors = FALSE)
rel <- req_quote_save(store, up, "REQ-0001", "Pipette tips / 200uL")
check("relative path under quotes/", grepl("^quotes/_pending/REQ-0001_[0-9]{8}_Pipette_tips_200uL\\.pdf$", rel))
check("file stored and resolvable", nzchar(req_quote_file(store, rel)) && file.exists(file.path(work, rel)))
rel2 <- req_quote_save(store, up, "REQ-0001", "Pipette tips / 200uL", rel)
check("replace moves old file to _replaced", rel2 != rel && !file.exists(file.path(work, rel)) && length(list.files(file.path(work, "quotes", "_replaced"))) == 1L)
check("traversal / non-quote paths not served", req_quote_file(store, "quotes/../data.xlsx") == "" && req_quote_file(store, "https://x/y.pdf") == "")
bad <- tempfile(fileext = ".pdf"); writeLines("not a pdf", bad)
check("non-PDF content rejected", inherits(try(req_quote_save(store, transform(up, datapath = bad), "R", "i"), silent = TRUE), "try-error"))
check("wrong extension rejected", inherits(try(req_quote_save(store, transform(up, name = "a.exe"), "R", "i"), silent = TRUE), "try-error"))
html <- as.character(requisition_request_form(function(x) paste0("t-", x), store = NULL))
check("form: details open, new labels, no old labels", grepl("<details class=\"req-form-section\" open", html) && grepl("Unit price (USD)", html, fixed = TRUE) && grepl("Quote PDF (Optional)", html, fixed = TRUE) &&
  grepl("Priority (Optional)", html, fixed = TRUE) && grepl("Physical state (Optional)", html, fixed = TRUE) && !grepl("paste a product link below", html, fixed = TRUE) && !grepl("Total price (USD", html, fixed = TRUE) && !grepl("Quote / supporting", html, fixed = TRUE))
message("ALL ", passed, " PASSED")
