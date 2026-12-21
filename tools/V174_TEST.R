# v1.7.4 logic test: pending quote PDF filed into the ERP order folder.
# Usage (app folder):  Rscript tools/V174_TEST.R <data_folder_made_by_make_test_data.R>
suppressMessages({library(shiny); library(bslib); library(DT); library(readxl); library(openxlsx); library(dplyr); library(stringr); library(lubridate)})
args <- commandArgs(trailingOnly = TRUE); src <- if (length(args)) args[[1]] else "data"
work <- file.path(tempdir(), "v174_data"); unlink(work, recursive = TRUE); dir.create(work)
file.copy(list.files(src, full.names = TRUE), work, recursive = TRUE)
Sys.setenv(GULAB_DATA_ROOT = work, GULAB_APP_ROOT = getwd())
passed <- 0L
check <- function(name, expr) { ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE }); if (!ok) stop("FAILED: ", name, call. = FALSE); passed <<- passed + 1L; message("PASS: ", name) }
source("R/site_config.R", local = FALSE, encoding = "UTF-8")
for (f in c("data_store.R", "ui_helpers.R", "auth.R", "module_computers_import.R", "module_computers.R", "module_asset.R", "module_inventory.R", "module_count.R",
            "requisition_phase2.R", "module_stock_link.R", "order_service.R", "comp_table.R", "module_requisitions.R", "module_funding_projects.R", "module_erp_flow.R", "auth_policy.R", "spatial_service.R", "module_reports.R"))
  tryCatch(source_site(file.path("R", f)), error = function(e) stop("could not load ", f, ": ", conditionMessage(e)))
root <- file.path(tempdir(), "req_root", "00_Requisitions"); dir.create(root, recursive = TRUE); Sys.setenv(GULAB_REQ_FOLDER_ROOT = root)
store <- list(data_root = work)
pdf <- tempfile(fileext = ".pdf"); writeBin(c(charToRaw("%PDF-1.4\n"), as.raw(1:50)), pdf)
up <- data.frame(name = "q.pdf", size = file.size(pdf), type = "application/pdf", datapath = pdf, stringsAsFactors = FALSE)
rel <- req_quote_save(store, up, "REQ-9", "Antibody")
check("upload goes to quotes/_pending", grepl("^quotes/_pending/REQ-9_", rel) && file.exists(file.path(work, rel)))
cols <- names(ensure_requisition_columns(data.frame(a = 1))); mk <- function(...) { r <- as.data.frame(as.list(setNames(rep("", length(cols)), cols)), check.names = FALSE, stringsAsFactors = FALSE); r[["Record ID"]] <- "REQ-9"; r[["Quote / Document Link"]] <- rel; e <- list(...); for (n in names(e)) r[[n]] <- e[[n]]; r }
r0 <- req_quote_file_one(store, mk())
check("no ERP ID: stays pending (waiting)", r0$status == "waiting" && file.exists(file.path(work, rel)) && identical(r0$row[["Quote / Document Link"]], rel))
row <- mk(`ERP Business Unit` = "COH01", `ERP Requisition ID` = "0000123")
r1 <- req_quote_file_one(store, row)
dest <- file.path(root, "COH010000123", basename(rel))
check("ERP ID linked: folder created, PDF copied, pending removed, path updated", r1$status == "filed" && file.exists(dest) && !file.exists(file.path(work, rel)) &&
  identical(r1$row[["Quote / Document Link"]], paste0("00_Requisitions/COH010000123/", basename(rel))))
check("filed quote resolves for download", identical(normalizePath(req_quote_file(store, r1$row[["Quote / Document Link"]])), normalizePath(dest)))
check("history logged", grepl("filed into the order folder", r1$row[["Status History"]]))
r2 <- req_quote_file_one(store, r1$row)
check("idempotent: second run is a no-op", r2$status == "none" && identical(r2$row, r1$row))
# failure keeps the pending file
rel2 <- req_quote_save(store, up, "REQ-10", "Gel")
blocker <- file.path(root, "COH010000555"); writeLines("x", blocker)   # a file where the folder should be
r3 <- req_quote_file_one(store, mk(`Record ID` = "REQ-10", `Quote / Document Link` = rel2, `ERP Business Unit` = "COH01", `ERP Requisition ID` = "0000555"))
check("failure keeps pending file and link", r3$status == "error" && file.exists(file.path(work, rel2)) && identical(r3$row[["Quote / Document Link"]], rel2))
unlink(blocker)
# bulk
df <- rbind(mk(`Record ID` = "REQ-10", `Quote / Document Link` = rel2, `ERP Business Unit` = "COH01", `ERP Requisition ID` = "0000555"), mk(`Record ID` = "REQ-11", `Quote / Document Link` = req_quote_save(store, up, "REQ-11", "Tips")), r1$row)
b <- req_quote_file_all(store, df)
check("bulk: 1 filed, 1 waiting, filed row untouched", b$filed == 1L && b$waiting == 1L && b$failed == 0L && req_quote_is_filed(b$df[["Quote / Document Link"]][1]) && identical(b$df[3, ], df[3, ]))
b2 <- req_quote_file_all(store, b$df)
check("bulk is idempotent", b2$filed == 0L && b2$waiting == 1L)
# same name already in folder with same size (interrupted earlier run)
rel4 <- req_quote_save(store, up, "REQ-12", "Plate"); d4 <- file.path(root, "COH010000777"); dir.create(d4); file.copy(file.path(work, rel4), file.path(d4, basename(rel4)))
r4 <- req_quote_file_one(store, mk(`Record ID` = "REQ-12", `Quote / Document Link` = rel4, `ERP Business Unit` = "COH01", `ERP Requisition ID` = "0000777"))
check("interrupted earlier copy is reused", r4$status == "filed" && length(list.files(d4)) == 1L && !file.exists(file.path(work, rel4)))
message("ALL ", passed, " PASSED")
