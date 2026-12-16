# Builds SYNTHETIC tank layouts (tanks/tank_slots.csv) from the Cell Line / PDX catalogs of a TEST data directory.
# Usage: Rscript tools/make_test_tanks.R <data_dir>     (never run against real lab data; refuses if tank_slots.csv exists)
args <- commandArgs(trailingOnly = TRUE); dd <- if (length(args)) args[[1]] else stop("Give the test data directory.")
suppressMessages(library(readxl)); APP_ROOT <- getwd(); DATA_ROOT <- dd
source(file.path("R", "ln2_slots.R"), local = TRUE)
f <- ln2_slots_path(); if (file.exists(f)) stop("tank_slots.csv exists - refusing to overwrite.")
dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
cl <- as.data.frame(read_excel(file.path(dd, "inventory", "INV_Cell_Lines.xlsx")), stringsAsFactors = FALSE)
ids <- cl[["Item ID"]][!is.na(cl[["Item ID"]])]; nm <- cl[["Item Name"]][!is.na(cl[["Item ID"]])]
set.seed(4); rows <- list(); k <- 0L
fill <- function(tank, racks, nbox, per, owner_of) {
  for (r in racks) for (b in seq_len(nbox)) { n <- per(r, b); if (n < 1L) next
    for (s in sample(81L, n)) { k <<- k %% length(ids) + 1L
      rows[[length(rows) + 1L]] <<- data.frame(Tank = tank, Rack = r, Box = as.character(b), Slot = as.character(s), Material = nm[k], Passage = "5", Amount = "1 vial", Source = "", Person = owner_of(r, b), Date = "2026-12-01", `Item ID` = ids[k], Note = "", Original = "", Updated = "", `Updated By` = "admin", check.names = FALSE, stringsAsFactors = FALSE) } } }
fill("LN2-TANK-1", LETTERS[1:7], 13L, function(r, b) if (r == "D") 70L else if (b <= 3L) 20L else 0L, function(r, b) if (b %% 2L) "Admin User" else "Alice Researcher")
fill("LN2-TANK-2", as.character(1:8), 10L, function(r, b) if (b <= 2L) 15L else 0L, function(r, b) "Alice Researcher")
ln2_csv_write(ln2_fill_cols(do.call(rbind, rows)), f); cat("wrote", length(rows), "slots\n")
