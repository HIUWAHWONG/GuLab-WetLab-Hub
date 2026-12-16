# Cell line record fields (identity, QC, culture, freezing, PDX), QC due dates and the QC line shown in the tank slot dialog.
cell_line_sheet <- "INV_Cell_Lines"                       # Cell Lines workbook (inventory/GULAB_Cell_Lines.xlsx)
cell_line_sheets <- c("INV_Cell_Lines", "INV_PDX_Models")  # both workbooks (PDX: inventory/GULAB_PDX_Models.xlsx)
cell_line_str_months <- 12L
cell_line_myco_months <- 3L
cell_line_new_fields <- data.frame(
  Field = c("Cellosaurus ID", "Cell Type / Tissue", "Disease", "Donor Sex", "Donor Age", "Lot Number", "MTA / Use Restriction",
    "STR Test Date", "STR Result", "Mycoplasma Test Date",
    "Culture Medium", "Serum / Additives", "Growth Mode", "Split Ratio", "Biosafety (BSL)", "Engineered Traits",
    "Freeze Date", "Freeze Passage", "Freeze Medium", "Freeze Batch", "Frozen By",
    "Patient Code", "Mouse Strain", "PDX Passage",
    "Aliases", "Morphology", "Doubling Time", "Subculture Protocol",
    "Clinical Stage", "Tissue Source", "Cell Count / Dose", "Engraftment / Harvest Info", "In Vitro Culture / OP9 Requirement"),
  Group = c(rep("Identity", 7), rep("QC", 3), rep("Culture", 6), rep("Freezing", 5), rep("PDX", 3), "Identity", rep("Culture", 3), rep("PDX", 5)),
  Def = c("Cellosaurus accession or RRID, e.g. CVCL_0045", "Tissue or cell type of origin", "Disease of the donor or model", "Donor sex (if known)", "Donor age (if known)", "Supplier lot number", "Material transfer agreement or use restriction (leave blank if none)",
    "Date of the latest STR profile", "Result of the latest STR profile against the reference", "Date of the latest mycoplasma test (result is in Mycoplasma Result)",
    "Base medium, e.g. RPMI-1640", "Serum and additives, e.g. 10% FBS, 1% Pen/Strep", "Adherent or suspension", "Usual split ratio or seeding density", "Biosafety level of the line", "Engineered traits, e.g. Cas9, luciferase, shRNA",
    "Date the stock was frozen", "Passage number at freezing", "Freezing medium", "Freeze batch label", "Person who froze the stock",
    "De-identified patient or sample code (no names or MRN)", "Mouse strain used for the model", "Passage in mice",
    "Other names or spellings of the line, separated by semicolons", "Cell shape, e.g. epithelial-like, round, fibroblast-like", "Population doubling time, e.g. 24 h", "How to split and feed the line, culture remarks",
    "Clinical stage of the donor sample, e.g. diagnosis, relapse", "Tissue the cells were harvested from, e.g. Spleen, Bone marrow", "Cells injected or frozen, e.g. 10 million", "Engraftment time in the mouse / harvest information, e.g. 16w", "Whether the cells need OP9 feeder cells in vitro, e.g. Requires OP9, No OP9 needed"),
  stringsAsFactors = FALSE)
# Columns that only make sense in one of the two workbooks are not added to the other one.
cell_line_fields_for <- function(sheet) {
  f <- cell_line_new_fields$Field
  pdx_only <- c("Patient Code", "Mouse Strain", "PDX Passage", "Clinical Stage", "Tissue Source", "Cell Count / Dose", "Engraftment / Harvest Info", "In Vitro Culture / OP9 Requirement")
  cell_only <- c("Cellosaurus ID", "Cell Type / Tissue", "Lot Number", "MTA / Use Restriction", "STR Test Date", "STR Result", "Growth Mode", "Split Ratio", "Morphology", "Doubling Time")
  if (identical(sheet, "INV_PDX_Models")) setdiff(f, cell_only) else setdiff(f, pdx_only)
}


cell_line_field_choices <- function(col) {
  switch(col,
    "Donor Sex" = c("", "Female", "Male", "Unknown"),
    "STR Result" = c("", "Match", "Mismatch", "Not tested"),
    "Growth Mode" = c("", "Adherent", "Suspension", "Mixed"),
    "Biosafety (BSL)" = c("", "BSL-1", "BSL-2"),
    "Freeze Passage" = c("", "P0 (Original)", paste0("P", 1:20), "Unknown"),
    "PDX Passage" = c("", "P0", paste0("P", 1:10), "Unknown"),
    "In Vitro Culture / OP9 Requirement" = c("", "Requires OP9", "No OP9 needed", "Unknown"),
    NULL)
}

# First start: add the new columns before History (existing data stays). The original file is backed up first.
cell_line_initialize_data <- function(data_root, backup_root) {
  lock <- file.path(data_root, "system", "Cell_Line_Columns.lock"); dir.create(dirname(lock), recursive = TRUE, showWarnings = FALSE)
  if (!dir.create(lock, showWarnings = FALSE)) return(invisible(FALSE))
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  for (sheet in cell_line_sheets) {
    path <- if (exists("DATA_FILES")) file.path(data_root, DATA_FILES[[sheet]]) else file.path(data_root, "inventory", paste0(sheet, ".xlsx"))
    if (!file.exists(path)) next
    df <- strip_internal_columns(read_first_sheet(path)); add <- setdiff(cell_line_fields_for(sheet), names(df))
    if (length(add)) {
      stamp <- paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", sample.int(999999, 1))
      dir.create(file.path(backup_root, "cell_line_columns", stamp), recursive = TRUE, showWarnings = FALSE)
      file.copy(path, file.path(backup_root, "cell_line_columns", stamp, basename(path)), overwrite = TRUE)
      new <- as.data.frame(stats::setNames(replicate(length(add), rep(NA_character_, nrow(df)), simplify = FALSE), add), check.names = FALSE, stringsAsFactors = FALSE)
      pos <- match("History", names(df)); pos <- if (is.na(pos)) ncol(df) else pos - 1L
      df <- cbind(df[seq_len(pos)], new, df[setdiff(seq_len(ncol(df)), seq_len(pos))], stringsAsFactors = FALSE)
      write_module_file(df, path, sheet)
    }
  }
  fdp <- file.path(data_root, "system", "Inventory_Field_Definitions.xlsx")
  if (file.exists(fdp)) tryCatch({
    fd <- strip_internal_columns(read_first_sheet(fdp))
    if ("Field Name" %in% names(fd)) { ren <- c("Disease Stage" = "Clinical Stage", "Latency / Harvest Time" = "Engraftment / Harvest Info"); hit <- fd[["Field Name"]] %in% names(ren) & !unname(ren[as.character(fd[["Field Name"]])]) %in% fd[["Field Name"]]; if (any(hit)) fd[["Field Name"]][hit] <- unname(ren[as.character(fd[["Field Name"]][hit])]) }
    miss <- !cell_line_new_fields$Field %in% fd[["Field Name"]]
    if (all(c("Field Name", "Definition / Use") %in% names(fd)) && any(miss) && nrow(fd)) {
      mx <- if ("Order" %in% names(fd)) suppressWarnings(max(as.numeric(fd[["Order"]]), na.rm = TRUE)) else 0
      rows <- fd[rep(1L, sum(miss)), , drop = FALSE]; rows[] <- NA_character_; k <- cell_line_new_fields[miss, , drop = FALSE]
      if ("Order" %in% names(rows)) rows[["Order"]] <- as.character(mx + seq_len(nrow(k)))
      rows[["Field Name"]] <- k$Field; rows[["Definition / Use"]] <- paste0(k$Def, " (", k$Group, ")")
      if ("Used In" %in% names(rows)) rows[["Used In"]] <- ifelse(k$Group == "PDX", "PDX Models", "Cell Lines")
      if ("Data Type" %in% names(rows)) rows[["Data Type"]] <- ifelse(grepl("Date", k$Field), "Date", "Text")
      write_module_file(rbind(fd, rows), fdp, "Inventory_Field_Definitions")
    }
  }, error = function(e) NULL)
  invisible(TRUE)
}

# Records of both workbooks (Cell Lines and PDX Models) in one table; NULL when neither can be read.
cell_line_all_records <- function(store) {
  dfs <- lapply(cell_line_sheets, function(s) tryCatch(strip_internal_columns(get_sheet(store, s)), error = function(e) NULL))
  dfs <- Filter(function(d) is.data.frame(d) && "Item ID" %in% names(d), dfs)
  if (!length(dfs)) return(NULL)
  dplyr::bind_rows(lapply(dfs, function(d) { d[] <- lapply(d, as.character); d }))
}

cell_line_due <- function(date, months, today = Sys.Date()) {
  d <- suppressWarnings(as.Date(as.character(date)))
  due <- seq_along(d); out <- rep(as.Date(NA), length(d))
  ok <- !is.na(d); if (any(ok)) out[ok] <- as.Date(vapply(d[ok], function(x) as.character(seq(x, by = paste(months, "months"), length.out = 2)[2]), ""))
  out
}
# One line of QC status for one cell line record (Item ID), used in the tank slot dialog.
cell_line_qc_line <- function(store, item_id, today = Sys.Date()) {
  if (!nzchar(item_id %||% "")) return("")
  df <- cell_line_all_records(store)
  if (is.null(df) || !"Item ID" %in% names(df)) return("")
  r <- df[trimws(as.character(df[["Item ID"]])) == item_id, , drop = FALSE]; if (!nrow(r)) return("")
  r <- r[1, , drop = FALSE]
  one <- function(label, date, months, res) {
    d <- suppressWarnings(as.Date(as.character(date))); res <- trimws(as.character(res %||% "")); res[is.na(res)] <- ""; res <- switch(toupper(res), N = "negative", P = "POSITIVE", res)
    if (is.na(d)) return(paste0(label, ": no date recorded", if (nzchar(res)) paste0(" (", res, ")")))
    due <- cell_line_due(d, months, today)
    paste0(label, ": ", format(d, "%Y-%m-%d"), if (nzchar(res)) paste0(" ", res), if (!is.na(due) && due < today) " - OVERDUE" else "")
  }
  g <- function(n) if (n %in% names(r)) r[[n]][1] else ""
  paste(one("STR", g("STR Test Date"), cell_line_str_months, g("STR Result")), one("Mycoplasma", g("Mycoplasma Test Date"), cell_line_myco_months, g("Mycoplasma Result (P/N)")), sep = "  |  ")
}
# Number of cell line records whose recorded STR / mycoplasma test is past its due date.
cell_line_overdue <- function(store, today = Sys.Date()) {
  df <- tryCatch(get_sheet(store, cell_line_sheet), error = function(e) NULL)
  if (is.null(df) || !nrow(df)) return(list(str = 0L, myco = 0L))
  if ("Xenograft (Y/N)" %in% names(df)) df <- df[toupper(trimws(as.character(df[["Xenograft (Y/N)"]]))) != "Y" | is.na(df[["Xenograft (Y/N)"]]), , drop = FALSE]
  cnt <- function(col, months) { if (!col %in% names(df)) return(0L); due <- cell_line_due(df[[col]], months, today); sum(!is.na(due) & due < today) }
  list(str = cnt("STR Test Date", cell_line_str_months), myco = cnt("Mycoplasma Test Date", cell_line_myco_months))
}
