# Cell Lines and PDX Models live in two workbooks (inventory/GULAB_Cell_Lines.xlsx and inventory/GULAB_PDX_Models.xlsx)
# instead of the old shared INV_Cell_Lines_and_PDXs.xlsx. Everything here runs once at start-up, before the data store is opened:
#  1. if a new workbook is missing but the old shared one exists, the old one is split by the Xenograft flag (IDs unchanged);
#  2. the ID counters get a row for each new workbook;
#  3. tank slots that still carry an old Item ID are re-pointed to the renumbered record (found through "Original ID: ..." in the History column).
# The old shared workbook is never changed or deleted.

cell_pdx_sheets <- c("INV_Cell_Lines", "INV_PDX_Models")
cell_pdx_old_sheet <- "INV_Cell_Lines_and_PDXs"

cell_pdx_path <- function(data_root, sheet) file.path(data_root, if (exists("DATA_FILES")) DATA_FILES[[sheet]] else file.path("inventory", paste0(sheet, ".xlsx")))

# Split one table of the old shared sheet with the same rule the app used before (Xenograft flag).
cell_pdx_split_df <- function(df) list(INV_Cell_Lines = filter_cell_pdx(df, "cell"), INV_PDX_Models = filter_cell_pdx(df, "pdx"))

cell_pdx_norm <- function(x) gsub("[^a-z0-9]", "", tolower(as.character(x)))

# old Item ID -> list(new = new Item ID, names = normalised names the record has had), read from History ("Original ID: ...").
cell_pdx_old_id_map <- function(tables) {
  out <- list(); names_by_new <- list()
  for (df in tables) {
    if (is.null(df) || !nrow(df) || !all(c("Item ID", "Item Name") %in% names(df))) next
    id <- trimws(as.character(df[["Item ID"]])); nm <- as.character(df[["Item Name"]])
    hist <- if ("History" %in% names(df)) as.character(df[["History"]]) else rep("", nrow(df)); hist[is.na(hist)] <- ""
    orig_id <- ifelse(grepl("Original ID: *GULAB-[A-Z]+-[0-9]{8}", hist), sub(".*Original ID: *(GULAB-[A-Z]+-[0-9]{8}).*", "\\1", hist), "")
    orig_nm <- ifelse(grepl("Original Name: ", hist), trimws(sub(".*Original Name: *([^;]*).*", "\\1", hist)), "")
    for (i in seq_len(nrow(df))) {
      if (!nzchar(id[i])) next
      nms <- unique(cell_pdx_norm(c(nm[i], orig_nm[i]))); nms <- nms[nzchar(nms)]
      names_by_new[[id[i]]] <- nms
      if (nzchar(orig_id[i])) out[[orig_id[i]]] <- list(new = id[i], names = nms)
    }
  }
  list(old = out, names_by_new = names_by_new)
}

cell_pdx_split_initialize_data <- function(data_root, backup_root) {
  paths <- vapply(cell_pdx_sheets, function(s) cell_pdx_path(data_root, s), character(1)); names(paths) <- cell_pdx_sheets
  old_path <- file.path(data_root, "inventory", paste0(cell_pdx_old_sheet, ".xlsx"))
  lock <- file.path(data_root, "system", "Cell_PDX_Split.lock"); dir.create(dirname(lock), recursive = TRUE, showWarnings = FALSE)
  if (!dir.create(lock, showWarnings = FALSE)) return(invisible(FALSE))
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  # 1. split the old shared workbook when a new one is missing
  if (any(!file.exists(paths)) && file.exists(old_path)) {
    parts <- cell_pdx_split_df(read_first_sheet(old_path))
    for (s in cell_pdx_sheets) if (!file.exists(paths[[s]])) {
      dir.create(dirname(paths[[s]]), recursive = TRUE, showWarnings = FALSE)
      write_module_file(strip_internal_columns(parts[[s]]), paths[[s]], s)
      message("Created ", basename(paths[[s]]), " from ", basename(old_path), " (", nrow(parts[[s]]), " records).")
    }
  }
  if (any(!file.exists(paths))) return(invisible(FALSE))
  tables <- lapply(paths, function(p) strip_internal_columns(read_first_sheet(p)))
  # 2. ID counters
  cp <- file.path(data_root, "system", "ID_Counters.xlsx")
  if (file.exists(cp)) tryCatch({
    cn <- strip_internal_columns(read_first_sheet(cp)); changed <- FALSE
    if (all(c("Data Module", "Prefix", "Last Number") %in% names(cn)) && nrow(cn)) {
      cn[] <- lapply(cn, function(v) { v <- as.character(v); v[is.na(v)] <- ""; v })
      for (s in cell_pdx_sheets) {
        prefix <- if (identical(s, "INV_PDX_Models")) "PDX" else "CL"
        ids <- if ("Item ID" %in% names(tables[[s]])) as.character(tables[[s]][["Item ID"]]) else character()
        ids <- ids[grepl(paste0("^GULAB-", prefix, "-[0-9]{8}$"), ids)]
        mx <- if (length(ids)) max(as.numeric(sub("^.*-", "", ids))) else 0
        i <- which(cn[["Data Module"]] == s)
        if (!length(i)) {
          tpl <- which(cn[["Data Module"]] == cell_pdx_old_sheet); tpl <- if (length(tpl)) tpl[1] else 1L
          cn <- rbind(cn, cn[tpl, , drop = FALSE]); i <- nrow(cn)
          cn[["Data Module"]][i] <- s; cn[["Prefix"]][i] <- prefix; cn[["Last Number"]][i] <- as.character(mx); changed <- TRUE
        } else { i <- i[1]; cur <- suppressWarnings(as.numeric(cn[["Last Number"]][i])); if (!is.finite(cur) || cur < mx) { cn[["Last Number"]][i] <- as.character(mx); changed <- TRUE } }
        if ("Next ID Preview" %in% names(cn)) { want <- sprintf("GULAB-%s-%08d", prefix, as.integer(as.numeric(cn[["Last Number"]][i])) + 1L); if (!identical(cn[["Next ID Preview"]][i], want)) { cn[["Next ID Preview"]][i] <- want; changed <- TRUE } }
      }
    }
    if (changed) {
      stamp <- paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", sample.int(999999, 1))
      dir.create(file.path(backup_root, "cell_pdx_split", stamp), recursive = TRUE, showWarnings = FALSE)
      file.copy(cp, file.path(backup_root, "cell_pdx_split", stamp, "ID_Counters.xlsx"), overwrite = TRUE)
      write_module_file(cn, cp, "ID_Counters")
    }
  }, error = function(e) warning("ID counters for Cell Lines / PDX Models were not updated: ", conditionMessage(e), call. = FALSE))
  # 3. tank slots
  tryCatch(cell_pdx_remap_slots(tables, backup_root), error = function(e) warning("Tank slots were not re-linked to the renumbered records: ", conditionMessage(e), call. = FALSE))
  invisible(TRUE)
}

# Decide what each slot's Item ID should be. Pure function (no file access) so it can be tested: returns the new slot table plus a report.
cell_pdx_remap_table <- function(slots, tables) {
  m <- cell_pdx_old_id_map(tables); report <- NULL
  id <- trimws(as.character(slots[["Item ID"]])); id[is.na(id)] <- ""
  mat <- cell_pdx_norm(slots[["Material"]])
  rows <- which(grepl("^GULAB-(CL|PDX)-[0-9]{8}$", id))
  new_id <- id; status <- rep("", length(id))
  for (i in rows) {
    cur <- m$names_by_new[[id[i]]]
    if (!is.null(cur) && (mat[i] == "" || mat[i] %in% cur)) next                    # already points at the right record
    cand <- m$old[[id[i]]]
    if (!is.null(cand) && (mat[i] == "" || mat[i] %in% cand$names)) { new_id[i] <- cand$new; status[i] <- "re-linked"; next }
    status[i] <- "NOT changed - name does not match; check by hand"
  }
  hit <- which(nzchar(status))
  if (length(hit)) report <- data.frame(Tank = slots$Tank[hit], Rack = slots$Rack[hit], Box = slots$Box[hit], Slot = slots$Slot[hit], Material = slots$Material[hit],
    `Old Item ID` = id[hit], `New Item ID` = ifelse(status[hit] == "re-linked", new_id[hit], id[hit]), Result = status[hit], check.names = FALSE, stringsAsFactors = FALSE)
  slots[["Item ID"]] <- ifelse(status == "re-linked", new_id, slots[["Item ID"]])
  list(slots = slots, report = report)
}

cell_pdx_remap_slots <- function(tables, backup_root) {
  f <- ln2_slots_path(); if (!file.exists(f)) return(invisible(0L))
  res <- cell_pdx_remap_table(ln2_slots_read(), tables)
  if (is.null(res$report)) return(invisible(0L))
  n_changed <- sum(res$report$Result == "re-linked"); stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  dir.create(file.path(backup_root, "cell_pdx_split", stamp), recursive = TRUE, showWarnings = FALSE)
  file.copy(f, file.path(backup_root, "cell_pdx_split", stamp, "tank_slots.csv"), overwrite = TRUE)
  utils::write.csv(res$report, file.path(dirname(f), paste0("slot_relink_report_", stamp, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  if (n_changed) ln2_slots_edit(function(d) cell_pdx_remap_table(d, tables)$slots)
  message("Tank slots: ", n_changed, " re-linked to renumbered records; ", sum(res$report$Result != "re-linked"), " left for manual check (see tanks/slot_relink_report_", stamp, ".csv).")
  invisible(n_changed)
}
