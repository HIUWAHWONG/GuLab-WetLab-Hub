# Cell Lines and PDX Models live in two workbooks (inventory/INV_Cell_Lines.xlsx and inventory/INV_PDX_Models.xlsx)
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
    orig_ids <- lapply(hist, function(h) { m <- regmatches(h, gregexpr("(Original|Previous) ID: *GULAB-[A-Z]+-[0-9]{8}", h))[[1]]; sub("^.*: *", "", m) })
    orig_nm <- ifelse(grepl("Original Name: ", hist), trimws(sub(".*Original Name: *([^;]*).*", "\\1", hist)), "")
    for (i in seq_len(nrow(df))) {
      if (!nzchar(id[i])) next
      nms <- unique(cell_pdx_norm(c(nm[i], orig_nm[i]))); nms <- nms[nzchar(nms)]
      names_by_new[[id[i]]] <- nms
      for (o in orig_ids[[i]]) out[[o]] <- c(out[[o]], list(list(new = id[i], names = nms)))   # one old ID can mean several records (old and current numbering)
    }
  }
  list(old = out, names_by_new = names_by_new)
}

cell_pdx_split_initialize_data <- function(data_root, backup_root) {
  paths <- vapply(cell_pdx_sheets, function(s) cell_pdx_path(data_root, s), character(1)); names(paths) <- cell_pdx_sheets
  old_path <- file.path(data_root, "inventory", paste0(cell_pdx_old_sheet, ".xlsx"))
  # files that were created under the earlier names GULAB_Cell_Lines.xlsx / GULAB_PDX_Models.xlsx are copied to the fixed names (the old file stays untouched)
  for (s_ in cell_pdx_sheets) {
    legacy <- file.path(data_root, "inventory", c(INV_Cell_Lines = "GULAB_Cell_Lines.xlsx", INV_PDX_Models = "GULAB_PDX_Models.xlsx")[[s_]])
    if (!file.exists(paths[[s_]]) && file.exists(legacy)) { dir.create(dirname(paths[[s_]]), recursive = TRUE, showWarnings = FALSE); if (file.copy(legacy, paths[[s_]])) message("Copied ", basename(legacy), " to ", basename(paths[[s_]]), ".") }
  }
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
  # 1b. v1.4.45: MXP2 / IAH8R move to PDX, PDX fields are put in their proper columns (runs once, backed up first)
  tryCatch(cell_pdx_rebalance(data_root, backup_root, paths), error = function(e) warning("PDX re-balance was not applied: ", conditionMessage(e), call. = FALSE))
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
    cands <- m$old[[id[i]]]; hit_c <- NULL
    for (cand in cands) if (mat[i] == "" || mat[i] %in% cand$names) { hit_c <- cand; break }
    if (!is.null(hit_c)) { new_id[i] <- hit_c$new; status[i] <- "re-linked"; next }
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

# ---- v1.4.45: 79 Cell Lines / 34 PDXs, misplaced PDX fields moved to their proper columns -----------------------------------------
# Runs once (marker file system/PDX_Rebalance_v1.done) and only after the records were backed up to backups/pdx_rebalance/<time>/.
# Safe to run again: moved records are no longer in Cell Lines, and the marker stops a second pass.
pdx_rebalance_names <- c("MXP2", "IAH8R")
pdx_clinical_stage_re <- "^(diagnosis|dx|relapse|rel|remission|refractory|relapsed|primary|at diagnosis|at relapse)$"
pdx_op9_segment_re <- "^(can |does not |doesn't |do not )?(grow|grows|grown|growth)( directly)?( (with|without|on|in) ?(out )?OP9( cells?)?)$|^(needs?|requires?|no) OP9( needed| required)?$"

# One OP9 text -> a standard value.
pdx_op9_normalize <- function(txt) {
  t <- tolower(trimws(txt))
  ifelse(grepl("without|no op9|not need|does not|doesn't|do not", t), "No OP9 needed", ifelse(grepl("op9", t), "Requires OP9", ""))
}

# Pure function (testable): put misplaced values of a PDX table into Clinical Stage / Engraftment / Harvest Info / In Vitro Culture / OP9 Requirement.
pdx_relocate_fields <- function(df) {
  if (!is.data.frame(df)) return(df)
  ren <- c("Disease Stage" = "Clinical Stage", "Latency / Harvest Time" = "Engraftment / Harvest Info")
  for (o in names(ren)) if (o %in% names(df) && !ren[[o]] %in% names(df)) names(df)[names(df) == o] <- ren[[o]]
  need <- c("Clinical Stage", "Engraftment / Harvest Info", "In Vitro Culture / OP9 Requirement")
  for (n in setdiff(need, names(df))) { df[[n]] <- rep(NA_character_, nrow(df)); if ("History" %in% names(df)) df <- df[, c(setdiff(names(df), c("History", n)), n, "History"), drop = FALSE] }
  blank <- function(x) { x <- trimws(as.character(x)); is.na(x) | !nzchar(x) | toupper(x) == "NA" }
  note <- rep("", nrow(df))
  # Mutation column holding a clinical stage -> Clinical Stage
  if ("Mutation" %in% names(df)) {
    v <- trimws(as.character(df[["Mutation"]])); hit <- !blank(v) & grepl(pdx_clinical_stage_re, tolower(v)) & blank(df[["Clinical Stage"]])
    df[["Clinical Stage"]][hit] <- v[hit]; df[["Mutation"]][hit] <- NA_character_; note[hit] <- paste0(note[hit], "; Moved Mutation -> Clinical Stage")
  }
  # Lot Number holding weeks in the mouse -> Engraftment / Harvest Info
  if ("Lot Number" %in% names(df)) {
    v <- trimws(as.character(df[["Lot Number"]])); hit <- !blank(v) & grepl("^[0-9]+ ?(w|wk|wks|week|weeks)$", tolower(v)) & blank(df[["Engraftment / Harvest Info"]])
    df[["Engraftment / Harvest Info"]][hit] <- v[hit]; df[["Lot Number"]][hit] <- NA_character_; note[hit] <- paste0(note[hit], "; Moved Lot Number -> Engraftment / Harvest Info")
  }
  # OP9 remarks written in Subculture Protocol / Notes -> In Vitro Culture / OP9 Requirement
  for (src in intersect(c("Subculture Protocol", "Notes"), names(df))) for (i in seq_len(nrow(df))) {
    cur <- as.character(df[[src]][i]); if (is.na(cur) || !nzchar(trimws(cur))) next
    sep <- if (grepl(" | ", cur, fixed = TRUE)) " | " else ";"
    parts <- trimws(strsplit(cur, sep, fixed = TRUE)[[1]]); is_op9 <- grepl(pdx_op9_segment_re, parts, ignore.case = TRUE)
    if (!any(is_op9)) next
    val <- pdx_op9_normalize(parts[is_op9][1])
    if (nzchar(val) && blank(df[["In Vitro Culture / OP9 Requirement"]][i])) df[["In Vitro Culture / OP9 Requirement"]][i] <- val
    df[[src]][i] <- if (all(is_op9)) NA_character_ else paste(parts[!is_op9], collapse = if (sep == ";") "; " else sep)
    note[i] <- paste0(note[i], "; Moved OP9 remark from ", src)
  }
  if (any(nzchar(note)) && "History" %in% names(df)) {
    h <- as.character(df[["History"]]); h[is.na(h)] <- ""
    df[["History"]] <- ifelse(nzchar(note), paste0(h, ifelse(nzchar(h), "; ", ""), sub("^; ", "", note)), h)
  }
  df
}

# Pure function (testable): take the named records out of the Cell Line table, append them to the PDX table with new GULAB-PDX- IDs.
pdx_move_records <- function(cl, pdx, names_to_move = pdx_rebalance_names) {
  nm_col <- "Item Name"; hit <- which(cell_pdx_norm(cl[[nm_col]]) %in% cell_pdx_norm(names_to_move))
  if (!length(hit)) return(list(cl = cl, pdx = pdx, moved = data.frame(Name = character(), `Old Item ID` = character(), `New Item ID` = character(), check.names = FALSE, stringsAsFactors = FALSE)))
  ids <- as.character(pdx[["Item ID"]]); ids <- ids[grepl("^GULAB-PDX-[0-9]{8}$", ids)]
  mx <- if (length(ids)) max(as.numeric(sub("^.*-", "", ids))) else 0
  mv <- cl[hit, , drop = FALSE]; old_id <- as.character(mv[["Item ID"]]); new_id <- sprintf("GULAB-PDX-%08d", as.integer(mx) + seq_along(hit))
  mv[["Item ID"]] <- new_id
  h <- if ("History" %in% names(mv)) as.character(mv[["History"]]) else rep("", nrow(mv)); h[is.na(h)] <- ""
  mv[["History"]] <- paste0(h, ifelse(nzchar(h), "; ", ""), "Previous ID: ", old_id, "; Moved from Cell Lines to PDXs (v1.4.45)")
  if ("Notes" %in% names(mv)) { n <- as.character(mv[["Notes"]]); mv[["Notes"]] <- ifelse(is.na(n), NA_character_, { r <- trimws(gsub("Review: Ph\\+ patient-like sample with no PDX evidence; classified Cell Line - verify", "", n)); r <- gsub("^[ |;]+|[ |;]+$", "", r); ifelse(nzchar(r), r, NA_character_) }) }
  if (!"Xenograft (Y/N)" %in% names(mv)) mv[["Xenograft (Y/N)"]] <- NA_character_
  mv[["Xenograft (Y/N)"]] <- "Y"
  for (n in setdiff(names(pdx), names(mv))) mv[[n]] <- rep(NA_character_, nrow(mv))
  mv <- mv[, names(pdx), drop = FALSE]
  mv[] <- lapply(mv, as.character)
  pdx2 <- rbind(pdx[, names(pdx), drop = FALSE], mv); rownames(pdx2) <- NULL
  list(cl = cl[-hit, , drop = FALSE], pdx = pdx2, moved = data.frame(Name = as.character(cl[[nm_col]][hit]), `Old Item ID` = old_id, `New Item ID` = new_id, check.names = FALSE, stringsAsFactors = FALSE))
}

# Workspace_Config: make sure the PDXs category exists, is shown right after Cell Lines and is called "PDXs".
pdx_ensure_category <- function(cfg) {
  if (!all(c("Category Key", "Display Name") %in% names(cfg)) || !nrow(cfg)) return(cfg)
  cfg[] <- lapply(cfg, function(v) { v <- as.character(v); v[is.na(v)] <- ""; v })
  i <- which(cfg[["Category Key"]] == "pdx")
  if (length(i)) { if (cfg[["Display Name"]][i[1]] %in% c("", "PDX Models", "PDX")) cfg[["Display Name"]][i[1]] <- "PDXs"; return(cfg) }
  j <- which(cfg[["Category Key"]] == "cell_lines"); if (!length(j)) return(cfg)
  row <- cfg[j[1], , drop = FALSE]; row[["Category Key"]] <- "pdx"; row[["Display Name"]] <- "PDXs"
  for (n in intersect(c("Default Category"), names(row))) row[[n]] <- "No"
  for (n in intersect(c("Enabled", "Physical Count"), names(row))) row[[n]] <- cfg[[n]][j[1]]
  if ("Display Order" %in% names(cfg)) {
    ord <- suppressWarnings(as.numeric(cfg[["Display Order"]])); o <- ord[j[1]]
    if (is.finite(o)) { bump <- is.finite(ord) & ord > o; cfg[["Display Order"]][bump] <- as.character(ord[bump] + 1); row[["Display Order"]] <- as.character(o + 1) }
  }
  rbind(cfg[seq_len(j[1]), , drop = FALSE], row, cfg[seq_len(nrow(cfg))[seq_len(nrow(cfg)) > j[1]], , drop = FALSE])
}

cell_pdx_rebalance <- function(data_root, backup_root, paths) {
  done <- file.path(data_root, "system", "PDX_Rebalance_v1.done")
  if (file.exists(done)) return(invisible(FALSE))
  cl <- strip_internal_columns(read_first_sheet(paths[["INV_Cell_Lines"]])); pdx <- strip_internal_columns(read_first_sheet(paths[["INV_PDX_Models"]]))
  cl[] <- lapply(cl, as.character); pdx[] <- lapply(pdx, as.character)
  # backup first: nothing is rewritten before every file below has been copied
  stamp <- paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", sample.int(999999, 1)); bdir <- file.path(backup_root, "pdx_rebalance", stamp)
  dir.create(bdir, recursive = TRUE, showWarnings = FALSE)
  keep <- c(paths, file.path(data_root, "system", "ID_Counters.xlsx"), file.path(data_root, "system", "Workspace_Config.xlsx"), file.path(data_root, "system", "Inventory_Field_Definitions.xlsx"), if (exists("ln2_slots_path")) ln2_slots_path())
  keep <- keep[file.exists(keep)]; ok <- file.copy(keep, file.path(bdir, basename(keep)), overwrite = TRUE)
  if (!all(ok)) stop("Backup to ", bdir, " failed; nothing was changed.")
  res <- pdx_move_records(cl, pdx)
  new_pdx <- pdx_relocate_fields(res$pdx)
  write_module_file(res$cl, paths[["INV_Cell_Lines"]], "INV_Cell_Lines")
  write_module_file(new_pdx, paths[["INV_PDX_Models"]], "INV_PDX_Models")
  cfgp <- file.path(data_root, "system", "Workspace_Config.xlsx")
  if (file.exists(cfgp)) tryCatch({ cfg <- strip_internal_columns(read_first_sheet(cfgp)); new_cfg <- pdx_ensure_category(cfg); if (!identical(dim(new_cfg), dim(cfg)) || !identical(as.character(new_cfg[["Display Name"]]), as.character(cfg[["Display Name"]]))) write_module_file(new_cfg, cfgp, "Workspace_Config") },
    error = function(e) warning("Workspace_Config was not updated with the PDXs category: ", conditionMessage(e), call. = FALSE))
  file.create(done)
  message("PDX re-balance: ", nrow(res$cl), " Cell Lines, ", nrow(new_pdx), " PDXs; moved ", nrow(res$moved), " (", paste(res$moved$Name, collapse = ", "), "). Backup: ", bdir)
  invisible(TRUE)
}
