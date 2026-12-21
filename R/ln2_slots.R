# Liquid nitrogen tank box maps: every box holds 81 slots (9 x 9). One row per occupied slot.
# Position = Rack + Box + Slot. Files live in <data>/tanks/ (tank_slots.csv, tank_boxes.csv).
ln2_slot_cols <- c("Tank", "Rack", "Box", "Slot", "Material", "Passage", "Amount", "Source", "Person", "Date", "Item ID", "Note", "Original", "Updated", "Updated By", "Freeze Medium", "Cell Number", "Batch", "Myco Tested", "Legacy Status")
ln2_fill_cols <- function(rows) { for (k in setdiff(ln2_slot_cols, names(rows))) rows[[k]] <- rep("", nrow(rows)); rows }
ln2_box_cols <- c("Tank", "Rack", "Box", "Note", "Updated", "Owner")
ln2_slots_path <- function() file.path(DATA_ROOT, "tanks", "tank_slots.csv")
ln2_boxes_path <- function() file.path(DATA_ROOT, "tanks", "tank_boxes.csv")
ln2_csv_read <- function(f, cols) {
  d <- if (file.exists(f) && file.info(f)$size > 0) tryCatch(utils::read.csv(f, colClasses = "character", check.names = FALSE, fileEncoding = "UTF-8", na.strings = character()), error = function(e) NULL) else NULL
  if (is.null(d)) d <- as.data.frame(stats::setNames(replicate(length(cols), character(), simplify = FALSE), cols), check.names = FALSE)
  for (k in setdiff(cols, names(d))) d[[k]] <- rep("", nrow(d))
  d[, cols, drop = FALSE]
}
ln2_slots_read <- function(tank = NULL) { d <- ln2_csv_read(ln2_slots_path(), ln2_slot_cols); if (!is.null(tank)) d <- d[d$Tank == tank, , drop = FALSE]; d }
ln2_boxes_read <- function(tank = NULL) { d <- ln2_csv_read(ln2_boxes_path(), ln2_box_cols); if (!is.null(tank)) d <- d[d$Tank == tank, , drop = FALSE]; d }
ln2_file_locked <- function(f, fn) {
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); lock <- paste0(f, ".lock"); got <- FALSE
  for (i in 1:50) { if (dir.create(lock, showWarnings = FALSE)) { got <- TRUE; break }; Sys.sleep(0.1) }
  if (!got) stop("The tank layout is busy. Try again in a moment.")
  on.exit(unlink(lock, recursive = TRUE), add = TRUE); fn()
}
ln2_csv_write <- function(d, f) { tmp <- paste0(f, ".tmp"); utils::write.csv(d, tmp, row.names = FALSE, fileEncoding = "UTF-8"); file.copy(tmp, f, overwrite = TRUE); unlink(tmp) }
# Change the slot file under a lock: fn(d) returns the new data frame.
ln2_slots_edit <- function(fn) ln2_file_locked(ln2_slots_path(), function() { d <- ln2_slots_read(); d2 <- fn(d); ln2_csv_write(d2[, ln2_slot_cols, drop = FALSE], ln2_slots_path()); invisible(d2) })
ln2_boxes_edit <- function(fn) ln2_file_locked(ln2_boxes_path(), function() { d <- ln2_boxes_read(); d2 <- fn(d); ln2_csv_write(d2[, ln2_box_cols, drop = FALSE], ln2_boxes_path()); invisible(d2) })
# First start after the update: copy the layout shipped with the app (never overwrites an existing file).
ln2_slots_seed <- function() {
  src <- file.path(APP_ROOT, "docs", "tank_seed"); dir.create(file.path(DATA_ROOT, "tanks"), recursive = TRUE, showWarnings = FALSE)
  n <- 0L
  if (!file.exists(ln2_slots_path()) && file.exists(file.path(src, "tank_slots.csv"))) { n <- n + file.copy(file.path(src, "tank_slots.csv"), ln2_slots_path()) }
  if (!file.exists(ln2_boxes_path()) && file.exists(file.path(src, "tank_boxes.csv"))) { n <- n + file.copy(file.path(src, "tank_boxes.csv"), ln2_boxes_path()) }
  invisible(n)
}
ln2_slot_key <- function(d) paste(d$Tank, d$Rack, d$Box, d$Slot, sep = "|")
# Slots are stored as 1-81 (row by row) but shown as A1-I9: the letter is the row, the number the column (slot 1 = A1, slot 9 = A9, slot 10 = B1).
ln2_slot_name <- function(n) { n <- suppressWarnings(as.integer(n)); ok <- !is.na(n) & n >= 1L & n <= 81L; out <- as.character(n); out[ok] <- paste0(LETTERS[(n[ok] - 1L) %/% 9L + 1L], (n[ok] - 1L) %% 9L + 1L); out[is.na(n)] <- ""; out }
ln2_slot_num <- function(x) {   # "B3", "b3" or the old number "12" -> 12; anything else -> NA
  x <- toupper(trimws(as.character(x))); out <- suppressWarnings(as.integer(x)); m <- grepl("^[A-I][1-9]$", x)
  out[m] <- (match(substr(x[m], 1, 1), LETTERS) - 1L) * 9L + as.integer(substr(x[m], 2, 2)); out[!is.na(out) & (out < 1L | out > 81L)] <- NA_integer_; out }
ln2_slot_show <- function(x) { x <- as.character(x); n <- ln2_slot_num(x); ifelse(is.na(n), x, ln2_slot_name(n)) }
ln2_slot_label <- function(rack, box, slot) paste0("Rack ", rack, ", Box ", box, ", Slot ", ln2_slot_show(slot))
# Default boxes per rack: Tank 1 = 13 in every rack; Tank 2 = as in the layout file (rack 6: 11, rack 8: 12, others 10).
ln2_default_boxes <- function(tank, racks) {
  if (identical(tank, "LN2-TANK-2")) { b <- c(10L, 10L, 10L, 10L, 10L, 11L, 10L, 12L); c(b, rep(10L, max(0L, racks - length(b))))[seq_len(racks)] } else rep(13L, racks)
}
ln2_boxes_for <- function(cfg, rack_labels, rack) { b <- as.integer(unlist(cfg$boxes)); i <- match(rack, rack_labels); if (is.na(i) || !length(b)) return(if (length(b)) b[1] else 13L); b[min(i, length(b))] }
# Short, colour-stable class for a material name (same material = same colour on the map)
ln2_hue <- function(x) { x <- tolower(gsub("[^a-z0-9]", "", tolower(as.character(x)))); vapply(x, function(s) { v <- utf8ToInt(s); if (!length(v)) 0L else as.integer(sum(v * seq_along(v)) %% 360L) }, integer(1)) }

# ---- v1.6.14 undo support -------------------------------------------------------------------------------------------
# tanks/tank_undo.csv remembers, per Usage ID, the slot rows a take-out / put-in removed or added (JSON), so any row of
# Recent activity can be undone later. tank_slots.csv and the Usage ledger formats are unchanged.
ln2_undo_cols <- c("Usage ID", "Tank", "Added", "Removed", "Saved")
ln2_undo_path <- function() file.path(DATA_ROOT, "tanks", "tank_undo.csv")
ln2_undo_read <- function() ln2_csv_read(ln2_undo_path(), ln2_undo_cols)
ln2_undo_rows_json <- function(d) if (is.null(d) || !nrow(d)) "" else as.character(jsonlite::toJSON(ln2_fill_cols(d)[, ln2_slot_cols, drop = FALSE], dataframe = "rows", auto_unbox = TRUE))
ln2_undo_rows_parse <- function(x) { x <- as.character(x); if (!length(x) || !nzchar(x[1])) return(NULL); d <- jsonlite::fromJSON(x[1], simplifyDataFrame = TRUE); if (!is.data.frame(d) || !nrow(d)) return(NULL); d[] <- lapply(d, as.character); ln2_fill_cols(d)[, ln2_slot_cols, drop = FALSE] }
ln2_undo_save <- function(usage_id, tank, added = NULL, removed = NULL) {
  if (!nzchar(usage_id) || ((is.null(added) || !nrow(added)) && (is.null(removed) || !nrow(removed)))) return(invisible(FALSE))
  ln2_file_locked(ln2_undo_path(), function() { d <- ln2_undo_read(); d <- d[d[["Usage ID"]] != usage_id, , drop = FALSE]
    d <- rbind(d, data.frame(`Usage ID` = usage_id, Tank = tank, Added = ln2_undo_rows_json(added), Removed = ln2_undo_rows_json(removed), Saved = format(Sys.time(), "%Y-%m-%d %H:%M"), check.names = FALSE, stringsAsFactors = FALSE))
    ln2_csv_write(d[, ln2_undo_cols, drop = FALSE], ln2_undo_path()) }); invisible(TRUE)
}
ln2_undo_has <- function(usage_ids) as.character(usage_ids) %in% ln2_undo_read()[["Usage ID"]]
# Put the slot file back the way it was before ledger entry `usage_id`. Refuses (error, nothing written) when the slots changed since.
# Returns the Item IDs whose stock must be re-synced, or NULL when nothing was recorded for the entry (stock-only undo).
ln2_undo_slots <- function(usage_id, backup_root = file.path(DATA_ROOT, "backups")) {
  u <- ln2_undo_read(); u <- u[u[["Usage ID"]] == usage_id, , drop = FALSE]; if (!nrow(u)) return(NULL)
  added <- ln2_undo_rows_parse(u$Added[1]); removed <- ln2_undo_rows_parse(u$Removed[1])
  ln2_slots_edit(function(d) {
    kd <- ln2_slot_key(d)
    if (!is.null(added)) { ka <- ln2_slot_key(added); m <- match(ka, kd)
      if (anyNA(m)) stop("Cannot undo: a slot this entry filled (", paste(ln2_slot_label(added$Rack, added$Box, added$Slot)[is.na(m)], collapse = "; "), ") has been emptied or moved since.")
      if (any(trimws(d$Material[m]) != trimws(added$Material) | trimws(d[["Item ID"]][m]) != trimws(added[["Item ID"]]))) stop("Cannot undo: a slot this entry filled has been changed since.") }
    if (!is.null(removed)) { kr <- ln2_slot_key(removed); kd_rest <- if (!is.null(added)) kd[!(kd %in% ln2_slot_key(added))] else kd   # a move/swap may re-use its own old keys
      if (any(kr %in% kd_rest)) stop("Cannot undo: a slot this entry emptied (", paste(ln2_slot_label(removed$Rack, removed$Box, removed$Slot)[kr %in% kd_rest], collapse = "; "), ") has been filled again since.") }
    if (file.exists(ln2_slots_path())) { dir.create(file.path(backup_root, "ln2_undo"), recursive = TRUE, showWarnings = FALSE); file.copy(ln2_slots_path(), file.path(backup_root, "ln2_undo", paste0("tank_slots_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")), overwrite = TRUE) }
    if (!is.null(added)) d <- d[!(kd %in% ln2_slot_key(added)), , drop = FALSE]
    if (!is.null(removed)) d <- rbind(d, removed)
    d })
  unique(c(added[["Item ID"]], removed[["Item ID"]]))
}

# ---- Fallback undo for legacy Take Out entries that have no row in tanks/tank_undo.csv ----
# Rebuild the emptied slot from the ledger row alone. Returns a one-row slot data frame, or NULL when the Position text is not parseable.
ln2_undo_parse_legacy <- function(usage_row, tank) {
  pos <- as.character(usage_row[["Position"]][1] %||% "")
  g <- function(re) { m <- regmatches(pos, regexec(re, pos)); if (length(m[[1]]) > 1L) trimws(m[[1]][2]) else "" }
  rack <- g("Rack ([^,]+)"); box <- g("Box ([^,]+)"); slot <- ln2_slot_num(g("Slots? ([A-Ia-i]?[0-9]+)"))
  if (!nzchar(rack) || !nzchar(box) || is.na(slot)) return(NULL)
  f <- function(k) { v <- as.character(usage_row[[k]][1] %||% ""); if (is.na(v)) "" else v }
  ln2_fill_cols(data.frame(Tank = tank, Rack = rack, Box = box, Slot = as.character(slot), Material = f("Item Name"), Person = f("User"),
    Date = f("Usage Date"), `Item ID` = f("Item ID"), Note = f("Purpose"), check.names = FALSE, stringsAsFactors = FALSE))
}

# TRUE only for a Take Out whose slot is parseable and currently empty.
ln2_undo_can_fallback <- function(usage_row, tank, occupied_keys = NULL) {
  if (is.null(usage_row) || !nrow(usage_row) || !identical(as.character(usage_row[["Entry Type"]][1]), "Tank Take Out")) return(FALSE)
  row <- ln2_undo_parse_legacy(usage_row, tank); if (is.null(row)) return(FALSE)
  if (is.null(occupied_keys)) occupied_keys <- ln2_slot_key(ln2_slots_read(tank))
  !(ln2_slot_key(row) %in% occupied_keys)
}

# Put the legacy take-out vial back. Re-checks inside the lock, backs up tank_slots.csv, returns the non-empty Item ID (for stock re-sync).
ln2_undo_fallback_slots <- function(usage_row, tank, backup_root = file.path(DATA_ROOT, "backups")) {
  row <- ln2_undo_parse_legacy(usage_row, tank); if (is.null(row)) stop("Cannot undo: the slot of this older entry could not be read.")
  ln2_slots_edit(function(d) {
    if (ln2_slot_key(row) %in% ln2_slot_key(d)) stop("Cannot undo: the slot this entry emptied (", ln2_slot_label(row$Rack, row$Box, row$Slot), ") has been filled again since.")
    if (file.exists(ln2_slots_path())) { dir.create(file.path(backup_root, "ln2_undo"), recursive = TRUE, showWarnings = FALSE); file.copy(ln2_slots_path(), file.path(backup_root, "ln2_undo", paste0("tank_slots_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")), overwrite = TRUE) }
    rbind(d, row[, names(d), drop = FALSE]) })
  id <- trimws(row[["Item ID"]]); id[nzchar(id)]
}
