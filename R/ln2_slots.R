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
