# Spatial service (v1.5.0): tanks / racks / boxes / slots data engine - no Shiny UI in this file.
# Slot storage, tank configuration, ledger + care log, automatic Stock Quantity write-back to INV_Cell_Lines / INV_PDX_Models,
# Owner filtering, label text. Reused by every spatial container (LN2 tanks now; -80 / -20 / 4 C freezers use the same functions).
# The .xlsx / .csv files stay the only data source and are written immediately.

# LN2 tank pages (LN2 TANKS > Tank 1 / Tank 2) - GuLab 1.3.1
ln2_ident_seeds <- site_cfg("ln2_ident_seeds", list())

# Every take-out / put-in is written to the stock ledger (data/workflow/Usage.xlsx) and, for items that
# exist in the inventory, to the item's Stock Quantity. Quantity = number of vials / tubes / boxes.
# How much was used from one tube goes into the note.
ln2_tanks <- c(`LN2-TANK-1` = "Liquid Nitrogen Tank 1", `LN2-TANK-2` = "Liquid Nitrogen Tank 2")

ln2_types <- c(out = "Tank Take Out", `in` = "Tank Put In", check = "Tank Check", move = "Tank Move", void = "Tank Void")

# ---- Startup: Locations list gets LN2-TANK-1 / LN2-TANK-2 (the old single LN2-TANK is retired) -------------
ln2_initialize_locations <- function(data_root, backup_root) {
  path <- file.path(data_root, "system", "Locations.xlsx")
  if (!file.exists(path)) return(invisible(FALSE))
  lock <- file.path(data_root, "system", "LN2_Locations.lock")
  if (!dir.create(lock, showWarnings = FALSE)) return(invisible(FALSE))
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  loc <- strip_internal_columns(read_first_sheet(path))
  code <- trimws(as.character(loc[["Location Code"]])); code[is.na(code)] <- ""
  nm_now <- trimws(as.character(loc[["Location Name"]])); nm_now[is.na(nm_now)] <- ""
  short <- vapply(names(ln2_tanks), function(cd) { i <- match(cd, code); !is.na(i) && identical(nm_now[i], sub("^Liquid Nitrogen", "LN2", ln2_tanks[[cd]])) }, logical(1))
  if (all(names(ln2_tanks) %in% code) && !"LN2-TANK" %in% code) {
    if (!any(short)) return(invisible(FALSE))
    for (cd in names(ln2_tanks)[short]) loc[["Location Name"]][match(cd, code)] <- ln2_tanks[[cd]]
    write_module_file(loc, path, "Locations"); return(invisible(TRUE))
  }
  key_col <- "Location Key"
  next_key <- function() {
    n <- suppressWarnings(as.integer(sub("^.*-", "", as.character(loc[[key_col]]))))
    sprintf("GULAB-LOC-%08d", if (any(!is.na(n))) max(n, na.rm = TRUE) + 1L else 1L)
  }
  mk <- function(cd, nm, desc) {
    r <- loc[1, , drop = FALSE]; r[1, ] <- NA_character_
    r[["Location Code"]] <- cd; r[["Location Name"]] <- nm; r[["Description"]] <- desc
    if (key_col %in% names(r)) r[[key_col]] <- next_key(); r
  }
  desc <- function(n) paste0("Liquid nitrogen storage tank ", n, " (cryogenic cell and sample storage)")
  dir.create(file.path(backup_root, "ln2_locations"), recursive = TRUE, showWarnings = FALSE)
  file.copy(path, file.path(backup_root, "ln2_locations", paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_Locations.xlsx")), overwrite = TRUE)
  old <- which(code == "LN2-TANK")
  if (length(old)) {
    loc[["Location Code"]][old[1]] <- "LN2-TANK-1"; loc[["Location Name"]][old[1]] <- ln2_tanks[["LN2-TANK-1"]]; loc[["Description"]][old[1]] <- desc(1)
    code[old[1]] <- "LN2-TANK-1"
    if (length(old) > 1L) { loc <- loc[-old[-1], , drop = FALSE]; code <- code[-old[-1]] }
  }
  if (!"LN2-TANK-1" %in% code) loc <- rbind(loc, mk("LN2-TANK-1", ln2_tanks[["LN2-TANK-1"]], desc(1)))
  if (!"LN2-TANK-2" %in% code) loc <- rbind(loc, mk("LN2-TANK-2", ln2_tanks[["LN2-TANK-2"]], desc(2)))
  write_module_file(loc, path, "Locations")
  # keep the drop-down vocabulary (ControlTable) in step with the list
  ct_path <- file.path(data_root, "system", "ControlTable.xlsx")
  if (file.exists(ct_path)) tryCatch({
    ct <- strip_internal_columns(read_first_sheet(ct_path))
    if ("Location Code" %in% names(ct)) {
      v <- sort(unique(trimws(as.character(loc[["Location Code"]])))); v <- v[nzchar(v) & !is.na(v)]
      ct[["Location Code"]] <- ""; ct[["Location Code"]][seq_along(v)] <- v
      write_module_file(ct, ct_path, "ControlTable")
    }
  }, error = function(e) NULL)
  invisible(TRUE)
}

# ---- Data helpers ----------------------------------------------------------------------------------------
ln2_ledger <- function(store, tank) {
  led <- stock_ledger_normalize(get_sheet(store, "Usage"))
  led <- led[led[["Entry Type"]] %in% unname(ln2_types) & trimws(led[["Source ID"]]) == tank, , drop = FALSE]
  led[order(paste(led[["Usage Date"]], led[["Entry Time"]], led[["Usage ID"]]), decreasing = TRUE), , drop = FALSE]
}

# Slot position written in a log entry ("Rack B, Box 1, Slot 12" or "Rack B, Box 1, Slots 3, 4") -> list(rack, box, slot of the first slot)
ln2_pos_slot <- function(pos) {
  pos <- as.character(pos %||% ""); g <- function(re) { m <- regmatches(pos, regexec(re, pos)); if (length(m[[1]]) > 1L) trimws(m[[1]][2]) else "" }
  list(rack = g("Rack ([^,]+)"), box = g("Box ([^,]+)"), slot = { sn <- ln2_slot_num(g("Slots? ([A-Ia-i]?[0-9]+)")); if (is.na(sn)) "" else as.character(sn) })
}

ln2_status <- function(led) {
  # status of every take-out: Out now / Returned / Voided / (blank for not expected back)
  st <- rep("", nrow(led))
  voided <- trimws(led[["Source Qty"]][led[["Entry Type"]] == ln2_types[["void"]]])
  is_out <- led[["Entry Type"]] == ln2_types[["out"]]
  st[is_out & toupper(trimws(led[["Will Return"]])) == "Y" & !nzchar(trimws(led[["Return ID"]]))] <- "Out now"
  st[is_out & nzchar(trimws(led[["Return ID"]]))] <- "Returned"
  st[led[["Usage ID"]] %in% voided] <- "Voided"
  st
}

ln2_items <- function(store, definitions, tank) {
  d <- inventory_all_records(store$sheets, definitions, "")
  if (!nrow(d)) return(d)
  d[inventory_location_code_matches(d[["Location Code"]], tank), , drop = FALSE]
}

ln2_user_name <- function(store, ids) {
  dir <- tryCatch(inventory_user_directory(get_sheet(store, "User_Access")), error = function(e) NULL)
  ids <- as.character(ids); ids[is.na(ids)] <- ""
  if (is.null(dir) || !nrow(dir)) return(ids)
  nm <- dir$name[match(tolower(ids), dir$id)]; ifelse(is.na(nm), ids, nm)
}

# Change the stock of one inventory item by delta (never below 0). Returns list(old,new,clamped).
ln2_adjust_stock <- function(store, definitions, key, item_id, delta, tank = NULL, position = "") {
  def <- definitions[[key]]; df <- get_sheet(store, def$sheet)
  idc <- find_col(df, c("^Item ID$")); sc <- inventory_stock_column(df)
  if (is.null(idc) || is.null(sc)) stop("This item has no stock quantity to update.")
  i <- which(trimws(as.character(df[[idc]])) == item_id)
  if (length(i) != 1L) stop("Inventory item not found. Refresh and try again.")
  old <- stock_num(df[[sc]][i]); if (is.na(old)) old <- 0
  new <- old + delta; clamped <- FALSE
  if (new < 0) { new <- 0; clamped <- TRUE }
  df[[sc]][i] <- stock_fmt(new)
  if (!is.null(tank)) {
    lc <- inventory_primary_location_column(df)
    if (!is.null(lc) && !isTRUE(inventory_location_code_matches(df[[lc]][i], tank))) df[[lc]][i] <- tank
    if (nzchar(position) && "Location Detail" %in% names(df)) df[["Location Detail"]][i] <- position
  }
  set_sheet(store, def$sheet, df)
  list(old = old, new = new, clamped = clamped)
}

# ---- Position (rack + box + slot), tank setup and care log -------------------------------------------------
ln2_pos_compose <- function(rack = "", box = "", slot = "") {
  rack <- trimws(rack %||% ""); box <- trimws(box %||% ""); slot <- trimws(slot %||% "")
  paste(c(if (nzchar(rack)) paste("Rack", rack), if (nzchar(box)) paste("Box", box), if (nzchar(slot)) paste("Slot", ln2_slot_show(slot))), collapse = ", ")
}

ln2_pos_parse <- function(txt) {
  txt <- as.character(txt); txt[is.na(txt)] <- ""
  grab <- function(words) { pat <- paste0("(?i)\\b(?:", words, ")\\s*[#:.-]?\\s*([A-Za-z0-9]+)")
    ifelse(grepl(pat, txt, perl = TRUE), sub(paste0("(?is).*", pat, ".*"), "\\1", txt, perl = TRUE), "") }
  rack <- grab("rack"); box <- grab("box|level|layer|shelf"); slot <- grab("slot")
  extra <- gsub("(?i)\\b(?:rack|box|level|layer|shelf|slot)\\s*[#:.-]?\\s*[A-Za-z0-9]+", "", txt, perl = TRUE)
  extra <- trimws(gsub("^[\\s,;/|-]+|[\\s,;/|-]+$", "", gsub("\\s*[,;|]\\s*[,;|]*\\s*", ", ", extra), perl = TRUE))
  data.frame(rack = rack, box = box, slot = slot, extra = extra, stringsAsFactors = FALSE)
}

ln2_dir <- function() file.path(DATA_ROOT, "tanks")

ln2_cfg <- function(tank) {
  f <- file.path(ln2_dir(), "tank_config.json")
  all <- if (file.exists(f)) tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list()) else list()
  base <- if (identical(tank, "LN2-TANK-2")) list(racks = 12L, style = "numbers", layout = "quad", group = 3L, check_days = 7L) else list(racks = 7L, style = "letters", layout = "cols", cols = c(2L, 3L, 2L), group = 0L, check_days = 7L)
  base$ident <- ln2_ident_seeds[[tank]]
  cf <- utils::modifyList(base, all[[tank]] %||% list())
  b <- suppressWarnings(as.integer(unlist(cf$boxes)))
  cf$boxes <- if (!length(b) || anyNA(b)) ln2_default_boxes(tank, cf$racks) else c(b, rep(b[length(b)], max(0L, cf$racks - length(b))))[seq_len(cf$racks)]
  cf
}

ln2_cfg_save <- function(tank, cfg) {
  f <- file.path(ln2_dir(), "tank_config.json"); dir.create(ln2_dir(), recursive = TRUE, showWarnings = FALSE)
  all <- if (file.exists(f)) tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list()) else list()
  all[[tank]] <- cfg; writeLines(jsonlite::toJSON(all, auto_unbox = TRUE, pretty = TRUE), f, useBytes = TRUE)
}

ln2_rack_labels <- function(n, style = "letters") { n <- as.integer(n); if (is.na(n) || n < 1L) n <- 6L; if (identical(style, "letters") && n <= 26L) LETTERS[seq_len(n)] else as.character(seq_len(n)) }

# ---- Tank identity (COH registration) and photos ----------------------------------------------------------
ln2_ident_fields <- list(
  list(k = "coh_name", l = "COH name"), list(k = "brand", l = "Brand"), list(k = "model", l = "Model"), list(k = "serial", l = "Serial no."),
  list(k = "coh_asset", l = "COH asset tag"), list(k = "building", l = "Building"), list(k = "room", l = "Room"), list(k = "position", l = "Position in room"),
  list(k = "department", l = "Department"), list(k = "pi", l = "Lab PI"), list(k = "emergency_power", l = "Emergency power"), list(k = "setpoint", l = "Temp. setpoint (C)"), list(k = "level_alarm", l = "Level alarms"),
  list(k = "monitor", l = "Monitor"), list(k = "monitor_node", l = "Monitor node"), list(k = "monitor_tag", l = "Monitor COH tag"), list(k = "sensor", l = "Wireless sensor"),
  list(k = "pm_due", l = "Preventive maintenance due"), list(k = "form_by", l = "Alarm form prepared by"), list(k = "form_ext", l = "COH extension"), list(k = "form_date", l = "Form date"))

ln2_photo_dir <- function() file.path(ln2_dir(), "photos")

ln2_photo_cols <- c("Tank", "File", "Caption", "Date", "By")

ln2_photo_read <- function() {
  f <- file.path(ln2_dir(), "photos.csv")
  d <- if (file.exists(f)) tryCatch(utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character", fileEncoding = "UTF-8"), error = function(e) NULL) else NULL
  if (is.null(d)) d <- as.data.frame(setNames(replicate(5, character(), simplify = FALSE), ln2_photo_cols))
  for (k in setdiff(ln2_photo_cols, names(d))) d[[k]] <- rep("", nrow(d))
  d <- d[, ln2_photo_cols, drop = FALSE]
  changed <- FALSE   # a tank with no photo yet gets the photos shipped with the app
  for (tk in names(ln2_tanks)) {
    sd <- file.path(APP_ROOT, "docs", "tank_seed", tk)
    if (!any(d$Tank == tk) && file.exists(file.path(sd, "photos.csv"))) {
      dir.create(file.path(ln2_photo_dir(), tk), recursive = TRUE, showWarnings = FALSE)
      file.copy(list.files(sd, pattern = "\\.jpg$", full.names = TRUE), file.path(ln2_photo_dir(), tk), overwrite = FALSE)
      sp <- utils::read.csv(file.path(sd, "photos.csv"), stringsAsFactors = FALSE, colClasses = "character", fileEncoding = "UTF-8")
      for (k in setdiff(ln2_photo_cols, names(sp))) sp[[k]] <- ""
      d <- rbind(d, sp[, ln2_photo_cols, drop = FALSE]); changed <- TRUE
    }
  }
  if (changed) { dir.create(ln2_dir(), recursive = TRUE, showWarnings = FALSE); utils::write.csv(d, f, row.names = FALSE, fileEncoding = "UTF-8") }
  d
}

ln2_photo_write <- function(d) utils::write.csv(d, file.path(ln2_dir(), "photos.csv"), row.names = FALSE, fileEncoding = "UTF-8")

ln2_care_cols <- c("ID", "Tank", "Kind", "Type", "Severity", "Title", "Note", "Date", "By", "Status", "Resolved By", "Resolved Date", "Resolution", "Next Due")

ln2_maint_types <- c("Level check", "Refill", "Inspection", "Cleaning / defrost", "Alarm / sensor test", "Service / repair", "Rack change", "Other")

ln2_care_path <- function() file.path(ln2_dir(), "care_log.csv")

ln2_care_read <- function() {
  f <- ln2_care_path()
  d <- if (file.exists(f) && file.info(f)$size > 0) tryCatch(utils::read.csv(f, colClasses = "character", check.names = FALSE, fileEncoding = "UTF-8", na.strings = character()), error = function(e) NULL) else NULL
  if (is.null(d)) d <- as.data.frame(setNames(replicate(length(ln2_care_cols), character(), simplify = FALSE), ln2_care_cols), check.names = FALSE)
  for (k in setdiff(ln2_care_cols, names(d))) d[[k]] <- rep("", nrow(d))
  d[, ln2_care_cols, drop = FALSE]
}

ln2_care_locked <- function(fn) {
  dir.create(ln2_dir(), recursive = TRUE, showWarnings = FALSE); lock <- paste0(ln2_care_path(), ".lock"); got <- FALSE
  for (i in 1:50) { if (dir.create(lock, showWarnings = FALSE)) { got <- TRUE; break }; Sys.sleep(0.1) }
  if (!got) stop("The tank log is busy. Try again in a moment.")
  on.exit(unlink(lock, recursive = TRUE), add = TRUE); fn()
}

ln2_care_write <- function(d) { f <- ln2_care_path(); tmp <- paste0(f, ".tmp"); utils::write.csv(d, tmp, row.names = FALSE, fileEncoding = "UTF-8"); file.copy(tmp, f, overwrite = TRUE); unlink(tmp) }

ln2_care_add <- function(row) ln2_care_locked(function() {
  d <- ln2_care_read(); n <- max(c(suppressWarnings(as.integer(sub("^TC-", "", d$ID))), 0L), na.rm = TRUE)
  new <- as.list(setNames(rep("", length(ln2_care_cols)), ln2_care_cols)); for (k in intersect(names(row), ln2_care_cols)) new[[k]] <- as.character(row[[k]])
  new$ID <- sprintf("TC-%04d", n + 1L); ln2_care_write(rbind(d, as.data.frame(new, check.names = FALSE, stringsAsFactors = FALSE))); new$ID })

ln2_care_update <- function(id, fields) ln2_care_locked(function() {
  d <- ln2_care_read(); i <- which(d$ID == id); if (!length(i)) stop("Record not found.")
  for (k in intersect(names(fields), ln2_care_cols)) d[[k]][i[1]] <- as.character(fields[[k]]); ln2_care_write(d) })

ln2_last_check <- function(d, tank) {
  x <- d[d$Tank == tank & d$Kind == "Maintenance" & d$Type %in% c("Level check", "Refill"), , drop = FALSE]
  dt <- suppressWarnings(as.Date(x$Date)); dt <- dt[!is.na(dt)]; if (length(dt)) max(dt) else as.Date(NA)
}

ln2_page_of <- function(tank) paste0("ln2_", sub("^.*-", "", tank))

# Reminders for the notification bell (managers)
ln2_care_tasks <- function() {
  out <- list(); d <- ln2_care_read()
  for (tank in names(ln2_tanks)) {
    lab <- ln2_tanks[[tank]]; pg <- ln2_page_of(tank)
    op <- d[d$Tank == tank & d$Kind == "Alert" & d$Status == "Open", , drop = FALSE]
    if (nrow(op)) out[[length(out) + 1L]] <- list(title = paste0(lab, ": ", nrow(op), " open alert", if (nrow(op) > 1L) "s" else ""), text = op$Title[nrow(op)], page = pg)
    last <- ln2_last_check(d, tank); cf <- ln2_cfg(tank)
    if (!is.na(last) && cf$check_days > 0L && Sys.Date() > last + cf$check_days) out[[length(out) + 1L]] <- list(title = paste0(lab, ": level check overdue"), text = paste("Last check", format(last)), page = pg)
    due <- d[d$Tank == tank & d$Kind == "Maintenance" & nzchar(d[["Next Due"]]), , drop = FALSE]
    if (nrow(due)) { due <- due[!duplicated(due$Type, fromLast = TRUE), , drop = FALSE]
      for (i in seq_len(nrow(due))) { nd <- suppressWarnings(as.Date(due[["Next Due"]][i])); if (!is.na(nd) && nd <= Sys.Date() + 3L)
        out[[length(out) + 1L]] <- list(title = paste0(lab, ": ", tolower(due$Type[i]), if (nd < Sys.Date()) " overdue" else " due soon"), text = paste("Due", format(nd)), page = pg) } }
  }
  out
}

# When something is put in, open take-outs of the same item (oldest first) that it covers are closed.
ln2_close_returns <- function(store, tank, it, qty, return_id) {
  led <- stock_ledger_normalize(get_sheet(store, "Usage"))
  if (!".row_id" %in% names(led)) led$.row_id <- seq_len(nrow(led))
  key <- if (nzchar(it$id)) it$id else it$name
  same <- if (nzchar(it$id)) trimws(led[["Item ID"]]) == it$id else tolower(trimws(led[["Item Name"]])) == tolower(it$name)
  st <- ln2_status(led)
  cand <- which(same & st == "Out now" & trimws(led[["Source ID"]]) == tank)
  if (!length(cand)) return(invisible(0L))
  cand <- cand[order(paste(led[["Usage Date"]][cand], led[["Entry Time"]][cand]))]
  left <- qty; n <- 0L
  for (i in cand) { need <- abs(stock_num(led[["Quantity"]][i])); if (is.na(need) || need > left + 1e-9) next
    led[["Return ID"]][i] <- return_id; led[["Return Date"]][i] <- format(Sys.Date(), "%Y-%m-%d"); left <- left - need; n <- n + 1L }
  if (n) set_sheet(store, "Usage", led)
  invisible(n)
}

# ---- 2. LN2 layout -> inventory sync (the tank slot file is the single source of truth for vial counts) ----------------------
ln2_tank_short <- function(code) { code <- as.character(code); n <- sub("^.*-", "", code); ifelse(grepl("^[0-9]+$", n), paste0("T", n), code) }

# One item's slots -> count, primary tank and the location summary "LN2-TANK-1: R1-B2 (4 vials), R1-B3 (1 vial)".
ln2_location_summary <- function(s) {
  if (!nrow(s)) return(list(n = 0L, primary = "", summary = ""))
  by_tank <- split(s, s$Tank)
  parts <- vapply(names(by_tank), function(tk) {
    t <- table(paste0("R", by_tank[[tk]]$Rack, "-B", by_tank[[tk]]$Box))
    paste0(tk, ": ", paste0(names(t), " (", as.integer(t), if_else_vial(as.integer(t)), ")", collapse = ", "))
  }, character(1))
  cnt <- vapply(by_tank, nrow, 1L)
  list(n = nrow(s), primary = names(by_tank)[which.max(cnt)], summary = paste(parts, collapse = " | "))
}

if_else_vial <- function(n) ifelse(n == 1L, " vial", " vials")

# Recompute Stock Quantity / location summary / Last Updated of the given Item IDs from the slot file and write them to INV_Cell_Lines / INV_PDX_Models.
# verified = TRUE also stamps Last Verified Date (the vial was physically handled). Returns one list entry per changed item: list(sheet, old, new).
ln2_sync_inventory <- function(store, item_ids, verified = FALSE, slots = NULL, today = format(Sys.Date(), "%Y-%m-%d")) {
  ids <- unique(trimws(as.character(item_ids))); ids <- ids[nzchar(ids) & !is.na(ids)]
  if (!length(ids)) return(invisible(list()))
  sl <- if (is.null(slots)) ln2_slots_read() else slots
  out <- list()
  for (sheet in cell_line_sheets) {
    df <- tryCatch(get_sheet(store, sheet), error = function(e) NULL)
    if (is.null(df) || !"Item ID" %in% names(df)) next
    hit <- which(trimws(as.character(df[["Item ID"]])) %in% ids); if (!length(hit)) next
    sc <- inventory_stock_column(df); if (is.null(sc)) next
    df <- p3_ensure_cols(df, p3_verify_columns)
    lc <- inventory_primary_location_column(df)
    if (!"Location Detail" %in% names(df)) df[["Location Detail"]] <- rep(NA_character_, nrow(df))
    for (i in hit) {
      id <- trimws(as.character(df[["Item ID"]][i])); info <- ln2_location_summary(sl[trimws(sl[["Item ID"]]) == id, , drop = FALSE])
      old <- stock_num(df[[sc]][i]); if (is.na(old)) old <- 0
      df[[sc]][i] <- stock_fmt(info$n)
      if (info$n > 0L) { if (!is.null(lc)) df[[lc]][i] <- info$primary; df[["Location Detail"]][i] <- info$summary }
      else df[["Location Detail"]][i] <- "None in tanks"
      for (dc in intersect(c("Last Updated", gulab_inv_date_col), names(df))) df[[dc]][i] <- today
      if (isTRUE(verified)) df[["Last Verified Date"]][i] <- today
      out[[id]] <- list(sheet = sheet, old = old, new = info$n, summary = info$summary)
    }
    set_sheet(store, sheet, df)
  }
  invisible(out)
}

# Which owner counts as "mine" for the Box Owner filter: the login id and the display name.
ln2_owner_keys <- function(store, me_id) {
  nm <- tryCatch(ln2_user_name(store, me_id), error = function(e) me_id)
  k <- tolower(trimws(c(me_id, nm, sub(" .*$", "", nm)))); unique(k[nzchar(k)])
}

# Box -> owner. An explicit owner on the box wins; otherwise the person who put in most of the vials.
ln2_box_owners <- function(slots, boxes) {
  keys <- unique(paste(slots$Rack, slots$Box, sep = "|")); out <- stats::setNames(rep("", length(keys)), keys)
  for (k in keys) { rb <- strsplit(k, "|", fixed = TRUE)[[1]]; p <- trimws(slots$Person[slots$Rack == rb[1] & slots$Box == rb[2]]); p <- p[nzchar(p)]
    if (length(p)) out[[k]] <- names(sort(table(p), decreasing = TRUE))[1] }
  if (nrow(boxes) && "Owner" %in% names(boxes)) for (i in which(nzchar(trimws(boxes$Owner)))) out[[paste(boxes$Rack[i], boxes$Box[i], sep = "|")]] <- trimws(boxes$Owner[i])
  out
}

# ---- Rack / Box owner assignment (v1.6.3): shared by the LN2 tank pages and the Freezer layouts page --------------------------
# Owner lives in tank_boxes.csv (column Owner, one row per box). A rack owner is simply "every box of the rack has the same owner".
spatial_member_names <- function(store) {
  dir <- tryCatch(inventory_user_directory(get_sheet(store, "User_Access")), error = function(e) NULL)
  nm <- if (!is.null(dir) && nrow(dir)) dir$name else character()
  kn <- tryCatch(site_cfg("known_users", NULL), error = function(e) NULL)
  if (is.data.frame(kn) && "label" %in% names(kn)) nm <- c(nm, as.character(kn$label)) else if (is.character(kn)) nm <- c(nm, kn)
  nm <- trimws(nm); sort(unique(nm[nzchar(nm)]))
}
# Set (or clear, owner = "") the owner of the listed boxes; keeps Note / Updated; drops rows that become completely empty. Returns the number of boxes changed.
spatial_assign_owner <- function(tank, racks, boxes, owner) {
  owner <- trimws(as.character(owner %||% "")); if (identical(tolower(owner), "unassigned")) owner <- ""
  key <- paste(racks, boxes, sep = "|"); n <- length(unique(key))
  ln2_boxes_edit(function(d) {
    for (k in unique(key)) { rb <- strsplit(k, "|", fixed = TRUE)[[1]]; i <- which(d$Tank == tank & d$Rack == rb[1] & d$Box == rb[2])
      if (length(i)) d$Owner[i] <- owner else if (nzchar(owner)) d <- rbind(d, data.frame(Tank = tank, Rack = rb[1], Box = rb[2], Note = "", Updated = "", Owner = owner, stringsAsFactors = FALSE)) }
    d[!(d$Tank == tank & !nzchar(d$Owner) & !nzchar(d$Note) & !nzchar(d$Updated)), , drop = FALSE] })
  n
}
# Owner shown on the button: the common owner of the rack's boxes, "Mixed" when they differ, "" when nobody owns any box.
spatial_rack_owner <- function(boxes, rack, nbox) {
  o <- vapply(as.character(seq_len(nbox)), function(b) { i <- which(boxes$Rack == rack & boxes$Box == b); if (length(i)) trimws(boxes$Owner[i[1]]) else "" }, "")
  u <- unique(o); if (length(u) == 1L) u else if (all(!nzchar(u[u != ""])) && length(u) <= 1L) "" else "Mixed"
}
# The modal. racks = labels, nbox = boxes per rack (named by rack), mode = "racks" | "boxes".
spatial_owner_modal <- function(ns, members, racks, nbox, cur_rack, cur_box, cur_owner, mode = "racks", boxes_only_current = FALSE) {
  chk <- function(id, choices, sel, all_id, all_lbl) tagList(tags$label(class = "ln2-own-all", tags$input(type = "checkbox", id = ns(all_id), onclick = sprintf("var c=this.checked;document.querySelectorAll('#%s input[type=checkbox]').forEach(function(x){x.checked=c});Shiny.setInputValue('%s',c?%s:['__none'],{priority:'event'})", ns(paste0(id, "_wrap")), ns(id), jsonlite::toJSON(unname(choices)))), all_lbl),
    tags$script(HTML(sprintf("Shiny.setInputValue('%s',%s,{priority:'event'})", ns(id), jsonlite::toJSON(if (length(sel)) as.character(sel) else "__none")))),
    div(id = ns(paste0(id, "_wrap")), class = "ln2-own-grid", lapply(choices, function(v) tags$label(class = "ln2-own-chk", tags$input(type = "checkbox", value = v, checked = if (v %in% sel) NA else NULL,
      onclick = sprintf("var w=document.getElementById('%s'),a=[];w.querySelectorAll('input:checked').forEach(function(x){a.push(x.value)});Shiny.setInputValue('%s',a.length?a:['__none'],{priority:'event'})", ns(paste0(id, "_wrap")), ns(id))), v))))
  modalDialog(size = "m", easyClose = TRUE, title = "Assign owner", class = "ln2-own-modal",
    selectInput(ns("own_to"), "Assign to", c("Unassigned", members), selected = if (nzchar(cur_owner) && cur_owner %in% members) cur_owner else "Unassigned", width = "100%"),
    radioButtons(ns("own_mode"), NULL, c("By Racks (Bulk)" = "racks", "By Boxes in Current Rack" = "boxes"), selected = mode, inline = TRUE),
    conditionalPanel(sprintf("input['%s'] == 'racks'", ns("own_mode")), chk("own_racks", racks, cur_rack, "own_racks_all", "Select all Racks")),
    conditionalPanel(sprintf("input['%s'] == 'boxes'", ns("own_mode")), div(class = "ln2-hint", paste0("Boxes in Rack ", cur_rack)), chk("own_boxes", as.character(seq_len(nbox[[cur_rack]] %||% 0L)), cur_box, "own_boxes_all", "Select all Boxes")),
    footer = tagList(modalButton("Cancel"), actionButton(ns("own_ok"), "Save Assignment", class = "btn btn-primary")))
}

# Owner of one box from the ln2_box_owners() vector ("" when the box is unknown / empty).
spatial_owner_of <- function(o, rack, box) { v <- unname(o[paste(rack, box, sep = "|")]); if (!length(v) || is.na(v[1])) "" else trimws(v[1]) }

# Server side of the owner button / modal. ctx: tank(), racks(), nbox() (named by rack), cur_rack(), cur_box(), boxes() (tank_boxes rows), after() (refresh), audit().
spatial_owner_server <- function(input, session, store, ctx) {
  ns <- session$ns; is_admin <- function() isTRUE(tryCatch(inventory_can_add(store), error = function(e) FALSE))
  open_it <- function(mode) {
    if (!is_admin()) return(showNotification("Only an inventory administrator (Super_Admin or Inventory_Manager) can assign owners.", type = "warning"))
    rk <- ctx$cur_rack(); bx <- ctx$boxes(); nb <- ctx$nbox(); cb <- as.character(ctx$cur_box()); i <- which(bx$Rack == rk & bx$Box == cb)
    cur <- if (identical(mode, "boxes")) (if (length(i)) trimws(bx$Owner[i[1]]) else "") else spatial_rack_owner(bx, rk, nb[[rk]] %||% 0L)
    showModal(spatial_owner_modal(ns, spatial_member_names(store), ctx$racks(), nb, rk, if (identical(cb, "all")) character() else cb, cur, mode))
  }
  observeEvent(input$own_open, open_it("racks"), ignoreInit = TRUE)
  observeEvent(input$own_open_box, open_it("boxes"), ignoreInit = TRUE)
  observeEvent(input$own_ok, tryCatch({
    if (!is_admin()) stop("Only an inventory administrator can assign owners.")
    who <- input$own_to %||% "Unassigned"; mode <- input$own_mode %||% "racks"; nb <- ctx$nbox(); tank <- ctx$tank()
    if (identical(mode, "racks")) { rk <- setdiff(as.character(unlist(input$own_racks)), "__none"); if (!length(rk)) stop("Tick at least one rack.")
      rb <- do.call(rbind, lapply(rk, function(r) data.frame(r = r, b = as.character(seq_len(nb[[r]] %||% 0L)), stringsAsFactors = FALSE))) }
    else { bs <- setdiff(as.character(unlist(input$own_boxes)), "__none"); if (!length(bs)) stop("Tick at least one box."); rb <- data.frame(r = ctx$cur_rack(), b = bs, stringsAsFactors = FALSE) }
    n <- spatial_assign_owner(tank, rb$r, rb$b, who); removeModal(); ctx$after()
    tryCatch(safe_append_audit_log(store, "Box owner assigned", "LN2", record_id = paste0(tank, " ", paste(unique(rb$r), collapse = ",")), details = paste0(n, " box(es) -> ", who)), error = function(e) NULL)
    showNotification(paste0(n, " box", if (n != 1L) "es", " now ", if (identical(who, "Unassigned")) "unassigned" else paste0("owned by ", who), "."), type = "message", duration = 5)
  }, error = function(e) showNotification(conditionMessage(e), type = "error")), ignoreInit = TRUE)
}

ln2_is_mine <- function(owner, keys) { o <- tolower(trimws(as.character(owner))); nzchar(o) & (o %in% keys | sub(" .*$", "", o) %in% keys) }

# ---- 3. Dymo label printing (4 fixed lines) ---------------------------------------------------------------------------------
label_default_presets <- function() list(
  tube = list(key = "tube", name = "Cryovial 25 x 13 mm", w = 25, h = 13, font = 6.5),
  vial = list(key = "vial", name = "Vial 57 x 32 mm", w = 57, h = 32, font = 11))

label_presets_path <- function() file.path(DATA_ROOT, "system", "label_presets.json")

label_presets <- function() {
  p <- label_default_presets(); f <- label_presets_path()
  if (file.exists(f)) { o <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list())
    for (k in intersect(names(o), names(p))) for (f2 in c("w", "h", "font")) { v <- suppressWarnings(as.numeric(o[[k]][[f2]])); if (length(v) == 1L && is.finite(v) && v > 0) p[[k]][[f2]] <- v } }
  p
}

label_presets_save <- function(key, w, h, font) {
  p <- label_presets(); if (!key %in% names(p)) stop("Unknown label preset.")
  w <- as.numeric(w); h <- as.numeric(h); font <- as.numeric(font)
  if (any(!is.finite(c(w, h, font))) || w < 10 || w > 120 || h < 8 || h > 120 || font < 3 || font > 30) stop("Width 10-120 mm, height 8-120 mm and font 3-30 pt, please.")
  o <- list(); f <- label_presets_path(); if (file.exists(f)) o <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list())
  o[[key]] <- list(w = w, h = h, font = font); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines(jsonlite::toJSON(o, auto_unbox = TRUE, pretty = TRUE), f, useBytes = TRUE); invisible(TRUE)
}

label_passage_text <- function(x) { x <- trimws(as.character(x %||% "")); x[is.na(x)] <- ""; ifelse(grepl("^[0-9]+$", x), paste0("P", x), x) }

# Physical coordinate such as "T1-R2-B3 [C4]". tank = "LN2-TANK-1" (or a freezer name), slot = 1..n; cols = grid columns.
label_position_text <- function(tank, rack, box, slot, cols = 9L) {
  s <- suppressWarnings(as.integer(slot)); nm <- ifelse(is.na(s), as.character(slot), paste0(LETTERS[(s - 1L) %/% cols + 1L], (s - 1L) %% cols + 1L))
  paste0(ln2_tank_short(tank), "-R", rack, "-B", box, ifelse(nzchar(nm), paste0(" [", nm, "]"), ""))
}

# The four lines: 1 name (bold, large), 2 "P5 | 2026-12-16" (semi-bold), 3 position, 4 "Owner: x | GuLab".
label_lines <- function(name, passage = "", date = "", position = "", owner = "") {
  d <- trimws(as.character(date %||% "")); dd <- suppressWarnings(as.Date(d)); if (!is.na(dd)) d <- format(dd, "%Y-%m-%d")
  l2 <- paste(c(label_passage_text(passage), d)[nzchar(c(label_passage_text(passage), d))], collapse = " | ")
  c(trimws(as.character(name %||% "")), l2, trimws(as.character(position %||% "")), paste0("Owner: ", if (nzchar(trimws(as.character(owner %||% "")))) trimws(as.character(owner)) else "-", " | GuLab"))
}

# ---- 2b. Generic box / grid engine (freezers, fridges; the LN2 tank page keeps its own 9 x 9 map and shares the hover card + sync) ------
# A container = anything that owns racks/shelves -> boxes -> a rows x cols grid. Occupancy lives in the same slot file as the tanks
# (tanks/tank_slots.csv); the "Tank" column simply holds the container code (a tank code or an INV_Equipment Item ID).
grid_dims <- function(spec, default = c(9L, 9L)) {   # "9x9", "10 x 10", "5x8" (rows x cols) -> c(rows, cols)
  m <- regmatches(as.character(spec %||% ""), regexec("^\\s*([0-9]+)\\s*[xX*]\\s*([0-9]+)\\s*$", as.character(spec %||% "")))[[1]]
  if (length(m) != 3L) return(default); r <- as.integer(m[2]); c <- as.integer(m[3])
  if (is.na(r) || is.na(c) || r < 1L || c < 1L || r > 26L || c > 26L) default else c(r, c)
}

grid_slot_name <- function(n, cols = 9L) { n <- suppressWarnings(as.integer(n)); ifelse(is.na(n) | n < 1L, "", paste0(LETTERS[(n - 1L) %/% cols + 1L], (n - 1L) %% cols + 1L)) }

# Freezer / fridge layout settings read from one INV_Equipment row.
freezer_config <- function(row) {
  g <- function(n) if (n %in% names(row)) trimws(as.character(row[[n]][1])) else ""
  num <- function(x, d) { v <- suppressWarnings(as.integer(x)); if (is.na(v) || v < 1L || v > 60L) d else v }
  list(enabled = tolower(g("Enable Spatial Layout")) %in% c("yes", "y", "true", "1"), racks = num(g("Layout Racks"), 4L), boxes = num(g("Layout Boxes per Rack"), 6L),
       dims = grid_dims(g("Layout Grid")), name = g("Equipment Name"), id = g("Item ID"))
}

# v1.5.4: one-step layout setup for a piece of equipment. Pure data change on its INV_Equipment row (idempotent: running it again with the same values changes nothing).
# Refuses to shrink a layout below slots that are already occupied. Returns list(id, name, racks, boxes, dims) on success; stop()s with a readable message otherwise.
freezer_configure <- function(store, item_id, racks, boxes, grid = "9x9") {
  inventory_require_add(store)
  df <- get_sheet(store, "INV_Equipment"); if (is.null(df) || !"Item ID" %in% names(df)) stop("Lab equipment is not loaded yet.", call. = FALSE)
  i <- which(trimws(as.character(df[["Item ID"]])) == trimws(as.character(item_id))); if (length(i) != 1L) stop("Pick a piece of equipment from the list.", call. = FALSE)
  racks <- suppressWarnings(as.integer(racks)); boxes <- suppressWarnings(as.integer(boxes)); dims <- grid_dims(grid, c(NA_integer_, NA_integer_))
  if (is.na(racks) || racks < 1L || racks > 60L) stop("Levels / racks must be a number from 1 to 60.", call. = FALSE)
  if (is.na(boxes) || boxes < 1L || boxes > 60L) stop("Boxes per rack must be a number from 1 to 60.", call. = FALSE)
  if (anyNA(dims) || !paste0(dims[1], "x", dims[2]) %in% c("9x9", "10x10")) stop("Choose a 9 x 9 or 10 x 10 box grid.", call. = FALSE)
  sl <- ln2_slots_read(as.character(item_id))
  if (nrow(sl)) {
    rr <- suppressWarnings(as.integer(sl$Rack)); bb <- suppressWarnings(as.integer(sl$Box)); ss <- suppressWarnings(as.integer(sl$Slot))
    if (any(rr > racks, na.rm = TRUE) || any(bb > boxes, na.rm = TRUE) || any(ss > prod(dims), na.rm = TRUE)) stop("Some vials are stored outside the new size. Move or remove them first, or choose a larger layout.", call. = FALSE)
  }
  for (cn in c("Enable Spatial Layout", "Layout Racks", "Layout Boxes per Rack", "Layout Grid")) if (!cn %in% names(df)) df[[cn]] <- ""
  want <- c("Enable Spatial Layout" = "Yes", "Layout Racks" = as.character(racks), "Layout Boxes per Rack" = as.character(boxes), "Layout Grid" = paste0(dims[1], "x", dims[2]))
  for (cn in names(want)) df[[cn]] <- as.character(df[[cn]])
  if (!all(vapply(names(want), function(cn) identical(trimws(df[[cn]][i]), want[[cn]]), TRUE))) { for (cn in names(want)) df[[cn]][i] <- want[[cn]]; set_sheet(store, "INV_Equipment", df) }
  nm <- find_col(df, c("^Equipment Name$", "^Item Name$"))
  safe_append_audit_log(store, "Freezer layout configured", "Layout", record_id = as.character(item_id), details = paste0(want[["Layout Racks"]], " racks x ", want[["Layout Boxes per Rack"]], " boxes, grid ", want[["Layout Grid"]]))
  list(id = as.character(item_id), name = if (is.null(nm)) as.character(item_id) else as.character(df[[nm]][i]), racks = racks, boxes = boxes, dims = dims)
}

freezer_containers <- function(store) {
  df <- tryCatch(get_sheet(store, "INV_Equipment"), error = function(e) NULL); if (is.null(df) || !nrow(df) || !"Item ID" %in% names(df)) return(list())
  out <- list(); nm <- find_col(df, c("^Equipment Name$", "^Item Name$"))
  for (i in seq_len(nrow(df))) { cf <- freezer_config(df[i, , drop = FALSE]); if (cf$enabled) { if (!nzchar(cf$name) && !is.null(nm)) cf$name <- as.character(df[[nm]][i]); out[[cf$id]] <- cf } }
  out
}

# First slot of an item (for View in Layout): list(tank, rack, box, name) or NULL
ln2_first_slot_of <- function(item_id) {
  sl <- ln2_slots_read(); s <- sl[trimws(sl[["Item ID"]]) == trimws(item_id) & grepl("^LN2-TANK-", sl$Tank), , drop = FALSE]; if (!nrow(s)) return(NULL)
  s <- s[order(s$Tank, suppressWarnings(as.integer(s$Rack)), suppressWarnings(as.integer(s$Box))), , drop = FALSE]
  list(tank = s$Tank[1], rack = s$Rack[1], box = s$Box[1], name = s$Material[1])
}

