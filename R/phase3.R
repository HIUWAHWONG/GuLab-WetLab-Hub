# Phase 3 helpers (v1.4.48): admin-only inventory creation, verify-on-touch, Dymo labels, generic box grids, release notes.
# Nothing here changes data unless a caller asks for it; every schema helper is idempotent.

# ---- 1. Who may create new inventory items ---------------------------------------------------------------------------
# Only inventory administrators add NEW items (rows) to any INV_* table. Everyone with "Manage Inventory" keeps the daily work
# (edit, take out, tank boxes, requisitions). Roles are compared in a spelling-tolerant way ("Super Admin" = "Super_Admin").
inventory_role_key <- function(x) gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(trimws(as.character(x %||% "")))))
inventory_admin_roles <- c("super_admin", "inventory_manager")
inventory_profile_can_add <- function(profile) {
  if (!isTRUE(profile$authorized)) return(FALSE)
  if (!isTRUE(profile$permissions[["Manage Inventory"]])) return(FALSE)
  explicit <- profile$permissions[["Add Inventory Items"]]          # optional column in Role_Permissions: lets the lab grant / withdraw it per role
  if (!is.null(explicit)) return(isTRUE(explicit))
  inventory_role_key(profile$role) %in% inventory_admin_roles
}
inventory_can_add <- function(store) {
  fn <- store$access_profile
  if (!is.function(fn)) return(FALSE)
  isTRUE(tryCatch(inventory_profile_can_add(fn()), error = function(e) FALSE))
}
inventory_add_denied_msg <- "Only an inventory administrator (Super_Admin or Inventory_Manager) can add new items. Ask an admin to add it, or submit a requisition."
inventory_require_add <- function(store) { if (!inventory_can_add(store)) stop(inventory_add_denied_msg, call. = FALSE); invisible(TRUE) }

# ---- Schema: new columns (idempotent, backed up first) -----------------------------------------------------------------
p3_equipment_columns <- c("Next PM / Calibration Due", "Service Vendor / Contract #", "Enable Spatial Layout", "Layout Racks", "Layout Boxes per Rack", "Layout Grid")
p3_pc_columns <- c("Connected Instrument", "Static IP / MAC", "Software Licenses")
p3_verify_columns <- c("Last Verified Date", "Legacy Status")
p3_ensure_cols <- function(df, cols) {
  for (k in setdiff(cols, names(df))) {
    v <- rep(NA_character_, nrow(df))
    pos <- match("History", names(df))
    df[[k]] <- v
    if (!is.na(pos)) { keep <- names(df); df <- df[, c(keep[seq_len(pos - 1L)], k, setdiff(keep[pos:length(keep)], k)), drop = FALSE] }
  }
  df
}
p3_columns_for <- function(sheet, df) {
  if (identical(sheet, "INV_Equipment")) return(p3_equipment_columns)
  if (identical(sheet, "INV_PC")) return(p3_pc_columns)
  if (grepl("^INV_", sheet) && !is.null(inventory_stock_column(df))) return(p3_verify_columns)
  character()
}
# Adds the Phase 3 columns to every INV_* workbook that lacks them. A timestamped copy of each changed workbook goes to <backups>/phase3_columns/ first.
# Running it again changes nothing.
phase3_initialize_data <- function(data_root, backup_root) {
  lock <- file.path(data_root, "system", "Phase3_Columns.lock"); dir.create(dirname(lock), recursive = TRUE, showWarnings = FALSE)
  if (!dir.create(lock, showWarnings = FALSE)) return(invisible(FALSE))
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  changed <- character()
  for (sheet in grep("^INV_", names(DATA_FILES), value = TRUE)) {
    path <- file.path(data_root, DATA_FILES[[sheet]]); if (!file.exists(path)) next
    df <- tryCatch(strip_internal_columns(read_first_sheet(path)), error = function(e) NULL); if (is.null(df)) next
    add <- setdiff(p3_columns_for(sheet, df), names(df)); if (!length(add)) next
    stamp <- paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", sample.int(999999, 1))
    dir.create(file.path(backup_root, "phase3_columns", stamp), recursive = TRUE, showWarnings = FALSE)
    file.copy(path, file.path(backup_root, "phase3_columns", stamp, basename(path)), overwrite = TRUE)
    write_module_file(p3_ensure_cols(df, add), path, sheet); changed <- c(changed, sheet)
  }
  if (length(changed)) message("Phase 3: added columns to ", paste(changed, collapse = ", "), ".")
  invisible(changed)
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
ln2_is_mine <- function(owner, keys) { o <- tolower(trimws(as.character(owner))); nzchar(o) & (o %in% keys | sub(" .*$", "", o) %in% keys) }

# ---- 4. Verify on touch ---------------------------------------------------------------------------------------------------
# Handling an item (quick -1, tank take out, count confirmation) stamps today as Last Verified Date.
inventory_mark_verified <- function(store, sheet, item_id, today = format(Sys.Date(), "%Y-%m-%d")) {
  df <- get_sheet(store, sheet); idc <- find_col(df, c("^Item ID$")); if (is.null(idc)) return(invisible(FALSE))
  i <- which(trimws(as.character(df[[idc]])) == trimws(item_id)); if (length(i) != 1L) return(invisible(FALSE))
  df <- p3_ensure_cols(df, p3_verify_columns); df[["Last Verified Date"]][i] <- today
  if (nzchar(trimws(as.character(df[["Legacy Status"]][i] %||% "")))) df[["Legacy Status"]][i] <- ""   # a handled item is no longer legacy / unverified
  set_sheet(store, sheet, df); invisible(TRUE)
}
# One-click "-1": reduce stock by qty (never below 0), stamp Last Verified Date, write a Usage row. Returns list(old, new, usage_id).
inventory_quick_take <- function(store, sheet, item_id, user, qty = 1, today = format(Sys.Date(), "%Y-%m-%d"), purpose = "Quick take out (-1)") {
  df <- get_sheet(store, sheet); idc <- find_col(df, c("^Item ID$")); sc <- inventory_stock_column(df)
  if (is.null(idc) || is.null(sc)) stop("This item has no stock quantity.")
  i <- which(trimws(as.character(df[[idc]])) == trimws(item_id)); if (length(i) != 1L) stop("Item not found. Refresh and try again.")
  old <- stock_num(df[[sc]][i]); if (is.na(old)) old <- 0
  if (old < qty) stop("Stock is already ", stock_fmt(old), ". Count it and correct the quantity first.")
  new <- old - qty; df <- p3_ensure_cols(df, p3_verify_columns)
  df[[sc]][i] <- stock_fmt(new); df[["Last Verified Date"]][i] <- today; df[["Legacy Status"]][i] <- ""
  for (dc in intersect(c("Last Updated", gulab_inv_date_col), names(df))) df[[dc]][i] <- today
  set_sheet(store, sheet, df)
  nm <- find_col(df, c("^Item Name$", "^Name$"))
  stock_ledger_append(store, list(list(`Item ID` = item_id, `Item Name` = if (!is.null(nm)) as.character(df[[nm]][i]) else "", User = user, Quantity = stock_fmt(-qty), Purpose = purpose,
    `Entry Type` = "Quick Take Out", Category = sheet, `Book Quantity` = stock_fmt(old), `Counted Quantity` = stock_fmt(new), `Entry Time` = format(Sys.time(), "%H:%M"))))
  usage_id <- tail(stock_ledger_normalize(get_sheet(store, "Usage"))[["Usage ID"]], 1)
  list(old = old, new = new, usage_id = usage_id)
}
# Undo of a quick take: put the quantity back and mark the Usage row voided.
inventory_quick_undo <- function(store, sheet, item_id, usage_id, user) {
  df <- get_sheet(store, sheet); idc <- find_col(df, c("^Item ID$")); sc <- inventory_stock_column(df)
  i <- which(trimws(as.character(df[[idc]])) == trimws(item_id)); if (length(i) != 1L) stop("Item not found.")
  led <- stock_ledger_normalize(get_sheet(store, "Usage")); k <- match(usage_id, led[["Usage ID"]]); if (is.na(k)) stop("Usage entry not found.")
  if (identical(led[["Entry Type"]][k], "Quick Take Out (undone)")) stop("Already undone.")
  q <- abs(stock_num(led[["Quantity"]][k])); old <- stock_num(df[[sc]][i]); if (is.na(old)) old <- 0
  df[[sc]][i] <- stock_fmt(old + q); set_sheet(store, sheet, df)
  led[["Entry Type"]][k] <- "Quick Take Out (undone)"; led[["Purpose"]][k] <- paste(led[["Purpose"]][k], "- undone by", user); set_sheet(store, "Usage", led)
  invisible(old + q)
}
inventory_verified_badge <- function(last_verified, legacy = "", today = Sys.Date(), stale_days = 90L) {
  d <- suppressWarnings(parse_flexible_date(as.character(last_verified))); lg <- trimws(as.character(legacy)); lg[is.na(lg)] <- ""
  out <- ifelse(nzchar(lg), "Legacy / Unverified", ifelse(is.na(d), "", ifelse(as.numeric(today - d) > stale_days, paste0("Verified ", format(d, "%Y-%m-%d")), paste0("✓ Verified ", format(d, "%m-%d")))))
  out
}
# Weekly smart micro-count: risk-ordered list of at most n items. Reasons, in priority order:
# low stock (<= 2), not verified for more than 90 days, newly received and not yet verified. Legacy-flagged items are left out.
micro_count_candidates <- function(store, definitions, n = 8L, today = Sys.Date(), stale_days = 90L, low_stock = 2, seed = as.integer(format(today, "%G%V"))) {
  rows <- list()
  for (key in names(definitions)) {
    def <- definitions[[key]]; if (!is.null(def$row_filter) || def$sheet %in% c("INV_PC", "INV_Equipment", cell_line_sheets)) next   # cell lines / PDXs are counted from the tank layout, not from a shelf count
    df <- tryCatch(get_sheet(store, def$sheet), error = function(e) NULL); if (is.null(df) || !nrow(df)) next
    idc <- find_col(df, c("^Item ID$")); sc <- inventory_stock_column(df); nm <- find_col(df, c("^Item Name$", "^Name$")); if (is.null(idc) || is.null(sc)) next
    lc <- inventory_primary_location_column(df)
    lv <- if ("Last Verified Date" %in% names(df)) suppressWarnings(parse_flexible_date(as.character(df[["Last Verified Date"]]))) else rep(as.Date(NA), nrow(df))
    lg <- if ("Legacy Status" %in% names(df)) trimws(as.character(df[["Legacy Status"]])) else rep("", nrow(df)); lg[is.na(lg)] <- ""
    stock <- stock_num(df[[sc]]); stock[is.na(stock)] <- 0
    recv <- if ("Received Date" %in% names(df)) suppressWarnings(parse_flexible_date(as.character(df[["Received Date"]]))) else rep(as.Date(NA), nrow(df))
    age <- as.numeric(today - lv)
    ids <- trimws(as.character(df[[idc]])); ok <- nzchar(ids) & !is.na(ids) & !nzchar(lg)
    low <- ok & stock <= low_stock & stock >= 0
    old <- ok & (is.na(lv) | age > stale_days) & stock > 0
    fresh <- ok & !is.na(recv) & as.numeric(today - recv) <= 30 & (is.na(lv) | lv < recv)
    reason <- ifelse(low, "Low stock", ifelse(fresh, "Newly received", ifelse(old, ifelse(is.na(lv), "Never verified", paste0("Not verified for ", round(age), " days")), "")))
    prio <- ifelse(low, 1L, ifelse(fresh, 2L, ifelse(old, 3L, 9L)))
    k <- which(reason != "" & ok); if (!length(k)) next
    rows[[key]] <- data.frame(key = key, sheet = def$sheet, `Item ID` = ids[k], Item = if (!is.null(nm)) as.character(df[[nm]][k]) else ids[k], Stock = stock[k],
      Location = if (!is.null(lc)) as.character(df[[lc]][k]) else "", Reason = reason[k], Priority = prio[k], Age = ifelse(is.na(age[k]), 9999, age[k]), check.names = FALSE, stringsAsFactors = FALSE)
  }
  if (!length(rows)) return(data.frame(key = character(), sheet = character(), `Item ID` = character(), Item = character(), Stock = numeric(), Location = character(), Reason = character(), Priority = integer(), Age = numeric(), check.names = FALSE))
  d <- do.call(rbind, rows); rownames(d) <- NULL
  set.seed(seed); d <- d[order(d$Priority, -d$Age, stats::runif(nrow(d))), , drop = FALSE]
  utils::head(d, max(1L, as.integer(n)))
}
# Count confirmation: matches = book quantity stays, otherwise the counted quantity replaces it; both stamp Last Verified Date and leave a Usage row.
inventory_count_confirm <- function(store, sheet, item_id, counted = NULL, user = "", note = "", today = format(Sys.Date(), "%Y-%m-%d")) {
  df <- get_sheet(store, sheet); idc <- find_col(df, c("^Item ID$")); sc <- inventory_stock_column(df)
  i <- which(trimws(as.character(df[[idc]])) == trimws(item_id)); if (length(i) != 1L) stop("Item not found.")
  old <- stock_num(df[[sc]][i]); if (is.na(old)) old <- 0
  new <- if (is.null(counted)) old else stock_num(counted); if (is.na(new) || new < 0) stop("Enter a valid counted quantity (0 or more).")
  df <- p3_ensure_cols(df, p3_verify_columns); df[["Last Verified Date"]][i] <- today; df[["Legacy Status"]][i] <- ""
  if (new != old) { df[[sc]][i] <- stock_fmt(new); for (dc in intersect(c("Last Updated", gulab_inv_date_col), names(df))) df[[dc]][i] <- today }
  set_sheet(store, sheet, df)
  if (new != old) stock_ledger_append(store, stock_count_rows(item_id, old, new, note, sheet, user, as.Date(today))) else
    stock_ledger_append(store, list(list(`Item ID` = item_id, User = user, Quantity = "0", Purpose = paste0("Micro-count: book = shelf", if (nzchar(note)) paste0(" (", note, ")") else ""), `Entry Type` = "Count Confirmed", Category = sheet, `Book Quantity` = stock_fmt(old), `Counted Quantity` = stock_fmt(new))))
  invisible(list(old = old, new = new))
}
inventory_set_legacy <- function(store, sheet, item_id, legacy = TRUE) {
  df <- get_sheet(store, sheet); idc <- find_col(df, c("^Item ID$")); i <- which(trimws(as.character(df[[idc]])) == trimws(item_id)); if (length(i) != 1L) stop("Item not found.")
  df <- p3_ensure_cols(df, p3_verify_columns); df[["Legacy Status"]][i] <- if (isTRUE(legacy)) "Legacy / Unverified" else ""
  set_sheet(store, sheet, df); invisible(TRUE)
}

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
label_html_doc <- function(labels, preset, copies = 1L, title = "Labels", autoprint = FALSE) {
  copies <- max(1L, min(50L, as.integer(copies)))
  esc <- function(x) htmltools::htmlEscape(x); f <- preset$font
  one <- function(l) sprintf('<div class="lbl"><div class="l1" style="font-size:%.2fpt">%s</div><div class="l2" style="font-size:%.2fpt">%s</div><div class="l3" style="font-size:%.2fpt">%s</div><div class="l4" style="font-size:%.2fpt">%s</div></div>',
    f * 1.18, esc(l[1]), f * 0.96, esc(l[2]), f * 0.9, esc(l[3]), f * 0.7, esc(l[4]))
  body <- paste(unlist(lapply(labels, function(l) rep(one(l), copies))), collapse = "")
  css <- sprintf("@page{size:%.1fmm %.1fmm;margin:0}*{box-sizing:border-box}html,body{margin:0;padding:0;font-family:Arial,Helvetica,sans-serif;color:#000}.lbl{width:%.1fmm;height:%.1fmm;padding:%.1fmm %.1fmm;overflow:hidden;page-break-after:always;break-after:page;display:flex;flex-direction:column;justify-content:space-between}.lbl div{white-space:nowrap;overflow:hidden;text-overflow:clip;line-height:1.12}.l1{font-weight:800}.l2{font-weight:600}.l3{font-weight:400}.l4{font-weight:400;color:#222}@media screen{body{background:#f3f4f6;padding:6px}.lbl{background:#fff;border:1px solid #cfd4dc;margin:0 6px 6px 0;display:inline-flex;vertical-align:top;page-break-after:auto;break-after:auto}}",
    preset$w, preset$h, preset$w, preset$h, min(1.2, preset$h * 0.06), min(1.6, preset$w * 0.06))
  paste0('<!DOCTYPE html><html><head><meta charset="utf-8"><title>', esc(title), '</title><style>', css, '</style></head><body>', body,
    if (isTRUE(autoprint)) '<script>window.onload=function(){setTimeout(function(){window.print();},250);};</script>' else '', '</body></html>')
}
# Server helper: registers the label dialog of a module. Returns open(labels) where labels = list of 4-element character vectors.
label_dialog_server <- function(input, output, session, store) {
  ns <- session$ns; cur <- shiny::reactiveVal(list())
  can_tune <- function() inventory_can_add(store) || isTRUE(tryCatch(store$access_profile()$permissions[["Manage Inventory"]], error = function(e) FALSE))
  preset_now <- shiny::reactive({ p <- label_presets(); k <- input$lbl_preset %||% "tube"; if (!k %in% names(p)) k <- "tube"; p[[k]] })
  output$lbl_preview <- shiny::renderUI({
    l <- cur(); if (!length(l)) return(NULL)
    pr <- preset_now(); cp <- suppressWarnings(as.integer(input$lbl_copies %||% 1L)); if (is.na(cp)) cp <- 1L
    shiny::tagList(shiny::div(class = "lbl-note", paste0(length(l) * max(1L, cp), " label(s), ", pr$w, " x ", pr$h, " mm")),
      htmltools::tags$iframe(class = "lbl-frame", srcdoc = label_html_doc(l[seq_len(min(length(l), 6L))], pr, min(max(1L, cp), 1L), "Preview"), style = sprintf("width:100%%;height:%dpx;border:1px solid #e5e7eb;border-radius:6px", as.integer(min(260, max(110, pr$h * 4 + 40))))))
  })
  open <- function(labels, preset = "tube", copies = 1L) {
    cur(labels); p <- label_presets()
    shiny::showModal(shiny::modalDialog(title = "Print label", size = "m", easyClose = TRUE,
      shiny::div(class = "lbl-controls",
        shiny::selectInput(ns("lbl_preset"), "Label", stats::setNames(names(p), vapply(p, function(z) z$name, "")), selected = preset, width = "100%"),
        shiny::numericInput(ns("lbl_copies"), "Copies per tube", value = copies, min = 1, max = 50, step = 1, width = "100%")),
      shiny::uiOutput(ns("lbl_preview")),
      htmltools::tags$details(class = "more-details", htmltools::tags$summary("Label size (mm) and font"),
        shiny::div(class = "lbl-controls", shiny::numericInput(ns("lbl_w"), "Width", p[[preset]]$w, min = 10, max = 120, width = "100%"), shiny::numericInput(ns("lbl_h"), "Height", p[[preset]]$h, min = 8, max = 120, width = "100%"),
          shiny::numericInput(ns("lbl_f"), "Font (pt)", p[[preset]]$font, min = 3, max = 30, step = 0.5, width = "100%")),
        shiny::actionButton(ns("lbl_save"), "Save size", class = "btn-light")),
      shiny::div(class = "task-note", "Set the printer to the Dymo label size and 100% scale (no margins)."),
      footer = shiny::tagList(shiny::modalButton("Close"), shiny::actionButton(ns("lbl_print"), "Print", class = "btn-primary"))))
  }
  shiny::observeEvent(input$lbl_preset, { p <- label_presets()[[input$lbl_preset]]; if (!is.null(p)) { shiny::updateNumericInput(session, "lbl_w", value = p$w); shiny::updateNumericInput(session, "lbl_h", value = p$h); shiny::updateNumericInput(session, "lbl_f", value = p$font) } }, ignoreInit = TRUE)
  shiny::observeEvent(input$lbl_save, tryCatch({ if (!can_tune()) stop("You do not have permission to change label sizes."); label_presets_save(input$lbl_preset, input$lbl_w, input$lbl_h, input$lbl_f); shiny::showNotification("Label size saved.", type = "message") }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error")))
  shiny::observeEvent(input$lbl_print, {
    l <- cur(); if (!length(l)) return(); pr <- preset_now(); cp <- suppressWarnings(as.integer(input$lbl_copies %||% 1L)); if (is.na(cp)) cp <- 1L
    pr$w <- suppressWarnings(as.numeric(input$lbl_w %||% pr$w)); pr$h <- suppressWarnings(as.numeric(input$lbl_h %||% pr$h)); pr$font <- suppressWarnings(as.numeric(input$lbl_f %||% pr$font))
    if (any(!is.finite(c(pr$w, pr$h, pr$font)))) return(shiny::showNotification("Check the label size.", type = "error"))
    session$sendCustomMessage("gulab.printLabels", list(html = label_html_doc(l, pr, cp, "Labels", autoprint = TRUE)))
    safe_append_audit_log(store, "Label print", "Label", record_id = paste(vapply(l, `[`, "", 1), collapse = ", "), details = paste0(length(l), " tube(s) x ", cp, ", ", pr$w, "x", pr$h, " mm"))
  })
  open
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
# Hover card shared by every grid: title, optional passage chip and a list of (label, value) rows; empty values are dropped.
grid_bubble_html <- function(name, passage = "", rows = list(), badges = character()) {
  rows <- Filter(function(r) nzchar(trimws(as.character(r[[2]] %||% ""))), rows)
  paste0('<div class="lt-h"><span class="lt-t">', htmltools::htmlEscape(name), '</span>', if (nzchar(label_passage_text(passage))) paste0('<span class="lt-p">', htmltools::htmlEscape(label_passage_text(passage)), '</span>') else "", '</div>',
    paste(vapply(rows, function(r) ln2_tip_row(r[[1]], as.character(r[[2]])), ""), collapse = ""),
    if (length(badges)) paste0('<div class="lt-q">', paste(badges, collapse = ""), '</div>') else "")
}
# Renders one box. s = slot rows of this box (Slot, Material, Passage, Date, Person, Amount, Note, "Item ID"); tips = named character vector slot -> bubble html.
grid_box_ui <- function(s, rows, cols, ns_sel, ns_dbl, tips = character(), dim_tokens = character(), selected = character()) {
  hue <- if (nrow(s)) ln2_hue(s$Material) else integer()
  txt <- if (nrow(s)) tolower(paste(s$Material, s$Passage, s$Person, s$Date, s$Note)) else character()
  cells <- lapply(seq_len(rows * cols), function(k) {
    i <- match(as.character(k), s$Slot); nm <- grid_slot_name(k, cols)
    click <- sprintf("var b=this;var g=b.closest('.ln2-slotgrid');var was=b.classList.contains('is-sel');[].forEach.call(g.querySelectorAll('.is-sel'),function(x){x.classList.remove('is-sel')});if(!was)b.classList.add('is-sel');Shiny.setInputValue('%s',[].map.call(g.querySelectorAll('.is-sel'),function(x){return x.getAttribute('data-k')}),{priority:'event'});", ns_sel)
    dbl <- sprintf("Shiny.setInputValue('%s',%d,{priority:'event'})", ns_dbl, k); sel <- as.character(k) %in% selected
    if (is.na(i)) return(htmltools::tags$button(type = "button", class = paste("ln2-slot is-empty", if (length(dim_tokens)) "is-dim", if (sel) "is-sel"), onclick = click, ondblclick = dbl, `data-k` = k, title = paste0("Slot ", nm, " - empty"), htmltools::tags$span(class = "ln2-slot-n", nm)))
    hit <- length(dim_tokens) && all(vapply(dim_tokens, function(t) grepl(t, txt[i], fixed = TRUE), logical(1)))
    sub <- paste(c(label_passage_text(s$Passage[i]), if (!is.na(suppressWarnings(as.Date(s$Date[i])))) format(as.Date(s$Date[i]), "%m/%d/%y")), collapse = " ")
    htmltools::tags$button(type = "button", class = paste("ln2-slot", if (sel) "is-sel", if (length(dim_tokens) && hit) "is-hit" else if (length(dim_tokens)) "is-dim"), style = sprintf("--h:%d", hue[i]), onclick = click, ondblclick = dbl, `data-k` = k,
      `data-ln2tip` = paste0('<div class="lt-slot">Slot ', nm, '</div>', (if (as.character(k) %in% names(tips)) tips[[as.character(k)]] else htmltools::htmlEscape(s$Material[i])), '<div class="lt-foot">Click to select, double-click for details</div>'),
      htmltools::tags$span(class = "ln2-slot-n", nm), htmltools::tags$span(class = "ln2-slot-m", s$Material[i]), htmltools::tags$span(class = "ln2-slot-d", sub))
  })
  htmltools::tags$div(class = "ln2-slotgrid", style = sprintf("grid-template-columns:repeat(%d,minmax(0,1fr));grid-auto-rows:clamp(44px,calc((100vh - 330px) / %d - 5px),84px)", cols, rows), cells)
}
# Freezer / fridge layout settings read from one INV_Equipment row.
freezer_config <- function(row) {
  g <- function(n) if (n %in% names(row)) trimws(as.character(row[[n]][1])) else ""
  num <- function(x, d) { v <- suppressWarnings(as.integer(x)); if (is.na(v) || v < 1L || v > 60L) d else v }
  list(enabled = tolower(g("Enable Spatial Layout")) %in% c("yes", "y", "true", "1"), racks = num(g("Layout Racks"), 4L), boxes = num(g("Layout Boxes per Rack"), 6L),
       dims = grid_dims(g("Layout Grid")), name = g("Equipment Name"), id = g("Item ID"))
}
freezer_containers <- function(store) {
  df <- tryCatch(get_sheet(store, "INV_Equipment"), error = function(e) NULL); if (is.null(df) || !nrow(df) || !"Item ID" %in% names(df)) return(list())
  out <- list(); nm <- find_col(df, c("^Equipment Name$", "^Item Name$"))
  for (i in seq_len(nrow(df))) { cf <- freezer_config(df[i, , drop = FALSE]); if (cf$enabled) { if (!nzchar(cf$name) && !is.null(nm)) cf$name <- as.character(df[[nm]][i]); out[[cf$id]] <- cf } }
  out
}
# PM / calibration status of one equipment row: "" / "due soon" (<= 30 days) / "overdue".
pm_due_status <- function(due, today = Sys.Date(), soon_days = 30L) {
  d <- suppressWarnings(parse_flexible_date(as.character(due))); n <- as.numeric(d - today)
  ifelse(is.na(d), "", ifelse(n < 0, "overdue", ifelse(n <= soon_days, "due soon", "")))
}
freezer_layout_ui <- function(id) {
  ns <- shiny::NS(id)
  v <- tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0")
  shiny::div(class = "gulab-ln2-page freezer-layout",
    htmltools::tags$head(htmltools::tags$link(rel = "stylesheet", href = paste0("ln2.css?v=", v)), htmltools::tags$script(src = paste0("ln2-tip.js?v=", v), defer = NA)),
    shiny::div(class = "ln2-toolbar", shiny::uiOutput(ns("pickers"), inline = TRUE), shiny::div(class = "asset-find-filter ln2-search", shiny::textInput(ns("vsearch"), NULL, placeholder = "Find a vial or item...", width = "100%")), shiny::div(class = "ln2-map-actions", shiny::uiOutput(ns("actions")))),
    shiny::uiOutput(ns("summary")), shiny::uiOutput(ns("grid")))
}
freezer_layout_server <- function(id, store, active = function() TRUE) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns; tick <- shiny::reactiveVal(0L); sel <- shiny::reactiveVal(NULL)
    open_label <- label_dialog_server(input, output, session, store)
    me <- function() tryCatch(stock_user(store), error = function(e) "")
    can_edit <- function() has_permission(store, "Manage Inventory")
    conts <- shiny::reactive({ shiny::req(isTRUE(active())); tick(); freezer_containers(store) })
    cur <- shiny::reactive({ cs <- conts(); k <- input$cont %||% names(cs)[1]; if (is.null(k) || !k %in% names(cs)) NULL else cs[[k]] })
    slots <- shiny::reactive({ tick(); cf <- cur(); if (is.null(cf)) ln2_slots_read()[0, ] else ln2_slots_read(cf$id) })
    output$pickers <- shiny::renderUI({
      cs <- conts(); if (!length(cs)) return(shiny::div(class = "task-note", "No freezer has Enable Spatial Layout = Yes yet. Edit a piece of equipment under Lab equipment, set Enable Spatial Layout to Yes and give it Layout Racks / Layout Boxes per Rack / Layout Grid."))
      cf <- cur(); sh <- shiny::isolate(input$rack %||% "1")
      shiny::tagList(shiny::selectInput(ns("cont"), NULL, stats::setNames(names(cs), vapply(cs, function(z) z$name, "")), selected = shiny::isolate(input$cont %||% names(cs)[1]), width = "230px"),
        shiny::selectInput(ns("rack"), NULL, stats::setNames(as.character(seq_len(cf$racks)), paste("Rack / shelf", seq_len(cf$racks))), selected = if (sh %in% as.character(seq_len(cf$racks))) sh else "1", width = "150px"),
        shiny::selectInput(ns("box"), NULL, stats::setNames(as.character(seq_len(cf$boxes)), paste("Box", seq_len(cf$boxes))), selected = shiny::isolate(input$box %||% "1"), width = "110px"))
    })
    cell_lines <- shiny::reactive({ tick(); ln2_cell_lines(store) })
    output$summary <- shiny::renderUI({
      cf <- cur(); if (is.null(cf)) return(NULL); s <- slots(); cap <- cf$dims[1] * cf$dims[2]
      per_box <- table(factor(paste0(s$Rack, "|", s$Box), levels = as.vector(outer(seq_len(cf$boxes), seq_len(cf$racks), function(b, r) paste0(r, "|", b)))))
      r <- input$rack %||% "1"
      shiny::div(class = "ln2-chips", shiny::span(class = "ln2-chip", paste0(nrow(s), " vials in ", cf$name)),
        lapply(seq_len(cf$boxes), function(b) { n <- as.integer(per_box[[paste0(r, "|", b)]]); shiny::tags$button(type = "button", class = paste("ln2-lvl", if (identical(input$box %||% "1", as.character(b))) "is-on" else if (n == 0L) "is-empty"), onclick = sprintf("Shiny.setInputValue('%s','%d',{priority:'event'})", ns("box_pick"), b), title = paste0("Box ", b, ": ", n, " of ", cap, " slots in use"),
          shiny::span(class = "ln2-lvl-t", b), shiny::span(class = "ln2-lvl-n", if (n == 0L) "-" else n), shiny::span(class = "ln2-lvl-m", shiny::span(style = sprintf("width:%d%%", as.integer(round(100 * n / cap)))))) }))
    })
    shiny::observeEvent(input$box_pick, shiny::updateSelectInput(session, "box", selected = as.character(input$box_pick)))
    shiny::observeEvent(list(input$cont, input$rack, input$box), sel(NULL), ignoreInit = TRUE)
    output$grid <- shiny::renderUI({
      cf <- cur(); if (is.null(cf)) return(NULL); r <- input$rack %||% "1"; b <- input$box %||% "1"; s <- slots(); s <- s[s$Rack == r & s$Box == b, , drop = FALSE]
      cl <- cell_lines(); tips <- vapply(seq_len(nrow(s)), function(i) { j <- match(trimws(s[["Item ID"]][i]), cl[["Item ID"]])
        grid_bubble_html(s$Material[i], s$Passage[i], list(list("Frozen / stored", s$Date[i]), list("Remaining", s$Amount[i]), list("Owner", s$Person[i]), list("Item ID", s[["Item ID"]][i]), list("Note", s$Note[i])),
          if (!is.na(j)) character() else ln2_tip_badge("Not linked to an inventory record", "na")) }, "")
      names(tips) <- s$Slot; q <- trimws(input$vsearch %||% "")
      grid_box_ui(s, cf$dims[1], cf$dims[2], ns("slot_sel"), ns("slot_click"), tips, if (nzchar(q)) inventory_search_tokens(q) else character())
    })
    output$actions <- shiny::renderUI({
      cf <- cur(); if (is.null(cf)) return(NULL); ks <- as.character(unlist(input$slot_sel)); s <- slots(); filled <- s$Slot[s$Rack == (input$rack %||% "1") & s$Box == (input$box %||% "1")]
      nf <- sum(ks %in% filled); ne <- sum(!ks %in% filled)
      b <- function(lbl, evt, ok, cls) shiny::tags$button(type = "button", class = paste("btn btn-sm ln2-rowbtn", cls), disabled = if (!ok) NA else NULL, onclick = sprintf("Shiny.setInputValue('%s',Date.now(),{priority:'event'})", ns(evt)), lbl)
      shiny::div(class = "ln2-actbar", shiny::span(class = "ln2-actmsg", if (!length(ks)) "Click a slot" else paste0(length(ks), " selected")),
        b("Take out", "act_take", nf > 0L && ne == 0L, "ln2-out"), b("Put in", "act_put", ne > 0L && nf == 0L && can_edit(), "ln2-in"), b("Print label", "act_label", nf > 0L && ne == 0L, ""))
    })
    ctx <- function() list(cf = cur(), r = input$rack %||% "1", b = input$box %||% "1", ks = sort(as.integer(unlist(input$slot_sel))))
    shiny::observeEvent(input$slot_click, { x <- ctx(); k <- as.integer(input$slot_click); s <- slots(); i <- which(s$Rack == x$r & s$Box == x$b & s$Slot == as.character(k))
      if (length(i)) { r <- s[i[1], ]; shiny::showModal(shiny::modalDialog(title = paste0(x$cf$name, " - ", grid_slot_name(k, x$cf$dims[2])), easyClose = TRUE, shiny::HTML(paste0('<div class="ln2-tipbox-static">', grid_bubble_html(r$Material, r$Passage, list(list("Date", r$Date), list("Owner", r$Person), list("Amount", r$Amount), list("Item ID", r[["Item ID"]]), list("Note", r$Note))), '</div>')), footer = shiny::modalButton("Close"))) }
      else { sel(list(k)); shiny::updateTextInput(session, "vsearch", value = input$vsearch %||% ""); put_dialog(x, k) } })
    put_dialog <- function(x, ks) {
      if (!can_edit()) return(shiny::showNotification("You have view-only access to layouts.", type = "warning"))
      cl <- cell_lines(); ch <- if (nrow(cl)) stats::setNames(cl[["Item ID"]], paste0(cl$Name, "  [", cl[["Item ID"]], "]")) else character()
      shiny::showModal(shiny::modalDialog(title = paste0("Put in ", length(ks), " vial(s) - ", x$cf$name, ", rack ", x$r, ", box ", x$b), size = "m", easyClose = FALSE,
        shiny::selectizeInput(ns("p_item"), "Item (cell line / PDX, or type a name)", choices = c("", ch), width = "100%", options = list(create = TRUE, createOnBlur = TRUE, placeholder = "Search or type a name")),
        shiny::div(class = "ln2-two", shiny::textInput(ns("p_passage"), "Passage / dilution", "", width = "100%"), shiny::textInput(ns("p_amount"), "Amount remaining", "", width = "100%")),
        shiny::div(class = "ln2-two", shiny::textInput(ns("p_owner"), "Owner", ln2_user_name(store, me()), width = "100%"), suppressWarnings(shiny::dateInput(ns("p_date"), "Date", Sys.Date(), width = "100%"))),
        htmltools::tags$details(class = "more-details", htmltools::tags$summary("More details (Optional)"), shiny::textInput(ns("p_note"), "Note", "", width = "100%")),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("p_ok"), "Put in", class = "btn-primary"))))
    }
    shiny::observeEvent(input$act_put, { x <- ctx(); sel(as.list(x$ks)); put_dialog(x, x$ks) })
    shiny::observeEvent(input$p_ok, tryCatch({
      x <- ctx(); ks <- unlist(sel()); if (!length(ks)) ks <- x$ks; if (!can_edit()) stop("You have view-only access to layouts.")
      m <- trimws(input$p_item %||% ""); if (!nzchar(m)) stop("Pick or type the item.")
      cl <- cell_lines(); id <- if (m %in% cl[["Item ID"]]) m else ""; nm <- if (nzchar(id)) cl$Name[match(id, cl[["Item ID"]])] else m
      now <- format(Sys.time(), "%Y-%m-%d %H:%M"); d_in <- if (length(input$p_date) && !is.na(input$p_date)) as.character(input$p_date) else format(Sys.Date())
      ln2_slots_edit(function(d) { used <- d$Slot[d$Tank == x$cf$id & d$Rack == x$r & d$Box == x$b]; if (any(as.character(ks) %in% used)) stop("One of those slots is already filled. Refresh.")
        add <- do.call(rbind, lapply(ks, function(k) data.frame(Tank = x$cf$id, Rack = x$r, Box = x$b, Slot = as.character(k), Material = nm, Passage = trimws(input$p_passage %||% ""), Amount = trimws(input$p_amount %||% ""), Source = "", Person = trimws(input$p_owner %||% ""), Date = d_in, `Item ID` = id, Note = trimws(input$p_note %||% ""), Original = "", Updated = now, `Updated By` = me(), check.names = FALSE, stringsAsFactors = FALSE)))
        rbind(d, ln2_fill_cols(add)) })
      if (nzchar(id)) ln2_sync_inventory(store, id)
      safe_append_audit_log(store, "Freezer put in", "Layout", record_id = if (nzchar(id)) id else nm, details = paste0(x$cf$name, " R", x$r, "-B", x$b, " x", length(ks)))
      shiny::removeModal(); sel(NULL); tick(tick() + 1L); shiny::showNotification(paste0("Put ", length(ks), " x ", nm, " into ", x$cf$name), type = "message")
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error")))
    shiny::observeEvent(input$act_take, tryCatch({
      x <- ctx(); s <- slots(); keys <- as.character(x$ks); hit <- s[s$Rack == x$r & s$Box == x$b & s$Slot %in% keys, , drop = FALSE]; if (!nrow(hit)) stop("Select filled slots.")
      ln2_slots_edit(function(d) { h <- d$Tank == x$cf$id & d$Rack == x$r & d$Box == x$b & d$Slot %in% keys; if (sum(h) < length(keys)) stop("A slot was already emptied. Refresh."); d[!h, , drop = FALSE] })
      for (id in unique(trimws(hit[["Item ID"]][nzchar(trimws(hit[["Item ID"]]))]))) {
        n <- sum(trimws(hit[["Item ID"]]) == id)
        stock_ledger_append(store, list(list(`Item ID` = id, `Item Name` = hit$Material[match(id, trimws(hit[["Item ID"]]))], User = me(), Quantity = stock_fmt(-n), Purpose = paste0("Take out of ", x$cf$name, " R", x$r, "-B", x$b), `Entry Type` = "Tank Take Out", `Source ID` = x$cf$id, `Entry Time` = format(Sys.time(), "%H:%M"))))
        ln2_sync_inventory(store, id, verified = TRUE) }
      safe_append_audit_log(store, "Freezer take out", "Layout", record_id = paste(hit$Material, collapse = ", "), details = paste0(x$cf$name, " R", x$r, "-B", x$b, " x", nrow(hit)))
      sel(NULL); tick(tick() + 1L); shiny::showNotification(paste0("Took out ", nrow(hit), " vial(s)."), type = "message")
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error")))
    shiny::observeEvent(input$act_label, { x <- ctx(); s <- slots(); hit <- s[s$Rack == x$r & s$Box == x$b & s$Slot %in% as.character(x$ks), , drop = FALSE]; if (!nrow(hit)) return()
      open_label(lapply(seq_len(nrow(hit)), function(i) label_lines(hit$Material[i], hit$Passage[i], hit$Date[i], label_position_text(x$cf$name, x$r, x$b, hit$Slot[i], x$cf$dims[2]), hit$Person[i]))) })
  })
}

# ---- 4b. Inventory list decoration: Verified badge, one-click -1, View in Layout ----------------------------------------------
html_cols_phase3 <- c("Verified", "Take out", "Layout", "Next PM / Calibration Due")
inventory_decorate_display <- function(display, sheet, today = Sys.Date()) {
  if (!"Item ID" %in% names(display) || !nrow(display)) return(display)
  stock_col <- inventory_stock_column(display); is_cell <- sheet %in% cell_line_sheets
  extra <- list()
  if (any(c("Last Verified Date", "Legacy Status") %in% names(display))) {
    b <- inventory_verified_badge(if ("Last Verified Date" %in% names(display)) display[["Last Verified Date"]] else rep("", nrow(display)), if ("Legacy Status" %in% names(display)) display[["Legacy Status"]] else rep("", nrow(display)), today)
    extra[["Verified"]] <- ifelse(b == "", "", sprintf('<span class="inv-verified %s">%s</span>', ifelse(grepl("^Legacy", b), "is-legacy", ifelse(grepl("^✓", b), "is-ok", "is-old")), htmltools::htmlEscape(b)))
  }
  if (!is.null(stock_col) && !is_cell) {
    q <- stock_num(display[[stock_col]])
    extra[["Take out"]] <- ifelse(is.na(q) | q < 1, "", '<button type="button" class="btn btn-sm inv-minus" title="Take one out (-1). Undo within 5 seconds.">-1</button>')
  }
  if (is_cell) {
    loc <- paste(if ("Location Code" %in% names(display)) display[["Location Code"]] else "", if ("Location Detail" %in% names(display)) display[["Location Detail"]] else "")
    extra[["Layout"]] <- ifelse(grepl("TANK", loc, ignore.case = TRUE), '<button type="button" class="btn btn-sm inv-layout" title="Show these vials in the tank layout">\U0001F4CD View in Layout</button>', "")
  }
  if ("Next PM / Calibration Due" %in% names(display)) {   # yellow within 30 days, red when overdue
    v <- as.character(display[["Next PM / Calibration Due"]]); v[is.na(v)] <- ""; st <- pm_due_status(v, today)
    display[["Next PM / Calibration Due"]] <- ifelse(st == "", htmltools::htmlEscape(v), sprintf('<span class="pm-due %s">%s%s</span>', ifelse(st == "overdue", "is-over", "is-soon"), htmltools::htmlEscape(v), ifelse(st == "overdue", " (overdue)", " (due soon)")))
  }
  if (!length(extra)) return(display)
  place <- function(df, name, vec, after = NULL) {   # next to the stock column for -1; otherwise at the end (before Item ID when that is the last column)
    pos <- if (!is.null(after) && after %in% names(df)) match(after, names(df)) else if ("Item ID" %in% utils::tail(names(df), 2L)) match("Item ID", names(df)) - 1L else ncol(df)
    left <- names(df)[seq_len(pos)]; right <- setdiff(names(df), left); out <- cbind(df[left], stats::setNames(data.frame(vec, stringsAsFactors = FALSE), name), df[right]); out
  }
  loc_col <- inventory_primary_location_column(display)
  for (k in intersect(c("Verified", "Take out", "Layout"), names(extra))) display <- place(display, k, extra[[k]], after = if (identical(k, "Layout")) loc_col else stock_col)
  display
}
inventory_decorate_js <- function(ns, idx_id) sprintf("table.on('click','button.inv-minus',function(e){e.stopPropagation();var r=table.row($(this).closest('tr')).data();Shiny.setInputValue('%s',{id:r[%d],t:Date.now()},{priority:'event'});});table.on('click','button.inv-layout',function(e){e.stopPropagation();var r=table.row($(this).closest('tr')).data();Shiny.setInputValue('%s',{id:r[%d],t:Date.now()},{priority:'event'});});", ns("quick_take"), idx_id, ns("view_layout"), idx_id)
# First slot of an item (for View in Layout): list(tank, rack, box, name) or NULL
ln2_first_slot_of <- function(item_id) {
  sl <- ln2_slots_read(); s <- sl[trimws(sl[["Item ID"]]) == trimws(item_id) & grepl("^LN2-TANK-", sl$Tank), , drop = FALSE]; if (!nrow(s)) return(NULL)
  s <- s[order(s$Tank, suppressWarnings(as.integer(s$Rack)), suppressWarnings(as.integer(s$Box))), , drop = FALSE]
  list(tank = s$Tank[1], rack = s$Rack[1], box = s$Box[1], name = s$Material[1])
}

phase3_form_choices <- function(choices) {
  if (is.null(choices)) choices <- list()
  choices[["Enable Spatial Layout"]] <- c("No", "Yes")
  choices[["Layout Grid"]] <- c("9x9", "10x10", "8x12", "5x5")
  choices
}
