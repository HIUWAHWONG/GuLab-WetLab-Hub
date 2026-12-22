# Phase 3 helpers (v1.4.48): admin-only inventory creation, verify-on-touch, Dymo labels, generic box grids, release notes.
# Nothing here changes data unless a caller asks for it; every schema helper is idempotent.

# ---- 1. Who may create new inventory items ---------------------------------------------------------------------------
# Only inventory administrators add NEW items (rows) to any INV_* table. Everyone with "Manage Inventory" keeps the daily work
# (edit, take out, tank boxes, requisitions). Roles are compared in a spelling-tolerant way ("Super Admin" = "Super_Admin").
inventory_role_key <- function(x) gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(trimws(as.character(x %||% "")))))
inventory_admin_roles <- c("super_admin", "inventory_manager")
inventory_profile_can_add <- function(profile) policy_allows_profile(profile, "inventory.add")   # rule lives in R/auth_policy.R
inventory_can_add <- function(store) policy_allows(store, "inventory.add")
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
  if (grepl("^INV_", sheet) && !is.null(inventory_stock_column(df))) return(c(p3_verify_columns, inv_policy_cols))   # v1.10.0: + replenishment policy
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
    out <- p3_ensure_cols(df, add)
    new_policy <- intersect(add, inv_policy_cols)
    if (length(new_policy)) out <- inv_policy_fill(out, sheet, new_policy)   # first-time smart defaults, only for the columns just added
    write_module_file(out, path, sheet); changed <- c(changed, sheet)
  }
  if (length(changed)) message("Phase 3: added columns to ", paste(changed, collapse = ", "), ".")
  invisible(changed)
}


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
# One-click "+1" (v1.9.1): add qty to stock, stamp Last Verified / Last Updated, write a Usage row (negative usage = stock added). Returns list(old, new, usage_id).
inventory_quick_add <- function(store, sheet, item_id, user, qty = 1, today = format(Sys.Date(), "%Y-%m-%d")) {
  df <- get_sheet(store, sheet); idc <- find_col(df, c("^Item ID$")); sc <- inventory_stock_column(df)
  if (is.null(idc) || is.null(sc)) stop("This item has no stock quantity.")
  i <- which(trimws(as.character(df[[idc]])) == trimws(item_id)); if (length(i) != 1L) stop("Item not found. Refresh and try again.")
  old <- stock_num(df[[sc]][i]); if (is.na(old)) old <- 0
  new <- old + qty; df <- p3_ensure_cols(df, p3_verify_columns)
  df[[sc]][i] <- stock_fmt(new); df[["Last Verified Date"]][i] <- today; df[["Legacy Status"]][i] <- ""
  for (dc in intersect(c("Last Updated", gulab_inv_date_col), names(df))) df[[dc]][i] <- today
  set_sheet(store, sheet, df)
  nm <- find_col(df, c("^Item Name$", "^Name$"))
  stock_ledger_append(store, list(list(`Item ID` = item_id, `Item Name` = if (!is.null(nm)) as.character(df[[nm]][i]) else "", User = user, Quantity = stock_fmt(qty), Purpose = "Quick add (+1)",
    `Entry Type` = "Quick Add", Category = sheet, `Book Quantity` = stock_fmt(old), `Counted Quantity` = stock_fmt(new), `Entry Time` = format(Sys.time(), "%H:%M"))))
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
# v1.5.0: Undo for a micro-count confirm / correction. Snapshot the cells a confirm may touch, restore them on Undo.
inventory_verify_snapshot <- function(store, sheet, item_id) {
  df <- get_sheet(store, sheet); idc <- find_col(df, c("^Item ID$")); sc <- inventory_stock_column(df); i <- which(trimws(as.character(df[[idc]])) == trimws(item_id))
  if (length(i) != 1L) stop("Item not found.")
  cols <- intersect(c(sc, "Last Verified Date", "Legacy Status", "Last Updated", gulab_inv_date_col), names(df))
  list(sheet = sheet, id = item_id, cells = stats::setNames(lapply(cols, function(cn) as.character(df[[cn]][i])), cols), t = Sys.time())
}
inventory_verify_restore <- function(store, sheet, item_id, snap) {
  df <- get_sheet(store, sheet); idc <- find_col(df, c("^Item ID$")); i <- which(trimws(as.character(df[[idc]])) == trimws(item_id)); if (length(i) != 1L) stop("Item not found.")
  df <- p3_ensure_cols(df, p3_verify_columns)
  for (cn in names(snap$cells)) df[[cn]][i] <- snap$cells[[cn]]
  set_sheet(store, sheet, df); invisible(TRUE)
}
inventory_set_legacy <- function(store, sheet, item_id, legacy = TRUE) {
  df <- get_sheet(store, sheet); idc <- find_col(df, c("^Item ID$")); i <- which(trimws(as.character(df[[idc]])) == trimws(item_id)); if (length(i) != 1L) stop("Item not found.")
  df <- p3_ensure_cols(df, p3_verify_columns); df[["Legacy Status"]][i] <- if (isTRUE(legacy)) "Legacy / Unverified" else ""
  set_sheet(store, sheet, df); invisible(TRUE)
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

# PM / calibration status of one equipment row: "" / "due soon" (<= 30 days) / "overdue".
pm_due_status <- function(due, today = Sys.Date(), soon_days = 30L) {
  d <- suppressWarnings(parse_flexible_date(as.character(due))); n <- as.numeric(d - today)
  ifelse(is.na(d), "", ifelse(n < 0, "overdue", ifelse(n <= soon_days, "due soon", "")))
}
freezer_layout_server <- function(id, store, active = function() TRUE) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns; tick <- shiny::reactiveVal(0L); sel <- shiny::reactiveVal(NULL)
    open_label <- label_dialog_server(input, output, session, store)
    me <- function() tryCatch(stock_user(store), error = function(e) "")
    can_edit <- function() policy_allows(store, "inventory.edit")
    conts <- shiny::reactive({ shiny::req(isTRUE(active())); tick(); freezer_containers(store) })
    cur <- shiny::reactive({ cs <- conts(); k <- want_cont() %||% input$cont %||% names(cs)[1]; if (is.null(k) || !k %in% names(cs)) NULL else cs[[k]] })
    slots <- shiny::reactive({ tick(); cf <- cur(); if (is.null(cf)) ln2_slots_read()[0, ] else ln2_slots_read(cf$id) })
    want_cont <- shiny::reactiveVal(NULL)
    is_admin <- function() isTRUE(tryCatch(inventory_can_add(store), error = function(e) FALSE))
    # v1.5.4: admin-only one-step setup (pick equipment, levels / racks, boxes per rack, 9x9 or 10x10) that opens the new grid at once.
    output$wizard_btn <- shiny::renderUI({ if (!is_admin()) return(NULL); shiny::actionButton(ns("wz_open"), "+ Configure Freezer Layout", class = "btn-primary-soft freezer-wizard-btn") })
    shiny::observeEvent(input$wz_open, {
      if (!is_admin()) return(shiny::showNotification(inventory_add_denied_msg, type = "warning"))
      eq <- tryCatch(get_sheet(store, "INV_Equipment"), error = function(e) NULL)
      if (is.null(eq) || !nrow(eq) || !"Item ID" %in% names(eq)) return(shiny::showNotification("No equipment found. Add the freezer under Lab equipment first.", type = "warning"))
      nm <- find_col(eq, c("^Equipment Name$", "^Item Name$")); ids <- trimws(as.character(eq[["Item ID"]])); ok <- nzchar(ids)
      on <- ids %in% names(freezer_containers(store)); lab <- paste0(if (is.null(nm)) ids else as.character(eq[[nm]]), "  [", ids, "]", ifelse(on, "  (layout set)", ""))
      shiny::showModal(shiny::modalDialog(title = "Configure freezer layout", size = "m", easyClose = TRUE,
        shiny::selectInput(ns("wz_equip"), "Freezer (from Lab equipment)", c("Choose..." = "", stats::setNames(ids[ok], lab[ok])), width = "100%"),
        shiny::div(class = "ln2-two", shiny::numericInput(ns("wz_racks"), "Levels / racks", 4, min = 1, max = 60, step = 1, width = "100%"), shiny::numericInput(ns("wz_boxes"), "Boxes per rack", 6, min = 1, max = 60, step = 1, width = "100%")),
        shiny::radioButtons(ns("wz_grid"), "Box grid", c("9 \u00d7 9 (81 slots)" = "9x9", "10 \u00d7 10 (100 slots)" = "10x10"), selected = "9x9", inline = TRUE),
        shiny::div(class = "task-note", "Saves the layout on the equipment record and opens its box map. Existing vials are never moved."),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("wz_ok"), "Save and open", class = "btn-primary"))))
    })
    shiny::observeEvent(input$cont, want_cont(NULL), ignoreInit = TRUE)
    shiny::observeEvent(input$wz_ok, tryCatch({
      r <- freezer_configure(store, input$wz_equip %||% "", input$wz_racks, input$wz_boxes, input$wz_grid %||% "9x9")
      want_cont(r$id); shiny::removeModal(); tick(tick() + 1L)
      shiny::showNotification(paste0(r$name, ": ", r$racks, " levels x ", r$boxes, " boxes, ", r$dims[1], "\u00d7", r$dims[2], " grid. Layout ready."), type = "message")
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error")), ignoreInit = TRUE)
    output$pickers <- shiny::renderUI({
      cs <- conts(); if (!length(cs)) return(shiny::div(class = "freezer-empty", shiny::strong("No freezer layout yet"), shiny::span(if (is_admin()) "Use + Configure Freezer Layout to pick a freezer and set its levels, racks and boxes." else "Ask an administrator to configure a freezer layout.")))
      cf <- cur(); sh <- shiny::isolate(input$rack %||% "1")
      shiny::tagList(shiny::selectInput(ns("cont"), NULL, stats::setNames(names(cs), vapply(cs, function(z) z$name, "")), selected = shiny::isolate(want_cont() %||% input$cont %||% names(cs)[1]), width = "230px"),
        shiny::selectInput(ns("rack"), NULL, stats::setNames(as.character(seq_len(cf$racks)), paste("Rack / shelf", seq_len(cf$racks))), selected = if (sh %in% as.character(seq_len(cf$racks))) sh else "1", width = "150px"),
        shiny::selectInput(ns("box"), NULL, stats::setNames(as.character(seq_len(cf$boxes)), paste("Box", seq_len(cf$boxes))), selected = shiny::isolate(input$box %||% "1"), width = "110px"))
    })
    cell_lines <- shiny::reactive({ tick(); ln2_cell_lines(store) })
    boxnotes <- shiny::reactive({ tick(); cf <- cur(); if (is.null(cf)) ln2_boxes_read()[0, ] else ln2_boxes_read(cf$id) })
    owner_f <- shiny::reactiveVal(NULL)   # NULL = my boxes when I own any, else all
    box_owner <- shiny::reactive({ cf <- cur(); if (is.null(cf)) return(character()); ln2_box_owners(slots(), boxnotes()) })
    mine_keys <- shiny::reactive({ o <- box_owner(); names(o)[ln2_is_mine(o, ln2_owner_keys(store, me()))] })
    owner_mode <- shiny::reactive({ m <- owner_f(); if (is.null(m)) { if (length(mine_keys())) "mine" else "all" } else m })
    show_box <- function(r, b) { if (!identical(owner_mode(), "mine")) return(TRUE); k <- paste(r, b, sep = "|"); k %in% mine_keys() || !(k %in% names(box_owner())) }
    shiny::observeEvent(input$owner_pick, owner_f(as.character(input$owner_pick)), ignoreInit = TRUE)
    f_nbox <- function() { cf <- cur(); if (is.null(cf)) return(list()); stats::setNames(rep(as.integer(cf$boxes), cf$racks), as.character(seq_len(cf$racks))) }
    spatial_owner_server(input, session, store, list(tank = function() cur()$id, racks = function() as.character(seq_len(cur()$racks)), nbox = f_nbox, cur_rack = function() input$rack %||% "1", cur_box = function() input$box %||% "1", boxes = boxnotes, after = function() tick(tick() + 1L)))
    output$summary <- shiny::renderUI({
      cf <- cur(); if (is.null(cf)) return(NULL); s <- slots(); cap <- cf$dims[1] * cf$dims[2]
      per_box <- table(factor(paste0(s$Rack, "|", s$Box), levels = as.vector(outer(seq_len(cf$boxes), seq_len(cf$racks), function(b, r) paste0(r, "|", b)))))
      r <- input$rack %||% "1"; m <- owner_mode(); bo <- box_owner(); cb <- input$box %||% "1"; ow <- spatial_owner_of(bo, r, cb); ro <- spatial_rack_owner(boxnotes(), r, cf$boxes)
      pill <- function(val, txt) shiny::tags$button(type = "button", class = paste("ln2-owner-pill", if (identical(m, val)) "is-on"), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("owner_pick"), val), txt)
      bxs <- Filter(function(b) show_box(r, as.character(b)) || identical(cb, as.character(b)), seq_len(cf$boxes))
      shiny::div(class = "ln2-chips", shiny::span(class = "ln2-chip", paste0(nrow(s), " vials in ", cf$name)), shiny::div(class = "ln2-owner-toggle", pill("mine", "My boxes"), pill("all", "All boxes")),
        lapply(bxs, function(b) { n <- as.integer(per_box[[paste0(r, "|", b)]]); shiny::tags$button(type = "button", class = paste("ln2-lvl", if (identical(cb, as.character(b))) "is-on" else if (n == 0L) "is-empty"), onclick = sprintf("Shiny.setInputValue('%s','%d',{priority:'event'})", ns("box_pick"), b), title = paste0("Box ", b, ": ", n, " of ", cap, " slots in use"),
          shiny::span(class = "ln2-lvl-t", b), shiny::span(class = "ln2-lvl-n", if (n == 0L) "-" else n), shiny::span(class = "ln2-lvl-m", shiny::span(style = sprintf("width:%d%%", as.integer(round(100 * n / cap)))))) }),
        if (isTRUE(inventory_can_add(store))) shiny::tags$button(type = "button", class = "ln2-own-btn", title = "Assign rack / box owners (admin)", onclick = sprintf("Shiny.setInputValue('%s',Date.now(),{priority:'event'})", ns("own_open")), paste0("\U0001F464 Owner: ", if (nzchar(ro)) ro else "Assign")),
        if (isTRUE(inventory_can_add(store))) shiny::tags$button(type = "button", class = "ln2-own-tag is-admin", title = "Change this box's owner", onclick = sprintf("Shiny.setInputValue('%s',Date.now(),{priority:'event'})", ns("own_open_box")), paste0("Box Owner: ", if (nzchar(ow)) ow else "Unassigned"))
        else shiny::span(class = "ln2-own-tag", paste0("Box Owner: ", if (nzchar(ow)) ow else "Unassigned")))
    })
    shiny::observeEvent(input$box_pick, shiny::updateSelectInput(session, "box", selected = as.character(input$box_pick)))
    shiny::observeEvent(list(input$cont, input$rack, input$box), sel(NULL), ignoreInit = TRUE)
    batch_on <- shiny::reactiveVal(FALSE)   # v1.6.12 Batch Select toggle (off = old single-click behaviour)
    shiny::observeEvent(input$batch_toggle, { batch_on(!batch_on()); sel(NULL) }, ignoreInit = TRUE)
    output$grid <- shiny::renderUI({
      cf <- cur(); if (is.null(cf)) return(NULL); r <- input$rack %||% "1"; b <- input$box %||% "1"; s <- slots(); s <- s[s$Rack == r & s$Box == b, , drop = FALSE]
      cl <- cell_lines(); tips <- vapply(seq_len(nrow(s)), function(i) { j <- match(trimws(s[["Item ID"]][i]), cl[["Item ID"]])
        grid_bubble_html(s$Material[i], s$Passage[i], list(list("Frozen / stored", s$Date[i]), list("Remaining", s$Amount[i]), list("Owner", s$Person[i]), list("Item ID", s[["Item ID"]][i]), list("Note", s$Note[i])),
          if (!is.na(j)) character() else ln2_tip_badge("Not linked to an inventory record", "na")) }, "")
      names(tips) <- s$Slot; q <- trimws(input$vsearch %||% "")
      grid_box_ui(s, cf$dims[1], cf$dims[2], ns("slot_sel"), ns("slot_click"), tips, if (nzchar(q)) inventory_search_tokens(q) else character(), batch = batch_on())
    })
    output$actions <- shiny::renderUI({
      cf <- cur(); if (is.null(cf)) return(NULL); ks <- as.character(unlist(input$slot_sel)); s <- slots(); filled <- s$Slot[s$Rack == (input$rack %||% "1") & s$Box == (input$box %||% "1")]
      nf <- sum(ks %in% filled); ne <- sum(!ks %in% filled)
      b <- function(lbl, evt, ok, cls) shiny::tags$button(type = "button", class = paste("btn btn-sm ln2-rowbtn", cls), disabled = if (!ok) NA else NULL, onclick = sprintf("Shiny.setInputValue('%s',Date.now(),{priority:'event'})", ns(evt)), lbl)
      normal <- list(if (length(ks) && nf > 0L && ne == 0L) b("Take out", "act_take", TRUE, "ln2-out"), if (length(ks) && ne > 0L && nf == 0L && can_edit()) b("Put in", "act_put", TRUE, "ln2-in"), b("Print", "act_label", nf > 0L && ne == 0L, ""))
      shiny::div(class = "ln2-actbar", grid_batch_bar(ns("slot_sel"), ns, batch_on(), ks, filled, normal))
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
    freezer_take <- function(keys, note = "") tryCatch({
      x <- ctx(); s <- slots(); keys <- as.character(keys); hit <- s[s$Rack == x$r & s$Box == x$b & s$Slot %in% keys, , drop = FALSE]; if (!nrow(hit)) stop("Select filled slots.")
      ln2_slots_edit(function(d) { h <- d$Tank == x$cf$id & d$Rack == x$r & d$Box == x$b & d$Slot %in% keys; if (sum(h) < length(keys)) stop("A slot was already emptied. Refresh."); d[!h, , drop = FALSE] })
      for (id in unique(trimws(hit[["Item ID"]][nzchar(trimws(hit[["Item ID"]]))]))) {
        n <- sum(trimws(hit[["Item ID"]]) == id)
        stock_ledger_append(store, list(list(`Item ID` = id, `Item Name` = hit$Material[match(id, trimws(hit[["Item ID"]]))], User = me(), Quantity = stock_fmt(-n), Purpose = trimws(paste0("Take out of ", x$cf$name, " R", x$r, "-B", x$b, if (nzchar(note)) paste0(" - ", note) else "")), `Entry Type` = "Tank Take Out", `Source ID` = x$cf$id, `Entry Time` = format(Sys.time(), "%H:%M"))))
        ln2_sync_inventory(store, id, verified = TRUE) }
      safe_append_audit_log(store, "Freezer take out", "Layout", record_id = paste(hit$Material, collapse = ", "), details = paste0(x$cf$name, " R", x$r, "-B", x$b, " x", nrow(hit), if (nzchar(note)) paste0(": ", note) else ""))
      shiny::removeModal(); sel(NULL); tick(tick() + 1L); shiny::showNotification(paste0("Took out ", nrow(hit), " vial(s)."), type = "message")
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error"))
    shiny::observeEvent(input$act_take, freezer_take(ctx()$ks))
    # v1.6.12 batch: Put In reuses put_dialog / p_ok (one write); Take Out shows a confirm list with an optional note
    batch_keys <- function(want_filled) { x <- ctx(); s <- slots(); used <- s$Slot[s$Rack == x$r & s$Box == x$b]; ks <- as.character(x$ks); if (want_filled) ks[ks %in% used] else ks[!ks %in% used] }
    shiny::observeEvent(input$batch_put, { x <- ctx(); ks <- batch_keys(FALSE); if (!length(ks)) return(); sel(as.list(as.integer(ks))); put_dialog(x, as.integer(ks)) })
    shiny::observeEvent(input$batch_take, { x <- ctx(); ks <- batch_keys(TRUE); if (!length(ks)) return(); s <- slots(); hit <- s[s$Rack == x$r & s$Box == x$b & s$Slot %in% ks, , drop = FALSE]; hit <- hit[order(as.integer(hit$Slot)), , drop = FALSE]
      take_keys(ks)
      shiny::showModal(shiny::modalDialog(title = paste0("Take out ", nrow(hit), " vial(s) - ", x$cf$name, ", rack ", x$r, ", box ", x$b), size = "m", easyClose = FALSE,
        shiny::div(class = "ln2-sel-list", lapply(seq_len(nrow(hit)), function(i) shiny::div(shiny::span(class = "ln2-sel-n", grid_slot_name(as.integer(hit$Slot[i]), x$cf$dims[2])), shiny::span(paste(c(hit$Material[i], label_passage_text(hit$Passage[i])), collapse = "  "))))),
        shiny::textAreaInput(ns("bt_note"), "Note (optional)", rows = 2, width = "100%"),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("bt_ok"), "Take out", class = "btn ln2-out-btn")))) })
    take_keys <- shiny::reactiveVal(character())
    shiny::observeEvent(input$bt_ok, freezer_take(take_keys(), trimws(input$bt_note %||% "")))
    shiny::observeEvent(input$act_label, { x <- ctx(); s <- slots(); hit <- s[s$Rack == x$r & s$Box == x$b & s$Slot %in% as.character(x$ks), , drop = FALSE]; if (!nrow(hit)) return()
      open_label(lapply(seq_len(nrow(hit)), function(i) label_lines(hit$Material[i], hit$Passage[i], hit$Date[i], label_position_text(x$cf$name, x$r, x$b, hit$Slot[i], x$cf$dims[2]), hit$Person[i]))) })
  })
}

# ---- 4b. Inventory list decoration: Verified badge, one-click -1, View in Layout ----------------------------------------------
html_cols_phase3 <- c("Verified", "Take out", "On Order", "Layout", "Next PM / Calibration Due")
inventory_decorate_display <- function(display, sheet, today = Sys.Date(), on_order = NULL) {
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
  if (!is.null(on_order) && length(on_order) == nrow(display) && any(nzchar(on_order)) && !is.null(stock_col)) extra[["On Order"]] <- on_order   # v1.10.0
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
  for (k in intersect(c("Verified", "Take out", "On Order", "Layout"), names(extra))) display <- place(display, k, extra[[k]], after = if (identical(k, "Layout")) loc_col else stock_col)
  display
}
inventory_decorate_js <- function(ns, idx_id) sprintf("table.on('click','button.inv-minus',function(e){e.stopPropagation();var r=table.row($(this).closest('tr')).data();Shiny.setInputValue('%s',{id:r[%d],t:Date.now()},{priority:'event'});});table.on('click','button.inv-layout',function(e){e.stopPropagation();var r=table.row($(this).closest('tr')).data();Shiny.setInputValue('%s',{id:r[%d],t:Date.now()},{priority:'event'});});", ns("quick_take"), idx_id, ns("view_layout"), idx_id)

phase3_form_choices <- function(choices) {
  if (is.null(choices)) choices <- list()
  choices[["Enable Spatial Layout"]] <- c("No", "Yes")
  choices[["Layout Grid"]] <- c("9x9", "10x10", "8x12", "5x5")
  choices
}
