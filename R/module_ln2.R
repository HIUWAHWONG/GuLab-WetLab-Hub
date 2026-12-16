# LN2 tank pages (LN2 TANKS > Tank 1 / Tank 2) - GuLab 1.3.1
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
# Top-view picture of a tank: square racks laid out as they stand in the tank. Each rack is clickable.
# layout "cols": columns of racks (cfg$cols, e.g. c(2,3,2)); layout "quad": a cross splits the tank into 4 areas of `group` racks each.
ln2_rack_rects <- function(n, layout = "cols", cols = NULL, group = 3L) {
  rects <- list()
  if (identical(layout, "quad") && n == 12L && group == 3L) {
    w <- 36; base <- list(c(16, 58), c(56, 18), c(56, 58))      # 3 racks fill one quarter of the tank
    for (q in 1:4) for (j in 1:3) {
      x <- base[[j]][1]; y <- base[[j]][2]
      if (q %in% c(2L, 3L)) x <- 200 - x - w
      if (q %in% c(3L, 4L)) y <- 200 - y - w
      rects[[(q - 1L) * 3L + j]] <- c(x = x, y = y, w = w, h = w)
    }
    return(rects)
  }
  if (is.null(cols) || sum(cols) != n) { k <- ceiling(sqrt(n)); cols <- rep(k, ceiling(n / k)); cols[length(cols)] <- n - sum(cols[-length(cols)]) }
  sz <- min(50, 156 / max(cols), 156 / length(cols)); gap <- 3; nc <- length(cols); i <- 0L
  tw <- nc * sz + (nc - 1) * gap; x0 <- 100 - tw / 2
  for (c in seq_len(nc)) { th <- cols[c] * sz + (cols[c] - 1) * gap; y0 <- 100 - th / 2
    for (r in seq_len(cols[c])) { i <- i + 1L; rects[[i]] <- c(x = x0 + (c - 1) * (sz + gap), y = y0 + (r - 1) * (sz + gap), w = sz, h = sz) } }
  rects
}
# Rack colours: racks in the same column (cols layout) or quarter (quad layout) of the tank share a colour,
# so the tank picture, the Rack label and the box chips all point to the same place.
ln2_hues <- c(222, 152, 28, 286, 188)
ln2_rack_groups <- function(n, layout = "cols", cols = NULL, group = 3L) {
  if (identical(layout, "quad") && n == 12L && group == 3L) return(rep(1:4, each = 3L))
  if (is.null(cols) || sum(cols) != n) { k <- ceiling(sqrt(n)); cols <- rep(k, ceiling(n / k)); cols[length(cols)] <- n - sum(cols[-length(cols)]) }
  rep(seq_along(cols), cols)
}
ln2_rack_hue <- function(rack, racks, layout = "cols", cols = NULL, group = 3L) {
  i <- match(rack, racks); if (is.na(i)) return(222)
  g <- ln2_rack_groups(length(racks), layout, cols, group); ln2_hues[(g[i] - 1L) %% length(ln2_hues) + 1L]
}
ln2_tank_svg <- function(racks, counts, selected, input_id, compact = FALSE, layout = "cols", cols = NULL, group = 3L) {
  n <- length(racks); rects <- ln2_rack_rects(n, layout, cols, group)
  secs <- lapply(seq_len(n), function(i) {
    r <- rects[[i]]; k <- counts[racks[i]]; k <- if (is.na(k)) 0L else as.integer(k); on <- identical(selected, racks[i])
    tags$g(class = paste("ln2-sector", if (on) "is-on" else if (k == 0L) "is-empty" else ""), style = paste0("--rk-h:", ln2_rack_hue(racks[i], racks, layout, cols, group)), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", input_id, if (on) "all" else racks[i]),
      tags$title(paste0("Rack ", racks[i], ": ", k, " vial", if (k == 1L) "" else "s")),
      tags$rect(x = r[["x"]], y = r[["y"]], width = r[["w"]], height = r[["h"]], rx = 3),
      tags$text(x = r[["x"]] + r[["w"]] / 2, y = r[["y"]] + r[["h"]] / 2 + if (compact) 6 else 1, class = "ln2-sec-l", `text-anchor` = "middle", racks[i]),
      if (!compact) tags$text(x = r[["x"]] + r[["w"]] / 2, y = r[["y"]] + r[["h"]] / 2 + 14, class = "ln2-sec-n", `text-anchor` = "middle", k))
  })
  tags$svg(viewBox = "0 0 200 200", class = "ln2-svg", role = "img", `aria-label` = "Tank racks, top view",
    tags$circle(cx = 100, cy = 100, r = 96, class = "ln2-wall"),
    if (identical(layout, "quad")) tagList(tags$line(x1 = 4, y1 = 100, x2 = 196, y2 = 100, class = "ln2-cross"), tags$line(x1 = 100, y1 = 4, x2 = 100, y2 = 196, class = "ln2-cross")),
    secs)
}
# ---- Tank identity (COH registration) and photos ----------------------------------------------------------
ln2_ident_fields <- list(
  list(k = "coh_name", l = "COH name"), list(k = "brand", l = "Brand"), list(k = "model", l = "Model"), list(k = "serial", l = "Serial no."),
  list(k = "coh_asset", l = "COH asset tag"), list(k = "building", l = "Building"), list(k = "room", l = "Room"), list(k = "position", l = "Position in room"),
  list(k = "department", l = "Department"), list(k = "pi", l = "Lab PI"), list(k = "emergency_power", l = "Emergency power"), list(k = "setpoint", l = "Temp. setpoint (C)"), list(k = "level_alarm", l = "Level alarms"),
  list(k = "monitor", l = "Monitor"), list(k = "monitor_node", l = "Monitor node"), list(k = "monitor_tag", l = "Monitor COH tag"), list(k = "sensor", l = "Wireless sensor"),
  list(k = "pm_due", l = "Preventive maintenance due"), list(k = "form_by", l = "Alarm form prepared by"), list(k = "form_ext", l = "COH extension"), list(k = "form_date", l = "Form date"))
ln2_ident_seeds <- site_cfg("ln2_ident_seeds", list())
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

# ---- UI ----------------------------------------------------------------------------------------------------
ln2_ui <- function(id, tank, label) {
  ns <- NS(id)
  div(class = "gulab-ln2-page",
    tags$head(tags$link(rel = "stylesheet", href = paste0("ln2.css?v=", tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0"))), tags$script(src = paste0("ln2-tip.js?v=", tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0")), defer = NA)),
    uiOutput(ns("alerts")),
    # Phase 4: two compact rows (<= 110 px): row 1 = owner switch + rack pills + status/Quick guide; row 2 = boxes (wrapping) + tabs + vial search.
    div(class = "ln2-p4-nav",
      uiOutput(ns("p4_row1")),
      div(class = "ln2-p4-row2",
        uiOutput(ns("p4_boxes"), class = "ln2-p4-boxes"),
        div(class = "ln2-p4-row2r", uiOutput(ns("p4_tabs"), inline = TRUE),
          conditionalPanel("input.tab != 'items' && input.tab != 'care'", ns = ns, div(class = "asset-find-filter ln2-search p4-vsearch", textInput(ns("vsearch"), NULL, placeholder = "Find a vial...", width = "100%")))))),
    tabsetPanel(id = ns("tab"), type = "tabs", selected = "map",
      tabPanel("Box map", value = "map",
        div(class = "ln2-map-grid",
          div(class = "ln2-map-main",
            div(class = "ln2-toolbar",
              uiOutput(ns("map_title"), inline = TRUE),
              div(class = "ln2-map-actions", uiOutput(ns("map_actions")))),
            uiOutput(ns("map_guide")), uiOutput(ns("boxgrid"))),
          div(class = "ln2-map-side",
            conditionalPanel("input.vsearch", ns = ns,
              div(class = "ln2-sub", "Found", span(class = "ln2-hint", "click a row to jump to that slot")),
              div(class = "full-table-panel ln2-panel", DTOutput(ns("vfound")))),
            uiOutput(ns("out_now_m")),
            div(class = "ln2-sub ln2-sub-log", "Recent activity", span(class = "ln2-hint", "click a position to find the slot; double-click to void or edit"), div(class = "ln2-logfilter", uiOutput(ns("log_who_m"), inline = TRUE))),
            div(class = "full-table-panel ln2-panel ln2-log", DTOutput(ns("log_m")))))),
      tabPanel("List", value = "items",
        div(class = "ln2-grid ln2-grid-main",
          div(class = "ln2-left",
            div(class = "ln2-itemsbar", uiOutput(ns("rackbar")), div(class = "asset-find-filter ln2-search", textInput(ns("search"), NULL, placeholder = paste0("Search ", label, " (name, rack, box...)"), width = "100%")),
              actionButton(ns("loc_open"), "Locations", icon = icon("location-dot"), class = "btn-light ln2-loc-btn", title = "Browse the tank by rack and box"),
              actionLink(ns("other"), "Item not listed?", class = "ln2-guide")),
            div(class = "full-table-panel ln2-panel", DTOutput(ns("items")))),
          div(class = "ln2-right",
            uiOutput(ns("out_now")),
            div(class = "ln2-sub ln2-sub-log", "Recent activity", span(class = "ln2-hint", "click a position to find the slot; double-click to void or edit"), div(class = "ln2-logfilter", uiOutput(ns("log_who"), inline = TRUE))),
            div(class = "full-table-panel ln2-panel ln2-log", DTOutput(ns("log")))))),
      tabPanel("Tank care", value = "care",
        div(class = "ln2-care-actions",
          actionButton(ns("c_level"), "Log level / refill", class = "btn-light"),
          actionButton(ns("c_report"), "Report a problem", class = "btn-light"),
          uiOutput(ns("c_admin"), inline = TRUE)),
        uiOutput(ns("care_id")),
        uiOutput(ns("care_tiles")),
        div(class = "ln2-sub", "Alerts", span(class = "ln2-hint", "admins: double-click an open alert to resolve it")),
        div(class = "full-table-panel ln2-panel", DTOutput(ns("alerts_tbl"))),
        div(class = "ln2-sub", "Maintenance and checks"),
        div(class = "full-table-panel ln2-panel", DTOutput(ns("maint_tbl"))))))
}

ln2_procedure_ui <- function(label) {
  tagList(
    tags$ol(class = "ln2-sop",
      tags$li(tags$b("Find it: "), "click a rack at the top, then a box; or type in the search box and click a row in ", tags$b("Found"), " to jump straight to that slot."),
      tags$li(tags$b("Take out: "), "click the filled slot on the Box map (a tick appears; the message beside the search box shows its number), then press ", tags$b("Take out"), ". Add a note if you like. Do it right away so the count stays true."),
      tags$li(tags$b("Bringing it back? "), "tick the box. It waits in ", tags$b("Out now"), " until you tap ", tags$b("Put back"), "."),
      tags$li(tags$b("Put in: "), "click an empty slot, then press ", tags$b("Put in"), " and fill in the material, passage and amount."),
      tags$li(tags$b("Details: "), "double-click a slot to see or edit that vial."),
      tags$li(tags$b("Slipped? "), "tap ", tags$b("Undo"), " in the message that appears, or double-click the entry in Activity."),
      tags$li(tags$b("Something wrong with the tank? "), "Tank care > ", tags$b("Report a problem"), ". An admin will pick it up.")),
    div(class = "ln2-note", "Safety: cryo gloves and face shield, never alone, keep the lid closed. Full procedure: Protocols > GL-PRO-003."))
}

ln2_guide_card_ui <- function() {
  step <- function(n, svg, title, sub) div(class = "ln2-gstep", div(class = "ln2-gico", HTML(svg)), div(class = "ln2-gtxt", tags$b(paste0(n, "  ", title)), span(sub)))
  arrow <- div(class = "ln2-garrow", HTML('<svg viewBox="0 0 30 20" width="30" height="20"><path d="M3 10h20M17 4l7 6-7 6" fill="none" stroke="#9aa6d8" stroke-width="2.4" stroke-linecap="round" stroke-linejoin="round"/></svg>'))
  tank <- '<svg viewBox="0 0 64 64" width="64" height="64"><circle cx="32" cy="32" r="29" fill="#f6f8fc" stroke="#27358f" stroke-width="2"/><g fill="#e8edff" stroke="#27358f"><rect x="14" y="20" width="11" height="11" rx="2"/><rect x="14" y="34" width="11" height="11" rx="2" fill="#27358f"/><rect x="27" y="12" width="11" height="11" rx="2"/><rect x="27" y="26" width="11" height="11" rx="2"/><rect x="27" y="40" width="11" height="11" rx="2"/><rect x="40" y="20" width="11" height="11" rx="2"/><rect x="40" y="34" width="11" height="11" rx="2"/></g></svg>'
  boxes <- paste0('<svg viewBox="0 0 64 64" width="64" height="64"><g font-family="Inter,Arial,sans-serif" text-anchor="middle">', paste(unlist(lapply(0:2, function(r) lapply(0:2, function(c) { k <- r * 3 + c + 1; on <- k == 5; x <- 4 + c * 19; y <- 6 + r * 19
    sprintf('<rect x="%d" y="%d" width="17" height="17" rx="4" fill="%s" stroke="#27358f" stroke-width="1.2"/><text x="%.1f" y="%d" font-size="8" font-weight="700" fill="%s">%d</text><rect x="%d" y="%d" width="%d" height="2" rx="1" fill="%s"/>', x, y, if (on) "#27358f" else "#eef2ff", x + 8.5, y + 10, if (on) "#fff" else "#27358f", k, x + 3, y + 13, if (on) 11 else 4 + (k * 5) %% 9, if (on) "#ffb86b" else "#27358f") }))), collapse = ""), '</g></svg>')
  grid <- paste0('<svg viewBox="0 0 64 64" width="64" height="64"><g stroke="#27358f" fill="#fff">', paste(unlist(lapply(0:4, function(r) lapply(0:4, function(c) sprintf('<rect x="%d" y="%d" width="10" height="10" fill="%s"/>', 7 + c * 11, 7 + r * 11, if (r == 2 && c == 2) "#ffb86b" else "#fff")))), collapse = ""), '</g></svg>')
  btns <- '<svg viewBox="0 0 64 64" width="64" height="64"><rect x="6" y="14" width="52" height="16" rx="8" fill="#fff4e0" stroke="#d97706"/><text x="32" y="26" text-anchor="middle" font-size="9" font-weight="700" fill="#b45309">Take out</text><rect x="6" y="36" width="52" height="16" rx="8" fill="#e8f7ee" stroke="#16a34a"/><text x="32" y="48" text-anchor="middle" font-size="9" font-weight="700" fill="#15803d">Put in</text></svg>'
  div(class = "ln2-guide-card", div(class = "ln2-guide-h", "How to find and log a vial"),
    div(class = "ln2-gsteps", step("1", tank, "Pick a rack", "the rack buttons at the top"), arrow, step("2", boxes, "Pick a box", "the Box buttons under the racks"), arrow, step("3", grid, "Click a slot", "to select it (double-click for details)"), arrow, step("4", btns, "Take out / Put in", "buttons beside the search box, above the map")),
    div(class = "ln2-guide-or", "Or type in the search box to find a vial anywhere in the tank."))

}

# ---- Server ------------------------------------------------------------------------------------------------
ln2_server <- function(id, store, definitions, tank, label, active = function() TRUE) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    tick <- reactiveVal(0L); void_id <- reactiveVal(""); rack_f <- reactiveVal("all"); box_f <- reactiveVal("all"); dlg <- reactiveVal(""); pre_sel <- reactiveVal(NULL); sel_slot <- reactiveVal(NULL); slot_ops <- reactiveVal(NULL); edit_id <- reactiveVal(NULL)
    last_entry <- reactiveVal(NULL); last_pos <- reactiveVal(list(rack = "", box = "")); resolve_id <- reactiveVal("")
    me <- function() tryCatch(stock_user(store), error = function(e) "")
    can_manage <- function() has_permission(store, "Manage Inventory")
    is_super <- function() identical(tryCatch(as.character(store$access_profile()$role), error = function(e) ""), "Super_Admin")
    defs <- function() active_asset_definitions(store, definitions)
    today <- function() format(Sys.Date(), "%Y-%m-%d")
    # Phase 3: the slot file is the single source of truth; after any slot change the stock, location summary and dates of the touched Cell Line / PDX items are recomputed from it.
    sync_items <- function(ids, verified = FALSE) tryCatch(ln2_sync_inventory(store, ids, verified = verified), error = function(e) showNotification(paste("Inventory sync failed:", conditionMessage(e)), type = "warning", duration = 8))
    owner_f <- reactiveVal(NULL)   # NULL = not chosen yet (default: my boxes when I own any), "mine" or "all"
    open_label <- label_dialog_server(input, output, session, store)

    ledger <- reactive({ req(active()); tick(); ln2_ledger(store, tank) })
    care <- reactive({ req(active()); tick(); d <- ln2_care_read(); d[d$Tank == tank, , drop = FALSE] })
    cfg <- reactive({ tick(); ln2_cfg(tank) })
    slots <- reactive({ req(active()); tick(); ln2_slots_read(tank) })
    boxnotes <- reactive({ tick(); ln2_boxes_read(tank) })
    rack_labels <- function() ln2_rack_labels(cfg()$racks, cfg()$style)
    rk_hue <- function(r) ln2_rack_hue(r, rack_labels(), cfg()$layout, unlist(cfg()$cols), cfg()$group)
    items_all <- reactive({
      req(active()); tick(); ensure_all_data_loaded(store)
      d <- ln2_items(store, defs(), tank)
      if (!nrow(d)) { e <- character(); return(data.frame(Item = e, Available = e, Rack = e, Box = e, Slot = e, Vials = integer(), Where = e, Category = e, `Item ID` = e, Identifier = e, `Location Detail` = e, .asset_key = e, check.names = FALSE, stringsAsFactors = FALSE)) }
      for (k in c("Available", "Identifier", "Location Detail", "Category")) if (!k %in% names(d)) d[[k]] <- ""
      p <- ln2_pos_parse(d[["Location Detail"]])
      d$Rack <- p$rack; d$Box <- p$box; d$Slot <- ln2_slot_show(p$slot)
      d$Vials <- 0L; d$Where <- ifelse(nzchar(d$Rack), paste(c(d$Rack), d$Box, sep = "-"), "")
      sl <- slots(); sl <- sl[nzchar(sl[["Item ID"]]), , drop = FALSE]
      if (nrow(sl)) {
        cnt <- table(sl[["Item ID"]]); m <- match(d[["Item ID"]], names(cnt)); d$Vials <- ifelse(is.na(m), 0L, as.integer(cnt[m]))
        w <- vapply(split(paste(sl$Rack, sl$Box, sep = "-"), sl[["Item ID"]]), function(x) { t <- table(x); paste0(names(t), " (", as.integer(t), ")", collapse = ", ") }, character(1))
        j <- match(d[["Item ID"]], names(w)); d$Where <- ifelse(is.na(j), d$Where, w[j])
      }
      d
    })
    in_rack <- function(d, rf, bf) {
      if (rf == "all") return(rep(TRUE, nrow(d)))
      if (rf == "__none") return(d$Vials == 0L & !nzchar(d$Rack))
      sl <- slots(); s <- sl[sl$Rack == rf & (bf == "all" | sl$Box == bf), , drop = FALSE]
      d[["Item ID"]] %in% s[["Item ID"]][nzchar(s[["Item ID"]])] | (d$Vials == 0L & d$Rack == rf & (bf == "all" | d$Box == bf))
    }
    items <- reactive({
      d <- items_all(); d <- d[in_rack(d, rack_f(), box_f()), , drop = FALSE]
      q <- trimws(input$search %||% "")
      if (nzchar(q) && nrow(d)) { txt <- tolower(paste(d$Item, d[["Item ID"]], d$Identifier, d[["Location Detail"]], d$Where, d$Category)); for (tk in inventory_search_tokens(q)) d <- d[grepl(tk, txt, fixed = TRUE), , drop = FALSE] }
      d
    })
    out_rows <- reactive({ led <- ledger(); if (!nrow(led)) return(led); led[ln2_status(led) == "Out now", , drop = FALSE] })
    open_alerts <- reactive({ d <- care(); d[d$Kind == "Alert" & d$Status == "Open", , drop = FALSE] })

    # ---- banner, chips ----------------------------------------------------------------------------------------
    output$alerts <- renderUI({
      if (!can_manage()) return(NULL); a <- open_alerts(); if (!nrow(a)) return(NULL)
      a <- a[order(match(a$Severity, c("Critical", "Warning", "Info"))), , drop = FALSE]
      div(class = "ln2-alerts", lapply(seq_len(min(3L, nrow(a))), function(i)
        div(class = paste("ln2-alert", paste0("sev-", tolower(a$Severity[i]))),
          span(class = "ln2-alert-ico", "!"),
          span(class = "ln2-alert-main", tags$b(a$Title[i]), span(class = "ln2-alert-sub", paste0(" - ", ln2_user_name(store, a$By[i]), ", ", a$Date[i]))),
          if (can_manage()) tags$button(type = "button", class = "btn btn-light btn-sm", onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("resolve_btn"), a$ID[i]), "Resolve"))),
        if (nrow(a) > 3L) div(class = "ln2-alert-more", paste0("+", nrow(a) - 3L, " more in Tank care")))
    })
    output$summary <- renderUI({
      d <- items_all(); o <- out_rows(); cr <- care(); last <- ln2_last_check(ln2_care_read(), tank); cf <- cfg()
      due <- if (is.na(last)) "No level check logged yet" else { n <- as.integer(Sys.Date() - last); if (n <= 0L) "Level checked today" else paste0("Level checked ", n, " d ago") }
      late <- !is.na(last) && cf$check_days > 0L && Sys.Date() > last + cf$check_days
      div(class = "ln2-chips",
        span(class = "ln2-chip", paste0(nrow(d), " item", if (nrow(d) == 1L) "" else "s", " in tank")),
        span(class = paste("ln2-chip", if (nrow(o)) "is-warn" else ""), paste0("Out now: ", nrow(o))),
        if (can_manage()) span(class = paste("ln2-chip ln2-chip-quiet", if (late) "is-bad" else ""), if (late) paste0(due, " - check due") else due))
    })

    # ---- Box Owner filter ("My boxes" / "All Lab") and rack occupancy bars -----------------------------------------------------
    owner_keys <- reactive({ ln2_owner_keys(store, me()) })
    box_owner <- reactive({ tick(); ln2_box_owners(slots(), boxnotes()) })
    mine_keys <- reactive({ o <- box_owner(); names(o)[ln2_is_mine(o, owner_keys())] })
    owner_mode <- reactive({ m <- owner_f(); if (is.null(m)) { if (length(mine_keys())) "mine" else "all" } else m })
    show_box <- function(rack, box) { if (!identical(owner_mode(), "mine")) return(TRUE); k <- paste(rack, box, sep = "|"); k %in% mine_keys() || !(k %in% names(box_owner())) }   # empty boxes always stay visible
    observeEvent(input$owner_pick, { owner_f(as.character(input$owner_pick)); pre_sel(NULL); rf <- rack_f(); box_f(if (rf %in% c("all", "__none")) "all" else first_box(rf)) }, ignoreInit = TRUE)
    output$owner_bar <- renderUI({
      req(active()); sl <- slots(); racks <- rack_labels(); m <- owner_mode()
      pill <- function(val, txt) tags$button(type = "button", class = paste("ln2-owner-pill", if (identical(m, val)) "is-on"), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("owner_pick"), val), txt)
      occ <- lapply(racks, function(r) { cap <- ln2_boxes_for(cfg(), racks, r) * 81L; n <- sum(sl$Rack == r); pct <- if (cap > 0L) as.integer(round(100 * n / cap)) else 0L
        tags$button(type = "button", class = paste("ln2-occ", if (pct >= 90L) "is-full" else if (pct >= 70L) "is-high"), title = paste0("Rack ", r, ": ", n, " of ", cap, " slots (", pct, "%)"), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("rack_pick"), r),
          span(class = "ln2-occ-l", r), span(class = "ln2-occ-b", span(style = sprintf("width:%d%%", pct))), span(class = "ln2-occ-p", paste0(pct, "%"))) })
      div(class = "ln2-ownerbar", div(class = "ln2-owner-toggle", span(class = "ln2-owner-k", "Boxes"), pill("mine", "My boxes"), pill("all", "All Lab"),
        if (identical(m, "mine") && !length(mine_keys())) span(class = "ln2-hint", "no box is registered to you yet")), div(class = "ln2-occs", span(class = "ln2-owner-k", "Occupancy"), occ))
    })
    # "View in Layout" from the inventory lists: jump to the rack / box of the item and highlight all of its vials
    observeEvent(store$layout_focus, { f <- store$layout_focus; req(!is.null(f), identical(f$tank, tank))
      owner_f("all"); pre_sel(NULL); rack_f(as.character(f$rack)); box_f(as.character(f$box))
      updateTabsetPanel(session, "tab", selected = "map") }, ignoreInit = TRUE)
    observeEvent(active(), { if (isTRUE(active())) session$onFlushed(function() tryCatch(if (can_manage()) showTab("tab", "care", session = session) else hideTab("tab", "care", session = session), error = function(e) NULL), once = TRUE) }, ignoreInit = FALSE)
    output$diagram <- renderUI({
      sl <- slots(); racks <- rack_labels(); cnt <- table(sl$Rack)
      div(class = if (rack_f() %in% c("all", "__none")) "ln2-nosel" else "", ln2_tank_svg(racks, setNames(as.integer(cnt), names(cnt)), rack_f(), ns("rack_pick"), compact = TRUE, layout = cfg()$layout, cols = unlist(cfg()$cols), group = cfg()$group))
    })
    output$diagram_big <- renderUI({
      sl <- slots(); cnt <- table(sl$Rack); rf <- rack_f()
      boxes <- if (rf %in% c("all", "__none")) div(class = "ln2-tm-empty", tags$b("Pick a rack"), span("click it on the tank picture, then pick a box here.")) else {
        nb <- ln2_boxes_for(cfg(), rack_labels(), rf); sr <- sl[sl$Rack == rf, , drop = FALSE]; bx <- as.character(seq_len(nb)); bx <- bx[vapply(bx, function(v) show_box(rf, v), TRUE)]; bc <- table(factor(sr$Box, levels = bx))
        div(style = paste0("--rk-h:", rk_hue(rf)),
          div(class = "ln2-tm-title", span(class = "ln2-rack-pill", paste0("Rack ", rf)), span(class = "ln2-hint", paste0(sum(bc), " vials")),
            tags$button(type = "button", class = "ln2-lvl-clear", onclick = sprintf("Shiny.setInputValue('%s','all',{priority:'event'})", ns("rack_pick")), "Show all racks")),
          div(class = "ln2-tm-boxes", lapply(bx, function(v) { n <- as.integer(bc[[v]])
            tags$button(type = "button", class = paste("ln2-lvl", if (identical(box_f(), v)) "is-on" else if (n == 0L) "is-empty" else ""), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("box_pick"), v), title = paste0("Rack ", rf, ", Box ", v, ": ", n, " of 81 slots in use"),
              span(class = "ln2-lvl-t", v), span(class = "ln2-lvl-n", if (n == 0L) "-" else n), span(class = "ln2-lvl-m", span(style = sprintf("width:%d%%", as.integer(round(100 * n / 81)))))) })))
      }
      div(class = paste("ln2-tm-grid", if (rf %in% c("all", "__none")) "ln2-nosel" else ""),
        ln2_tank_svg(rack_labels(), setNames(as.integer(cnt), names(cnt)), rf, ns("rack_pick"), compact = TRUE, layout = cfg()$layout, cols = unlist(cfg()$cols), group = cfg()$group),
        boxes)
    })
    # ---- items tab ---------------------------------------------------------------------------------------------
    output$rackbar <- renderUI({
      d <- items_all(); if (!nrow(d)) return(NULL); rf <- rack_f()
      chip <- function(val, text, n) tags$button(type = "button", class = paste("ln2-rack", if (identical(rf, val)) "is-on" else ""), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("rack_pick"), val), text, span(class = "ln2-rack-n", n))
      none <- sum(in_rack(d, "__none", "all"))
      div(class = "ln2-racks", chip("all", "All", nrow(d)), if (!rf %in% c("all", "__none")) chip(rf, if (box_f() == "all") paste("Rack", rf) else paste0("Rack ", rf, ", Box ", box_f()), sum(in_rack(d, rf, box_f()))), if (none) chip("__none", "No position", none))
    })
    # Phase 4: picking a rack opens its first used box straight away, so the slot grid is on screen after one click.
    first_box <- function(rf) {
      nb <- ln2_boxes_for(cfg(), rack_labels(), rf); bx <- as.character(seq_len(nb)); bx <- bx[vapply(bx, function(v) show_box(rf, v), TRUE)]
      if (!length(bx)) return("all"); used <- bx[bx %in% slots()$Box[slots()$Rack == rf]]; if (length(used)) used[1] else bx[1]
    }
    observeEvent(input$rack_pick, { pre_sel(NULL); rf <- as.character(input$rack_pick); rack_f(rf); box_f(if (rf %in% c("all", "__none")) "all" else first_box(rf)); updateTabsetPanel(session, "tab", selected = "map") })
    observeEvent(input$box_pick, { pre_sel(NULL); box_f(as.character(input$box_pick)); updateTabsetPanel(session, "tab", selected = "map") })
    # ---- Phase 4 navigation: two compact rows, last position remembered per user and tank ----------------------------------------
    output$p4_row1 <- renderUI({
      req(active()); sl <- slots(); racks <- rack_labels(); m <- owner_mode(); rf <- rack_f(); o <- out_rows()
      pill <- function(val, txt) tags$button(type = "button", class = paste("ln2-owner-pill", if (identical(m, val)) "is-on"), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("owner_pick"), val), txt)
      pills <- lapply(racks, function(r) { cap <- ln2_boxes_for(cfg(), racks, r) * 81L; n <- sum(sl$Rack == r); pct <- if (cap > 0L) as.integer(round(100 * n / cap)) else 0L
        tags$button(type = "button", class = paste("ln2-rk", if (identical(rf, r)) "is-on", if (pct >= 90L) "is-full" else if (pct >= 70L) "is-high"), title = paste0("Rack ", r, ": ", n, " of ", cap, " slots (", pct, "%)"),
          onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("rack_pick"), r), span(class = "ln2-rk-t", paste0(r, " · ", pct, "%")), span(class = "ln2-rk-b", span(style = sprintf("width:%d%%", min(100L, pct))))) })
      div(class = "ln2-p4-row1",
        div(class = "ln2-owner-toggle", pill("mine", "My boxes"), pill("all", "All Lab")),
        div(class = paste("ln2-p4-racks", if (length(racks) > 8L) "is-dense"), pills),
        div(class = "ln2-p4-status", span(class = paste("ln2-p4-stat", if (nrow(o)) "is-warn"), paste0(nrow(items_all()), " items · Out: ", nrow(o))),
          actionLink(ns("sop"), tagList(icon("circle-question"), "Quick guide"), class = "ln2-guide-pill")))
    })
    output$p4_boxes <- renderUI({
      req(active()); rf <- rack_f()
      if (rf %in% c("all", "__none")) return(span(class = "ln2-hint", "Pick a rack"))
      nb <- ln2_boxes_for(cfg(), rack_labels(), rf); bx <- as.character(seq_len(nb)); bx <- bx[vapply(bx, function(v) show_box(rf, v), TRUE)]
      sr <- slots(); sr <- sr[sr$Rack == rf, , drop = FALSE]; cnt <- table(factor(sr$Box, levels = bx))
      div(class = "ln2-bxwrap", style = paste0("--rk-h:", rk_hue(rf)), lapply(bx, function(v) { n <- as.integer(cnt[[v]])
        tags$button(type = "button", class = paste("ln2-bx", if (identical(box_f(), v)) "is-on", if (n == 0L) "is-empty"), title = paste0("Rack ", rf, ", Box ", v, ": ", n, " of 81 slots in use, ", 81L - n, " free"),
          onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("box_pick"), v), paste0("Box ", v, " (", 81L - n, ")")) }))
    })
    output$p4_tabs <- renderUI({
      cur <- input$tab %||% "map"; tb <- function(val, txt) tags$button(type = "button", class = paste("ln2-tabbtn", if (identical(cur, val)) "is-on"), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("p4_tab"), val), txt)
      div(class = "ln2-tabseg", tb("map", "Box map"), tb("items", "List"), if (can_manage()) tb("care", "Tank care"))
    })
    observeEvent(input$p4_tab, updateTabsetPanel(session, "tab", selected = as.character(input$p4_tab)), ignoreInit = TRUE)
    ln2_mem_key <- function() paste0("gulab.ln2.", tolower(me()), ".", tank)
    mem_asked <- reactiveVal(FALSE)
    observeEvent(active(), { if (isTRUE(active()) && !mem_asked()) { mem_asked(TRUE); session$sendCustomMessage("gulab.p4.ln2_load", list(input = ns("p4_saved"), key = ln2_mem_key())) } }, ignoreInit = FALSE)
    observeEvent(input$p4_saved, {
      if (!identical(rack_f(), "all")) return()   # "View in Layout" / a dashboard shortcut already chose a position
      sv <- input$p4_saved; racks <- rack_labels(); sl <- slots(); rf <- as.character(sv$rack %||% "")
      if (!rf %in% racks) { used <- racks[racks %in% sl$Rack]; rf <- if (length(used)) used[1] else racks[1] }
      rack_f(rf); bx <- as.character(sv$box %||% ""); nb <- ln2_boxes_for(cfg(), racks, rf)
      box_f(if (identical(rf, as.character(sv$rack %||% "")) && bx %in% as.character(seq_len(nb))) bx else first_box(rf))
    }, ignoreInit = TRUE)
    observeEvent(list(rack_f(), box_f()), { if (!rack_f() %in% c("all", "__none")) session$sendCustomMessage("gulab.p4.ln2_save", list(key = ln2_mem_key(), rack = rack_f(), box = box_f())) }, ignoreInit = TRUE)
    observeEvent(tick(), { store$slots_rev <- (store$slots_rev %||% 0L) + 1L }, ignoreInit = TRUE)   # slot changes reach the Dashboard / other pages at once
    output$nav_title <- renderUI({
      rf <- rack_f()
      if (rf %in% c("all", "__none")) return(div(class = "ln2-nav-h", tags$b("Choose a rack"), span(class = "ln2-nav-s", "click it on the tank picture, top right"), HTML('<svg viewBox="0 0 40 16" width="34" height="14" aria-hidden="true"><path d="M2 8h30M26 2l8 6-8 6" fill="none" stroke="#27358f" stroke-width="2.4" stroke-linecap="round" stroke-linejoin="round"/></svg>')))
      div(class = "ln2-nav-h", span(class = "ln2-rack-pill", style = paste0("--rk-h:", rk_hue(rf)), paste0("Rack ", rf)), 
        tags$button(type = "button", class = "ln2-lvl-clear", onclick = sprintf("Shiny.setInputValue('%s','all',{priority:'event'})", ns("rack_pick")), "Show all racks"))
    })
    output$boxbar <- renderUI({
      rf <- rack_f(); if (rf %in% c("all", "__none")) return(NULL)
      nb <- ln2_boxes_for(cfg(), rack_labels(), rf); sl <- slots(); sl <- sl[sl$Rack == rf, , drop = FALSE]
      bx <- as.character(seq_len(nb)); cnt <- table(factor(sl$Box, levels = bx)); bx <- bx[vapply(bx, function(v) show_box(rf, v), TRUE)]
      cell <- function(v) { n <- as.integer(cnt[[v]])
        tags$button(type = "button", class = paste("ln2-lvl", if (identical(box_f(), v)) "is-on" else if (n == 0L) "is-empty" else ""),
          onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("box_pick"), v), title = paste0("Rack ", rf, ", Box ", v, ": ", n, " of 81 slots in use"),
          span(class = "ln2-lvl-t", v), span(class = "ln2-lvl-n", if (n == 0L) "-" else n), span(class = "ln2-lvl-m", span(style = sprintf("width:%d%%", as.integer(round(100 * n / 81)))))) }
      div(class = "ln2-levels", style = paste0("--rk-h:", rk_hue(rf)),
        div(class = "ln2-lvgrid", style = sprintf("grid-template-columns:repeat(%d,minmax(0,1fr))", length(bx)), lapply(bx, cell)))
    })
    output$items <- renderDT({
      d <- items(); act <- if (nrow(d)) rep('<button type="button" class="btn btn-sm ln2-rowbtn ln2-out" data-act="out">Take out</button><button type="button" class="btn btn-sm ln2-rowbtn ln2-in" data-act="in">Put in</button>', nrow(d)) else character()
      cell <- if (nrow(d)) paste0('<div class="ln2-it">', htmltools::htmlEscape(d$Item), '</div>', ifelse(nzchar(d$Where), paste0('<div class="ln2-where" title="Rack-Box (vials)">', htmltools::htmlEscape(d$Where), '</div>'), '<div class="ln2-where ln2-nopos">no position yet</div>')) else character()
      show <- data.frame(Item = cell, `In stock` = d$Available, `On map` = ifelse(d$Vials > 0L, d$Vials, ""), ` ` = act, `Item ID` = d[["Item ID"]], check.names = FALSE, stringsAsFactors = FALSE)
      opts <- compact_dt_options(pageLength = 15, scrollX = FALSE, columns = names(show)); opts$scrollX <- FALSE; opts$autoWidth <- FALSE; opts$scrollY <- "calc(100vh - 330px)"
      opts$columnDefs <- c(opts$columnDefs, list(list(visible = FALSE, targets = ncol(show) - 1L), list(orderable = FALSE, searchable = FALSE, className = "ln2-actcol", width = "150px", targets = ncol(show) - 2L), list(width = "62px", targets = 1:2)))
      datatable(show, rownames = FALSE, selection = "none", escape = 2:3, options = opts, class = "stripe hover",
        callback = JS(sprintf("table.on('click','button.ln2-rowbtn',function(e){e.stopPropagation();var r=table.row($(this).closest('tr')).data();Shiny.setInputValue('%s',{id:r[r.length-1],act:$(this).data('act'),t:Date.now()},{priority:'event'});});table.on('dblclick','tbody tr',function(){var r=table.row(this).data();if(r)Shiny.setInputValue('%s',{id:r[r.length-1],t:Date.now()},{priority:'event'});});", ns("row_act"), ns("row_move"))))
    }, server = FALSE)
    out_now_ui <- function() {
      o <- out_rows(); if (!nrow(o)) return(NULL)
      div(class = "ln2-out", div(class = "ln2-sub", "Out now - waiting to be put back"),
        lapply(seq_len(nrow(o)), function(i) {
          days <- suppressWarnings(as.integer(Sys.Date() - as.Date(o[["Usage Date"]][i]))); late <- !is.na(days) && days >= 1L
          div(class = paste("ln2-out-row", if (late) "is-late" else ""),
            span(class = "ln2-out-main", paste0(o[["Item Name"]][i], " x", stock_fmt(abs(stock_num(o[["Quantity"]][i])))),
              span(class = "ln2-out-sub", paste0(ln2_user_name(store, o[["User"]][i]), " - ", o[["Usage Date"]][i], if (late) paste0(" (", days, " d)") else ""))),
            tags$button(type = "button", class = "btn btn-light btn-sm", onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("back_id"), o[["Usage ID"]][i]), "Put back"))
        }))
    }
    output$out_now <- renderUI(out_now_ui())
    output$out_now_m <- renderUI(out_now_ui())

    # ---- activity tab -------------------------------------------------------------------------------------------
    log_who <- reactiveVal("")
    led_view <- reactive({ led <- ledger(); w <- log_who(); if (nzchar(w) && nrow(led)) led[tolower(trimws(led$User)) == tolower(w), , drop = FALSE] else led })
    who_select <- function(id) renderUI({
      led <- ledger(); u <- unique(trimws(led$User[nzchar(trimws(led$User))])); cur <- isolate(log_who())
      ch <- c("Everyone" = "", setNames(u, vapply(u, function(x) sub(" .*$", "", ln2_user_name(store, x)), character(1))))
      selectInput(ns(id), NULL, choices = ch, selected = if (cur %in% ch) cur else "", width = "150px")
    })
    output$log_who <- who_select("log_who_sel"); output$log_who_m <- who_select("log_who_sel_m")
    observeEvent(input$log_who_sel, { if (!identical(input$log_who_sel, log_who())) log_who(input$log_who_sel %||% "") }, ignoreInit = TRUE)
    observeEvent(input$log_who_sel_m, { if (!identical(input$log_who_sel_m, log_who())) log_who(input$log_who_sel_m %||% "") }, ignoreInit = TRUE)
    log_dt <- function(scroll) {
      full <- ledger(); led <- led_view()
      if (!nrow(full)) return(datatable(data.frame(Message = "Nothing logged yet - it will appear here."), rownames = FALSE, selection = "none", options = list(dom = "t")))
      if (!nrow(led)) return(datatable(data.frame(Message = "No entries for this person."), rownames = FALSE, selection = "none", options = list(dom = "t")))
      st <- ln2_status(full)[match(led[["Usage ID"]], full[["Usage ID"]])]
      q <- ifelse(nzchar(trimws(led[["Quantity"]])), paste0(" x", stock_fmt(abs(stock_num(led[["Quantity"]])))), "")
      itm <- ifelse(nzchar(led[["Item Name"]]), led[["Item Name"]], led[["Item ID"]])
      txt <- paste0(sub("^Tank ", "", led[["Entry Type"]]), ": ", itm, q, ifelse(nzchar(st), paste0(" [", st, "]"), ""))
      pos <- trimws(led[["Position"]]); ps <- lapply(pos, ln2_pos_slot); has <- vapply(ps, function(x) nzchar(x$rack) && nzchar(x$box), logical(1))
      entry <- paste0(htmltools::htmlEscape(txt), ifelse(has, paste0('<div class="ln2-where"><a href="#" class="ln2-goslot" title="Show this slot on the Box map" data-i="', seq_len(nrow(led)), '">', htmltools::htmlEscape(pos), '</a></div>'), ""))
      show <- data.frame(When = htmltools::htmlEscape(paste(substring(led[["Usage Date"]], 6), led[["Entry Time"]])), Entry = entry,
        Who = htmltools::htmlEscape(sub(" .*$", "", ln2_user_name(store, led[["User"]]))), check.names = FALSE, stringsAsFactors = FALSE)
      opts <- compact_dt_options(pageLength = 15, scrollX = FALSE, columns = names(show)); opts$scrollX <- FALSE; opts$scrollY <- scroll; opts$columnDefs <- list(list(className = "ln2-wrap", targets = "_all"))
      datatable(show, rownames = FALSE, selection = "single", escape = FALSE, options = opts, class = "stripe hover",
        callback = JS(sprintf("table.on('dblclick','tbody tr',function(){Shiny.setInputValue('%s',{i:table.row(this).index()+1,t:Date.now()},{priority:'event'});});table.on('click','a.ln2-goslot',function(e){e.preventDefault();e.stopPropagation();Shiny.setInputValue('%s',{i:parseInt($(this).attr('data-i'),10),t:Date.now()},{priority:'event'});});", ns("log_dbl"), ns("log_go"))))
    }
    observeEvent(input$log_go, {
      v <- led_view(); i <- as.integer(input$log_go$i); if (length(i) != 1L || is.na(i) || i < 1L || i > nrow(v)) return()
      p <- ln2_pos_slot(v[["Position"]][i]); if (!nzchar(p$rack) || !nzchar(p$box)) return()
      if (!p$rack %in% rack_labels()) return(showNotification(paste0("Rack ", p$rack, " is not in this tank any more."), type = "warning"))
      pre_sel(if (nzchar(p$slot)) p$slot else NULL); rack_f(p$rack); box_f(p$box); updateTabsetPanel(session, "tab", selected = "map")
      sl <- slots(); if (nzchar(p$slot) && !any(sl$Rack == p$rack & sl$Box == p$box & sl$Slot == p$slot)) showNotification(paste0("Slot ", ln2_slot_show(p$slot), " is empty now (the vial was taken out or moved)."), type = "message", duration = 5)
    })
    output$log <- renderDT(log_dt("calc(100vh - 480px)"), server = FALSE)
    output$log_m <- renderDT(log_dt("calc(100vh - 560px)"), server = FALSE)

    # ---- dialogs ------------------------------------------------------------------------------------------------
    item_choices <- function(include_out = FALSE) {
      d <- ln2_items(store, defs(), tank)
      ch <- if (nrow(d)) setNames(d[["Item ID"]], paste0(d$Item, "  (", d$Available, ")")) else character()
      if (include_out) { o <- out_rows(); if (nrow(o)) {
        oc <- setNames(ifelse(nzchar(o[["Item ID"]]), o[["Item ID"]], o[["Item Name"]]), paste0("OUT NOW: ", o[["Item Name"]], " x", stock_fmt(abs(stock_num(o[["Quantity"]])))))
        ch <- c(oc[!duplicated(oc)], ch[!ch %in% oc]) } }
      ch
    }
    who_ui <- function() {
      cur <- me(); dir <- tryCatch(inventory_user_directory(get_sheet(store, "User_Access")), error = function(e) NULL)
      if (can_manage() && !is.null(dir) && nrow(dir)) selectInput(ns("f_who"), "Logging for", setNames(dir$id, paste0(dir$name, " (", dir$id, ")")), selected = if (cur %in% dir$id) cur else NULL, width = "100%")
      else div(class = "ln2-who", "Logging as ", tags$b(ln2_user_name(store, cur)))
    }
    item_ui <- function(selected = NULL, include_out = FALSE, create = TRUE) selectizeInput(ns("f_item"), "Item", choices = c(`Pick an item` = "", item_choices(include_out)), selected = selected, width = "100%",
      options = list(create = create, createOnBlur = create, persist = FALSE, placeholder = if (create) "Pick an item, or type a new name" else "Pick an item",
        render = I("{option_create: function(data, escape){return '<div class=\"create\">Not in the list? Use <strong>' + escape(data.input) + '</strong></div>';}}")))
    box_choices <- function(rack) { cf <- cfg(); n <- if (nzchar(rack)) ln2_boxes_for(cf, rack_labels(), rack) else max(unlist(cf$boxes)); as.character(seq_len(n)) }
    slot_choices <- function(rack, box, occupied) {
      sl <- slots(); s <- sl[sl$Rack == rack & sl$Box == box, , drop = FALSE]; k <- as.character(1:81)
      if (occupied) { s <- s[order(as.integer(s$Slot)), , drop = FALSE]; setNames(s$Slot, paste0(ln2_slot_name(s$Slot), " - ", s$Material)) } else { free <- setdiff(k, s$Slot); setNames(free, ln2_slot_name(free)) }
    }
    pos_ui <- function(rack = "", box = "", slot = "") {
      cf <- cfg(); lp <- last_pos(); if (!nzchar(rack)) rack <- lp$rack; if (!nzchar(box)) box <- lp$box
      mk <- function(id, lab, ch, cur) selectizeInput(ns(id), lab, choices = c("", unique(c(ch, cur[nzchar(cur)]))), selected = cur, width = "100%", options = list(create = FALSE, placeholder = lab))
      div(class = "ln2-three", mk("f_rack", "Rack", rack_labels(), rack), mk("f_box", "Box", box_choices(rack), box), selectizeInput(ns("f_slot"), "Slot (A1-I9)", choices = c(c(" " = ""), if (nzchar(rack) && nzchar(box)) slot_choices(rack, box, FALSE) else setNames(as.character(1:81), ln2_slot_name(1:81))), selected = if (nzchar(slot) && !is.na(ln2_slot_num(slot))) as.character(ln2_slot_num(slot)) else "", width = "100%", options = list(create = FALSE, placeholder = "Slot")))
    }
    item_position <- function(id) { d <- items_all(); i <- match(id, d[["Item ID"]]); if (is.na(i)) NULL else list(rack = d$Rack[i], box = d$Box[i], slot = d$Slot[i]) }
    open_dialog <- function(kind, selected = NULL) {
      dlg(kind); pre <- if (!is.null(selected) && nzchar(selected)) item_position(selected) else NULL
      title <- switch(kind, out = paste("Take out of", label), `in` = paste("Put into", label), move = "Change position")
      showModal(modalDialog(size = "m", easyClose = FALSE, title = title,
        who_ui(), item_ui(selected, include_out = identical(kind, "in"), create = !identical(kind, "move")),
        if (kind == "out") div(id = ns("from_wrap"), selectizeInput(ns("f_from"), "Slots you took from (optional)", choices = character(), multiple = TRUE, width = "100%", options = list(placeholder = "Pick the slots on the Box map"))),
        if (kind != "move") numericInput(ns("f_qty"), "How many (vials / tubes / boxes)", value = 1, min = 0, step = 1, width = "180px"),
        if (kind != "out") pos_ui(pre$rack %||% "", pre$box %||% "", ""),
        if (kind == "in") div(class = "ln2-hint", "Slot is optional. With more than one vial the next free slots are used."),
        if (kind != "move") textAreaInput(ns("f_note"), "Note (optional)", rows = 2, width = "100%", placeholder = if (kind == "out") "e.g. 50 uL from one tube, for the Friday experiment" else "e.g. new freeze, passage 5"),
        if (kind == "out") checkboxInput(ns("f_back"), "I'll bring it back to this tank", FALSE),
        footer = tagList(modalButton("Cancel"), actionButton(ns("save_move"), switch(kind, out = "Save", `in` = "Save", move = "Save position"), class = "btn btn-primary"))))
      if (kind == "out" && !is.null(selected) && nzchar(selected)) { fill_from(selected) }
    }
    fill_from <- function(id) {
      sl <- slots(); s <- sl[sl[["Item ID"]] == id & nzchar(id), , drop = FALSE]
      ch <- if (nrow(s)) setNames(paste(s$Rack, s$Box, s$Slot, sep = "|"), paste0(ln2_slot_label(s$Rack, s$Box, s$Slot), if_else_blank(s$Passage, " - P"), if_else_blank(s$Date, " - "))) else character()
      updateSelectizeInput(session, "f_from", choices = ch, selected = character())
    }
    if_else_blank <- function(x, pre) ifelse(nzchar(x), paste0(pre, x), "")
    observeEvent(input$f_from, { if (dlg() == "out" && length(input$f_from)) updateNumericInput(session, "f_qty", value = length(input$f_from)) }, ignoreNULL = TRUE)
    observeEvent(input$other, open_dialog("in"))
    observeEvent(input$row_act, open_dialog(if (identical(input$row_act$act, "in")) "in" else "out", input$row_act$id), ignoreInit = TRUE)
    observeEvent(input$row_move, item_info(input$row_move$id), ignoreInit = TRUE)
    observeEvent(input$info_move, open_dialog("move", input$info_move), ignoreInit = TRUE)
    observeEvent(input$info_act, open_dialog(if (identical(input$info_act$act, "in")) "in" else "out", input$info_act$id), ignoreInit = TRUE)
    observeEvent(input$back_id, {
      led <- ledger(); r <- led[led[["Usage ID"]] == input$back_id, , drop = FALSE]; if (!nrow(r)) return()
      open_dialog("in", if (nzchar(r[["Item ID"]][1])) r[["Item ID"]][1] else r[["Item Name"]][1])
      updateNumericInput(session, "f_qty", value = abs(stock_num(r[["Quantity"]][1])))
    })
    # choosing an item that already has a position fills Rack / Box; for a take-out the item's slots are offered
    observeEvent(input$f_item, {
      if (dlg() == "out") { fill_from(input$f_item %||% ""); return() }
      if (!dlg() %in% c("in", "move")) return(); p <- item_position(input$f_item %||% ""); if (is.null(p)) return()
      if (nzchar(p$rack)) updateSelectizeInput(session, "f_rack", choices = c("", rack_labels()), selected = p$rack)
      if (nzchar(p$box)) updateSelectizeInput(session, "f_box", choices = c("", box_choices(p$rack)), selected = p$box)
    }, ignoreInit = TRUE)
    observeEvent(input$f_rack, { if (!dlg() %in% c("in", "move")) return(); r <- input$f_rack %||% ""; updateSelectizeInput(session, "f_box", choices = c("", box_choices(r)), selected = if ((input$f_box %||% "") %in% box_choices(r)) input$f_box else "") }, ignoreInit = TRUE)
    observeEvent(list(input$f_rack, input$f_box), {
      if (dlg() != "in") return(); r <- input$f_rack %||% ""; b <- input$f_box %||% ""; if (!nzchar(r) || !nzchar(b)) return()
      fr <- slot_choices(r, b, FALSE); updateSelectizeInput(session, "f_slot", choices = c(c(" " = ""), fr), selected = if (length(fr)) unname(fr)[1] else "")
    }, ignoreInit = TRUE)

    resolve_item <- function(value) {
      value <- trimws(as.character(value %||% "")); if (!nzchar(value)) return(NULL)
      d <- ln2_items(store, defs(), tank); i <- match(value, d[["Item ID"]])
      if (!is.na(i)) return(list(linked = TRUE, id = value, name = d$Item[i], key = d$.asset_key[i]))
      all <- inventory_all_records(store$sheets, defs(), value); j <- which(all[["Item ID"]] == value)
      if (length(j)) return(list(linked = TRUE, id = value, name = all$Item[j[1]], key = all$.asset_key[j[1]]))
      list(linked = FALSE, id = "", name = value, key = "")
    }
    actor_id <- function() { w <- input$f_who; if (!is.null(w) && nzchar(w) && can_manage()) w else me() }
    log_entry <- function(kind, it, qty, note, extra = list()) {
      row <- c(list(`Item ID` = it$id, `Item Name` = it$name, User = actor_id(), Quantity = if (is.na(qty)) "" else stock_fmt(qty), Purpose = note, `Entry Type` = ln2_types[[kind]],
        Category = if (it$linked) definitions[[it$key]]$sheet else "", `Source ID` = tank, `Entry Time` = format(Sys.time(), "%H:%M")), extra)
      stock_ledger_append(store, list(row)); tail(stock_ledger_normalize(get_sheet(store, "Usage"))[["Usage ID"]], 1)
    }
    toast <- function(msg, undo_id = NULL, type = "message") {
      if (!is.null(undo_id)) last_entry(list(id = tail(undo_id, 1), ids = undo_id, t = Sys.time()))
      showNotification(tagList(msg, if (!is.null(undo_id)) actionLink(ns("undo_last"), "Undo", style = "margin-left:10px;font-weight:700")), type = type, id = ns("toast"), duration = if (is.null(undo_id)) 5 else 9)
    }
    person_name <- function() ln2_user_name(store, actor_id())
    # Put vials into free slots / take vials out of slots. Validates first, then writes. Returns the slot rows added or removed.
    slots_put <- function(rack, box, first, n, it, note, person, date) {
      rows <- NULL
      ln2_slots_edit(function(d) {
        used <- d$Slot[d$Tank == tank & d$Rack == rack & d$Box == box]
        free <- setdiff(as.character(seq.int(first, 81L)), used)
        if (length(free) < n) stop(paste0("Not enough free slots in Rack ", rack, ", Box ", box, " from slot ", ln2_slot_name(first), " (need ", n, ", free ", length(free), ")."))
        free <- free[seq_len(n)]
        rows <<- data.frame(Tank = tank, Rack = rack, Box = box, Slot = free, Material = it$name, Passage = "", Amount = "", Source = "", Person = person, Date = date, `Item ID` = it$id, Note = note, Original = "", Updated = format(Sys.time(), "%Y-%m-%d %H:%M"), `Updated By` = actor_id(), check.names = FALSE, stringsAsFactors = FALSE)
        rows <<- ln2_fill_cols(rows)
        rbind(d, rows)
      })
      rows
    }
    slots_take <- function(keys) {
      removed <- NULL
      ln2_slots_edit(function(d) { k <- paste(d$Rack, d$Box, d$Slot, sep = "|"); hit <- d$Tank == tank & k %in% keys
        if (sum(hit) < length(keys)) stop("One of those slots was already emptied. Refresh and try again.")
        removed <<- d[hit, , drop = FALSE]; d[!hit, , drop = FALSE] })
      removed
    }
    save_move <- function() {
      kind <- dlg()
      tryCatch({
        it <- resolve_item(input$f_item); if (is.null(it)) stop("Pick an item first.")
        if (kind == "move" && !it$linked) stop("Pick an item from the list to change its position.")
        from <- if (kind == "out") as.character(input$f_from %||% character()) else character()
        q <- if (kind == "move") 0 else if (length(from)) length(from) else suppressWarnings(as.numeric(input$f_qty)); if (kind != "move" && (is.na(q) || q <= 0)) stop("Enter how many (more than 0).")
        sl1 <- suppressWarnings(as.integer(input$f_slot %||% "")); if (kind != "out" && !is.na(sl1) && (sl1 < 1L || sl1 > 81L)) stop("Slot must be between A1 and I9.")
        rk <- trimws(input$f_rack %||% ""); bx <- trimws(input$f_box %||% "")
        if (kind == "in" && !is.na(sl1) && (!nzchar(rk) || !nzchar(bx))) stop("Pick the rack and box for that slot.")
        note <- trimws(input$f_note %||% ""); pos <- if (kind == "out") "" else ln2_pos_compose(rk, bx, if (is.na(sl1)) "" else as.character(sl1))
        if (kind == "move" && !nzchar(pos)) stop("Pick a rack and box.")
        # box map first (it checks that the slots are free / taken), then stock and log
        added <- NULL; removed <- NULL
        if (kind == "in" && !is.na(sl1)) added <- slots_put(rk, bx, sl1, as.integer(q), it, note, person_name(), today())
        if (kind == "out" && length(from)) { removed <- slots_take(from); pos <- paste(ln2_slot_label(removed$Rack, removed$Box, removed$Slot), collapse = "; ") }
        stock <- NULL; msg <- NULL
        if (it$linked) stock <- ln2_adjust_stock(store, defs(), it$key, it$id, if (kind == "out") -q else if (kind == "in") q else 0, tank = if (kind != "out") tank else NULL, position = if (kind == "in" && !is.na(sl1)) ln2_pos_compose(rk, bx, "") else pos)
        if (!is.null(stock) && stock$clamped) { note <- trimws(paste0(note, " [stock was ", stock_fmt(stock$old), ", set to 0 - please recount]")); msg <- "The stock was lower than the amount taken, so it is now 0. An inventory manager will recount." }
        extra <- list(`Will Return` = if (kind == "out" && isTRUE(input$f_back)) "Y" else "N", Position = pos,
          `Book Quantity` = if (is.null(stock)) "" else stock_fmt(stock$old), `Counted Quantity` = if (is.null(stock)) "" else stock_fmt(stock$new))
        new_id <- log_entry(kind, it, if (kind == "move") NA_real_ else if (kind == "out") -q else q, note, extra)
        slot_ops(if (!is.null(added) || !is.null(removed)) list(id = new_id, added = added, removed = removed) else NULL)
        if (kind == "in") { ln2_close_returns(store, tank, it, q, new_id); last_pos(list(rack = rk, box = bx)) }
        safe_append_audit_log(store, paste("LN2", switch(kind, out = "take out", `in` = "put in", move = "move")), "LN2", record_id = if (nzchar(it$id)) it$id else it$name,
          field = "Quantity", old_value = if (is.null(stock)) "" else stock_fmt(stock$old), new_value = if (is.null(stock)) "" else stock_fmt(stock$new), details = paste0(tank, if (nzchar(pos)) paste0(" ", pos) else "", ": ", note))
        if (it$linked) sync_items(it$id, verified = identical(kind, "out"))
        removeModal(); tick(tick() + 1L)
        toast(paste0("Logged: ", it$name, if (kind == "move") paste0(" is now at ", pos) else paste0(" x", stock_fmt(q), if (!is.null(stock)) paste0(" (", stock_fmt(stock$new), " in stock now)") else " - an inventory manager will add it to the inventory")), new_id, if (is.null(msg)) "message" else "warning")
        if (!is.null(msg)) showNotification(msg, type = "warning", duration = 10)
      }, error = function(e) showNotification(conditionMessage(e), type = "error"))
    }
    observeEvent(input$save_move, save_move())

    # ---- box map (81 slots per box) ---------------------------------------------------------------------------
    vq <- reactive({ q <- trimws(input$vsearch %||% ""); if (nzchar(q)) inventory_search_tokens(q) else character() })
    slot_text <- function(d) tolower(paste(d$Material, d$Passage, d$Amount, d$Source, d$Person, d$Date, d$Note, d$Original, d$Rack, d$Box))
    output$map_title <- renderUI({
      rf <- rack_f(); bf <- box_f()
      if (rf %in% c("all", "__none") || bf == "all") return(NULL)
      sl <- slots(); n <- sum(sl$Rack == rf & sl$Box == bf); bn <- boxnotes(); nt <- bn[bn$Rack == rf & bn$Box == bf, , drop = FALSE]
      note <- if (nrow(nt) && nzchar(nt$Note[1])) nt$Note[1] else ""; upd <- if (nrow(nt) && nzchar(nt$Updated[1])) paste0("updated ", nt$Updated[1]) else ""
      div(class = "ln2-map-title", style = paste0("--rk-h:", rk_hue(rf)), span(class = "ln2-rack-pill", paste0("Rack ", rf, " / Box ", bf)),
        span(class = "ln2-map-sub", title = paste(c(paste0(n, " of 81 slots in use"), note, upd), collapse = " - "), paste0(n, "/81")),
        if (nzchar(note)) span(class = "ln2-map-note", title = note, note),
        if (can_manage()) actionLink(ns("box_note"), "Note", class = "ln2-guide", title = "Box note"),
        if (can_manage()) actionLink(ns("box_move"), "Move", class = "ln2-guide", title = "Move or swap this box"))
    })
    output$map_actions <- renderUI({
      rf <- rack_f(); bf <- box_f(); if (rf %in% c("all", "__none") || bf == "all") return(NULL)
      ks <- as.character(unlist(input$slot_sel)); sl <- slots(); filled <- sl$Slot[sl$Rack == rf & sl$Box == bf]
      nf <- sum(ks %in% filled); ne <- sum(!ks %in% filled)
      can_out <- nf > 0L && ne == 0L; can_in <- ne > 0L && nf == 0L
      ks <- ks[order(as.integer(ks))]; kn <- ln2_slot_name(ks); lab <- if (length(ks) <= 6L) paste(kn, collapse = ", ") else paste0(paste(kn[1:6], collapse = ", "), " ... (", length(ks), " in all)")
      msg <- if (!length(ks)) "Click a slot" else if (nf && ne) "Select only filled or only empty slots" else paste0(if (length(ks) == 1L) "Slot " else "Slots ", lab, if (nf) " - filled" else " - empty")
      div(class = "ln2-actbar", span(class = paste("ln2-actmsg", if (nf && ne) "is-warn" else ""), msg),
        tags$button(type = "button", class = "btn btn-sm ln2-rowbtn ln2-out", disabled = if (!can_out) NA else NULL, title = "Take out the vial in the selected slot (needs a filled slot)", onclick = sprintf("Shiny.setInputValue('%s',Date.now(),{priority:'event'})", ns("act_take")), "Take out"),
        tags$button(type = "button", class = "btn btn-sm ln2-rowbtn ln2-in", disabled = if (!can_in) NA else NULL, title = "Put a vial into the selected slot (needs an empty slot)", onclick = sprintf("Shiny.setInputValue('%s',Date.now(),{priority:'event'})", ns("act_put")), "Put in"),
        tags$button(type = "button", class = "btn btn-sm ln2-rowbtn", disabled = if (!(nf > 0L)) NA else NULL, title = "Print a Dymo label for each selected filled slot", onclick = sprintf("Shiny.setInputValue('%s',Date.now(),{priority:'event'})", ns("act_label")), "Print label"))
    })
    output$map_guide <- renderUI(NULL)   # Phase 4: the illustrated how-to lives in the Quick guide popup
    observeEvent(list(rack_f(), box_f()), sel_slot(NULL), ignoreInit = TRUE)
    open_act <- function(kind) {
      rf <- rack_f(); bf <- box_f(); ks <- as.character(unlist(input$slot_sel)); req(length(ks) > 0L)
      ks <- ks[order(as.integer(ks))]; sel_slot(list(rack = rf, box = bf, slot = ks[1], slots = ks, filled = identical(kind, "take")))
      sl <- slots(); s0 <- sl[sl$Rack == rf & sl$Box == bf & sl$Slot %in% ks, , drop = FALSE]; s0 <- s0[order(as.integer(s0$Slot)), , drop = FALSE]
      where <- paste0("Rack ", rf, ", Box ", bf)
      if (identical(kind, "take")) {
        showModal(modalDialog(size = "m", easyClose = FALSE, title = paste0("Take out ", nrow(s0), " vial", if (nrow(s0) == 1L) "" else "s", " - ", where), who_ui(),
          div(class = "ln2-sel-list", lapply(seq_len(nrow(s0)), function(i) div(span(class = "ln2-sel-n", paste0("Slot ", ln2_slot_name(s0$Slot[i]))), span(paste(c(s0$Material[i], if (nzchar(s0$Passage[i])) paste0("P", s0$Passage[i]), s0$Date[i]), collapse = "  "))))),
          textAreaInput(ns("sl_note"), "Note (optional)", rows = 2, width = "100%", placeholder = "e.g. 50 uL from one tube, for the Friday experiment"),
          footer = tagList(modalButton("Cancel"), actionButton(ns("sl_take"), "Take out", class = "btn ln2-out-btn"))))
      } else {
        showModal(modalDialog(size = "m", easyClose = FALSE, title = paste0("Put in ", length(ks), " vial", if (length(ks) == 1L) "" else "s", " - ", where, ", slot", if (length(ks) == 1L) " " else "s ", paste(ln2_slot_name(ks), collapse = ", ")), who_ui(), slot_fields(NULL),
          div(class = "ln2-hint", "One vial goes into each selected slot."),
          footer = tagList(modalButton("Cancel"), actionButton(ns("sl_put"), "Put in", class = "btn btn-primary"))))
      }
    }
    observeEvent(input$act_label, {
      rf <- rack_f(); bf <- box_f(); ks <- as.character(unlist(input$slot_sel)); sl <- slots(); s0 <- sl[sl$Rack == rf & sl$Box == bf & sl$Slot %in% ks, , drop = FALSE]
      if (!nrow(s0)) return(showNotification("Select filled slots first.", type = "warning"))
      s0 <- s0[order(as.integer(s0$Slot)), , drop = FALSE]
      open_label(lapply(seq_len(nrow(s0)), function(i) label_lines(s0$Material[i], s0$Passage[i], s0$Date[i], label_position_text(tank, s0$Rack[i], s0$Box[i], s0$Slot[i]), s0$Person[i])))
    }, ignoreInit = TRUE)
    observeEvent(input$act_take, open_act("take"), ignoreInit = TRUE)
    observeEvent(input$act_put, open_act("put"), ignoreInit = TRUE)
    output$boxgrid <- renderUI({
      rf <- rack_f(); bf <- box_f(); if (rf %in% c("all", "__none") || bf == "all") return(NULL)
      pre <- pre_sel(); sl <- slots(); s <- sl[sl$Rack == rf & sl$Box == bf, , drop = FALSE]; tk <- vq(); hue <- ln2_hue(s$Material); txt <- slot_text(s)
      cl_all <- ln2_cell_lines(store); bkey <- function(d) paste(ifelse(nzchar(d[["Item ID"]]), d[["Item ID"]], d$Material), d$Batch, d$Date, d$Passage, sep = "|"); bcount <- table(bkey(sl))
      tip_for <- function(i) { id <- trimws(s[["Item ID"]][i]); j <- if (nzchar(id)) match(id, cl_all[["Item ID"]]) else NA_integer_
        tryCatch(ln2_slot_tip_html(s[i, , drop = FALSE], if (is.na(j)) NULL else cl_all[j, , drop = FALSE], as.integer(bcount[[bkey(s[i, , drop = FALSE])]] %||% 1L)), error = function(e) htmltools::htmlEscape(paste(s$Material[i], s$Passage[i]))) }
      cells <- lapply(1:81, function(k) {
        i <- match(as.character(k), s$Slot); dbl <- sprintf("Shiny.setInputValue('%s',%d,{priority:'event'})", ns("slot_click"), k)
        click <- sprintf("var b=this;var g=b.closest('.ln2-slotgrid');var was=b.classList.contains('is-sel');[].forEach.call(g.querySelectorAll('.is-sel'),function(x){x.classList.remove('is-sel')});if(!was)b.classList.add('is-sel');Shiny.setInputValue('%s',[].map.call(g.querySelectorAll('.is-sel'),function(x){return x.getAttribute('data-k')}),{priority:'event'});", ns("slot_sel"))
        if (is.na(i)) return(tags$button(type = "button", class = paste("ln2-slot is-empty", if (length(tk)) "is-dim" else "", if (identical(pre, as.character(k))) "is-sel" else ""), onclick = click, ondblclick = dbl, `data-k` = k, title = paste0("Slot ", ln2_slot_name(k), " - empty. Click to select, double-click to put a vial in."), span(class = "ln2-slot-n", ln2_slot_name(k))))
        hit <- length(tk) && all(vapply(tk, function(t) grepl(t, txt[i], fixed = TRUE), logical(1)))
        sub <- paste(c(if (nzchar(s$Passage[i])) paste0("P", s$Passage[i]), if (!is.na(suppressWarnings(as.Date(s$Date[i])))) format(as.Date(s$Date[i]), "%m/%d/%y")), collapse = " ")
        tags$button(type = "button", class = paste("ln2-slot", if (identical(pre, as.character(k))) "is-sel" else "", if (length(tk) && hit) "is-hit" else if (length(tk)) "is-dim" else ""), style = sprintf("--h:%d", hue[i]), onclick = click, ondblclick = dbl, `data-k` = k,
          `data-ln2tip` = paste0('<div class="lt-slot">Slot ', ln2_slot_name(k), '</div>', tip_for(i), '<div class="lt-foot">Click to select, double-click for details</div>'), `aria-label` = paste0("Slot ", ln2_slot_name(k), ": ", s$Material[i]),
          span(class = "ln2-slot-n", ln2_slot_name(k)), span(class = "ln2-slot-m", s$Material[i]), span(class = "ln2-slot-d", sub))
      })
      div(class = "ln2-slotgrid", cells, tags$script(HTML(sprintf("Shiny.setInputValue('%s',%s,{priority:'event'});", ns("slot_sel"), if (is.null(pre)) "[]" else sprintf("['%s']", pre)))))
    })
    output$vfound <- renderDT({
      tk <- vq(); sl <- slots()
      if (!length(tk)) return(datatable(data.frame(Message = "Type in the search box to find a vial anywhere in this tank."), rownames = FALSE, selection = "none", options = list(dom = "t")))
      txt <- slot_text(sl); ok <- rep(TRUE, nrow(sl)); for (t in tk) ok <- ok & grepl(t, txt, fixed = TRUE); d <- sl[ok, , drop = FALSE]
      if (!nrow(d)) return(datatable(data.frame(Message = "No vial matches."), rownames = FALSE, selection = "none", options = list(dom = "t")))
      d <- d[order(d$Rack, as.integer(d$Box), as.integer(d$Slot)), , drop = FALSE]
      show <- data.frame(Rack = d$Rack, Box = d$Box, Slot = ln2_slot_name(d$Slot), Material = d$Material, Passage = d$Passage, Date = d$Date, Person = d$Person, check.names = FALSE, stringsAsFactors = FALSE)
      opts <- compact_dt_options(pageLength = 15, scrollX = FALSE, columns = names(show)); opts$scrollX <- FALSE; opts$scrollY <- "calc(100vh - 360px)"
      datatable(show, rownames = FALSE, selection = "single", escape = TRUE, options = opts, class = "stripe hover")
    }, server = FALSE)
    observeEvent(input$vfound_rows_selected, {
      i <- input$vfound_rows_selected; tk <- vq(); if (!length(i) || !length(tk)) return()
      sl <- slots(); txt <- slot_text(sl); ok <- rep(TRUE, nrow(sl)); for (t in tk) ok <- ok & grepl(t, txt, fixed = TRUE); d <- sl[ok, , drop = FALSE]; d <- d[order(d$Rack, as.integer(d$Box), as.integer(d$Slot)), , drop = FALSE]
      if (i > nrow(d)) return(); pre_sel(as.character(d$Slot[i])); rack_f(d$Rack[i]); box_f(d$Box[i])
    })

    # ---- one place to find things: item details + Locations browser ---------------------------------------------
    sel_js <- function(...) sprintf("var p=this.parentNode;p.querySelectorAll('.is-on').forEach(function(x){x.classList.remove('is-on')});this.classList.add('is-on');Shiny.setInputValue('%s',%s,{priority:'event'});", ...)
    item_info <- function(id) {
      d <- items_all(); i <- match(id, d[["Item ID"]]); if (is.na(i)) return()
      sl <- slots(); s <- sl[sl[["Item ID"]] == id & nzchar(id), , drop = FALSE]; s <- s[order(s$Rack, suppressWarnings(as.integer(s$Box)), suppressWarnings(as.integer(s$Slot))), , drop = FALSE]
      body <- if (nrow(s)) div(class = "ln2-poslist",
        div(class = "ln2-hint", "Double-click a row to open that box on the Box map."),
        tags$table(class = "ln2-mini", tags$thead(tags$tr(lapply(c("Rack", "Box", "Slot", "Passage", "Date", "Person"), tags$th))),
          tags$tbody(lapply(seq_len(nrow(s)), function(k) tags$tr(ondblclick = sprintf("Shiny.setInputValue('%s','%s|%s',{priority:'event'})", ns("loc_go"), s$Rack[k], s$Box[k]),
            tags$td(s$Rack[k]), tags$td(s$Box[k]), tags$td(ln2_slot_name(s$Slot[k])), tags$td(s$Passage[k]), tags$td(s$Date[k]), tags$td(s$Person[k])))))) else
        div(class = "ln2-hint", if (nzchar(d$Rack[i])) paste0("Recorded position: ", d[["Location Detail"]][i]) else "No position recorded yet. Use Change position, or click an empty slot on the Box map.")
      btn <- function(act, txt, cls) tags$button(type = "button", class = paste("btn btn-sm", cls), onclick = sprintf("Shiny.setInputValue('%s',{id:'%s',act:'%s',t:Date.now()},{priority:'event'})", ns("info_act"), id, act), txt)
      showModal(modalDialog(size = "m", easyClose = TRUE, title = d$Item[i],
        div(class = "ln2-info-top", span(class = "ln2-chip", paste0("In stock: ", d$Available[i])), span(class = "ln2-chip", paste0(nrow(s), " vial", if (nrow(s) == 1L) "" else "s", " on the map"))), body,
        footer = tagList(modalButton("Close"), tags$button(type = "button", class = "btn btn-light", onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("info_move"), id), "Change position"), btn("in", "Put in", "ln2-in"), btn("out", "Take out", "ln2-out"))))
    }
    loc_r <- reactiveVal(""); loc_b <- reactiveVal("")
    observeEvent(input$loc_open, {
      rf <- rack_f(); loc_r(if (rf %in% c("all", "__none")) "" else rf); loc_b(if (rf %in% c("all", "__none")) "" else if (box_f() == "all") "" else box_f())
      showModal(modalDialog(size = "l", easyClose = TRUE, title = paste("Locations -", label),
        div(class = "ln2-loc-hint", tags$b("Click"), " a rack or a box to see what is inside.  ", tags$b("Double-click"), " a rack to list its items, or a box to open its 81-slot map."),
        div(class = "ln2-loc-racks", uiOutput(ns("loc_racks"))), uiOutput(ns("loc_boxes")), uiOutput(ns("loc_contents")),
        footer = modalButton("Close")))
    })
    output$loc_racks <- renderUI({
      sl <- slots(); racks <- rack_labels(); cnt <- table(factor(sl$Rack, levels = racks)); cur <- isolate(loc_r())
      div(class = "ln2-loc-row", span(class = "ln2-loc-lab", "Rack"), lapply(racks, function(r) tags$button(type = "button", class = paste("ln2-lvl ln2-loc-rack", if (identical(cur, r)) "is-on" else if (cnt[[r]] == 0L) "is-empty" else ""), style = paste0("--rk-h:", rk_hue(r)),
        title = paste0("Rack ", r, ": ", cnt[[r]], " vials. Double-click to list its items."),
        onclick = sel_js(ns("loc_rack"), sprintf("'%s'", r)), ondblclick = sprintf("Shiny.setInputValue('%s','%s|',{priority:'event'})", ns("loc_go"), r),
        span(class = "ln2-lvl-t", r), span(class = "ln2-lvl-n", cnt[[r]]))))
    })
    observeEvent(input$loc_rack, { loc_r(as.character(input$loc_rack)); loc_b("") })
    observeEvent(input$loc_box, loc_b(as.character(input$loc_box)))
    output$loc_boxes <- renderUI({
      r <- loc_r(); if (!nzchar(r)) return(NULL)
      nb <- ln2_boxes_for(cfg(), rack_labels(), r); sl <- slots(); sl <- sl[sl$Rack == r, , drop = FALSE]; bx <- as.character(seq_len(nb)); cnt <- table(factor(sl$Box, levels = bx)); cur <- isolate(loc_b())
      div(class = "ln2-loc-row", style = paste0("--rk-h:", rk_hue(r)), span(class = "ln2-loc-lab", "Box"), div(class = "ln2-loc-boxes", lapply(bx, function(v) { n <- as.integer(cnt[[v]])
        tags$button(type = "button", class = paste("ln2-lvl", if (identical(cur, v)) "is-on" else if (n == 0L) "is-empty" else ""), title = paste0("Rack ", r, ", Box ", v, ": ", n, " of 81 slots in use. Double-click to open the map."),
          onclick = sel_js(ns("loc_box"), sprintf("'%s'", v)), ondblclick = sprintf("Shiny.setInputValue('%s','%s|%s',{priority:'event'})", ns("loc_go"), r, v),
          span(class = "ln2-lvl-t", v), span(class = "ln2-lvl-n", if (n == 0L) "-" else n), span(class = "ln2-lvl-m", span(style = sprintf("width:%d%%", as.integer(round(100 * n / 81)))))) })))
    })
    output$loc_contents <- renderUI({
      r <- loc_r(); b <- loc_b(); if (!nzchar(r)) return(div(class = "ln2-loc-empty", "Pick a rack above."))
      sl <- slots(); sl <- sl[sl$Rack == r, , drop = FALSE]
      if (nzchar(b)) {
        s <- sl[sl$Box == b, , drop = FALSE]; s <- s[order(as.integer(s$Slot)), , drop = FALSE]; bn <- boxnotes(); nt <- bn[bn$Rack == r & bn$Box == b, , drop = FALSE]
        meta <- paste(c(paste0(nrow(s), " of 81 slots used"), if (nrow(nt) && nzchar(nt$Updated[1])) paste0("box updated ", nt$Updated[1]), if (nrow(nt) && nzchar(nt$Note[1])) nt$Note[1]), collapse = " - ")
        div(class = "ln2-loc-box", div(class = "ln2-loc-title", paste0("Rack ", r, ", Box ", b), span(class = "ln2-hint", meta)),
          if (!nrow(s)) div(class = "ln2-loc-empty", "This box is empty.") else div(class = "ln2-loc-scroll", tags$table(class = "ln2-mini", tags$thead(tags$tr(lapply(c("Slot", "Material", "Passage", "Amount", "Person", "Date"), tags$th))),
            tags$tbody(lapply(seq_len(nrow(s)), function(k) tags$tr(tags$td(ln2_slot_name(s$Slot[k])), tags$td(s$Material[k]), tags$td(s$Passage[k]), tags$td(s$Amount[k]), tags$td(s$Person[k]), tags$td(s$Date[k])))))))
      } else {
        m <- sl[nzchar(sl$Material), , drop = FALSE]
        if (!nrow(m)) return(div(class = "ln2-loc-empty", paste0("Rack ", r, " has no vials recorded.")))
        agg <- do.call(rbind, lapply(split(m, tolower(m$Material)), function(x) data.frame(Material = x$Material[1], Vials = nrow(x), Boxes = paste(unique(x$Box[order(as.integer(x$Box))]), collapse = ", "), stringsAsFactors = FALSE)))
        agg <- agg[order(-agg$Vials, agg$Material), , drop = FALSE]
        div(class = "ln2-loc-box", div(class = "ln2-loc-title", paste0("Rack ", r, " - everything inside"), span(class = "ln2-hint", paste0(nrow(m), " vials, ", nrow(agg), " materials. Click a box above for its slots."))),
          div(class = "ln2-loc-scroll", tags$table(class = "ln2-mini", tags$thead(tags$tr(lapply(c("Material", "Vials", "In boxes"), tags$th))),
            tags$tbody(lapply(seq_len(nrow(agg)), function(k) tags$tr(tags$td(agg$Material[k]), tags$td(agg$Vials[k]), tags$td(agg$Boxes[k])))))))
      }
    })
    observeEvent(input$loc_go, {
      v <- strsplit(as.character(input$loc_go), "|", fixed = TRUE)[[1]]; r <- v[1]; b <- if (length(v) > 1L) v[2] else ""; if (is.na(b)) b <- ""
      rack_f(r); box_f(if (nzchar(b)) b else "all"); removeModal(); updateTabsetPanel(session, "tab", selected = if (nzchar(b)) "map" else "items")
      showNotification(if (nzchar(b)) paste0("Rack ", r, ", Box ", b, " - click a slot to see or take out the vial.") else paste0("Showing the items in Rack ", r, ". Click All to go back."), type = "message", duration = 5)
    })
    observeEvent(input$box_move, {
      if (!can_manage()) return(); rf <- rack_f(); bf <- box_f(); if (rf %in% c("all", "__none") || bf == "all") return()
      n <- sum(slots()$Rack == rf & slots()$Box == bf)
      showModal(modalDialog(size = "s", easyClose = TRUE, title = paste0("Move or swap Rack ", rf, ", Box ", bf),
        div(class = "ln2-note", paste0("The whole box (", n, " vial", if (n == 1L) "" else "s", ", with its note) goes to the place you pick. If that place already holds a box, the two boxes swap.")),
        div(class = "ln2-two", selectInput(ns("bm_rack"), "To rack", rack_labels(), selected = rf, width = "100%"), uiOutput(ns("bm_box_ui"))),
        uiOutput(ns("bm_info")),
        footer = tagList(modalButton("Cancel"), actionButton(ns("bm_ok"), "Move box", class = "btn btn-primary"))))
    })
    output$bm_box_ui <- renderUI({
      tr <- input$bm_rack %||% rack_f(); nb <- ln2_boxes_for(cfg(), rack_labels(), tr); sl <- slots(); cnt <- table(factor(sl$Box[sl$Rack == tr], levels = as.character(seq_len(nb))))
      ch <- setNames(as.character(seq_len(nb)), paste0(seq_len(nb), ifelse(as.integer(cnt) > 0L, paste0(" - ", as.integer(cnt), " vials"), "")))
      selectInput(ns("bm_box"), "To box", ch, selected = if (identical(tr, rack_f())) box_f() else "1", width = "100%")
    })
    output$bm_info <- renderUI({
      tr <- input$bm_rack %||% ""; tb <- input$bm_box %||% ""; if (!nzchar(tr) || !nzchar(tb)) return(NULL)
      sl <- slots(); n <- sum(sl$Rack == tr & sl$Box == tb)
      if (identical(c(tr, tb), c(rack_f(), box_f()))) return(div(class = "ln2-note", "That is where the box is now. Pick another place."))
      div(class = "ln2-note", if (n) paste0("Rack ", tr, ", Box ", tb, " holds ", n, " vial", if (n == 1L) "" else "s", ": the two boxes will swap places.") else paste0("Rack ", tr, ", Box ", tb, " is empty: the box will move there."))
    })
    observeEvent(input$bm_ok, tryCatch({
      if (!can_manage()) stop("Only an inventory manager can move boxes.")
      rf <- rack_f(); bf <- box_f(); tr <- as.character(input$bm_rack %||% ""); tb <- as.character(input$bm_box %||% "")
      if (!nzchar(tr) || !nzchar(tb)) stop("Pick the place to move the box to.")
      if (identical(c(tr, tb), c(rf, bf))) stop("That is where the box is now.")
      stamp <- format(Sys.time(), "%Y-%m-%d %H:%M"); swapped <- FALSE; moved <- 0L
      touched <- { sl0 <- slots(); sl0[["Item ID"]][(sl0$Rack == rf & sl0$Box == bf) | (sl0$Rack == tr & sl0$Box == tb)] }
      ln2_slots_edit(function(d) {
        a <- d$Tank == tank & d$Rack == rf & d$Box == bf; b <- d$Tank == tank & d$Rack == tr & d$Box == tb
        moved <<- sum(a); swapped <<- any(b)
        if (!any(a) && !any(b)) stop("Both boxes are empty - nothing to move.")
        d$Rack[a] <- tr; d$Box[a] <- tb; d$Rack[b] <- rf; d$Box[b] <- bf
        d$Updated[a | b] <- stamp; d[["Updated By"]][a | b] <- actor_id(); d })
      ln2_boxes_edit(function(d) {
        a <- d$Tank == tank & d$Rack == rf & d$Box == bf; b <- d$Tank == tank & d$Rack == tr & d$Box == tb
        d$Rack[a] <- tr; d$Box[a] <- tb; d$Rack[b] <- rf; d$Box[b] <- bf; d })
      what <- paste0("Box ", bf, " (Rack ", rf, ") ", if (swapped) "swapped with" else "moved to", " Rack ", tr, ", Box ", tb)
      log_entry("move", list(id = "", name = what, linked = FALSE, key = ""), NA_real_, "", list(Position = ln2_pos_compose(tr, tb, "")))
      safe_append_audit_log(store, "LN2 box move", "LN2", record_id = paste0(tank, " ", rf, "-", bf), details = what)
      sync_items(touched)
      rack_f(tr); box_f(tb); pre_sel(NULL); removeModal(); tick(tick() + 1L)
      showNotification(paste0(what, "."), type = "message", duration = 6)
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$box_note, {
      if (!can_manage()) return(); bn <- boxnotes(); nt <- bn[bn$Rack == rack_f() & bn$Box == box_f(), , drop = FALSE]
      showModal(modalDialog(size = "s", easyClose = TRUE, title = paste0("Box note - Rack ", rack_f(), ", Box ", box_f()),
        textInput(ns("bn_text"), "Note", value = if (nrow(nt)) nt$Note[1] else "", placeholder = "e.g. from Yanan", width = "100%"),
        dateInput(ns("bn_date"), "Last updated", value = if (nrow(nt) && nzchar(nt$Updated[1])) as.Date(nt$Updated[1]) else Sys.Date(), width = "100%"),
        footer = tagList(modalButton("Cancel"), actionButton(ns("bn_ok"), "Save", class = "btn btn-primary"))))
    })
    observeEvent(input$bn_ok, tryCatch({
      rk <- rack_f(); bx <- box_f(); nt <- trimws(input$bn_text %||% ""); up <- if (length(input$bn_date) && !is.na(input$bn_date)) as.character(input$bn_date) else ""
      ln2_boxes_edit(function(d) { d <- d[!(d$Tank == tank & d$Rack == rk & d$Box == bx), , drop = FALSE]; rbind(d, data.frame(Tank = tank, Rack = rk, Box = bx, Note = nt, Updated = up, stringsAsFactors = FALSE)) })
      removeModal(); tick(tick() + 1L)
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))

    # click a slot: details / edit / take out, or put a vial in an empty slot
    people_choices <- function(cur = "") {
      dir <- tryCatch(inventory_user_directory(get_sheet(store, "User_Access")), error = function(e) NULL)
      nm <- if (!is.null(dir) && nrow(dir)) dir$name else character()
      unique(c("", nm, cur[nzchar(cur)]))
    }
    # Material dropdown: cell lines from the Cell Line sheet (value = Item ID, searchable by name / alias / species / ID), then other items and typed names
    mat_choices <- function(cur_name = "") {
      cl <- ln2_cell_lines(store); it <- ln2_items(store, defs(), tank); on <- if (nrow(it)) it$Item[!it[["Item ID"]] %in% cl[["Item ID"]]] else character()
      ln2_material_choices(cl, on, cur_name)
    }
    mat_value <- function(r) { if (is.null(r)) return(""); id <- trimws(r[["Item ID"]]); if (nzchar(id) && id %in% ln2_cell_lines(store)[["Item ID"]]) id else r$Material }
    slot_fields <- function(r = NULL) tagList(
      selectizeInput(ns("sl_material"), "Cell line / material", choices = mat_choices(if (is.null(r)) "" else r$Material), selected = mat_value(r), width = "100%",
        options = list(create = TRUE, createOnBlur = TRUE, placeholder = "Search a cell line, or type a name", onInitialize = I('function() { if (!this.getValue()) this.setValue(""); }'))),
      uiOutput(ns("nl_hint")),
      div(class = "ln2-two ln2-passage-row", textInput(ns("sl_passage"), "Passage (P number)", if (is.null(r)) "" else r$Passage, placeholder = "e.g. P5", width = "100%"), textInput(ns("sl_amount"), "Amount", if (is.null(r)) "" else r$Amount, placeholder = "e.g. 10 x 10^6 cells", width = "100%")),
      div(class = "ln2-two", selectizeInput(ns("sl_person"), "Person", choices = people_choices(if (is.null(r)) "" else r$Person), selected = if (is.null(r)) person_name() else r$Person, width = "100%", options = list(create = TRUE, createOnBlur = TRUE)),
        suppressWarnings(dateInput(ns("sl_date"), "Date frozen", value = if (is.null(r) || !nzchar(r$Date) || is.na(suppressWarnings(as.Date(r$Date)))) Sys.Date() else as.Date(r$Date), width = "100%"))),
      tags$details(class = "more-details", tags$summary("More details (Optional)"),
      div(class = "ln2-two", textInput(ns("sl_source"), "Source", if (is.null(r)) "" else r$Source, placeholder = "e.g. DSMZ", width = "100%"), textInput(ns("sl_cells"), "Cells per vial", if (is.null(r)) "" else r[["Cell Number"]], placeholder = "e.g. 5 x 10^6", width = "100%")),
      div(class = "ln2-two", textInput(ns("sl_fmed"), "Freezing medium", if (is.null(r)) "" else r[["Freeze Medium"]], placeholder = "e.g. 90% FBS + 10% DMSO", width = "100%"), textInput(ns("sl_batch"), "Freeze batch", if (is.null(r)) "" else r$Batch, placeholder = "e.g. B2026-03", width = "100%")),
      div(class = "ln2-two", selectInput(ns("sl_myco"), "Mycoplasma tested at freeze", c("", "Negative", "Positive", "Not tested"), selected = if (is.null(r)) "" else r[["Myco Tested"]], width = "100%"), selectInput(ns("sl_legacy"), "Legacy status", c("", "Legacy", "Verified"), selected = if (is.null(r)) "" else r[["Legacy Status"]], width = "100%"))),
      textInput(ns("sl_note"), "Note (optional)", if (is.null(r)) "" else r$Note, width = "100%"))
    observeEvent(input$slot_click, {
      rf <- rack_f(); bf <- box_f(); k <- as.character(input$slot_click); sl <- slots(); r <- sl[sl$Rack == rf & sl$Box == bf & sl$Slot == k, , drop = FALSE]
      sel_slot(list(rack = rf, box = bf, slot = k, filled = nrow(r) > 0L))
      if (!nrow(r)) {
        showModal(modalDialog(size = "m", easyClose = FALSE, title = paste0("Put a vial in ", ln2_slot_label(rf, bf, k)), who_ui(), slot_fields(NULL),
          footer = tagList(modalButton("Cancel"), actionButton(ns("sl_put"), "Put in", class = "btn btn-primary"))))
      } else {
        r <- r[1, , drop = FALSE]
        showModal(modalDialog(size = "m", easyClose = FALSE, title = ln2_slot_label(rf, bf, k),
          if (nzchar(r$Original)) div(class = "ln2-orig", tags$b("As written: "), r$Original), who_ui(), { q <- cell_line_qc_line(store, r[["Item ID"]]); if (nzchar(q)) div(class = "ln2-orig", tags$b("Cell line QC: "), q) }, slot_fields(r),
          div(class = "ln2-three", selectizeInput(ns("sl_rack"), "Move to rack", rack_labels(), selected = rf, width = "100%"), selectizeInput(ns("sl_box"), "Box", box_choices(rf), selected = bf, width = "100%"), selectizeInput(ns("sl_slotno"), "Slot", setNames(as.character(1:81), ln2_slot_name(1:81)), selected = k, width = "100%")),
          footer = tagList(modalButton("Cancel"), actionButton(ns("sl_take"), "Take out", class = "btn ln2-out-btn"), actionButton(ns("sl_save"), "Save changes", class = "btn btn-primary"))))
      }
    })
    slots_after_item <- function(r, b, k) { d <- ln2_slots_read(tank); v <- d[["Item ID"]][d$Rack == r & d$Box == b & d$Slot == k]; if (length(v)) v[1] else "" }
    sl_item <- function() { m <- trimws(input$sl_material %||% ""); if (!nzchar(m)) stop("Enter the material name.")
      if (m %in% ln2_cell_lines(store)[["Item ID"]]) return(resolve_item(m))   # picked from the Cell Line sheet: linked by Item ID
      chk <- tryCatch(nl_check(m), error = function(e) list(action = "use", name = m, suggestions = character())); if (identical(chk$action, "use")) m <- chk$name   # name library: spelling variants and aliases are saved under the approved name
      resolve_item_name(m) }
    # live name check under the Material box (name library, soft: suggestions only, the person may keep the typed spelling)
    output$nl_hint <- renderUI({
      m <- trimws(input$sl_material %||% ""); if (!nzchar(m)) return(NULL)
      if (m %in% ln2_cell_lines(store)[["Item ID"]]) return(div(class = "nl-hint nl-ok", "Linked to the cell line record ", tags$b(m)))
      chk <- tryCatch(nl_check(m), error = function(e) NULL); if (is.null(chk)) return(NULL)
      if (identical(chk$action, "use")) return(if (!identical(chk$name, m)) div(class = "nl-hint nl-ok", "Will be saved as ", tags$b(chk$name)) else div(class = "nl-hint nl-ok", "In the name library"))
      div(class = "nl-hint nl-warn", "Not in the name library. ", if (length(chk$suggestions)) tagList("Did you mean ", lapply(chk$suggestions, function(x) tags$a(href = "#", class = "nl-sug", onclick = sprintf("Shiny.setInputValue('%s',%s,{priority:'event'});return false;", ns("nl_pick"), jsonlite::toJSON(x, auto_unbox = TRUE)), x)), "? ") else NULL, "You can keep your spelling; an admin will review it.")
    })
    observeEvent(input$nl_pick, { x <- as.character(input$nl_pick); updateSelectizeInput(session, "sl_material", choices = mat_choices(x), selected = x) })
    # a typed material name links to an inventory item of this tank when it has the same name
    resolve_item_name <- function(m) {
      d <- ln2_items(store, defs(), tank); i <- which(tolower(trimws(d$Item)) == tolower(m)); if (length(i) == 1L) return(resolve_item(d[["Item ID"]][i]))
      resolve_item(m)
    }
    sl_when <- function() if (length(input$sl_date) && !is.na(input$sl_date)) as.character(input$sl_date) else today()
    observeEvent(input$sl_put, tryCatch({
      ss <- sel_slot(); req(!is.null(ss)); it <- sl_item(); person <- trimws(input$sl_person %||% ""); ks <- as.character(ss$slots %||% ss$slot); n <- length(ks)
      rows <- NULL
      ln2_slots_edit(function(d) { if (any(d$Tank == tank & d$Rack == ss$rack & d$Box == ss$box & d$Slot %in% ks)) stop("One of those slots was just filled by someone else. Refresh.")
        rows <<- do.call(rbind, lapply(ks, function(k) data.frame(Tank = tank, Rack = ss$rack, Box = ss$box, Slot = k, Material = it$name, Passage = trimws(input$sl_passage %||% ""), Amount = trimws(input$sl_amount %||% ""), Source = trimws(input$sl_source %||% ""), Person = person, Date = sl_when(), `Item ID` = it$id, Note = trimws(input$sl_note %||% ""), Original = "", Updated = format(Sys.time(), "%Y-%m-%d %H:%M"), `Updated By` = actor_id(), `Freeze Medium` = trimws(input$sl_fmed %||% ""), `Cell Number` = trimws(input$sl_cells %||% ""), Batch = trimws(input$sl_batch %||% ""), `Myco Tested` = trimws(input$sl_myco %||% ""), `Legacy Status` = trimws(input$sl_legacy %||% ""), check.names = FALSE, stringsAsFactors = FALSE)))
        rbind(d, ln2_fill_cols(rows)) })
      pos <- if (n == 1L) ln2_slot_label(ss$rack, ss$box, ks) else paste0("Rack ", ss$rack, ", Box ", ss$box, ", Slots ", paste(ln2_slot_name(ks), collapse = ", ")); stock <- NULL
      if (it$linked) stock <- ln2_adjust_stock(store, defs(), it$key, it$id, n, tank = tank, position = ln2_pos_compose(ss$rack, ss$box, ""))
      { raw_m <- trimws(input$sl_material %||% ""); chk <- if (raw_m %in% ln2_cell_lines(store)[["Item ID"]]) NULL else tryCatch(nl_check(raw_m), error = function(e) NULL)
        if (!is.null(chk) && identical(chk$action, "confirm")) tryCatch(nl_record_pending(raw_m, paste(tank, "put in"), chk$suggestions, person), error = function(e) NULL) }
      new_id <- log_entry("in", it, n, trimws(input$sl_note %||% ""), list(`Will Return` = "N", Position = pos, `Book Quantity` = if (is.null(stock)) "" else stock_fmt(stock$old), `Counted Quantity` = if (is.null(stock)) "" else stock_fmt(stock$new)))
      slot_ops(list(id = new_id, ids = new_id, added = rows, removed = NULL))
      if (it$linked) sync_items(it$id)
      safe_append_audit_log(store, "LN2 put in", "LN2", record_id = if (nzchar(it$id)) it$id else it$name, details = paste0(tank, " ", pos))
      pre_sel(NULL); removeModal(); tick(tick() + 1L); toast(paste0("Logged: ", it$name, " x", n, " in ", pos), new_id)
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$sl_take, tryCatch({
      ss <- sel_slot(); req(!is.null(ss)); ks <- as.character(ss$slots %||% ss$slot); removed <- slots_take(paste(ss$rack, ss$box, ks, sep = "|"))
      grp <- ifelse(nzchar(removed[["Item ID"]]), removed[["Item ID"]], paste0("name:", removed$Material)); ids <- character(); lastname <- ""
      for (g in unique(grp)) {
        r <- removed[grp == g, , drop = FALSE]; n <- nrow(r)
        it <- if (nzchar(r[["Item ID"]][1])) resolve_item(r[["Item ID"]][1]) else list(linked = FALSE, id = "", name = r$Material[1], key = "")
        pos <- if (n == 1L) ln2_slot_label(r$Rack, r$Box, r$Slot) else paste0("Rack ", r$Rack[1], ", Box ", r$Box[1], ", Slots ", paste(ln2_slot_name(r$Slot), collapse = ", ")); stock <- NULL
        if (it$linked) stock <- ln2_adjust_stock(store, defs(), it$key, it$id, -n)
        ids <- c(ids, log_entry("out", it, -n, trimws(input$sl_note %||% ""), list(`Will Return` = "N", Position = pos, `Book Quantity` = if (is.null(stock)) "" else stock_fmt(stock$old), `Counted Quantity` = if (is.null(stock)) "" else stock_fmt(stock$new))))
        safe_append_audit_log(store, "LN2 take out", "LN2", record_id = if (nzchar(it$id)) it$id else it$name, details = paste0(tank, " ", pos)); lastname <- it$name
      }
      slot_ops(list(id = tail(ids, 1), ids = ids, added = NULL, removed = removed))
      sync_items(removed[["Item ID"]], verified = TRUE)
      pre_sel(NULL); removeModal(); tick(tick() + 1L); toast(if (length(ids) == 1L && nrow(removed) == 1L) paste0("Logged: ", lastname, " taken out of ", ln2_slot_label(removed$Rack, removed$Box, removed$Slot)) else paste0("Logged: ", nrow(removed), " vials taken out"), ids)
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$sl_rack, { r <- input$sl_rack %||% ""; if (nzchar(r)) updateSelectizeInput(session, "sl_box", choices = box_choices(r), selected = if ((input$sl_box %||% "") %in% box_choices(r)) input$sl_box else box_choices(r)[1]) }, ignoreInit = TRUE)
    observeEvent(input$sl_save, tryCatch({
      ss <- sel_slot(); req(!is.null(ss)); m <- trimws(input$sl_material %||% ""); if (!nzchar(m)) stop("Enter the material name.")
      pick <- if (m %in% ln2_cell_lines(store)[["Item ID"]]) resolve_item(m) else NULL; if (!is.null(pick)) m <- pick$name
      nr <- as.character(input$sl_rack %||% ss$rack); nb <- as.character(input$sl_box %||% ss$box); ns_ <- as.character(input$sl_slotno %||% ss$slot)
      moved <- !identical(c(nr, nb, ns_), c(ss$rack, ss$box, ss$slot))
      d0 <- NULL; old_item <- NULL
      ln2_slots_edit(function(d) {
        i <- which(d$Tank == tank & d$Rack == ss$rack & d$Box == ss$box & d$Slot == ss$slot); if (length(i) != 1L) stop("The slot changed. Refresh and try again.")
        old_item <<- trimws(d[["Item ID"]][i])
        if (moved && any(d$Tank == tank & d$Rack == nr & d$Box == nb & d$Slot == ns_)) stop(paste0(ln2_slot_label(nr, nb, ns_), " is not empty."))
        if (!is.null(pick)) d[["Item ID"]][i] <- pick$id else if (!identical(m, d$Material[i])) d[["Item ID"]][i] <- tryCatch(resolve_item_name(m)$id, error = function(e) "")
        d[["Legacy Status"]][i] <- trimws(input$sl_legacy %||% "")
        d$Material[i] <- m; d$Passage[i] <- trimws(input$sl_passage %||% ""); d$Amount[i] <- trimws(input$sl_amount %||% ""); d$Source[i] <- trimws(input$sl_source %||% ""); d$Person[i] <- trimws(input$sl_person %||% ""); d$Date[i] <- sl_when(); d$Note[i] <- trimws(input$sl_note %||% ""); d[["Freeze Medium"]][i] <- trimws(input$sl_fmed %||% ""); d[["Cell Number"]][i] <- trimws(input$sl_cells %||% ""); d$Batch[i] <- trimws(input$sl_batch %||% ""); d[["Myco Tested"]][i] <- trimws(input$sl_myco %||% "")
        d$Rack[i] <- nr; d$Box[i] <- nb; d$Slot[i] <- ns_; d$Updated[i] <- format(Sys.time(), "%Y-%m-%d %H:%M"); d[["Updated By"]][i] <- actor_id(); d })
      sync_items(c(old_item, if (!is.null(pick)) pick$id else trimws(slots_after_item(nr, nb, ns_))))
      safe_append_audit_log(store, "LN2 slot edit", "LN2", record_id = m, details = paste0(tank, " ", ln2_slot_label(ss$rack, ss$box, ss$slot), if (moved) paste0(" -> ", ln2_slot_label(nr, nb, ns_)) else ""))
      removeModal(); tick(tick() + 1L); showNotification(if (moved) paste0("Moved to ", ln2_slot_label(nr, nb, ns_)) else "Saved.", type = "message", duration = 4)
      if (moved) { rack_f(nr); box_f(nb) }
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))

    # ---- void / undo ---------------------------------------------------------------------------------------------
    void_entry <- function(usage_id) {
      led <- stock_ledger_normalize(get_sheet(store, "Usage")); r <- led[led[["Usage ID"]] == usage_id, , drop = FALSE]; if (!nrow(r)) stop("Entry not found.")
      mine <- identical(tolower(trimws(r[["User"]][1])), tolower(me())) && identical(r[["Usage Date"]][1], today())
      if (!(can_manage() || mine)) stop("Only the person who made the entry (same day) or an inventory manager can void it.")
      if (usage_id %in% trimws(led[["Source Qty"]][led[["Entry Type"]] == ln2_types[["void"]]])) stop("This entry is already voided.")
      if (nzchar(trimws(r[["Return ID"]][1]))) stop("This take-out was already put back. Void the put-in first.")
      q <- stock_num(r[["Quantity"]][1]); bk <- stock_num(r[["Book Quantity"]][1]); ct <- stock_num(r[["Counted Quantity"]][1])
      if (!is.na(bk) && !is.na(ct)) q <- ct - bk
      if (is.na(q)) q <- 0
      if (nzchar(r[["Item ID"]][1]) && nzchar(r[["Category"]][1]) && q != 0) { key <- names(definitions)[match(r[["Category"]][1], vapply(definitions, `[[`, character(1), "sheet"))]
        if (!is.na(key)) ln2_adjust_stock(store, defs(), key, r[["Item ID"]][1], -q) }
      stock_ledger_append(store, list(list(`Item ID` = r[["Item ID"]][1], `Item Name` = r[["Item Name"]][1], User = me(), Quantity = if (q == 0) "" else stock_fmt(-q), Purpose = paste("Voided", usage_id),
        `Entry Type` = ln2_types[["void"]], Category = r[["Category"]][1], `Source ID` = tank, `Source Qty` = usage_id, `Entry Time` = format(Sys.time(), "%H:%M"))))
      safe_append_audit_log(store, "LN2 void", "LN2", record_id = usage_id, details = paste(tank, r[["Item Name"]][1])); tick(tick() + 1L)
    }
    observeEvent(input$undo_last, {
      le <- last_entry(); if (is.null(le)) return()
      tryCatch({ for (vid in (le$ids %||% le$id)) void_entry(vid); last_entry(NULL); removeNotification(ns("toast"))
        so <- slot_ops()
        if (!is.null(so) && identical(so$id, le$id)) {
          if (!is.null(so$added)) ln2_slots_edit(function(d) d[!(paste(d$Tank, d$Rack, d$Box, d$Slot) %in% paste(so$added$Tank, so$added$Rack, so$added$Box, so$added$Slot)), , drop = FALSE])
          if (!is.null(so$removed)) ln2_slots_edit(function(d) { k <- paste(so$removed$Tank, so$removed$Rack, so$removed$Box, so$removed$Slot); keep <- !(paste(d$Tank, d$Rack, d$Box, d$Slot) %in% k); rbind(d[keep, , drop = FALSE], so$removed) })
          sync_items(c(so$added[["Item ID"]], so$removed[["Item ID"]]))
          slot_ops(NULL); tick(tick() + 1L)
        }
        showNotification("Undone.", type = "message", duration = 3) }, error = function(e) showNotification(conditionMessage(e), type = "error"))
    })
    observeEvent(input$log_dbl, {
      led <- ledger(); v <- led_view(); i <- as.integer(input$log_dbl$i); if (length(i) != 1L || is.na(i) || i < 1L || i > nrow(v)) return()
      r <- v[i, , drop = FALSE]; st <- ln2_status(led)[match(r[["Usage ID"]], led[["Usage ID"]])]
      voidable <- r[["Entry Type"]] %in% c(ln2_types[["out"]], ln2_types[["in"]], ln2_types[["move"]]) && nzchar(trimws(r[["Item ID"]])) && !(st %in% c("Voided", "Returned"))
      title_txt <- paste0(sub("^Tank ", "", r[["Entry Type"]]), ": ", r[["Item Name"]], " (", r[["Usage Date"]], " ", r[["Entry Time"]], ")")
      if (can_manage()) {   # v1.4.14: managers may correct note, person and date of a history entry
        void_id(r[["Usage ID"]]); edit_id(r[["Usage ID"]])
        dir <- tryCatch(inventory_user_directory(get_sheet(store, "User_Access")), error = function(e) NULL)
        who_choices <- if (!is.null(dir) && nrow(dir)) setNames(dir$id, paste0(dir$name, " (", dir$id, ")")) else character()
        cur_u <- trimws(r[["User"]]); if (nzchar(cur_u) && !cur_u %in% who_choices) who_choices <- c(who_choices, setNames(cur_u, cur_u))
        d0 <- suppressWarnings(as.Date(r[["Usage Date"]])); if (is.na(d0)) d0 <- Sys.Date()
        showModal(modalDialog(size = "m", easyClose = TRUE, title = "History entry", div(class = "ln2-hint", title_txt),
          div(class = "ln2-two", selectInput(ns("h_user"), "Person", who_choices, selected = cur_u, width = "100%"), dateInput(ns("h_date"), "Date", value = d0, width = "100%")),
          textAreaInput(ns("h_note"), "Note", value = r[["Purpose"]], rows = 2, width = "100%"),
          div(class = "ln2-note", "Item and quantity cannot be edited here; void the entry and log it again if they were wrong. Edits are recorded in the Audit log."),
          footer = tagList(modalButton("Close"), if (is_super()) actionButton(ns("h_delete"), "Delete entry", class = "btn btn-danger-soft"), if (voidable) actionButton(ns("do_void"), "Void entry", class = "btn btn-danger-soft"), actionButton(ns("h_save"), "Save changes", class = "btn btn-primary"))))
        return()
      }
      if (!voidable) return()
      void_id(r[["Usage ID"]])
      showModal(modalDialog(size = "s", easyClose = TRUE, title = "Void this entry?",
        div(title_txt),
        div(class = "ln2-note", "The stock is put right and the entry stays in the log as voided. The Box map is not changed - fix the slot there if needed."),
        footer = tagList(modalButton("Keep"), actionButton(ns("do_void"), "Void entry", class = "btn btn-danger"))))
    })
    observeEvent(input$h_save, {
      tryCatch({
        if (!can_manage()) stop("Only an inventory manager can edit history.")
        id <- edit_id(); req(!is.null(id))
        led <- stock_ledger_normalize(get_sheet(store, "Usage")); k <- match(id, led[["Usage ID"]]); if (is.na(k)) stop("Entry not found.")
        before <- paste(led[["User"]][k], led[["Usage Date"]][k], led[["Purpose"]][k], sep = " | ")
        led[["User"]][k] <- trimws(input$h_user %||% led[["User"]][k]); led[["Usage Date"]][k] <- format(as.Date(input$h_date), "%Y-%m-%d"); led[["Purpose"]][k] <- trimws(input$h_note %||% "")
        set_sheet(store, "Usage", led)
        safe_append_audit_log(store, "LN2 history edit", "LN2", record_id = id, details = paste0(tank, " | before: ", before, " | after: ", led[["User"]][k], " | ", led[["Usage Date"]][k], " | ", led[["Purpose"]][k]))
        tick(tick() + 1L); removeModal(); showNotification("History entry updated.", type = "message", duration = 4)
      }, error = function(e) showNotification(conditionMessage(e), type = "error"))
    })
    observeEvent(input$h_delete, {
      if (!is_super()) return()
      led <- stock_ledger_normalize(get_sheet(store, "Usage")); id <- edit_id(); k <- match(id, led[["Usage ID"]]); if (is.na(k)) return()
      pair <- sum(trimws(led[["Source Qty"]]) == id & led[["Entry Type"]] == ln2_types[["void"]])
      showModal(modalDialog(size = "s", easyClose = TRUE, title = "Delete this log entry?",
        div(paste0(led[["Entry Type"]][k], ": ", led[["Item Name"]][k], " (", led[["Usage Date"]][k], " ", led[["Entry Time"]][k], ")")),
        div(class = "ln2-note", "The entry is removed from the log for good", if (pair) " together with its void entry", ". Stock and the Box map are not changed. To correct a mistake, use Void entry instead. The deletion is recorded in the Audit log."),
        footer = tagList(modalButton("Keep"), actionButton(ns("do_delete"), "Delete entry", class = "btn btn-danger"))))
    })
    observeEvent(input$do_delete, {
      tryCatch({
        if (!is_super()) stop("Only a Super Admin can delete log entries.")
        led <- stock_ledger_normalize(get_sheet(store, "Usage")); id <- edit_id(); k <- match(id, led[["Usage ID"]]); if (is.na(k)) stop("Entry not found.")
        drop <- (led[["Usage ID"]] == id) | (trimws(led[["Source Qty"]]) == id & led[["Entry Type"]] == ln2_types[["void"]])
        what <- paste(led[["Entry Type"]][k], led[["Item Name"]][k], led[["Usage Date"]][k])
        set_sheet(store, "Usage", led[!drop, , drop = FALSE])
        safe_append_audit_log(store, "LN2 history delete", "LN2", record_id = id, details = paste0(tank, " | ", what, " | rows removed: ", sum(drop)))
        tick(tick() + 1L); removeModal(); showNotification("Log entry deleted.", type = "message", duration = 4)
      }, error = function(e) showNotification(conditionMessage(e), type = "error"))
    })
    observeEvent(input$do_void, { tryCatch({ void_entry(void_id()); removeModal(); showNotification("Entry voided.", type = "message", duration = 4) }, error = function(e) showNotification(conditionMessage(e), type = "error")) })
    observeEvent(input$sop, showModal(modalDialog(size = "l", easyClose = TRUE, title = paste(label, "- quick guide"), ln2_guide_card_ui(), ln2_procedure_ui(label), footer = modalButton("Close"))))

    # ---- tank care -------------------------------------------------------------------------------------------------
    output$c_admin <- renderUI(if (can_manage()) tagList(actionButton(ns("c_maint"), "Add maintenance", class = "btn-primary-soft"), actionButton(ns("c_setup"), "Tank setup", class = "btn-light")))
    dir.create(ln2_photo_dir(), recursive = TRUE, showWarnings = FALSE); ln2_photo_read(); shiny::addResourcePath("tankphotos", ln2_photo_dir())
    photos_tick <- reactiveVal(0L)
    output$care_id <- renderUI({
      cfg(); tick(); id <- cfg()$ident %||% list(); photos_tick(); ph <- ln2_photo_read(); ph <- ph[ph$Tank == tank, , drop = FALSE]
      cell <- function(f) { v <- trimws(as.character(id[[f$k]] %||% "")); div(class = "ln2-id-cell", div(class = "ln2-id-k", f$l), div(class = paste("ln2-id-v", if (!nzchar(v)) "is-empty"), title = v, if (nzchar(v)) v else "-")) }
      ct <- id$contacts %||% list(); ct <- Filter(function(z) nzchar(trimws(z$name %||% "")), ct)
      div(class = "ln2-idcard",
        div(class = "ln2-idcard-head", div(class = "ln2-sub", "Tank identity"), span(class = "ln2-hint", "as registered at City of Hope"),
          div(class = "ln2-idcard-btns", downloadButton(ns("af_dl"), "Alarm form", class = "btn-secondary-soft", title = "Download the COH Alarmed Equipment Data sheet for this tank, ready to print"),
            if (can_manage()) tagList(actionButton(ns("ph_add"), "Add photo", class = "btn-light"), actionButton(ns("id_edit"), "Edit", class = "btn-primary-soft")))),
        div(class = "ln2-idcard-body",
          div(class = "ln2-idcard-left",
            div(class = "ln2-id-grid", lapply(ln2_ident_fields, cell)),
            if (length(ct)) div(class = "ln2-contacts", div(class = "ln2-id-k", "Call in an emergency (in this order)"),
              lapply(seq_along(ct), function(i) div(class = "ln2-contact", span(class = "ln2-contact-n", i), span(class = "ln2-contact-name", ct[[i]]$name), span(ct[[i]]$phone %||% ""), span(class = "ln2-contact-mail", ct[[i]]$email %||% ""))))),
          div(class = "ln2-idcard-right", if (nrow(ph)) tagList(
            tags$a(href = paste0("tankphotos/", tank, "/", ph$File[1]), target = "_blank", tags$img(class = "ln2-photo-main", src = paste0("tankphotos/", tank, "/", ph$File[1]), alt = ph$Caption[1])),
            div(class = "ln2-photo-cap", ph$Caption[1]),
            if (nrow(ph) > 1L) div(class = "ln2-photo-strip", lapply(2:nrow(ph), function(i) tags$a(href = paste0("tankphotos/", tank, "/", ph$File[i]), target = "_blank", title = ph$Caption[i], tags$img(src = paste0("tankphotos/", tank, "/", ph$File[i]), alt = ph$Caption[i])))))
          else div(class = "ln2-photo-empty", "No photo yet. Admins: Add photo."))))
    })
    output$af_dl <- downloadHandler(filename = function() af_file_name(af_from_tank(tank)), content = function(file) af_fill(af_from_tank(tank), file))
    observeEvent(input$id_edit, {
      if (!can_manage()) return(); id <- cfg()$ident %||% list(); ct <- id$contacts %||% list()
      ct <- c(ct, rep(list(list(name = "", phone = "", email = "")), max(0L, 3L - length(ct))))[1:3]
      showModal(modalDialog(size = "l", easyClose = FALSE, title = paste("Tank identity -", label),
        div(class = "ln2-hint", "As registered at City of Hope (asset tag, Alarmed Equipment Data form)."),
        div(class = "ln2-id-form", lapply(ln2_ident_fields, function(f) textInput(ns(paste0("id_", f$k)), f$l, as.character(id[[f$k]] %||% ""), width = "100%"))),
        div(class = "ln2-sub", "Emergency contacts (in order)"),
        lapply(1:3, function(i) div(class = "ln2-ct-row", textInput(ns(paste0("ct_name", i)), NULL, ct[[i]]$name %||% "", placeholder = "Name", width = "100%"),
          textInput(ns(paste0("ct_phone", i)), NULL, ct[[i]]$phone %||% "", placeholder = "Cell phone", width = "100%"), textInput(ns(paste0("ct_mail", i)), NULL, ct[[i]]$email %||% "", placeholder = "Email", width = "100%"))),
        footer = tagList(modalButton("Cancel"), actionButton(ns("id_ok"), "Save", class = "btn btn-primary"))))
    })
    observeEvent(input$id_ok, tryCatch({
      if (!can_manage()) stop("Only admins can change the tank identity.")
      v <- lapply(setNames(nm = vapply(ln2_ident_fields, `[[`, "", "k")), function(f) trimws(input[[paste0("id_", f)]] %||% ""))
      v$contacts <- lapply(1:3, function(i) list(name = trimws(input[[paste0("ct_name", i)]] %||% ""), phone = trimws(input[[paste0("ct_phone", i)]] %||% ""), email = trimws(input[[paste0("ct_mail", i)]] %||% "")))
      cf <- cfg(); cf$ident <- v; ln2_cfg_save(tank, cf)
      safe_append_audit_log(store, "LN2 tank identity", "LN2", record_id = tank, details = paste(v$coh_name, v$coh_asset, v$building, v$room, sep = " | ")); care_done("Tank identity saved.")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$ph_add, {
      if (!can_manage()) return()
      showModal(modalDialog(size = "s", easyClose = FALSE, title = "Add tank photo",
        fileInput(ns("ph_file"), NULL, accept = c("image/jpeg", "image/png"), buttonLabel = "Choose photo", placeholder = "JPG or PNG", width = "100%"),
        textInput(ns("ph_cap"), NULL, placeholder = "Caption (e.g. whole tank, label)", width = "100%"),
        footer = tagList(modalButton("Cancel"), actionButton(ns("ph_ok"), "Save", class = "btn btn-primary"))))
    })
    observeEvent(input$ph_ok, tryCatch({
      if (!can_manage()) stop("Only admins can add photos.")
      f <- input$ph_file; if (is.null(f)) stop("Choose a photo first.")
      ext <- tolower(tools::file_ext(f$name)); if (!ext %in% c("jpg", "jpeg", "png")) stop("Use a JPG or PNG photo.")
      dd <- file.path(ln2_photo_dir(), tank); dir.create(dd, recursive = TRUE, showWarnings = FALSE)
      fn <- paste0(format(Sys.time(), "%Y%m%d-%H%M%S"), ".", ext); file.copy(f$datapath, file.path(dd, fn))
      d <- ln2_photo_read(); d <- rbind(d, data.frame(Tank = tank, File = fn, Caption = trimws(input$ph_cap %||% ""), Date = today(), By = me(), stringsAsFactors = FALSE)); ln2_photo_write(d)
      safe_append_audit_log(store, "LN2 tank photo", "LN2", record_id = tank, details = fn); photos_tick(photos_tick() + 1L); removeModal(); showNotification("Photo added.", type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    output$care_tiles <- renderUI({
      d <- ln2_care_read(); d <- d[d$Tank == tank, , drop = FALSE]; cf <- cfg(); last <- ln2_last_check(d, tank)
      nxt <- if (!is.na(last) && cf$check_days > 0L) last + cf$check_days else as.Date(NA); late <- !is.na(nxt) && Sys.Date() > nxt
      svc <- d[d$Kind == "Maintenance" & !d$Type %in% c("Level check", "Refill"), , drop = FALSE]; svd <- suppressWarnings(max(as.Date(svc$Date), na.rm = TRUE)); if (!is.finite(svd)) svd <- as.Date(NA)
      nd <- suppressWarnings(as.Date(d[["Next Due"]][d$Kind == "Maintenance" & nzchar(d[["Next Due"]])])); nd <- nd[!is.na(nd)]; nd <- if (length(nd)) min(nd[nd >= Sys.Date() - 365]) else as.Date(NA)
      tile <- function(k, v, sub = "", cls = "") div(class = paste("ln2-tile", cls), div(class = "ln2-tile-k", k), div(class = "ln2-tile-v", v), if (nzchar(sub)) div(class = "ln2-tile-s", sub))
      div(class = "ln2-tiles",
        tile("Level check", if (is.na(last)) "Not logged" else format(last), if (!is.na(nxt)) paste0(if (late) "Overdue since " else "Next by ", format(nxt)) else "", if (late) "is-bad" else ""),
        tile("Open alerts", nrow(open_alerts()), if (nrow(open_alerts())) "see below" else "all clear", if (nrow(open_alerts())) "is-warn" else "is-ok"),
        tile("Last service", if (is.na(svd)) "-" else format(svd), if (nrow(svc)) svc$Type[which.max(as.Date(svc$Date))] else ""),
        tile("Next scheduled", if (is.na(nd)) "-" else format(nd), "", if (!is.na(nd) && nd < Sys.Date()) "is-bad" else ""))
    })
    output$alerts_tbl <- renderDT({
      d <- care(); d <- d[d$Kind == "Alert", , drop = FALSE]
      if (!nrow(d)) return(datatable(data.frame(Message = "No alerts. Use Report a problem if something looks wrong."), rownames = FALSE, selection = "none", options = list(dom = "t")))
      d <- d[order(d$Status != "Open", paste(d$Date, d$ID), decreasing = c(FALSE, TRUE), method = "radix"), , drop = FALSE]
      show <- data.frame(Date = d$Date, Severity = c(Info = "Heads-up", Warning = "Needs attention", Critical = "Urgent")[d$Severity], Title = d$Title, Note = d$Note, By = ln2_user_name(store, d$By), Status = d$Status,
        Resolution = ifelse(nzchar(d[["Resolved Date"]]), paste0(d[["Resolved Date"]], " ", ln2_user_name(store, d[["Resolved By"]]), ": ", d$Resolution), ""), ID = d$ID, check.names = FALSE, stringsAsFactors = FALSE)
      opts <- compact_dt_options(pageLength = 10, scrollX = TRUE, columns = names(show)); opts$scrollY <- "260px"; opts$scrollCollapse <- TRUE
      opts$columnDefs <- c(opts$columnDefs, list(list(visible = FALSE, targets = ncol(show) - 1L)))
      dt <- datatable(show, rownames = FALSE, selection = "none", escape = TRUE, options = opts, class = "stripe hover",
        callback = JS(sprintf("table.on('dblclick','tbody tr',function(){var r=table.row(this).data();if(r)Shiny.setInputValue('%s',r[r.length-1],{priority:'event'});});", ns("alert_dbl"))))
      formatStyle(dt, "Status", color = styleEqual(c("Open", "Resolved"), c("#b3261e", "#0f7b4a")), fontWeight = "600")
    }, server = FALSE)
    output$maint_tbl <- renderDT({
      d <- care(); d <- d[d$Kind == "Maintenance", , drop = FALSE]
      if (!nrow(d)) return(datatable(data.frame(Message = "No maintenance or level checks logged yet."), rownames = FALSE, selection = "none", options = list(dom = "t")))
      d <- d[order(paste(d$Date, d$ID), decreasing = TRUE), , drop = FALSE]
      show <- data.frame(Date = d$Date, Type = d$Type, Detail = d$Title, By = ln2_user_name(store, d$By), Note = d$Note, `Next due` = d[["Next Due"]], check.names = FALSE, stringsAsFactors = FALSE)
      opts <- compact_dt_options(pageLength = 10, scrollX = TRUE, columns = names(show)); opts$scrollY <- "260px"; opts$scrollCollapse <- TRUE
      datatable(show, rownames = FALSE, selection = "none", escape = TRUE, options = opts, class = "stripe hover")
    }, server = FALSE)
    care_done <- function(msg) { removeModal(); tick(tick() + 1L); showNotification(msg, type = "message", duration = 4) }
    observeEvent(input$c_level, showModal(modalDialog(size = "s", easyClose = FALSE, title = paste("Level check -", label),
      radioButtons(ns("l_type"), NULL, c("Level check" = "Level check", "Tank was refilled" = "Refill"), inline = TRUE),
      textInput(ns("l_level"), "LN2 level", placeholder = "e.g. 70% or 12 in", width = "100%"),
      textAreaInput(ns("l_note"), "Note (optional)", rows = 2, width = "100%"),
      footer = tagList(modalButton("Cancel"), actionButton(ns("l_ok"), "Save", class = "btn btn-primary")))))
    observeEvent(input$l_ok, tryCatch({
      lv <- trimws(input$l_level %||% ""); if (!nzchar(lv) && input$l_type == "Level check") stop("Enter the level you read.")
      ln2_care_add(list(Tank = tank, Kind = "Maintenance", Type = input$l_type, Title = lv, Note = trimws(input$l_note %||% ""), Date = today(), By = me(), Status = "Done"))
      safe_append_audit_log(store, paste("LN2", tolower(input$l_type)), "LN2", record_id = tank, details = lv); care_done("Saved.")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$c_report, showModal(modalDialog(size = "m", easyClose = FALSE, title = paste("Report a problem -", label),
      radioButtons(ns("a_sev"), "How urgent?", c("Heads-up" = "Info", "Needs attention" = "Warning", "Urgent" = "Critical"), selected = "Warning", inline = TRUE),
      textInput(ns("a_title"), "What is wrong?", placeholder = "e.g. Level looks low, damaged rack, alarm beeping", width = "100%"),
      textAreaInput(ns("a_note"), "Details (optional)", rows = 2, width = "100%"),
      footer = tagList(modalButton("Cancel"), actionButton(ns("a_ok"), "Send to admins", class = "btn btn-primary")))))
    observeEvent(input$a_ok, tryCatch({
      t <- trimws(input$a_title %||% ""); if (!nzchar(t)) stop("Say briefly what is wrong.")
      ln2_care_add(list(Tank = tank, Kind = "Alert", Type = "Alert", Severity = input$a_sev, Title = t, Note = trimws(input$a_note %||% ""), Date = today(), By = me(), Status = "Open"))
      safe_append_audit_log(store, "LN2 alert", "LN2", record_id = tank, details = t); care_done("Thanks - the admins can see it now.")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    resolve_open <- function(id) {
      if (!can_manage()) return(showNotification("Only admins can resolve alerts.", type = "warning"))
      d <- ln2_care_read(); r <- d[d$ID == id & d$Status == "Open", , drop = FALSE]; if (!nrow(r)) return(); resolve_id(id)
      showModal(modalDialog(size = "s", easyClose = TRUE, title = "Resolve alert", div(class = "ln2-sum", tags$b(r$Title[1]), div(class = "ln2-hint", paste(ln2_user_name(store, r$By[1]), r$Date[1]))),
        textAreaInput(ns("r_note"), "What was done?", rows = 2, width = "100%", placeholder = "e.g. Refilled, alarm reset, rack replaced"),
        footer = tagList(modalButton("Cancel"), actionButton(ns("r_ok"), "Mark resolved", class = "btn btn-primary"))))
    }
    observeEvent(input$resolve_btn, resolve_open(as.character(input$resolve_btn)))
    observeEvent(input$alert_dbl, resolve_open(as.character(input$alert_dbl)))
    observeEvent(input$r_ok, tryCatch({
      ln2_care_update(resolve_id(), list(Status = "Resolved", `Resolved By` = me(), `Resolved Date` = today(), Resolution = trimws(input$r_note %||% "")))
      safe_append_audit_log(store, "LN2 alert resolved", "LN2", record_id = resolve_id(), details = trimws(input$r_note %||% "")); care_done("Alert resolved.")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$c_maint, {
      if (!can_manage()) return(); dir <- tryCatch(inventory_user_directory(get_sheet(store, "User_Access")), error = function(e) NULL); cur <- me()
      showModal(modalDialog(size = "m", easyClose = FALSE, title = paste("Add maintenance -", label),
        div(class = "ln2-two", selectInput(ns("m_type"), "Type", ln2_maint_types, width = "100%"), dateInput(ns("m_date"), "Date", value = Sys.Date(), format = "yyyy-mm-dd", autoclose = TRUE, width = "100%")),
        if (!is.null(dir) && nrow(dir)) selectInput(ns("m_by"), "Done by", setNames(dir$id, paste0(dir$name, " (", dir$id, ")")), selected = if (cur %in% dir$id) cur else NULL, width = "100%"),
        textInput(ns("m_title"), "Summary", placeholder = "e.g. LN2 delivery 160 L, vendor service visit", width = "100%"),
        textAreaInput(ns("m_note"), "Note (optional)", rows = 2, width = "100%"),
        suppressWarnings(dateInput(ns("m_next"), "Next due (optional)", value = NA, format = "yyyy-mm-dd", autoclose = TRUE, width = "220px")),
        footer = tagList(modalButton("Cancel"), actionButton(ns("m_ok"), "Save", class = "btn btn-primary"))))
    })
    observeEvent(input$m_ok, tryCatch({
      if (!can_manage()) stop("Only admins can add maintenance records.")
      dd <- function(z) if (length(z) && !is.na(z)) as.character(z) else ""
      ln2_care_add(list(Tank = tank, Kind = "Maintenance", Type = input$m_type, Title = trimws(input$m_title %||% ""), Note = trimws(input$m_note %||% ""), Date = dd(input$m_date), By = input$m_by %||% me(), Status = "Done", `Next Due` = dd(input$m_next)))
      safe_append_audit_log(store, "LN2 maintenance", "LN2", record_id = tank, details = paste(input$m_type, trimws(input$m_title %||% ""))); care_done("Maintenance saved.")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$c_setup, {
      if (!can_manage()) return(); cf <- cfg()
      showModal(modalDialog(size = "s", easyClose = FALSE, title = paste("Tank setup -", label),
        div(class = "ln2-hint", "These numbers fill the Rack and Box lists."),
        numericInput(ns("s_racks"), "Number of racks", cf$racks, min = 1, max = 60, step = 1), textInput(ns("s_boxes"), "Boxes per rack (one number, or one per rack)", paste(unlist(cf$boxes), collapse = ", "), width = "100%"),
        numericInput(ns("s_days"), "Level check every (days, 0 = off)", cf$check_days, min = 0, max = 365, step = 1),
        footer = tagList(modalButton("Cancel"), actionButton(ns("s_ok"), "Save", class = "btn btn-primary"))))
    })
    observeEvent(input$s_ok, tryCatch({
      if (!can_manage()) stop("Only admins can change the tank setup.")
      n <- function(z, lo, hi, d) { z <- suppressWarnings(as.integer(z)); if (is.na(z)) d else max(lo, min(hi, z)) }
      nr <- n(input$s_racks, 1L, 60L, cfg()$racks)
      bz <- suppressWarnings(as.integer(trimws(strsplit(input$s_boxes %||% "", "[,; ]+")[[1]]))); bz <- bz[!is.na(bz)]
      if (!length(bz) || any(bz < 1L | bz > 40L)) stop("Boxes per rack: enter numbers from 1 to 40.")
      if (length(bz) == 1L) bz <- rep(bz, nr) else if (length(bz) != nr) stop(paste0("Boxes per rack: enter one number, or ", nr, " numbers (one per rack)."))
      ln2_cfg_save(tank, utils::modifyList(cfg(), list(racks = nr, boxes = as.list(bz), check_days = n(input$s_days, 0L, 365L, 7L))))
      safe_append_audit_log(store, "LN2 tank setup", "LN2", record_id = tank); care_done("Tank setup saved.")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
  })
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
