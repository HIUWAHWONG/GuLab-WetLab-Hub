# Alarmed Equipment Data form (Facilities/Engineering sheet) - one record per alarmed device, filled into the COH template.
# Template: DATA_ROOT/templates/Alarmed_Equipment_Data_Template.xlsx (copied from docs/templates on first use; replace the file when COH issues a new revision).
af_template_path <- function() {
  f <- file.path(DATA_ROOT, "templates", "Alarmed_Equipment_Data_Template.xlsx")
  if (!file.exists(f)) { dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); file.copy(file.path(APP_ROOT, "docs", "templates", "Alarmed_Equipment_Data_Template.xlsx"), f) }
  f
}
af_store_path <- function() file.path(DATA_ROOT, "system", "alarm_forms.json")
af_all <- function() {
  f <- af_store_path()
  if (!file.exists(f)) {   # first use: the forms already posted in the lab (docs/alarm_seed)
    sf <- file.path(APP_ROOT, "docs", "alarm_seed", "alarm_forms.json"); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    if (file.exists(sf)) file.copy(sf, f)
  }
  if (file.exists(f)) tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list()) else list()
}
# An equipment record is linked to its alarm form by Item ID, or by tag (the forms already posted are filed by tag).
af_row_tag <- function(df) { v <- if ("Asset Tag" %in% names(df)) as.character(df[["Asset Tag"]]) else rep("", nrow(df)); trimws(sub("^(?i)(BIS#?|NOTAG)\\s*", "", v, perl = TRUE)) }
af_find_key <- function(row) { all <- af_all(); id <- as.character(row[["Item ID"]][1]); tg <- af_row_tag(row)[1]
  if (!is.null(all[[id]])) return(id); if (nzchar(tg)) for (k in names(all)) if (identical(trimws(all[[k]]$tag %||% ""), tg)) return(k); id }
af_tank_tags <- function() { z <- vapply(names(ln2_tanks), function(k) trimws(as.character(ln2_cfg(k)$ident$coh_asset %||% "")), ""); z[nzchar(z)] }
af_has_alarm <- function(df) { all <- af_all(); all <- Filter(function(z) !isFALSE(z$alarmed), all); tags <- c(vapply(all, function(z) trimws(z$tag %||% ""), ""), unname(af_tank_tags())); ids <- names(all)
  id <- if ("Item ID" %in% names(df)) as.character(df[["Item ID"]]) else rep("", nrow(df)); tg <- af_row_tag(df); ifelse(id %in% ids | (nzchar(tg) & tg %in% tags[nzchar(tags)]), "Yes", "") }
af_add_column <- function(display, df) { if (!nrow(display) || !"Item ID" %in% names(display)) return(display); display[["Alarm"]] <- af_has_alarm(display); pos <- match("Asset Tag", names(display), nomatch = 1L)
  display[, c(names(display)[seq_len(pos)][names(display)[seq_len(pos)] != "Alarm"], "Alarm", setdiff(names(display)[-seq_len(pos)], "Alarm")), drop = FALSE] }
af_blank <- function() list(name = "", brand = "", tag = "", serial = "", building = "@@site_building@@", room = "", department = "@@site_department@@", pi = "@@site_pi@@", emergency_power = "Yes", setpoint = "", type = "", node = "", input = "",
  form_by = "", form_ext = "", form_date = format(Sys.Date()), source = "", pm_due = "", vendor = "",
  contacts = site_cfg("alarm_contacts_blank", list()))
af_get <- function(key) { v <- af_all()[[key]] %||% list(); r <- utils::modifyList(af_blank(), v[setdiff(names(v), "contacts")], keep.null = FALSE); if (length(v$contacts)) r$contacts <- v$contacts; r }
af_save <- function(key, rec) { all <- af_all(); all[[key]] <- rec; dir.create(dirname(af_store_path()), recursive = TRUE, showWarnings = FALSE); writeLines(jsonlite::toJSON(all, auto_unbox = TRUE, pretty = TRUE), af_store_path(), useBytes = TRUE); invisible(TRUE) }
af_delete <- function(key) { all <- af_all(); all[[key]] <- NULL; writeLines(jsonlite::toJSON(all, auto_unbox = TRUE, pretty = TRUE), af_store_path(), useBytes = TRUE) }
# A tank's record comes from its Tank identity card (Tank care), so there is one place to edit.
af_from_tank <- function(tank) {
  id <- ln2_cfg(tank)$ident %||% list(); g <- function(k) as.character(id[[k]] %||% "")
  rec <- af_blank(); rec$name <- ln2_tanks[[tank]]; rec$brand <- g("brand"); rec$tag <- g("coh_asset"); rec$serial <- g("serial"); rec$building <- g("building"); rec$room <- paste(trimws(g("room")), if (nzchar(g("position"))) paste0("(", g("position"), ")") else "")
  rec$room <- trimws(rec$room); rec$department <- g("department"); rec$pi <- g("pi"); rec$emergency_power <- g("emergency_power"); rec$setpoint <- g("setpoint"); rec$form_by <- g("form_by"); rec$form_ext <- g("form_ext"); rec$form_date <- g("form_date")
  if (length(id$contacts)) rec$contacts <- id$contacts; rec$source <- "tank"; rec$type <- "Cryofreezer / LN2 tank"
  nd <- regmatches(g("monitor_node"), regexec("(?i)node\\s*(\\d+)\\s*(?:IN|input)\\s*(\\d+)", g("monitor_node"), perl = TRUE))[[1]]; if (length(nd) == 3L) { rec$node <- nd[2]; rec$input <- nd[3] }
  rec
}
# Rees/COH rules: every field filled (PI and setpoint included), at least 3 contacts with a phone, sheet refreshed twice a year or when a contact changes.
af_check <- function(rec) {
  miss <- character(); chk <- c(brand = "Brand", tag = "Tag #", building = "Building", room = "Room", department = "Department", pi = "Lab PI", emergency_power = "Emergency power", setpoint = "Setpoint", form_by = "Prepared by", form_ext = "Extension", form_date = "Date")
  for (k in names(chk)) if (!nzchar(trimws(rec[[k]] %||% ""))) miss <- c(miss, chk[[k]])
  ct <- Filter(function(z) nzchar(trimws(z$name %||% "")) && nzchar(trimws(z$phone %||% "")), rec$contacts %||% list()); if (length(ct) < 3L) miss <- c(miss, "3 contacts with phone")
  d <- suppressWarnings(as.Date(rec$form_date)); due <- if (is.na(d)) as.Date(NA) else seq(d, by = "6 months", length.out = 2L)[2]
  list(missing = miss, due = due, late = !is.na(due) && Sys.Date() > due)
}
af_pm_note <- function(rec) { st <- pm_due_status(rec$pm_due %||% ""); if (identical(st, "overdue")) " PM / calibration overdue." else if (identical(st, "due soon")) " PM / calibration due within 30 days." else "" }
af_status <- function(rec) paste0(af_status_core(rec), af_pm_note(rec))
af_status_core <- function(rec) { z <- af_check(rec); if (length(z$missing)) paste("Missing:", paste(z$missing, collapse = ", ")) else if (z$late) paste("Update due since", format(z$due)) else if (!is.na(z$due)) paste("OK, next update by", format(z$due)) else "OK" }
af_fill <- function(rec, file) {
  # The template is edited as plain XML (cells are only filled in), so every other part of the COH sheet stays exactly as issued.
  if (!grepl("^([A-Za-z]:|/|\\\\)", file)) file <- file.path(getwd(), file); file <- normalizePath(file, winslash = "/", mustWork = FALSE); td <- tempfile("af_"); dir.create(td); on.exit(unlink(td, recursive = TRUE), add = TRUE)
  utils::unzip(af_template_path(), exdir = td); sf <- file.path(td, "xl", "worksheets", "sheet1.xml")
  x <- paste(readLines(sf, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  esc <- function(v) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", v, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  put <- function(cell, v, num = FALSE) {
    if (is.null(v) || length(v) == 0L || is.na(v) || !nzchar(trimws(as.character(v)))) return(invisible())
    pat <- paste0('<c r="', cell, '"( s="[0-9]+")?[^>]*?(/>|></c>)'); m <- regmatches(x, regexpr(pat, x)); if (!length(m)) return(invisible())
    st <- sub(pat, "\\1", m)
    new <- if (num && !is.na(suppressWarnings(as.numeric(v)))) paste0('<c r="', cell, '"', st, '><v>', as.numeric(v), '</v></c>')
           else paste0('<c r="', cell, '"', st, ' t="inlineStr"><is><t xml:space="preserve">', esc(trimws(as.character(v))), '</t></is></c>')
    x <<- sub(pat, gsub("\\", "\\\\", new, fixed = TRUE), x)
  }
  put("C23", rec$brand); put("C24", rec$tag); put("C25", rec$serial); put("H23", rec$building); put("H24", rec$room, TRUE); put("H25", rec$department); put("H26", rec$pi)
  put("E16", rec$emergency_power); put("D28", rec$setpoint, TRUE)
  ct <- rec$contacts %||% list(); for (i in seq_len(min(3L, length(ct)))) { r <- 34L + i; put(paste0("B", r), ct[[i]]$name); put(paste0("E", r), ct[[i]]$phone); put(paste0("I", r), ct[[i]]$email) }
  put("A40", rec$form_by); put("D40", rec$form_ext, TRUE)
  dt <- suppressWarnings(as.Date(rec$form_date)); if (!is.na(dt)) put("F40", as.numeric(dt) - as.numeric(as.Date("1899-12-30")), TRUE)
  writeLines(x, sf, useBytes = TRUE)
  old <- setwd(td); on.exit(setwd(old), add = TRUE)
  fl <- list.files(".", recursive = TRUE, all.files = TRUE); fl <- c(intersect("[Content_Types].xml", fl), setdiff(fl, "[Content_Types].xml"))
  if (file.exists(file)) unlink(file); zip::zip(file, fl, recurse = FALSE, mode = "mirror")
  invisible(file)
}
af_file_name <- function(rec) paste0("Alarmed_Equipment_Data_", gsub("[^A-Za-z0-9]+", "_", if (nzchar(rec$tag)) rec$tag else rec$name), ".xlsx")

# ---- shared form pieces (Settings list and the Lab Equipment page use the same editor) -------------------------------
af_types <- c("Ultralow freezer", "Freezer", "Refrigerator", "Incubator", "Cryofreezer", "Cryofreezer / LN2 tank", "Cold room", "Other")
af_fields_ui <- function(ns, s, pfx = "") {
  f <- function(k, l) textInput(ns(paste0(pfx, "e_", k)), l, s[[k]] %||% "", width = "100%")
  ct <- s$contacts %||% list(); ct <- c(ct, rep(list(list(name = "", phone = "", email = "")), max(0L, 3L - length(ct))))[1:3]
  tagList(
    div(class = "ln2-id-form", f("name", "Device name"), selectInput(ns(paste0(pfx, "e_type")), "Type", unique(c(af_types, s$type %||% "")), s$type %||% "Other", width = "100%"), f("brand", "Brand"), f("tag", "Tag #"), f("serial", "Serial #"),
      f("building", "Building"), f("room", "Room"), f("department", "Department"), f("pi", "Lab PI"), selectInput(ns(paste0(pfx, "e_emergency_power")), "Emergency power", c(`Choose...` = "", "Yes", "No"), s$emergency_power %||% "", width = "100%"),
      f("setpoint", "Temperature setpoint (C)"), f("node", "Rees node"), f("input", "Rees input"), f("form_by", "Form prepared by"), f("form_ext", "COH extension"), f("vendor", "Service vendor / contract #"), f("pm_due", "Next PM / calibration due (YYYY-MM-DD)"),
      div(class = "form-group", tags$label("Date prepared"), dateInput(ns(paste0(pfx, "e_form_date")), NULL, value = suppressWarnings(as.Date(s$form_date)), width = "100%"))),
    div(class = "ln2-sub", "Emergency contacts (in order; at least 3 with a phone)"),
    lapply(1:3, function(i) div(class = "ln2-ct-row", textInput(ns(paste0(pfx, "c_name", i)), NULL, ct[[i]]$name %||% "", placeholder = "Name", width = "100%"), textInput(ns(paste0(pfx, "c_phone", i)), NULL, ct[[i]]$phone %||% "", placeholder = "Cell phone", width = "100%"), textInput(ns(paste0(pfx, "c_mail", i)), NULL, ct[[i]]$email %||% "", placeholder = "Email", width = "100%"))))
}
af_collect <- function(input, base, pfx = "") {
  rec <- base
  for (k in c("name", "type", "brand", "tag", "serial", "building", "room", "department", "pi", "emergency_power", "setpoint", "node", "input", "form_by", "form_ext", "vendor", "pm_due")) rec[[k]] <- trimws(input[[paste0(pfx, "e_", k)]] %||% "")
  rec$form_date <- format(input[[paste0(pfx, "e_form_date")]] %||% Sys.Date())
  rec$contacts <- lapply(1:3, function(i) list(name = trimws(input[[paste0(pfx, "c_name", i)]] %||% ""), phone = trimws(input[[paste0(pfx, "c_phone", i)]] %||% ""), email = trimws(input[[paste0(pfx, "c_mail", i)]] %||% "")))
  rec
}
af_from_equipment <- function(row) {   # row = one INV_Equipment record
  g <- function(k) if (k %in% names(row)) trimws(as.character(row[[k]][1] %||% "")) else ""
  rec <- af_blank(); rec$name <- g("Item Name"); rec$brand <- g("Manufacturer"); rec$tag <- sub("^(?i)(BIS#?|NOTAG)\\s*", "", g("Asset Tag"), perl = TRUE); rec$serial <- g("Serial Number")
  rec$room <- trimws(sub("(?i)^room\\s*", "", g("Location Detail"), perl = TRUE)); rec$source <- "equipment"; rec$vendor <- g("Service Vendor / Contract #"); rec$pm_due <- g("Next PM / Calibration Due"); rec$type <- if (grepl("freezer|-80", paste(g("Equipment Category"), g("Item Name")), ignore.case = TRUE)) "Freezer" else if (grepl("incubat", g("Equipment Category"), ignore.case = TRUE)) "Incubator" else "Other"
  rec
}
# The modal shown on the Lab Equipment page: "Does it have an alarm system?" -> fill the sheet, save, download.
af_equipment_modal <- function(ns, row, title = "Alarm form") {
  tt <- af_tank_tags(); tg <- af_row_tag(row)[1]; if (nzchar(tg) && tg %in% tt) { showNotification(paste0(ln2_tanks[[names(tt)[match(tg, tt)]]], " is alarmed - edit its form in the tank's Tank care page (Tank identity)."), type = "message", duration = 8); return("") }
  key <- af_find_key(row); ex <- af_all()[[key]]; rec <- if (is.null(ex)) af_from_equipment(row) else af_get(key); on <- !is.null(ex) && !isFALSE(ex$alarmed)
  showModal(modalDialog(size = "l", easyClose = FALSE, title = paste(title, "-", rec$name),
    radioButtons(ns("af_has"), "Does this equipment have an alarm system (Rees/Centron)?", c("No alarm system" = "no", "Yes - fill in the Alarmed Equipment Data sheet" = "yes"), if (on) "yes" else "no", inline = TRUE),
    conditionalPanel(sprintf("input['%s'] == 'yes'", ns("af_has")), af_fields_ui(ns, rec, "af_")),
    footer = tagList(modalButton("Close"), conditionalPanel(sprintf("input['%s'] == 'yes'", ns("af_has")), style = "display:inline-block", downloadButton(ns("af_dl"), "Download form", class = "btn-secondary-soft")), actionButton(ns("af_save"), "Save", class = "btn btn-primary"))))
  key
}
af_equipment_server <- function(input, output, session, store, current_row, on_saved = function() NULL) {
  ns <- session$ns; key <- reactiveVal("")
  open <- function(row, title = "Alarm form") { key(af_equipment_modal(ns, row, title)) }
  go <- function() { r <- current_row(); if (is.null(r) || !nrow(r)) return(showNotification("Select an equipment record first.", type = "warning")); open(r) }
  observeEvent(input$af_open, { if (isTRUE(input$af_open > 0L)) go() }, ignoreInit = TRUE)
  observeEvent(input$af_open_d, { if (isTRUE(input$af_open_d > 0L)) go() }, ignoreInit = TRUE)
  cur <- function() { base <- af_get(key()); base <- if (is.null(af_all()[[key()]])) utils::modifyList(base, list()) else base; af_collect(input, base, "af_") }
  observeEvent(input$af_save, tryCatch({
    if (!has_permission(store, "Manage Inventory")) stop("You do not have permission to change this.")
    k <- key(); if (!nzchar(k)) return()
    if (identical(input$af_has, "yes")) { rec <- cur(); rec$alarmed <- TRUE; rec$source <- "equipment"; af_save(k, rec); safe_append_audit_log(store, "Alarm form saved", "Alarm forms", record_id = k, details = rec$name); showNotification(paste0("Alarm form saved. ", af_status(rec)), type = "message", duration = 6) }
    else { all <- af_all(); if (!is.null(all[[k]])) { r <- all[[k]]; r$alarmed <- FALSE; af_save(k, r) }; showNotification("Saved: no alarm system.", type = "message") }
    removeModal(); on_saved()
  }, error = function(e) showNotification(conditionMessage(e), type = "error")))
  output$af_dl <- downloadHandler(filename = function() af_file_name(cur()), content = function(file) af_fill(cur(), file))
  list(open = open)
}

# ---- Settings > Lab setup > Alarm forms: every alarmed device (tanks, freezers, incubators ...) in one list --------
alarmform_ui <- function(id) {
  ns <- NS(id)
  div(class = "sysx-card", div(class = "sysx-sec",
    div(class = "sysx-h", span(class = "sysx-dot"), span(class = "sysx-t", "Alarm forms"), span(class = "sysx-s", "COH 'Alarmed Equipment Data' sheet, one per alarmed device")),
    div(class = "sysx-body",
      div(class = "nl-bar", uiOutput(ns("summary"), inline = TRUE), div(class = "nl-bar-r", actionButton(ns("add"), "Add device", class = "btn-primary-soft"), actionButton(ns("edit"), "Edit", class = "btn-light"),
        downloadButton(ns("dl"), "Download form", class = "btn-secondary-soft"), downloadButton(ns("dl_list"), "Device list", class = "btn-light", title = "Printable list with node and input numbers, to post in the lab"), actionButton(ns("del"), "Remove", class = "btn-light"))),
      div(class = "ln2-hint", style = "margin:4px 0 8px", "Select a device, then Edit or Download. Print the sheet, put it in a sheet protector and post it on the equipment. COH rules: every field filled, at least 3 contacts with a phone, refreshed twice a year or whenever a contact changes. Liquid nitrogen tanks are edited in their Tank care page."),
      div(class = "full-table-panel", DTOutput(ns("tbl"))),
      if (length(site_cfg("alarm_reference_lines", character()))) tags$details(class = "af-ref", tags$summary(site_cfg("alarm_reference_title", "Alarm quick reference")),
        tags$ul(lapply(site_cfg("alarm_reference_lines", character()), tags$li))))))
}
alarmform_server <- function(id, store) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns; tick <- reactiveVal(0L); can <- function() has_permission(store, "Manage Workspace")
    me <- function() tryCatch(stock_user(store), error = function(e) "")
    rows <- reactive({ tick()
      tk <- lapply(names(ln2_tanks), function(k) c(list(key = k), af_from_tank(k))); ot <- af_all(); ot <- ot[!names(ot) %in% names(ln2_tanks)]
      ot <- Filter(function(z) !isFALSE(z$alarmed), ot)
      c(tk, lapply(names(ot), function(k) c(list(key = k), af_get(k)))) })
    output$summary <- renderUI({ r <- rows(); bad <- sum(vapply(r, function(z) { c <- af_check(z); length(c$missing) > 0L || c$late }, logical(1)))
      span(class = paste("ln2-pill", if (bad) "is-warn" else "is-ok"), paste0(length(r), " devices", if (bad) paste0(" - ", bad, " need attention") else " - all complete")) })
    output$tbl <- renderDT({
      r <- rows(); d <- data.frame(Device = vapply(r, function(z) z$name, ""), Type = vapply(r, function(z) z$type %||% "", ""), `Tag #` = vapply(r, function(z) z$tag, ""), Room = vapply(r, function(z) z$room, ""),
        `Set (C)` = vapply(r, function(z) z$setpoint, ""), `Node / Input` = vapply(r, function(z) if (nzchar(z$node %||% "")) paste0(z$node, " / ", z$input %||% "") else "", ""), `Form date` = vapply(r, function(z) z$form_date, ""),
        Status = vapply(r, af_status, ""), check.names = FALSE, stringsAsFactors = FALSE)
      dt <- datatable(d, rownames = FALSE, selection = "single", class = "stripe hover", options = list(dom = "t", pageLength = 100, scrollY = "380px", scrollCollapse = TRUE, scrollX = TRUE))
      formatStyle(dt, "Status", color = JS("value.indexOf('OK')===0 ? '#0f7b4a' : '#b3261e'"), fontWeight = "600")
    }, server = FALSE)
    sel <- reactive({ i <- input$tbl_rows_selected; if (length(i)) rows()[[i]] else NULL })
    observeEvent(input$add, {
      if (!can()) return(); eq <- tryCatch(get_sheet(store, "INV_Equipment"), error = function(e) NULL)
      ch <- if (!is.null(eq) && nrow(eq)) stats::setNames(as.character(eq[["Item ID"]]), paste0(eq[["Item Name"]], if ("Asset Tag" %in% names(eq)) paste0("  [", eq[["Asset Tag"]], "]") else "")) else character()
      showModal(modalDialog(size = "s", easyClose = FALSE, title = "Add device",
        div(class = "ln2-hint", "Pick it from Lab Equipment to copy brand, tag and serial, or leave empty to type it yourself."),
        selectizeInput(ns("a_eq"), NULL, c(`Type it myself` = "", ch), width = "100%"), textInput(ns("a_name"), "Device name", width = "100%"),
        footer = tagList(modalButton("Cancel"), actionButton(ns("a_ok"), "Add", class = "btn btn-primary"))))
    })
    observeEvent(input$a_ok, tryCatch({
      if (!can()) stop("Only admins can add devices."); rec <- af_blank(); key <- ""
      if (nzchar(input$a_eq %||% "")) { eq <- get_sheet(store, "INV_Equipment"); r <- eq[as.character(eq[["Item ID"]]) == input$a_eq, , drop = FALSE]; key <- input$a_eq; rec <- af_from_equipment(r) }
      else { nm <- trimws(input$a_name %||% ""); if (!nzchar(nm)) stop("Enter a device name or pick one from Lab Equipment."); key <- paste0("DEV-", format(Sys.time(), "%Y%m%d%H%M%S")); rec$name <- nm }
      if (nzchar(trimws(input$a_name %||% ""))) rec$name <- trimws(input$a_name)
      ex <- af_all()[[key]]; if (!is.null(ex) && !isFALSE(ex$alarmed)) stop("That device already has a form.")
      rec$alarmed <- TRUE; rec$form_by <- ln2_user_name(store, me()); af_save(key, rec); removeModal(); tick(tick() + 1L)
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$edit, {
      s <- sel(); if (is.null(s)) { showNotification("Select a device first.", type = "warning"); return() }
      if (!can()) return(); if (identical(s$source, "tank")) { showNotification("Liquid nitrogen tanks are edited in their Tank care page (Tank identity > Edit).", type = "message"); return() }
      showModal(modalDialog(size = "l", easyClose = FALSE, title = paste("Alarm form -", s$name), af_fields_ui(ns, s),
        footer = tagList(modalButton("Cancel"), actionButton(ns("e_ok"), "Save", class = "btn btn-primary"))))
    })
    observeEvent(input$e_ok, tryCatch({
      s <- sel(); if (is.null(s) || !can()) return(); rec <- af_collect(input, af_get(s$key)); rec$alarmed <- TRUE
      af_save(s$key, rec); safe_append_audit_log(store, "Alarm form saved", "Alarm forms", record_id = s$key, details = rec$name); removeModal(); tick(tick() + 1L)
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$del, {
      s <- sel(); if (is.null(s) || !can()) return(); if (identical(s$source, "tank")) { showNotification("A tank's form can't be removed - it follows the tank.", type = "message"); return() }
      r <- af_get(s$key); r$alarmed <- FALSE; af_save(s$key, r); tick(tick() + 1L)
    })
    output$dl <- downloadHandler(filename = function() { s <- sel(); if (is.null(s)) "Alarmed_Equipment_Data.xlsx" else af_file_name(s) },
      content = function(file) { s <- sel(); if (is.null(s)) stop("Select a device first."); af_fill(s, file) })
    output$dl_list <- downloadHandler(filename = function() paste0("Alarmed_Equipment_List_", Sys.Date(), ".xlsx"), content = function(file) {
      r <- rows(); d <- data.frame(Device = vapply(r, function(z) z$name, ""), Type = vapply(r, function(z) z$type %||% "", ""), `Tag #` = vapply(r, function(z) z$tag, ""), Room = vapply(r, function(z) z$room, ""),
        Node = vapply(r, function(z) z$node %||% "", ""), Input = vapply(r, function(z) z$input %||% "", ""), `Setpoint (C)` = vapply(r, function(z) z$setpoint, ""), `Emergency power` = vapply(r, function(z) z$emergency_power, ""),
        `Form date` = vapply(r, function(z) z$form_date, ""), Status = vapply(r, af_status, ""), check.names = FALSE, stringsAsFactors = FALSE)
      wb <- openxlsx::createWorkbook(); openxlsx::addWorksheet(wb, "Alarmed equipment", orientation = "landscape"); openxlsx::writeData(wb, 1, d, headerStyle = openxlsx::createStyle(textDecoration = "bold", fgFill = "#E8EFFF", border = "bottom"))
      openxlsx::setColWidths(wb, 1, 1:ncol(d), "auto"); openxlsx::pageSetup(wb, 1, fitToWidth = 1, fitToHeight = 0); openxlsx::saveWorkbook(wb, file, overwrite = TRUE) })
  })
}
