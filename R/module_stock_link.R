# Requisition -> Inventory stock link and consumption ledger (GuLab stock-link 1.0)
# The ledger lives in the existing Usage workbook (data/workflow/Usage.xlsx).
# Entry Type: Receipt (+, from a requisition), Consumption (-, found at physical count),
#             Count Gain (+, count above book quantity).

stock_ledger_cols <- c("Usage ID", "Item ID", "User", "Quantity", "Usage Date", "Purpose",
                       "Return ID", "Return Date", "Entry Type", "Category", "Source ID",
                       "Source Qty", "Book Quantity", "Counted Quantity", "Item Name", "Entry Time", "Will Return", "Position")

stock_num <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(x))))
stock_fmt <- function(x) ifelse(is.na(x), "", format(round(x, 4), trim = TRUE, scientific = FALSE))

stock_ledger_normalize <- function(df) {
  if (is.null(df)) df <- data.frame()
  for (nm in stock_ledger_cols) if (!nm %in% names(df)) df[[nm]] <- rep("", nrow(df))
  df[] <- lapply(df, function(x) { if (is.factor(x)) x <- as.character(x); if (is.character(x)) x[is.na(x)] <- ""; x })
  df
}

# Requisition quantity already moved into inventory for one requisition.
stock_source_stocked <- function(ledger, source_id) {
  ledger <- stock_ledger_normalize(ledger)
  hit <- ledger[["Entry Type"]] == "Receipt" & trimws(ledger[["Source ID"]]) == trimws(source_id)
  v <- stock_num(ledger[["Source Qty"]][hit])
  sum(v, na.rm = TRUE)
}

stock_stockable_definitions <- function(definitions) {
  # v1.4.47: Cell Lines and PDX Models are separate workbooks with a Stock Quantity (vials), so they can receive stock too.
  keep <- vapply(definitions, function(d) is.null(d$row_filter) && !identical(d$sheet, "INV_PC") &&
                   !identical(d$sheet, "INV_Equipment"), logical(1))
  definitions[keep]
}

# Guess the inventory category from the requisition's text.
stock_guess_category <- function(definitions, req_text) {
  txt <- tolower(req_text)
  rules <- c(INV_Antibodies = "antibod", INV_Plasmids = "plasmid", INV_Primers = "primer|oligo",
             INV_Kits = "\\bkit", INV_Consumables = "consumable|tip|tube|plate|glove|pipet",
             INV_Reagents = "reagent|buffer|medi(a|um)|serum|chemical")
  for (sh in names(rules)) {
    k <- which(vapply(definitions, function(d) identical(d$sheet, sh), logical(1)))
    if (length(k) && grepl(rules[[sh]], txt)) return(names(definitions)[k[1]])
  }
  names(definitions)[1]
}

# Append rows to the ledger (IDs come from the Usage counter). rows: list of named lists.
stock_ledger_append <- function(store, rows) {
  led <- stock_ledger_normalize(get_sheet(store, "Usage"))
  if (!".row_id" %in% names(led)) led$.row_id <- seq_len(nrow(led))
  for (r in rows) {
    one <- as.list(setNames(rep("", length(stock_ledger_cols)), stock_ledger_cols))
    for (nm in intersect(names(r), stock_ledger_cols)) one[[nm]] <- as.character(r[[nm]])
    one[["Usage ID"]] <- next_stable_id(store, "Usage")
    if (!nzchar(one[["Usage Date"]])) one[["Usage Date"]] <- format(Sys.Date(), "%Y-%m-%d")
    add <- as.data.frame(one, stringsAsFactors = FALSE, check.names = FALSE)
    for (nm in setdiff(names(led), names(add))) add[[nm]] <- if (nm == ".row_id") 0L else ""
    add <- add[, names(led), drop = FALSE]
    add$.row_id <- if (nrow(led)) max(led$.row_id, na.rm = TRUE) + 1L else 1L
    led <- rbind(led, add)
  }
  set_sheet(store, "Usage", led)
  invisible(led)
}

# Pure helper: new inventory df after adding qty to an existing item or creating a new one.
stock_receive_into <- function(inv, stock_col, qty, mode, item_row_id = NULL, new_id = NULL,
                               fields = list()) {
  if (!".row_id" %in% names(inv)) inv$.row_id <- seq_len(nrow(inv))
  if (identical(mode, "existing")) {
    idx <- which(inv$.row_id == item_row_id)
    if (length(idx) != 1L) stop("Inventory item not found. Refresh and try again.")
    old <- stock_num(inv[[stock_col]][idx]); if (is.na(old)) old <- 0
    inv[[stock_col]][idx] <- stock_fmt(old + qty)
    for (nm in intersect(names(fields), names(inv))) {
      if (nm %in% c("Received Date") && nzchar(fields[[nm]])) inv[[nm]][idx] <- fields[[nm]]
    }
    return(list(df = inv, item_id = as.character(inv[["Item ID"]][idx]), old = old, new = old + qty))
  }
  add <- as.data.frame(as.list(setNames(rep("", ncol(inv)), names(inv))), stringsAsFactors = FALSE, check.names = FALSE)
  add[["Item ID"]] <- new_id
  add[[stock_col]] <- stock_fmt(qty)
  for (nm in intersect(names(fields), names(add))) add[[nm]] <- fields[[nm]]
  add$.row_id <- if (nrow(inv)) max(inv$.row_id, na.rm = TRUE) + 1L else 1L
  list(df = rbind(inv, add), item_id = new_id, old = 0, new = qty)
}

# Pure helper: ledger rows for a physical count.
stock_count_rows <- function(item_ids, old, new, notes, category, user, date = Sys.Date()) {
  out <- list()
  o <- stock_num(old); n <- stock_num(new)
  for (i in seq_along(item_ids)) {
    if (is.na(o[i]) || is.na(n[i]) || o[i] == n[i]) next
    d <- n[i] - o[i]
    out[[length(out) + 1L]] <- list(
      `Item ID` = item_ids[i], User = user, Quantity = stock_fmt(d),
      `Usage Date` = format(date, "%Y-%m-%d"),
      Purpose = paste0("Physical count", if (nzchar(notes[i])) paste0(": ", notes[i]) else ""),
      `Entry Type` = if (d < 0) "Consumption" else "Count Gain", Category = category,
      `Book Quantity` = stock_fmt(o[i]), `Counted Quantity` = stock_fmt(n[i]))
  }
  out
}

stock_user <- function(store) {
  tryCatch(normalize_login_name(store$access_profile()$username), error = function(e) "")
}

# ---- Requisition -> inventory stock-in (manual dialog, banner and automatic on Received) -----------------
requisition_stock_summary <- function(store, row) {
  rid <- requisition_value(row, "Record ID")
  recv <- stock_num(requisition_value(row, "Quantity Received"))
  if (is.na(recv)) recv <- 0
  done <- stock_source_stocked(get_sheet(store, "Usage"), rid)
  list(received = recv, stocked = done, left = max(recv - done, 0), record_id = rid)
}
# Received orders whose quantity is not in inventory yet (Stocked Flag is not TRUE; SKIP = "not for inventory").
requisition_stock_pending <- function(df) {
  if (!is.data.frame(df) || !nrow(df) || !"Status" %in% names(df)) return(df[0, , drop = FALSE])
  st <- trimws(as.character(df$Status)); st[is.na(st)] <- ""
  fl <- if ("Stocked Flag" %in% names(df)) toupper(trimws(as.character(df[["Stocked Flag"]]))) else rep("", nrow(df)); fl[is.na(fl)] <- ""
  df[st == "Received" & !fl %in% c("TRUE", "SKIP"), , drop = FALSE]
}
# Inventory tables that can receive stock (for the link in the editor) and the items of one table.
requisition_stock_table_choices <- function(store, definitions) {
  d <- tryCatch(stock_stockable_definitions(active_asset_definitions(store, definitions)), error = function(e) list())
  if (!length(d)) return(c("Not linked" = ""))
  c(stats::setNames("", "Not linked"), stats::setNames(vapply(d, `[[`, "", "sheet"), vapply(d, `[[`, "", "title")))
}
requisition_stock_item_choices <- function(store, sheet) {
  if (!nzchar(sheet) || !grepl("^INV_", sheet)) return(c("Choose an item" = ""))
  inv <- tryCatch(get_sheet(store, sheet), error = function(e) NULL); if (is.null(inv) || !"Item ID" %in% names(inv)) return(c("Choose an item" = ""))
  nm <- find_col(inv, c("^Item Name$", "^Name$")); ids <- as.character(inv[["Item ID"]]); ok <- !is.na(ids) & nzchar(ids)
  c(stats::setNames("", "Choose an item"), stats::setNames(ids[ok], paste0(ids[ok], if (!is.null(nm)) paste0(" - ", inv[[nm]][ok]) else "")))
}
requisition_stock_linked <- function(row) nzchar(requisition_value(row, "Stock Table")) && nzchar(requisition_value(row, "Stock Item ID"))

# Adds the purchased quantity of one requisition to an inventory item (existing, or a new item) and records it in the ledger,
# the requisition history and the audit log. Safe to call twice: the quantity already in the ledger for this requisition is never added again.
requisition_stock_in <- function(store, record_id, sheet, item_id = "", mode = "existing", new_name = "", mult = 1, qty = NULL, actor = "") {
  df <- ensure_requisition_columns(get_sheet(store, "Requisitions"))
  idx <- which(as.character(df[["Record ID"]]) == record_id)
  if (length(idx) != 1L) stop("Requisition ", record_id, " was not found.")
  row <- df[idx, , drop = FALSE]
  if (identical(toupper(requisition_value(row, "Stocked Flag")), "TRUE")) return(list(status = "already", added = 0, item_id = requisition_value(row, "Stock Item ID")))
  ordered <- stock_num(requisition_value(row, "Quantity")); if (is.na(ordered)) ordered <- 0
  done <- stock_source_stocked(get_sheet(store, "Usage"), record_id)
  rq <- if (is.null(qty)) max(ordered - done, 0) else qty
  if (is.na(mult) || mult <= 0) stop("Inventory units per order unit must be above zero.")
  inv <- get_sheet(store, sheet); stock_col <- find_col(inv, c("^Stock Quantity$"))
  if (is.null(stock_col)) stop("This category has no Stock Quantity column.")
  res <- NULL; added <- 0
  if (rq > 0) {
    added <- rq * mult
    fields <- list(`Received Date` = format(Sys.Date(), "%Y-%m-%d")); new_id <- NULL; item_row <- NULL
    if (identical(mode, "existing")) {
      if (!nzchar(trimws(item_id))) stop("Choose the inventory item.")
      hit <- which(trimws(as.character(inv[["Item ID"]])) == trimws(item_id))
      if (length(hit) != 1L) stop("Inventory item ", item_id, " was not found in ", sheet, ".")
      item_row <- if (".row_id" %in% names(inv)) inv$.row_id[hit] else hit
    } else {
      inventory_require_add(store)   # creating a NEW inventory item is admin-only (UI and backend)
      if (!nzchar(trimws(new_name))) stop("Enter a name for the new item.")
      new_id <- next_stable_id(store, sheet)
      nm_col <- find_col(inv, c("^Item Name$")); if (!is.null(nm_col)) fields[[nm_col]] <- trimws(new_name)
      fields$Unit <- requisition_value(row, "Unit of Measure (UOM)")
      fields[["Vendor / Supplier"]] <- requisition_value(row, "Supplier / Vendor")
      fields[["Catalog Number"]] <- requisition_value(row, "Supplier Item #")
      fields[["Date of Purchase"]] <- requisition_value(row, "Order Date")
      fields[["Notes"]] <- paste("Created from requisition", record_id)
    }
    res <- stock_receive_into(inv, stock_col, added, mode, item_row, new_id, fields)
    out <- res$df
    today <- format(Sys.Date(), "%Y-%m-%d"); at <- which(as.character(out[["Item ID"]]) == res$item_id)
    for (dc in intersect(c("Last Updated", gulab_inv_date_col), names(out))) out[[dc]][at] <- today
    set_sheet(store, sheet, out)
    ok <- tryCatch({
      stock_ledger_append(store, list(list(`Item ID` = res$item_id, User = actor, Quantity = stock_fmt(added),
        Purpose = paste("Received from requisition", record_id), `Entry Type` = "Receipt", Category = sheet, `Source ID` = record_id,
        `Source Qty` = stock_fmt(rq), `Book Quantity` = stock_fmt(res$old), `Counted Quantity` = stock_fmt(res$new))))
      TRUE }, error = function(e) conditionMessage(e))
    safe_append_audit_log(store, "Stock Receipt", sheet, res$item_id, details = paste("Added", stock_fmt(added), "from requisition", record_id))
    if (!isTRUE(ok)) warning("Stock was updated but the ledger entry failed: ", ok, call. = FALSE)
  }
  # link + flag on the requisition (last, so a failure here cannot double-count: the ledger already holds the receipt)
  df <- ensure_requisition_columns(get_sheet(store, "Requisitions")); idx <- which(as.character(df[["Record ID"]]) == record_id)
  if (length(idx) == 1L) {
    row <- df[idx, , drop = FALSE]
    target <- if (!is.null(res)) res$item_id else item_id
    row[["Stock Table"]] <- sheet; if (nzchar(target)) row[["Stock Item ID"]] <- target
    left_after <- max(ordered - done - rq, 0)
    if (is.null(qty) || left_after <= 0) row[["Stocked Flag"]] <- "TRUE"
    row <- requisition_add_history(row, actor, if (!is.null(res)) paste0("Stocked ", stock_fmt(added), " into ", sheet, " ", res$item_id, " (stock ", stock_fmt(res$old), " -> ", stock_fmt(res$new), ")")
                                               else paste0("Already in inventory; linked to ", sheet, " ", target))
    df[idx, names(row)] <- row
    funding_save_requisitions(store, df, check_projects = FALSE)
  }
  list(status = if (is.null(res)) "linked" else "stocked", added = added, item_id = if (!is.null(res)) res$item_id else item_id,
       old = if (!is.null(res)) res$old else NA_real_, new = if (!is.null(res)) res$new else NA_real_)
}
# Called after any status change (inline, detail drawer, editor, ERP sync). When the order just became Received and is linked to an
# inventory item, its quantity is added automatically. Unlinked orders are left for the banner. Never throws.
requisition_stock_after_change <- function(store, record_ids, old_status = "", notify = TRUE) {
  tell <- function(msg, type = "message") if (isTRUE(notify)) tryCatch(shiny::showNotification(msg, type = type, duration = 10), error = function(e) NULL)
  out <- list()
  for (rid in unique(as.character(record_ids))) {
    r <- tryCatch({
      df <- ensure_requisition_columns(get_sheet(store, "Requisitions")); row <- df[which(as.character(df[["Record ID"]]) == rid), , drop = FALSE]
      if (nrow(row) != 1L || !identical(requisition_value(row, "Status"), "Received") || identical(old_status, "Received")) NULL
      else if (!nrow(requisition_stock_pending(row))) NULL
      else if (!requisition_stock_linked(row)) { tell(paste0(rid, " is received but not linked to an inventory item yet. Use the banner at the top to add it to stock."), "warning"); list(id = rid, status = "unlinked") }
      else if (!has_permission(store, "Manage Inventory")) { tell(paste0(rid, " is received; adding it to inventory needs Manage Inventory permission."), "warning"); list(id = rid, status = "no_permission") }
      else {
        res <- requisition_stock_in(store, rid, requisition_value(row, "Stock Table"), requisition_value(row, "Stock Item ID"), "existing", actor = stock_user(store))
        tell(if (identical(res$status, "stocked")) paste0("Added ", stock_fmt(res$added), " to ", res$item_id, " (now ", stock_fmt(res$new), ").") else paste0(rid, ": already in inventory."))
        c(list(id = rid), res)
      }
    }, error = function(e) { tell(paste0("Automatic stock-in failed for ", rid, ": ", conditionMessage(e)), "error"); list(id = rid, status = "error", message = conditionMessage(e)) })
    if (!is.null(r)) out[[length(out) + 1L]] <- r
  }
  invisible(out)
}

requisition_stock_server <- function(input, output, session, store, selected, definitions, on_saved = function() NULL, df_all = NULL) {
  ns <- session$ns
  stock_target <- reactiveVal(NULL)
  defs <- function() {
    a <- tryCatch(active_asset_definitions(store, definitions), error = function(e) definitions)
    stock_stockable_definitions(a)
  }
  current_row <- function() {
    id <- stock_target(); if (is.null(id)) return(NULL)
    df <- ensure_requisition_columns(get_sheet(store, "Requisitions")); r <- df[which(as.character(df[["Record ID"]]) == id), , drop = FALSE]
    if (nrow(r) == 1L) r else NULL
  }
  can_stock <- function() has_permission(store, "Manage Inventory") && has_permission(store, "Manage Requisitions")
  open_modal <- function(row) {
    if (!can_stock())
      return(showNotification("Adding to inventory needs both Manage Requisitions and Manage Inventory permission.", type = "error"))
    stock_target(requisition_value(row, "Record ID"))
    s <- requisition_stock_summary(store, row)
    ordered <- stock_num(requisition_value(row, "Quantity")); if (is.na(ordered)) ordered <- 0
    left <- max(if (identical(requisition_value(row, "Status"), "Received")) ordered - s$stocked else s$left, 0)
    if (left <= 0) return(showNotification(
      if (s$received <= 0 && ordered <= 0) "Nothing received yet. Record Quantity Received first (set status to Partially Received / Received)."
      else "Everything received on this requisition is already in inventory.", type = "warning", duration = 8))
    d <- defs(); if (!length(d)) return(showNotification("No stockable inventory category is enabled.", type = "error"))
    linked <- requisition_stock_linked(row) && requisition_value(row, "Stock Table") %in% vapply(d, `[[`, "", "sheet")
    guess <- if (linked) names(d)[match(requisition_value(row, "Stock Table"), vapply(d, `[[`, "", "sheet"))] else
      stock_guess_category(d, paste(requisition_value(row, "Item Type"), requisition_value(row, "Request Category"), requisition_value(row, "Item Description")))
    showModal(modalDialog(
      title = "Add received items to inventory", size = "m", easyClose = FALSE,
      p(class = "task-note", paste0(requisition_value(row, "Item Description"), " - ordered ", ordered, ", already in inventory ", s$stocked, ", left to add ", left, ".")),
      selectInput(ns("stock_category"), "Inventory category (Reagents, Consumables, Antibodies, Cell Lines, PDXs ...)", choices = setNames(names(d), vapply(d, `[[`, "", "title")), selected = guess),
      radioButtons(ns("stock_mode"), NULL, inline = TRUE,
                   choices = if (inventory_can_add(store)) c("Add to an existing item" = "existing", "Create a new item" = "new") else c("Add to an existing item" = "existing"), selected = "existing"),
      conditionalPanel(sprintf("input['%s']=='existing'", ns("stock_mode")),
                       selectizeInput(ns("stock_item"), "Inventory item", choices = NULL,
                                      options = list(placeholder = "Type an Item ID or name"))),
      conditionalPanel(sprintf("input['%s']=='new'", ns("stock_mode")),
                       textInput(ns("stock_name"), "New item name", value = requisition_value(row, "Item Description"))),
      fluidRow(
        column(6, numericInput(ns("stock_qty"), "Requisition quantity to add", value = left, min = 0, step = 1)),
        column(6, numericInput(ns("stock_mult"), "Inventory units per requisition unit", value = 1, min = 0, step = 1))),
      uiOutput(ns("stock_preview")),
      footer = tagList(modalButton("Cancel"), actionButton(ns("stock_skip"), "Not for inventory", class = "btn-light",
                                                          title = "Mark this order as not stocked on purpose (services, consumed on delivery ...)"),
                       actionButton(ns("stock_confirm"), "Add to inventory", class = "btn-primary"))))
  }
  observeEvent(input$stock_open, { row <- selected(); req(!is.null(row)); open_modal(row) })
  observeEvent(input$stock_banner_open, {
    req(is.function(df_all)); p <- requisition_stock_pending(df_all()); req(nrow(p) > 0)
    p <- p[order(!vapply(seq_len(nrow(p)), function(i) requisition_stock_linked(p[i, , drop = FALSE]), logical(1))), , drop = FALSE]
    open_modal(p[1, , drop = FALSE])
  })
  observeEvent(list(input$stock_category, input$stock_mode), {
    d <- defs(); k <- input$stock_category; req(!is.null(k), k %in% names(d))
    inv <- get_sheet(store, d[[k]]$sheet)
    nm <- find_col(inv, c("^Item Name$", "^Name$"))
    ids <- as.character(inv[["Item ID"]]); lab <- paste0(ids, if (!is.null(nm)) paste0(" - ", inv[[nm]]) else "")
    row <- current_row(); sel <- if (!is.null(row) && identical(requisition_value(row, "Stock Table"), d[[k]]$sheet)) requisition_value(row, "Stock Item ID") else NULL
    updateSelectizeInput(session, "stock_item", choices = setNames(ids, lab), selected = sel, server = TRUE)
  }, ignoreInit = FALSE)
  output$stock_preview <- renderUI({
    q <- suppressWarnings(as.numeric(input$stock_qty)) * suppressWarnings(as.numeric(input$stock_mult))
    if (is.na(q) || q <= 0) return(div(class = "count-warning", "Enter a quantity above zero."))
    div(class = "count-ready", paste("Stock will increase by", stock_fmt(q), "inventory unit(s)."))
  })
  observeEvent(input$stock_skip, {
    row <- current_row(); req(!is.null(row)); if (!can_stock()) return()
    tryCatch({
      df <- ensure_requisition_columns(get_sheet(store, "Requisitions")); idx <- which(as.character(df[["Record ID"]]) == requisition_value(row, "Record ID"))
      r <- df[idx, , drop = FALSE]; r[["Stocked Flag"]] <- "SKIP"
      r <- requisition_add_history(r, stock_user(store), "Marked as not for inventory"); df[idx, names(r)] <- r
      funding_save_requisitions(store, df, check_projects = FALSE)
      safe_append_audit_log(store, "Stock Skip", "Requisitions", requisition_value(row, "Record ID"), details = "Marked as not for inventory")
      removeModal(); on_saved()
    }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 8))
  })
  observeEvent(input$stock_confirm, {
    row <- current_row(); req(!is.null(row))
    if (!can_stock()) return()
    tryCatch({
      d <- defs(); k <- input$stock_category; req(k %in% names(d)); def <- d[[k]]
      rq <- suppressWarnings(as.numeric(input$stock_qty)); mult <- suppressWarnings(as.numeric(input$stock_mult))
      if (is.na(rq) || rq <= 0 || is.na(mult) || mult <= 0) stop("Enter quantities above zero.")
      s <- requisition_stock_summary(store, row)
      ordered <- stock_num(requisition_value(row, "Quantity")); if (is.na(ordered)) ordered <- 0
      avail <- max(if (identical(requisition_value(row, "Status"), "Received")) ordered - s$stocked else s$left, 0)
      if (rq > avail + 1e-9) stop("That is more than the quantity still waiting to be added (", avail, ").")
      mode <- input$stock_mode %||% "existing"
      res <- requisition_stock_in(store, requisition_value(row, "Record ID"), def$sheet, trimws(input$stock_item %||% ""), mode,
                                  trimws(input$stock_name %||% ""), mult, qty = rq, actor = stock_user(store))
      removeModal(); on_saved()
      showNotification(paste0("Added ", stock_fmt(res$added), " to ", res$item_id, " (now ", stock_fmt(res$new), ")."), type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 8))
  })
}

# ---- Physical Count page: ledger viewer -------------------------------------------------
stock_ledger_ui <- function(ns) {
  section_card("Stock ledger",
               "Receipts from requisitions (+) and consumption found at physical counts (-). Newest first.",
               DTOutput(ns("stock_ledger")),
               downloadButton(ns("stock_ledger_csv"), "Download ledger (CSV)", class = "btn-secondary-soft"))
}

stock_ledger_server <- function(input, output, session, store, trigger) {
  ledger <- function() {
    trigger()
    led <- stock_ledger_normalize(get_sheet(store, "Usage"))
    led <- led[, intersect(c("Usage Date", "Entry Type", "Item ID", "Category", "Quantity", "Book Quantity",
                             "Counted Quantity", "Source ID", "Purpose", "User", "Usage ID"), names(led)), drop = FALSE]
    led[rev(seq_len(nrow(led))), , drop = FALSE]
  }
  output$stock_ledger <- renderDT(datatable(ledger(), rownames = FALSE,
                                            options = list(pageLength = 10, scrollX = TRUE), class = "stripe hover"), server = FALSE)
  output$stock_ledger_csv <- downloadHandler(filename = function() paste0("stock_ledger_", Sys.Date(), ".csv"),
                                             content = function(file) write.csv(ledger(), file, row.names = FALSE, na = ""))
}

