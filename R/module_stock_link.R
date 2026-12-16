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
  keep <- vapply(definitions, function(d) is.null(d$row_filter) && !d$sheet %in% c("INV_Cell_Lines", "INV_PDX_Models") && !identical(d$sheet, "INV_PC") &&
                   !identical(d$sheet, "INV_Equipment"), logical(1))
  definitions[keep]
}

# Guess the inventory category from the requisition's text.
stock_guess_category <- function(definitions, req_text) {
  txt <- tolower(req_text)
  rules <- c(INV_Antibodies = "antibod", INV_Plasmids = "plasmid", INV_Primers = "primer|oligo",
             INV_Kits = "\\bkit", INV_Consumables = "consumable|tip|tube|plate|glove|pipet",
             INV_Reagents = "reagent|buffer|media|serum|chemical")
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

# ---- Requisition drawer: "Add to inventory" ---------------------------------------------
requisition_stock_summary <- function(store, row) {
  rid <- requisition_value(row, "Record ID")
  recv <- stock_num(requisition_value(row, "Quantity Received"))
  if (is.na(recv)) recv <- 0
  done <- stock_source_stocked(get_sheet(store, "Usage"), rid)
  list(received = recv, stocked = done, left = max(recv - done, 0), record_id = rid)
}

requisition_stock_server <- function(input, output, session, store, selected, definitions, on_saved = function() NULL) {
  ns <- session$ns
  defs <- function() {
    a <- tryCatch(active_asset_definitions(store, definitions), error = function(e) definitions)
    stock_stockable_definitions(a)
  }
  observeEvent(input$stock_open, {
    row <- selected(); req(!is.null(row))
    if (!has_permission(store, "Manage Inventory") || !has_permission(store, "Manage Requisitions"))
      return(showNotification("Adding to inventory needs both Manage Requisitions and Manage Inventory permission.", type = "error"))
    s <- requisition_stock_summary(store, row)
    if (s$left <= 0) return(showNotification(
      if (s$received <= 0) "Nothing received yet. Record Quantity Received first (set status to Partially Received / Received)."
      else "Everything received on this requisition is already in inventory.", type = "warning", duration = 8))
    d <- defs(); if (!length(d)) return(showNotification("No stockable inventory category is enabled.", type = "error"))
    guess <- stock_guess_category(d, paste(requisition_value(row, "Item Type"), requisition_value(row, "Request Category"),
                                           requisition_value(row, "Item Description")))
    showModal(modalDialog(
      title = "Add received items to inventory", size = "m", easyClose = FALSE,
      p(class = "task-note", paste0(requisition_value(row, "Item Description"), " - received ", s$received,
                                    ", already in inventory ", s$stocked, ", left to add ", s$left, ".")),
      selectInput(ns("stock_category"), "Inventory category", choices = setNames(names(d), vapply(d, `[[`, "", "title")), selected = guess),
      radioButtons(ns("stock_mode"), NULL, inline = TRUE,
                   choices = c("Add to an existing item" = "existing", "Create a new item" = "new")),
      conditionalPanel(sprintf("input['%s']=='existing'", ns("stock_mode")),
                       selectizeInput(ns("stock_item"), "Inventory item", choices = NULL,
                                      options = list(placeholder = "Type an Item ID or name"))),
      conditionalPanel(sprintf("input['%s']=='new'", ns("stock_mode")),
                       textInput(ns("stock_name"), "New item name", value = requisition_value(row, "Item Description"))),
      fluidRow(
        column(6, numericInput(ns("stock_qty"), "Requisition quantity to add", value = s$left, min = 0, step = 1)),
        column(6, numericInput(ns("stock_mult"), "Inventory units per requisition unit", value = 1, min = 0, step = 1))),
      uiOutput(ns("stock_preview")),
      footer = tagList(modalButton("Cancel"), actionButton(ns("stock_confirm"), "Add to inventory", class = "btn-primary"))))
  })
  observeEvent(list(input$stock_category, input$stock_mode), {
    d <- defs(); k <- input$stock_category; req(!is.null(k), k %in% names(d))
    inv <- get_sheet(store, d[[k]]$sheet)
    nm <- find_col(inv, c("^Item Name$", "^Name$"))
    ids <- as.character(inv[["Item ID"]]); lab <- paste0(ids, if (!is.null(nm)) paste0(" - ", inv[[nm]]) else "")
    updateSelectizeInput(session, "stock_item", choices = setNames(as.character(inv$.row_id), lab), server = TRUE)
  }, ignoreInit = FALSE)
  output$stock_preview <- renderUI({
    q <- suppressWarnings(as.numeric(input$stock_qty)) * suppressWarnings(as.numeric(input$stock_mult))
    if (is.na(q) || q <= 0) return(div(class = "count-warning", "Enter a quantity above zero."))
    div(class = "count-ready", paste("Stock will increase by", stock_fmt(q), "inventory unit(s)."))
  })
  observeEvent(input$stock_confirm, {
    row <- selected(); req(!is.null(row))
    if (!has_permission(store, "Manage Inventory") || !has_permission(store, "Manage Requisitions")) return()
    tryCatch({
      d <- defs(); k <- input$stock_category; req(k %in% names(d)); def <- d[[k]]
      s <- requisition_stock_summary(store, row)
      rq <- suppressWarnings(as.numeric(input$stock_qty)); mult <- suppressWarnings(as.numeric(input$stock_mult))
      if (is.na(rq) || rq <= 0 || is.na(mult) || mult <= 0) stop("Enter quantities above zero.")
      if (rq > s$left + 1e-9) stop("That is more than the quantity still waiting to be added (", s$left, ").")
      qty <- rq * mult
      inv <- get_sheet(store, def$sheet); stock_col <- find_col(inv, c("^Stock Quantity$"))
      if (is.null(stock_col)) stop("This category has no Stock Quantity column.")
      mode <- input$stock_mode %||% "existing"
      fields <- list(`Received Date` = format(Sys.Date(), "%Y-%m-%d"))
      new_id <- NULL
      if (identical(mode, "existing")) {
        if (is.null(input$stock_item) || !nzchar(input$stock_item)) stop("Choose the inventory item.")
      } else {
        nm_in <- trimws(input$stock_name %||% ""); if (!nzchar(nm_in)) stop("Enter a name for the new item.")
        new_id <- next_stable_id(store, def$sheet)
        nm_col <- find_col(inv, c("^Item Name$"))
        if (!is.null(nm_col)) fields[[nm_col]] <- nm_in
        fields$Unit <- requisition_value(row, "Unit of Measure (UOM)")
        fields[["Vendor / Supplier"]] <- requisition_value(row, "Supplier / Vendor")
        fields[["Catalog Number"]] <- requisition_value(row, "Supplier Item #")
        fields[["Date of Purchase"]] <- requisition_value(row, "Order Date")
        fields[["Notes"]] <- paste("Created from requisition", s$record_id)
      }
      res <- stock_receive_into(inv, stock_col, qty, mode, as.integer(input$stock_item %||% 0), new_id, fields)
      set_sheet(store, def$sheet, res$df)
      ok <- tryCatch({
        stock_ledger_append(store, list(list(
          `Item ID` = res$item_id, User = stock_user(store), Quantity = stock_fmt(qty),
          Purpose = paste("Received from requisition", s$record_id), `Entry Type` = "Receipt",
          Category = def$sheet, `Source ID` = s$record_id, `Source Qty` = stock_fmt(rq),
          `Book Quantity` = stock_fmt(res$old), `Counted Quantity` = stock_fmt(res$new))))
        TRUE }, error = function(e) conditionMessage(e))
      safe_append_audit_log(store, "Stock Receipt", def$sheet, res$item_id,
                            details = paste("Added", stock_fmt(qty), "from requisition", s$record_id))
      removeModal(); on_saved()
      if (isTRUE(ok)) showNotification(paste0("Added ", stock_fmt(qty), " to ", res$item_id, " (now ", stock_fmt(res$new), ")."), type = "message")
      else showNotification(paste("Stock was updated, but the ledger entry failed:", ok), type = "warning", duration = 12)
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

