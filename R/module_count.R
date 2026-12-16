count_key_col <- function(df) {
  find_col(df, c(
    "^Item ID", "^Equipment ID", "^Number$", "^Position$",
    "^Name$", "^Cell line$", "^Item Name"
  ))
}

count_stock_col <- function(df) {
  find_col(df, c(
    "Stock Quantity", "Packages in Stock", "Available Vials",
    "^Remaining$", "Back-Up", "^Condition$"
  ))
}

# Normalize identifiers used for matching only; leave inventory descriptions intact.
count_match_text <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- chartr(
    "ＡＢＣＤＥＦＧＨＩＪＫＬＭＮＯＰＱＲＳＴＵＶＷＸＹＺａｂｃｄｅｆｇｈｉｊｋｌｍｎｏｐｑｒｓｔｕｖｗｘｙｚ０１２３４５６７８９",
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789", x
  )
  x <- gsub("[\u2010-\u2015\u2212\uFF0D]", "-", x, perl = TRUE)
  x <- gsub("[\u200B-\u200D\uFEFF]", "", x, perl = TRUE)
  x <- gsub("[\u00A0\u2000-\u200A\u202F\u205F\u3000]", " ", x, perl = TRUE)
  trimws(x)
}

count_category_from_filename <- function(filename, categories) {
  name <- tolower(basename(filename))
  keys <- names(categories)
  matches <- keys[vapply(keys, function(key) {
    grepl(paste0(
      "^physical_count_", key,
      "(_[0-9]{4}-[0-9]{2}-[0-9]{2})?(\\([0-9]+\\))?\\.xlsx$"
    ), name)
  }, logical(1))]
  if (length(matches) != 1L) stop(
    "Cannot identify an enabled inventory category from this filename. Upload a system-generated Physical_Count_<category>.xlsx file."
  )
  matches[[1]]
}

physical_count_module_ui <- function(id, definitions) {
  ns <- NS(id)
  tagList(
    page_header(
      "Stock Count",
      "Download a count sheet, enter observed quantities, validate changes and update inventory"
    ),
    section_card(
      "This week's spot check",
      "Five to ten items, riskiest first: low stock, not verified for 90+ days, or newly received. Check the shelf, then tap one button. Taking something out also counts as a check.",
      uiOutput(ns("micro_ui"))
    ),
    div(
      class = "count-steps",
      div(class = "count-step is-active", span("1"), p("Download template")),
      div(class = "count-step", span("2"), p("Enter physical count")),
      div(class = "count-step", span("3"), p("Upload and validate")),
      div(class = "count-step", span("4"), p("Apply update"))
    ),
    div(
      class = "settings-grid equal-card-grid",
      section_card(
        "Prepare Count Sheet",
        "Choose a category to download a count sheet. Uploading a completed count sheet selects its category from the filename automatically.",
        uiOutput(ns("category_selector")),
        uiOutput(ns("category_note")),
        div(
          class = "template-actions",
          downloadButton(ns("download_template"), "Download Count Sheet", class = "btn-primary-soft"),
          downloadButton(ns("download_blank"), "Download Blank Template", class = "btn-secondary-soft")
        )
      ),
      section_card(
        "Upload Completed Sheet",
        "Only validated rows will be applied. The existing module file is backed up automatically.",
        fileInput(ns("upload"), "Completed count workbook", accept = c(".xlsx")),
        uiOutput(ns("validation_status")),
        actionButton(ns("apply"), "Apply Validated Counts", class = "btn btn-primary", disabled = "disabled")
      )
    ),
    section_card(
      "Validation Preview",
      "Review the proposed changes before updating the inventory file.",
      DTOutput(ns("preview"))
    ),
    stock_ledger_ui(ns)
  )
}

physical_count_module_server <- function(id, store, definitions) {
  moduleServer(id, function(input, output, session) {
    validated <- reactiveVal(NULL)
    stock_ledger_server(input, output, session, store, trigger = validated)

    # ---- Phase 3: weekly smart micro-count -----------------------------------------------------------------------
    micro_tick <- reactiveVal(0L)
    micro_can <- function() policy_allows(store, "inventory.count") || policy_allows(store, "inventory.edit")
    micro_rows <- reactive({
      req(store$page_ready("physical_count")); micro_tick(); ensure_all_data_loaded(store)
      micro_count_candidates(store, active_asset_definitions(store, definitions, physical_count_only = TRUE), n = 8L)
    })
    output$micro_ui <- renderUI({
      d <- micro_rows()
      if (!nrow(d)) return(div(class = "count-ready", "Nothing needs a spot check right now."))
      send <- function(evt, d_i, extra = "") sprintf("Shiny.setInputValue('%s',{sheet:'%s',id:'%s'%s,t:Date.now()},{priority:'event'})", session$ns(evt), d$sheet[d_i], d$`Item ID`[d_i], extra)
      div(class = "micro-grid", lapply(seq_len(nrow(d)), function(i) {
        inp <- paste0("mc_qty_", i)
        div(class = paste("micro-card", if (d$Reason[i] == "Low stock") "is-risk"),
          div(class = "micro-name", d$Item[i]), div(class = "micro-meta", paste0(d$`Item ID`[i], if (nzchar(d$Location[i])) paste0(" \u00b7 ", d$Location[i]) else "")),
          div(class = "micro-row", span(class = "micro-qty", paste0("Book: ", stock_fmt(d$Stock[i]))), span(class = "micro-why", d$Reason[i])),
          if (micro_can()) div(class = "micro-actions",
            tags$button(type = "button", class = "btn btn-sm btn-primary-soft", onclick = send("mc_ok", i), "\u2713 Book matches shelf"),
            tags$input(type = "number", min = 0, step = "any", id = session$ns(inp), class = "micro-input", placeholder = "counted"),
            tags$button(type = "button", class = "btn btn-sm btn-light", onclick = send("mc_fix", i, sprintf(",qty:document.getElementById('%s').value", session$ns(inp))), "Correct"),
            tags$button(type = "button", class = "btn btn-sm btn-light", title = "Old sample of unclear origin: grey it out and stop asking", onclick = send("mc_legacy", i), "Legacy")))
      }))
    })
    micro_undo <- reactiveVal(NULL)
    # v1.5.0: no confirmation dialog; a 5 second toast offers Undo (restores the quantity / verified date cells that were touched).
    micro_act <- function(fn, msg, snap = NULL) tryCatch({
      if (!micro_can()) stop("You do not have permission to count.")
      micro_undo(snap); fn(); micro_tick(micro_tick() + 1L)
      showNotification(tagList(msg, if (!is.null(snap)) actionLink(session$ns("mc_undo"), "Undo", style = "margin-left:10px;font-weight:700")), type = "message", duration = 5, id = session$ns("mc_toast"))
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
    observeEvent(input$mc_undo, tryCatch({
      q <- micro_undo(); if (is.null(q)) stop("Nothing to undo."); if (as.numeric(difftime(Sys.time(), q$t, units = "secs")) > 12) stop("Too late to undo.")
      inventory_verify_restore(store, q$sheet, q$id, q); micro_undo(NULL); safe_append_audit_log(store, "Micro-count undone", q$sheet, q$id)
      removeNotification(session$ns("mc_toast")); micro_tick(micro_tick() + 1L); showNotification("Undone.", type = "message", duration = 3)
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$mc_ok, { x <- input$mc_ok; snap <- tryCatch(inventory_verify_snapshot(store, x$sheet, x$id), error = function(e) NULL); micro_act(function() { inventory_count_confirm(store, x$sheet, x$id, NULL, stock_user(store)); safe_append_audit_log(store, "Micro-count OK", x$sheet, x$id) }, "\u2713 Verified.", snap) })
    observeEvent(input$mc_fix, { x <- input$mc_fix; snap <- tryCatch(inventory_verify_snapshot(store, x$sheet, x$id), error = function(e) NULL); micro_act(function() { r <- inventory_count_confirm(store, x$sheet, x$id, x$qty, stock_user(store), "micro-count correction"); safe_append_audit_log(store, "Micro-count correction", x$sheet, x$id, field = "Stock Quantity", old_value = stock_fmt(r$old), new_value = stock_fmt(r$new)) }, "Quantity corrected and verified.", snap) })
    observeEvent(input$mc_legacy, { x <- input$mc_legacy; micro_act(function() { inventory_set_legacy(store, x$sheet, x$id, TRUE); safe_append_audit_log(store, "Marked Legacy / Unverified", x$sheet, x$id) }, "Marked Legacy / Unverified. It will not be asked again.") })

    output$category_selector <- renderUI({
      req(store$page_ready("physical_count"))
      active <- active_asset_definitions(store, definitions, physical_count_only = TRUE)
      if (!length(active)) return(div(class = "count-warning", "No categories are enabled for physical counting."))
      choices <- setNames(names(active), vapply(active, `[[`, character(1), "title"))
      selected <- input$category
      if (is.null(selected) || !selected %in% names(active)) selected <- default_asset_key(store, definitions, TRUE)
      selectInput(session$ns("category"), "Inventory category", choices = choices, selected = selected)
    })

    category_df <- reactive({
      req(store$page_ready("physical_count"))
      active <- active_asset_definitions(store, definitions, physical_count_only = TRUE)
      req(input$category %in% names(active))
      definition <- active[[input$category]]
      df <- get_sheet(store, definition$sheet)
      if (!is.null(definition$row_filter)) df <- definition$row_filter(df)
      df
    })

    output$category_note <- renderUI({
      df <- category_df()
      key <- count_key_col(df)
      stock <- count_stock_col(df)
      if (is.null(stock)) {
        div(class = "count-warning", "This category has no recognized stock field. The template can be used for notes, but quantities cannot be applied automatically.")
      } else {
        div(class = "count-ready", paste(nrow(df), "records · Match field:", key %||% "Row number", "· Update field:", stock))
      }
    })

    output$download_template <- downloadHandler(
      filename = function() paste0("Physical_Count_", input$category, "_", Sys.Date(), ".xlsx"),
      content = function(file) {
        req(policy_allows(store, "inventory.count"))
        df <- strip_internal_columns(category_df())
        stock <- count_stock_col(df)
        df$`Current Quantity` <- if (!is.null(stock)) as.character(df[[stock]]) else ""
        df$`Counted Quantity` <- ""
        df$`Count Notes` <- ""
        wb <- openxlsx::createWorkbook()
        openxlsx::addWorksheet(wb, "Physical Count")
        openxlsx::writeDataTable(wb, "Physical Count", df, tableStyle = "TableStyleMedium2")
        openxlsx::freezePane(wb, "Physical Count", firstRow = TRUE)
        openxlsx::setColWidths(wb, "Physical Count", cols = seq_len(ncol(df)), widths = "auto")
        openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
      }
    )

    output$download_blank <- downloadHandler(
      filename = function() paste0("Blank_Inventory_Template_", input$category, ".xlsx"),
      content = function(file) {
        req(policy_allows(store, "inventory.count"))
        df <- strip_internal_columns(category_df())
        blank <- df[0, , drop = FALSE]
        blank$`Counted Quantity` <- character()
        blank$`Count Notes` <- character()
        wb <- openxlsx::createWorkbook()
        openxlsx::addWorksheet(wb, "Inventory Template")
        openxlsx::writeData(
          wb, "Inventory Template", blank,
          headerStyle = openxlsx::createStyle(
            fgFill = "#3157D5", fontColour = "#FFFFFF",
            textDecoration = "bold", halign = "center"
          )
        )
        openxlsx::freezePane(wb, "Inventory Template", firstRow = TRUE)
        openxlsx::setColWidths(wb, "Inventory Template", cols = seq_len(ncol(blank)), widths = "auto")
        openxlsx::addStyle(
          wb, "Inventory Template",
          openxlsx::createStyle(fgFill = "#F5F7FB", border = "Bottom", borderColour = "#DDE3EC"),
          rows = 2:26, cols = seq_len(ncol(blank)), gridExpand = TRUE, stack = TRUE
        )
        openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
      }
    )

    observeEvent(input$upload, {
      validated(NULL)
      shinyjs_toggle <- function(enabled) {
        session$sendCustomMessage("toggle-count-apply", list(id = session$ns("apply"), enabled = enabled))
      }
      tryCatch({
        incoming <- normalize_sheet(readxl::read_excel(input$upload$datapath, sheet = 1, col_types = "text"))
        names(incoming) <- make.unique(count_match_text(names(incoming)), sep = "_")
        active <- active_asset_definitions(store, definitions, physical_count_only = TRUE)
        upload_category <- count_category_from_filename(input$upload$name, active)
        updateSelectInput(session, "category", selected = upload_category)
        definition <- active[[upload_category]]
        current <- get_sheet(store, definition$sheet)
        if (!is.null(definition$row_filter)) current <- definition$row_filter(current)
        req_cols <- c("Counted Quantity", "Count Notes")
        if (!all(req_cols %in% names(incoming))) stop(paste(
          "The count sheet is missing required columns:",
          paste(setdiff(req_cols, names(incoming)), collapse = ", "),
          ". Download a new Count Sheet for this category."
        ))
        stock <- count_stock_col(current)
        if (is.null(stock)) stop("The selected category has no supported stock field.")
        key <- count_key_col(current)
        proposed <- trimws(as.character(incoming$`Counted Quantity`))
        keep <- nzchar(proposed) & !is.na(proposed)
        incoming <- incoming[keep, , drop = FALSE]
        if (!nrow(incoming)) stop("No counted quantities were entered.")

        if (is.null(key) || !key %in% names(incoming)) stop(
          "The count sheet has no matching ID column for its filename category. Download a new Count Sheet for this category."
        )
        incoming_ids <- count_match_text(incoming[[key]])
        current_ids <- count_match_text(current[[key]])
        if (anyNA(incoming_ids) || any(!nzchar(incoming_ids)) || anyDuplicated(incoming_ids)) stop(
          "Counted rows must have unique, nonempty Item IDs. Check the count sheet before uploading."
        )
        if (anyDuplicated(current_ids)) stop("Current inventory contains duplicate Item IDs; physical counts cannot be applied safely.")
        idx <- match(incoming_ids, current_ids)
        if (all(is.na(idx))) stop(paste0(
          "None of the ", nrow(incoming), " counted Item IDs match the current ",
          upload_category, " inventory. Check the file and the server inventory data. No changes were made."
        ))
        preview <- data.frame(
          Match = incoming[[key]],
          `Current Quantity` = ifelse(is.na(idx), NA, as.character(current[[stock]][idx])),
          `Counted Quantity` = incoming$`Counted Quantity`,
          `Count Notes` = incoming$`Count Notes`,
          Status = ifelse(is.na(idx), "Not matched", "Ready"),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        validated(list(preview = preview, indices = idx, stock = stock, key = key, category = upload_category))
        shinyjs_toggle(any(!is.na(idx)))
      }, error = function(e) {
        shinyjs_toggle(FALSE)
        showNotification(conditionMessage(e), type = "error", duration = 8)
      })
    })

    output$validation_status <- renderUI({
      x <- validated()
      if (is.null(x)) return(div(class = "count-muted", "No completed count sheet loaded."))
      ready <- sum(!is.na(x$indices))
      missed <- sum(is.na(x$indices))
      div(class = if (missed) "count-warning" else "count-ready",
          paste("Category:", definitions[[x$category]]$title, "·", ready, "rows ready ·", missed, "unmatched"))
    })

    output$preview <- renderDT({
      x <- validated()
      df <- if (is.null(x)) data.frame() else x$preview
      display <- format_display_dates(df)
      datatable(display, rownames = FALSE,
                options = compact_dt_options(15, scrollX = ncol(display) > 6, columns = names(display)),
                class = "stripe hover")
    }, server = FALSE)

    observeEvent(input$apply, {
      if (!policy_allows(store, "inventory.count")) return(showNotification("You do not have permission to apply physical counts.", type = "error"))
      x <- validated()
      req(!is.null(x), identical(x$category, input$category), any(!is.na(x$indices)))
      showModal(modalDialog(
        title = "Apply physical count",
        p(paste("Update", sum(!is.na(x$indices)), "inventory records? If this is the first change to this category today, the previous file is backed up first.")),
        footer = tagList(modalButton("Cancel"), actionButton(session$ns("confirm_apply"), "Apply Counts", class = "btn-primary"))
      ))
    })

    observeEvent(input$confirm_apply, {
      x <- validated(); req(!is.null(x), identical(x$category, input$category))
      definition <- definitions[[x$category]]
      full <- get_sheet(store, definition$sheet)
      visible <- get_sheet(store, definition$sheet)
      if (!is.null(definition$row_filter)) visible <- definition$row_filter(visible)
      ready <- which(!is.na(x$indices))
      if (!length(ready) || !identical(
        count_match_text(visible[[x$key]][x$indices[ready]]),
        count_match_text(x$preview$Match[ready])
      )) {
        removeModal()
        validated(NULL)
        return(showNotification("Inventory changed since validation. Upload the count sheet again before applying.", type = "error"))
      }
      visible_ids <- visible$.row_id[x$indices[ready]]
      full_idx <- match(visible_ids, full$.row_id)
      if (anyNA(full_idx)) {
        removeModal()
        validated(NULL)
        return(showNotification("Inventory changed since validation. Upload the count sheet again before applying.", type = "error"))
      }
      old_stock <- as.character(full[[x$stock]][full_idx])
      count_item_ids <- as.character(full[["Item ID"]][full_idx] %||% full[[x$key]][full_idx])
      full[[x$stock]][full_idx] <- as.character(x$preview$`Counted Quantity`[ready])
      set_sheet(store, definition$sheet, full)
      ledger_note <- tryCatch({
        rows <- stock_count_rows(count_item_ids, old_stock, x$preview$`Counted Quantity`[ready],
                                 as.character(x$preview$`Count Notes`[ready]), definition$sheet, stock_user(store))
        if (length(rows)) stock_ledger_append(store, rows)
        length(rows)
      }, error = function(e) { showNotification(paste("Counts applied, but the consumption ledger failed:", conditionMessage(e)), type = "warning", duration = 12); 0L })
      validated(NULL)
      removeModal()
      showNotification(paste0("Physical count applied and the previous inventory file was backed up. ", ledger_note, " change(s) written to the stock ledger."), type = "message", duration = 8)
    })
  })
}
