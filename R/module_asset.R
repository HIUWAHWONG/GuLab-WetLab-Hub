asset_toolbar_ui <- function(id, can_manage = TRUE) {
    if (grepl("(^|-)asset_pc$", id)) 
        return(pc_directory_toolbar_ui(id, can_manage))
    ns <- NS(id)
    div(class = "asset-toolbar asset-find-toolbar", div(class = "asset-find-filter", style = "flex:2 1 320px;", tags$label("Search"), textInput(ns("search"), NULL, placeholder = if (grepl("(^|-)lab$", id)) "Equipment, asset tag, manufacturer, serial number or custodian" else "Name, ID or location", width = "100%")), div(class = "asset-find-filter", style = "display:none;", tags$label("Location"), selectInput(ns("location_filter"), NULL, choices = c(`All locations` = "__ALL__"), width = "100%")), div(class = "asset-find-filter", style = "display:none;", tags$label("Stock"), selectInput(ns("stock_filter"), NULL, choices = c(Any = "any", `In stock` = "in_stock", `Out of stock` = "out_of_stock"), selected = "any", width = "100%")), 
        div(class = "asset-find-attention", style = if (grepl("(^|-)lab$", id)) "display:none !important;" else NULL, tags$label("Status"), checkboxInput(ns("attention_only"), "Attention only", FALSE)))
}

asset_module_ui <- function(id, definition, can_manage = TRUE, show_toolbar = TRUE, can_add = can_manage) {
    if (identical(definition$sheet, "INV_PC")) 
        return(pc_directory_ui(id, definition, can_manage, show_toolbar, can_add))
    ns <- NS(id)
    div(class = "gulab-asset-workspace", page_header(definition$title, definition$subtitle, div(class = "operational-actions", if (isTRUE(can_add)) 
        actionButton(ns("add"), "Add", class = "btn-primary-soft"), if (isTRUE(can_manage)) 
        actionButton(ns("edit"), "Edit", class = "btn-light", title = "Edit the selected record"), if (isTRUE(can_manage)) 
        actionButton(ns("details"), "Details", class = "btn-light", title = "Details, duplicate or archive the selected record"), if (isTRUE(can_manage) && identical(definition$sheet, "INV_Equipment")) actionButton(ns("af_open"), "Alarm form", class = "btn-light", title = "Alarm system and the COH Alarmed Equipment Data sheet for the selected equipment"), downloadButton(ns("export_csv"), "Export CSV", class = "btn-secondary-soft"), tags$details(class = "inventory-columns", tags$summary("Columns"), div(class = "inventory-column-panel", uiOutput(ns("column_picker")))), actionButton(ns("clear_search"), "Reset", class = "btn-light"), actionButton(ns("refresh"), "Refresh", class = "btn-light"))), div(class = "asset-overview-strip", 
        uiOutput(ns("metrics")), uiOutput(ns("search_summary"))), if (isTRUE(show_toolbar)) 
        asset_toolbar_ui(id, can_manage), div(class = paste("full-table-panel", if (isTRUE(can_manage)) 
        "inline-edit-enabled"
    else ""), DTOutput(ns("table"))), uiOutput(ns("drawer")))
}

asset_module_server <- function(id, store, definition, active = function() TRUE) {
    if (identical(definition$sheet, "INV_PC")) 
        return(pc_directory_server(id, store, definition, active))
    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        edit_mode <- reactiveVal(NULL)
        selected_id <- reactiveVal(NULL)
        drawer_open <- reactiveVal(FALSE)
        table_refresh <- reactiveVal(0)
        search_query <- reactiveVal("")
        editor_base_signature <- reactiveVal(NULL)
        observe({
            req(isTRUE(active()))
            invalidateLater(15000, session)
            expected <- (store$signatures %||% list())[[definition$sheet]] %||% NA_character_
            if (is.na(expected)) 
                return()
            current <- module_file_signature(module_disk_path(store, definition$sheet))
            if (!is.na(current) && !identical(current, expected)) {
                reload_sheet_from_disk(store, definition$sheet)
                selected_id(NULL)
                drawer_open(FALSE)
                showNotification(paste(definition$title, "was updated by another session."), type = "message", duration = 4)
            }
        })
        observeEvent(input$search, {
            search_query(trimws(input$search %||% ""))
        }, ignoreNULL = FALSE)
        source_df <- reactive({
            req(isTRUE(active()))
            df <- get_sheet(store, definition$sheet)
            if (!is.null(definition$row_filter)) 
                df <- definition$row_filter(df)
            df
        })
        observe({
            req(!is.null(input$location_filter))
            df <- source_df()
            values <- inventory_location_filter_values(df)
            selected <- input$location_filter %||% "__ALL__"
            if (!selected %in% c("__ALL__", values)) 
                selected <- "__ALL__"
            updateSelectInput(session, "location_filter", choices = c(`All locations` = "__ALL__", setNames(values, values)), selected = selected)
        })
        filtered_df <- reactive({
            df <- source_df()
            if (nrow(df) == 0) 
                return(df)
            q <- search_query()
            if (nzchar(q)) 
                df <- df[inventory_search_mask(df, q), , drop = FALSE]
            location <- input$location_filter %||% "__ALL__"
            if (!identical(location, "__ALL__") && nrow(df)) {
                loc_col <- inventory_primary_location_column(df)
                if (!is.null(loc_col)) {
                  loc_values <- trimws(as.character(df[[loc_col]]))
                  df <- df[!is.na(loc_values) & tolower(loc_values) == tolower(location), , drop = FALSE]
                }
                else {
                  df <- df[0, , drop = FALSE]
                }
            }
            stock_mode <- input$stock_filter %||% "any"
            if (!identical(stock_mode, "any") && nrow(df)) {
                df <- df[inventory_stock_mask(df, stock_mode, definition$title), , drop = FALSE]
            }
            if (isTRUE(input$attention_only) && nrow(df)) {
                df <- df[attention_mask(df, definition$title), , drop = FALSE]
            }
            mode <- store$inventory_task %||% "all"
            if (nrow(df) && mode != "all") 
                df <- df[inventory_issue_mask(df, mode, definition$title, store$inventory_task_days %||% 90L), , drop = FALSE]
            df
        })
        picker_src <- function() { d <- source_df(); if (identical(definition$sheet, "INV_Equipment") && "Item ID" %in% names(d)) d[["Alarm"]] <- ""; d }
        output$column_picker <- renderUI({
            columns <- names(safe_display_df(prioritize_inventory_columns(picker_src()), Inf))
            mandatory <- intersect(c("Item ID", "Item Name", "Equipment Name", "Name", "Cell line", "Target Name"), columns)
            selected <- isolate(input$visible_columns)
            if (is.null(selected)) 
                selected <- inventory_core_columns(picker_src(), definition$title)
            tagList(p(class = "task-note", "Item identity stays visible. Extra fields remain in details and CSV exports."), checkboxGroupInput(ns("visible_columns"), NULL, choices = setdiff(columns, mandatory), selected = intersect(selected, setdiff(columns, mandatory))), div(class = "inventory-column-actions", actionButton(ns("columns_core"), "Core columns", class = "btn-light"), actionButton(ns("columns_all"), "Show all", class = "btn-light")))
        })
        observeEvent(input$columns_core, {
            columns <- names(source_df())
            updateCheckboxGroupInput(session, "visible_columns", selected = inventory_core_columns(picker_src(), definition$title))
        })
        observeEvent(input$columns_all, {
            columns <- setdiff(names(source_df()), ".row_id")
            updateCheckboxGroupInput(session, "visible_columns", selected = columns)
        })
        output$search_summary <- renderUI({
            all_df <- source_df()
            df <- filtered_df()
            stock_col <- inventory_stock_column(df)
            in_stock <- if (!is.null(stock_col) && nrow(df)) {
                sum(parse_number(df[[stock_col]]) > 0, na.rm = TRUE)
            }
            else 0
            locations <- inventory_location_filter_values(df)
            query <- search_query()
            parts <- c(paste0("Showing ", format(nrow(df), big.mark = ","), " of ", format(nrow(all_df), big.mark = ","), " records"), NULL, NULL)
            div(class = "inventory-search-summary", span(paste(parts, collapse = " · ")), if (nzchar(query)) 
                span(class = "inventory-search-query", paste0("Search: “", query, "”")))
        })
        observeEvent(input$clear_search, {
            search_query("")
            updateTextInput(session, "search", value = "")
            updateSelectInput(session, "location_filter", selected = "__ALL__")
            updateSelectInput(session, "stock_filter", selected = "any")
            updateCheckboxInput(session, "attention_only", value = FALSE)
            store$inventory_task <- "all"
            selected_id(NULL)
            drawer_open(FALSE)
        }, ignoreInit = TRUE)
        output$metrics <- renderUI({
            df <- source_df()
            att <- if (nrow(df)) 
                sum(attention_mask(df, definition$title))
            else 0
            loc <- find_col(df, c("^Location Code$", "^Storage Location$", "^Location$", "Freezer", "Box"))
            missing_loc <- if (is.null(loc) || nrow(df) == 0) 
                0
            else sum(is.na(df[[loc]]) | trimws(as.character(df[[loc]])) == "")
            div(class = "metric-grid metric-grid-3", metric_card("Total records", nrow(df), paste("Registered", definition$title), "blue"), metric_card("Attention", att, "Recorded stock, expiry, service or explicit alerts", "amber"), metric_card("Missing location", missing_loc, "Records needing storage assignment", "teal"))
        })
        output$coverage_note <- renderUI({
            df <- source_df()
            parts <- character()
            if (inventory_expiry_applies(definition$title)) 
                parts <- c(parts, paste0(sum(!is.na(inventory_expiry_dates(df))), " / ", nrow(df), " expiry dates recorded"))
            if (inventory_minimum_applies(definition$title)) 
                parts <- c(parts, paste0(sum(!inventory_issue_mask(df, "missing_minimum", definition$title)), " / ", nrow(df), " minimum stock levels recorded"))
            column <- inventory_stock_column(df)
            if (!is.null(column) && nrow(df)) {
                x <- parse_number(df[[column]])
                if (all(is.finite(x)) && all(x == 1)) 
                  parts <- c(parts, "All recorded quantities are 1; verify what one unit represents")
            }
            if (length(parts)) 
                div(class = "inventory-coverage-note", paste(parts, collapse = " · "))
        })
        output$table <- renderDT({
            table_refresh()
            df <- filtered_df()
            display <- safe_display_df(prioritize_inventory_columns(df), Inf)
            if (identical(definition$sheet, "INV_Equipment")) display <- af_add_column(display, df)
            unit_col <- inventory_unit_column(display)
            if (!is.null(unit_col)) 
                display[[unit_col]] <- inventory_unit_code(display[[unit_col]])
            oo_html <- tryCatch({ oo <- inv_on_order_info(get_sheet(store, "Requisitions"), df, definition$sheet); inv_on_order_pill(oo$qty, oo$eta, oo$detail) }, error = function(e) NULL)
            display <- inventory_decorate_display(display, definition$sheet, on_order = oo_html)
            can_edit <- policy_allows(store, "inventory.edit")
            locked <- c(inventory_inline_locked_columns(names(display)), inventory_unit_column(display), html_cols_phase3)
            editable <- FALSE
            if (isTRUE(can_edit)) {
                disabled <- match(locked, names(display), nomatch = 0L) - 1L
                disabled <- disabled[disabled >= 0L]
                editable <- list(target = "cell", disable = list(columns = disabled))
            }
            options <- compact_dt_options(pageLength = 15, columns = names(display))
            selected_columns <- input$visible_columns
            if (is.null(selected_columns)) 
                selected_columns <- inventory_core_columns(display, definition$title)
            selected_columns <- union(selected_columns, html_cols_phase3)
            options$columnDefs <- c(inventory_visibility_rules(names(display), selected_columns), options$columnDefs)
            if (inventory_is_cell_pdx_table(display)) options$columnDefs <- c(options$columnDefs, list(list(targets = match("Item Name", names(display)) - 1L, className = "inv-item-name"), list(targets = match(intersect(c("Freeze Passage", "PDX Passage"), names(display)), names(display)) - 1L, className = "inv-passage")))
            location_col <- inventory_primary_location_column(display)
            if (!is.null(location_col)) {
                codes <- unique(as.character(display[[location_col]]))
                tips <- inventory_location_tooltips(codes, get_sheet(store, "Locations"))
                tips_json <- as.character(jsonlite::toJSON(stats::setNames(unname(tips), codes), auto_unbox = TRUE))
                column_index <- match(location_col, names(display)) - 1L
                options$rowCallback <- htmlwidgets::JS(sprintf("(function() { var tips = %s; return function(row, data) { var cell = $(row).find('td').eq(%d); cell.attr('title', tips[data[%d]] || '').addClass('location-code-tooltip'); }; })()", tips_json, column_index, column_index))
            }
            datatable(display, rownames = FALSE, selection = "single", editable = editable, callback = htmlwidgets::JS(paste0(as.character(inventory_unit_callback(df, display, store, ns)), task_status_callback(display), gulab_choice_callback(display, df, store, ns), inventory_decorate_js(ns, match("Item ID", names(display)) - 1L))), escape = which(!names(display) %in% html_cols_phase3), options = options, class = "stripe hover")
        }, server = TRUE)
        # ---- Phase 3: one-click -1 with 5 s undo, View in Layout, Print label --------------------------------------------
        quick_last <- reactiveVal(NULL)
        open_label <- label_dialog_server(input, output, session, store)
        observeEvent(input$quick_take, {
            tryCatch({
                if (!(policy_allows(store, "inventory.view") || policy_allows(store, "inventory.edit"))) stop("You do not have access to inventory.")
                id <- as.character(input$quick_take$id %||% ""); if (!nzchar(id)) stop("Item not found.")
                if (definition$sheet %in% cell_line_sheets) stop("Cell lines and PDXs are counted from the tank layout. Use View in Layout and Take out.")
                res <- inventory_quick_take(store, definition$sheet, id, stock_user(store))
                quick_last(list(id = id, usage = res$usage_id, sheet = definition$sheet, t = Sys.time()))
                safe_append_audit_log(store, "Quick take out", definition$sheet, id, field = "Stock Quantity", old_value = stock_fmt(res$old), new_value = stock_fmt(res$new), details = "Quick -1")
                table_refresh(table_refresh() + 1L)
                gulab_toast(session, "Stock updated \u00b7 Today"); showNotification(tagList(paste0("Took 1 out. ", stock_fmt(res$new), " left. \u2713 Verified. "), actionLink(ns("quick_undo"), "Undo", style = "font-weight:700")), id = ns("quick_toast"), duration = 5, type = "message")
            }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 7))
        })
        observeEvent(input$view_layout_d, { rec <- selected_record(); req(!is.null(rec), nrow(rec) == 1L); drawer_open(FALSE); f <- tryCatch(ln2_first_slot_of(as.character(rec[["Item ID"]][1])), error = function(e) NULL)
            if (is.null(f)) return(showNotification("No vials of this item are on a tank layout yet.", type = "warning")); store$layout_focus <- c(f, list(t = as.numeric(Sys.time()), item_id = as.character(rec[["Item ID"]][1]))) })
        observeEvent(input$quick_add, {
            tryCatch({
                if (!policy_allows(store, "inventory.edit")) stop("You do not have permission to change stock.")
                id <- as.character(input$quick_add$id %||% ""); if (!nzchar(id)) stop("Item not found.")
                if (definition$sheet %in% cell_line_sheets) stop("Cell lines and PDXs are counted from the tank layout. Use View in Layout and Put in.")
                res <- inventory_quick_add(store, definition$sheet, id, stock_user(store))
                safe_append_audit_log(store, "Quick add", definition$sheet, id, field = "Stock Quantity", old_value = stock_fmt(res$old), new_value = stock_fmt(res$new), details = "Quick +1")
                table_refresh(table_refresh() + 1L)
                gulab_toast(session, paste0("Stock updated \u00b7 ", stock_fmt(res$new), " \u00b7 Today"))
            }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 7))
        })
        observeEvent(input$quick_undo, {
            tryCatch({
                q <- quick_last(); if (is.null(q) || as.numeric(difftime(Sys.time(), q$t, units = "secs")) > 8) stop("Too late to undo.")
                inventory_quick_undo(store, q$sheet, q$id, q$usage, stock_user(store)); quick_last(NULL)
                safe_append_audit_log(store, "Quick take out undone", q$sheet, q$id)
                removeNotification(ns("quick_toast")); table_refresh(table_refresh() + 1L); showNotification("Undone.", type = "message", duration = 3)
            }, error = function(e) showNotification(conditionMessage(e), type = "error"))
        })
        observeEvent(input$view_layout, {
            id <- as.character(input$view_layout$id %||% ""); f <- tryCatch(ln2_first_slot_of(id), error = function(e) NULL)
            if (is.null(f)) return(showNotification("No vials of this item are on a tank layout yet.", type = "warning"))
            store$layout_focus <- c(f, list(t = as.numeric(Sys.time()), item_id = id))
        })
        print_label_for <- function(rec) {
            nm <- find_col(rec, c("^Item Name$", "^Name$")); pass <- find_col(rec, c("^Freeze Passage$", "^PDX Passage$", "^Working Dilution$", "^Dilution$"))
            dt <- find_col(rec, c("^Freeze Date$", "^Received Date$", "^Date of Purchase$")); loc <- inventory_primary_location_column(rec)
            own <- find_col(rec, c("^Owner$", "^Frozen By$", "^Ordered By$"))
            pos <- paste(c(if (!is.null(loc)) as.character(rec[[loc]][1]), if ("Location Detail" %in% names(rec)) as.character(rec[["Location Detail"]][1])), collapse = " ")
            label_lines(if (!is.null(nm)) rec[[nm]][1] else rec[["Item ID"]][1], if (!is.null(pass)) rec[[pass]][1] else "", if (!is.null(dt)) rec[[dt]][1] else "", gsub("\\s+", " ", trimws(sub("LN2-TANK-", "T", pos))), if (!is.null(own)) rec[[own]][1] else "")
        }
        observeEvent(input$print_label, {
            rec <- selected_record(); if (is.null(rec) || !nrow(rec)) return(showNotification("Select a record first.", type = "warning"))
            open_label(list(print_label_for(rec)), preset = "vial")
        })
        observeEvent(input$table_rows_selected, {
            idx <- input$table_rows_selected
            df <- filtered_df()
            if (length(idx) && idx <= nrow(df)) {
                selected_id(df$.row_id[idx])
                if (!policy_allows(store, "inventory.edit")) 
                  drawer_open(TRUE)
            }
        })
        observeEvent(input$details, {
            if (is.null(selected_id())) 
                return(showNotification("Select a record first.", type = "warning"))
            drawer_open(TRUE)
        })
        observeEvent(input$choice_change, {
            if (!policy_allows(store, "inventory.edit")) 
                return(showNotification("You have view-only inventory access.", type = "error"))
            event <- input$choice_change
            tryCatch({
                assert_module_current(store, definition$sheet)
                full_df <- get_sheet(store, definition$sheet)
                id_col <- find_col(full_df, c("^Item ID$"))
                column <- as.character(event$column %||% "")
                if (is.null(id_col) || !column %in% names(full_df) || column %in% inventory_inline_locked_columns(column)) 
                  stop("Refresh the table before editing this field.")
                allowed <- field_choices_for_columns(store, column, include_location_codes = TRUE)[[column]]
                index <- which(as.character(full_df[[id_col]]) == as.character(event$record_id))
                if (length(index) != 1L) 
                  stop("This record is no longer available. Refresh the table.")
                old <- as.character(full_df[[column]][index])
                if (is.na(old)) 
                  old <- ""
                if (!identical(old, as.character(event$old %||% ""))) 
                  stop(column, " changed after this table loaded. Refresh before saving.")
                value <- trimws(as.character(event$value %||% ""))
                if (!nzchar(value) || !is.null(allowed) && value %in% unname(allowed)) {
                  value <- normalize_inline_inventory_value(store, column, value, old)
                } else stop("Choose a value from the list.")
                if (!identical(value, old)) {
                  full_df[[column]][index] <- value
                  set_sheet(store, definition$sheet, full_df)
                  safe_append_audit_log(store, "Inline dropdown", definition$sheet, as.character(event$record_id), column, old, value)
                  saved_notice(paste0("Saved ✓  ", column))
                }
                table_refresh(table_refresh() + 1L)
            }, error = function(e) {
                table_refresh(table_refresh() + 1L)
                showNotification(conditionMessage(e), type = "error", duration = 8)
            })
        })
        observeEvent(input$unit_change, {
            if (!policy_allows(store, "inventory.edit")) 
                return(showNotification("You have view-only inventory access.", type = "error"))
            event <- input$unit_change
            tryCatch({
                assert_module_current(store, definition$sheet)
                full_df <- get_sheet(store, definition$sheet)
                id_col <- find_col(full_df, c("^Item ID$"))
                column <- as.character(event$column %||% "")
                if (is.null(id_col) || !inventory_is_unit_column(column) || !column %in% names(full_df)) 
                  stop("Refresh the inventory table before editing this Unit.")
                index <- which(as.character(full_df[[id_col]]) == as.character(event$record_id))
                if (length(index) != 1L) 
                  stop("This record is no longer available. Refresh the table.")
                old <- as.character(full_df[[column]][index])
                if (is.na(old)) 
                  old <- ""
                if (!identical(old, as.character(event$old %||% ""))) 
                  stop("Unit changed after this table loaded. Refresh before saving.")
                value <- inventory_unit_normalize(store, event$value, old)
                if (!identical(value, old)) {
                  full_df[[column]][index] <- value
                  set_sheet(store, definition$sheet, full_df)
                  safe_append_audit_log(store, "Inline Unit dropdown", definition$sheet, as.character(event$record_id), column, old, value)
                  saved_notice("Unit saved.")
                }
                table_refresh(table_refresh() + 1L)
            }, error = function(e) {
                table_refresh(table_refresh() + 1L)
                showNotification(conditionMessage(e), type = "error", duration = 8)
            })
        })
        observeEvent(input$table_cell_edit, {
            if (!policy_allows(store, "inventory.edit")) {
                table_refresh(table_refresh() + 1)
                return(showNotification("You have view-only inventory access.", type = "error"))
            }
            info <- input$table_cell_edit
            view_df <- filtered_df()
            display <- safe_display_df(prioritize_inventory_columns(view_df), Inf)
            if (identical(definition$sheet, "INV_Equipment")) display <- af_add_column(display, view_df)
            row_index <- suppressWarnings(as.integer(info$row))
            column_index <- suppressWarnings(as.integer(info$col)) + 1L
            if (is.na(row_index) || is.na(column_index) || row_index < 1L || row_index > nrow(view_df) || column_index < 1L || column_index > ncol(display)) {
                table_refresh(table_refresh() + 1)
                return(showNotification("Could not identify the edited cell. Please try again.", type = "error"))
            }
            column <- names(display)[column_index]
            if (identical(column, "Alarm")) {
                table_refresh(table_refresh() + 1)
                return(showNotification("Use the Alarm form button to change the alarm system.", type = "message"))
            }
            if (column %in% inventory_inline_locked_columns(names(display))) {
                table_refresh(table_refresh() + 1)
                return(showNotification(paste(column, "is locked for inline editing."), type = "warning"))
            }
            row_id <- view_df$.row_id[row_index]
            full_df <- get_sheet(store, definition$sheet)
            full_index <- which(full_df$.row_id == row_id)
            if (length(full_index) != 1L || !column %in% names(full_df)) {
                table_refresh(table_refresh() + 1)
                return(showNotification("The record changed. Click Refresh and try again.", type = "warning"))
            }
            old_value <- as.character(full_df[[column]][full_index] %||% "")
            tryCatch({
                new_value <- normalize_inline_inventory_value(store, column, info$value, old_value)
                if (identical(definition$sheet, "INV_PC") && identical(column, "PC Type") && !new_value %in% c("Laptop", "Desktop")) 
                  stop("Choose Laptop or Desktop for PC Type.")
                if (identical(definition$sheet, "INV_PC") && column %in% c("Asset Tag", "Asset Number")) {
                  candidate <- full_df[full_index, , drop = FALSE]
                  candidate[[column]] <- new_value
                  pc_validate_record(candidate, full_df, row_id)
                }
                if (identical(trimws(old_value), trimws(new_value))) {
                  table_refresh(table_refresh() + 1)
                  return(invisible(NULL))
                }
                record_id <- inventory_record_id(full_df, full_index)
                full_df[[column]][full_index] <- new_value
                set_sheet(store, definition$sheet, full_df)
                safe_append_audit_log(store, "Inline Edit", definition$sheet, record_id, column, old_value, new_value, paste("Edited from", definition$title, "table"))
                selected_id(row_id)
                table_refresh(table_refresh() + 1)
                saved_notice(paste0("Saved ✓  ", column))
            }, error = function(e) {
                table_refresh(table_refresh() + 1)
                showNotification(conditionMessage(e), type = "error", duration = 8)
            })
        })
        observeEvent(input$refresh, {
            tryCatch({
                reload_sheet_from_disk(store, definition$sheet)
                reload_sheet_from_disk(store, "ID_Counters")
                reload_sheet_from_disk(store, "Locations")
                reload_sheet_from_disk(store, "ControlTable")
                selected_id(NULL)
                drawer_open(FALSE)
                table_refresh(table_refresh() + 1)
                showNotification("Refreshed from the current Excel file.", type = "message", duration = 2)
            }, error = function(e) {
                showNotification(conditionMessage(e), type = "error", duration = 8)
            })
        })
        af_srv <- NULL
        if (identical(definition$sheet, "INV_Equipment")) af_srv <- af_equipment_server(input, output, session, store, function() selected_record(), function() table_refresh(table_refresh() + 1))
        selected_record <- reactive({
            id_value <- selected_id()
            df <- source_df()
            if (is.null(id_value) || nrow(df) == 0) 
                return(NULL)
            df[df$.row_id == id_value, , drop = FALSE]
        })
        output$drawer <- renderUI({
            if (!isTRUE(drawer_open()) || is.null(selected_record())) 
                return(NULL)
            div(class = "drawer-backdrop", div(class = "record-drawer", div(class = "drawer-header", div(span(class = "drawer-eyebrow", definition$title), h2("Record Details")), actionButton(ns("close_drawer"), "×", class = "drawer-close", title = "Close")), if (policy_allows(store, "inventory.edit")) 
                div(class = "drawer-actions", actionButton(ns("edit"), "Edit", class = "btn-primary-soft"), if (inventory_can_add(store)) actionButton(ns("duplicate"), "Duplicate", class = "btn-secondary-soft"), if (identical(definition$sheet, "INV_Equipment")) actionButton(ns("af_open_d"), "Alarm form", class = "btn-secondary-soft"), actionButton(ns("archive"), "Archive / Delete", class = "btn-danger-soft")), div(class = "drawer-body", div(class = "drawer-tools", actionButton(ns("print_label"), "\U0001F5A8\uFE0F Print Label", class = "btn-light"), if (definition$sheet %in% cell_line_sheets) actionButton(ns("view_layout_d"), "\U0001F4CD View in Layout", class = "btn-light"), tags$a(class = "btn btn-light xook-link", href = "https://xook.uk", target = "_blank", rel = "noopener noreferrer", title = "Open the xook.uk lab calculators", "\u29C9 Calculators")), if (identical(definition$sheet, "INV_Equipment")) { k <- af_find_key(selected_record()); z <- af_all()[[k]]; div(class = "af-drawer-line", span(class = "af-k", "Alarm system"), if (!is.null(z) && !isFALSE(z$alarmed)) span(class = "af-v", paste("Yes -", af_status(af_get(k)))) else span(class = "af-v is-none", "No")) }, if (identical(definition$sheet, cell_line_sheet)) cell_line_stock_ui(selected_record()), record_detail_ui(prioritize_inventory_columns(selected_record()), paste(definition$title, "details")))))
        })
        observeEvent(input$close_drawer, drawer_open(FALSE))
        show_editor <- function(mode = c("add", "edit", "duplicate")) {
            if (!policy_allows(store, "inventory.edit")) 
                return(showNotification("You have view-only inventory access.", type = "error"))
            mode <- match.arg(mode)
            if (mode %in% c("add", "duplicate") && !inventory_can_add(store)) 
                return(showNotification(inventory_add_denied_msg, type = "error", duration = 8))
            current <- selected_record()
            if (mode %in% c("edit", "duplicate") && (is.null(current) || nrow(current) == 0)) {
                showNotification("Select a record first.", type = "warning")
                return()
            }
            edit_mode(mode)
            editor_base_signature((store$signatures %||% list())[[definition$sheet]])
            showModal(modalDialog(title = switch(mode, add = paste("Add", definition$title), edit = "Edit record", duplicate = "Duplicate record"), size = "l", easyClose = FALSE, shiny::tagList(if (identical(definition$sheet, "INV_PC") && identical(mode, "add")) 
                pc_bulk_button(ns("pc_bulk_from_add")), uiOutput(ns("editor_form"))), footer = tagList(modalButton("Cancel"), actionButton(ns("save_record"), "Save", class = "btn-primary"))))
        }
        observeEvent(input$add, show_editor("add"))
        observeEvent(input$edit, show_editor("edit"))
        observeEvent(input$duplicate, show_editor("duplicate"))
        output$editor_form <- renderUI({
            req(isTRUE(active()), !is.null(edit_mode()))
            df <- prioritize_inventory_columns(get_sheet(store, definition$sheet))
            current <- selected_record()
            values <- if (edit_mode() == "add") 
                NULL
            else prioritize_inventory_columns(current)
            if (identical(definition$sheet, "INV_PC") && edit_mode() == "add") {
                values <- df[rep(NA_integer_, 1), , drop = FALSE]
                values[] <- ""
                values$Unit <- "EA"
                values[["Stock Quantity"]] <- ""
                values[["PC Status"]] <- "Requested"
            }
            if (inventory_is_cell_pdx_table(df) && edit_mode() == "add" && "Unit" %in% names(df) && "VI" %in% inventory_unit_form_choices(control_list_values(store, "UOM"))) {
                values <- df[rep(NA_integer_, 1), , drop = FALSE]
                values[] <- ""
                values$Unit <- "VI"
            }
            if (identical(definition$sheet, "INV_PC")) 
                return(pc_form_ui(ns, df, values, store))
            row_form_ui(ns, df[, setdiff(names(df), c("Category", if (identical(definition$sheet, "INV_Equipment")) c("Stock Quantity", "Unit", "Expiration Date", "Received Date") else character())), drop = FALSE], values, locked_columns = "Item ID", locked_last = inventory_is_cell_pdx_table(df), core_count = 6L, select_choices = phase3_form_choices(field_choices_for_columns(store, names(df), include_location_codes = TRUE)))
        })
        observeEvent(input$save_record, {
            if (!policy_allows(store, "inventory.edit")) 
                return(showNotification("You do not have permission to change inventory.", type = "error"))
            if (edit_mode() %in% c("add", "duplicate") && !inventory_can_add(store)) 
                return(showNotification(inventory_add_denied_msg, type = "error", duration = 8))
            if (!identical(editor_base_signature(), (store$signatures %||% list())[[definition$sheet]])) {
                return(showNotification("This category changed while the form was open. Close the form and reopen the record before saving.", type = "error", duration = 8))
            }
            full_df <- get_sheet(store, definition$sheet)
            template <- prioritize_inventory_columns(full_df)
            if (identical(definition$sheet, "INV_Equipment")) template <- template[, setdiff(names(template), c("Stock Quantity", "Unit", "Expiration Date", "Received Date")), drop = FALSE]
            new_row <- collect_row_form(input, template, locked_columns = "Item ID")
            if (identical(definition$sheet, "INV_Equipment") && !identical(edit_mode(), "edit")) { new_row[["Stock Quantity"]] <- "1"; new_row[["Unit"]] <- "EA" }
            for (unit_column in names(new_row)[vapply(names(new_row), inventory_is_unit_column, logical(1))]) {
                old_unit <- if (edit_mode() == "edit" && !is.null(selected_record())) 
                  as.character(selected_record()[[unit_column]][1] %||% "")
                else ""
                new_row[[unit_column]] <- inventory_unit_normalize(store, new_row[[unit_column]][1], old_unit)
            }
            if ("Ordered By" %in% names(new_row)) 
                new_row[["Ordered By"]] <- inventory_user_names(new_row[["Ordered By"]], get_sheet(store, "User_Access"))
            if (!is.null(definition$xenograft_default)) {
                xen_col <- find_col(full_df, c("Xenograft"))
                if (!is.null(xen_col) && edit_mode() %in% c("add", "duplicate")) 
                  new_row[[xen_col]] <- definition$xenograft_default
            }
            if ("Category" %in% names(full_df) && edit_mode() %in% c("add", "duplicate")) new_row[["Category"]] <- definition$title
            location_col <- find_col(full_df, c("^Location Code$"))
            if (!is.null(location_col) && location_col %in% names(new_row)) {
                location_code <- trimws(as.character(new_row[[location_col]][1] %||% ""))
                old_location <- if (identical(edit_mode(), "edit") && !is.null(selected_record())) 
                  trimws(as.character(selected_record()[[location_col]][1] %||% ""))
                else ""
                if (nzchar(location_code) && !identical(location_code, old_location)) {
                  allowed_locations <- location_choice_values(store)
                  if (!is_valid_location_code(location_code) || (length(allowed_locations) && !location_code %in% allowed_locations)) 
                    return(showNotification("Choose a location from Settings > Locations, or keep this record's existing location.", type = "error"))
                }
            }
            mode <- edit_mode()
            old_row <- NULL
            if (identical(definition$sheet, "INV_PC")) {
                issue <- tryCatch({
                  pc_validate_record(new_row, full_df, if (mode == "edit") 
                    selected_id()
                  else NULL)
                  NULL
                }, error = function(e) conditionMessage(e))
                if (!is.null(issue)) 
                  return(showNotification(issue, type = "error"))
                if (!nzchar(trimws(as.character(new_row[["Item Name"]][1])))) 
                  new_row[["Item Name"]] <- paste(as.character(new_row[["PC Type"]][1]), as.character(new_row[[pc_asset_column(new_row)]][1]))
            }
            record_id <- ""
            if (mode == "edit") {
                rid <- selected_id()
                idx <- which(full_df$.row_id == rid)
                if (length(idx) == 1) {
                  old_row <- full_df[idx, , drop = FALSE]
                  record_id <- inventory_record_id(full_df, idx)
                  for (nm in names(new_row)) full_df[idx, nm] <- new_row[[nm]][1]
                }
            }
            else {
                id_col <- find_col(full_df, c("^Item ID$"))
                if (!is.null(id_col)) 
                  new_row[[id_col]] <- next_stable_id(store, definition$sheet)
                new_row$.row_id <- if (nrow(full_df)) 
                  max(full_df$.row_id, na.rm = TRUE) + 1
                else 1
                full_df <- bind_rows(full_df, new_row)
                selected_id(new_row$.row_id[1])
                record_id <- inventory_record_id(full_df, nrow(full_df))
            }
            tryCatch({
                set_sheet(store, definition$sheet, full_df)
                if (identical(mode, "edit") && !is.null(old_row)) {
                  for (nm in names(new_row)) {
                    old_value <- as.character(old_row[[nm]][1] %||% "")
                    new_value <- as.character(new_row[[nm]][1] %||% "")
                    if (!identical(trimws(old_value), trimws(new_value))) {
                      safe_append_audit_log(store, "Edit", definition$sheet, record_id, nm, old_value, new_value, "Edited in full record form")
                    }
                  }
                }
                else {
                  safe_append_audit_log(store, if (identical(mode, "duplicate")) 
                    "Duplicate"
                  else "Add", definition$sheet, record_id, details = paste("Record", if (identical(mode, "duplicate")) 
                    "duplicated"
                  else "added", "in", definition$title))
                }
                removeModal()
                table_refresh(table_refresh() + 1)
                saved_notice("Record saved ✓")
                if (identical(definition$sheet, "INV_Equipment") && identical(mode, "add") && !is.null(af_srv)) af_srv$open(new_row, "Alarm system?")
            }, error = function(e) {
                table_refresh(table_refresh() + 1)
                showNotification(conditionMessage(e), type = "error", duration = 8)
            })
        })
        observeEvent(input$archive, {
            if (!policy_allows(store, "inventory.edit")) 
                return(showNotification("You do not have permission to change inventory.", type = "error"))
            current <- selected_record()
            if (is.null(current) || nrow(current) == 0) {
                showNotification("Select a record first.", type = "warning")
                return()
            }
            showModal(modalDialog(title = "Archive or delete record", p("This removes the selected row from the active inventory file. The day's first change backup protects the previous file."), footer = tagList(modalButton("Cancel"), actionButton(ns("confirm_delete"), "Delete record", class = "btn-danger"))))
        })
        observeEvent(input$confirm_delete, {
            if (!policy_allows(store, "inventory.edit")) 
                return(showNotification("You do not have permission to change inventory.", type = "error"))
            full_df <- get_sheet(store, definition$sheet)
            rid <- selected_id()
            idx <- which(full_df$.row_id == rid)
            record_id <- if (length(idx) == 1L) 
                inventory_record_id(full_df, idx)
            else ""
            tryCatch({
                full_df <- full_df[full_df$.row_id != rid, , drop = FALSE]
                set_sheet(store, definition$sheet, full_df)
                safe_append_audit_log(store, "Delete", definition$sheet, record_id, details = paste("Deleted from", definition$title))
                selected_id(NULL)
                drawer_open(FALSE)
                removeModal()
                table_refresh(table_refresh() + 1)
                showNotification("Record deleted ✓", type = "message", duration = 2)
            }, error = function(e) {
                table_refresh(table_refresh() + 1)
                showNotification(conditionMessage(e), type = "error", duration = 8)
            })
        })
        output$export_csv <- downloadHandler(filename = function() paste0(gsub("[^A-Za-z0-9]+", "_", definition$title), "_", Sys.Date(), ".csv"), content = function(file) write.csv(strip_internal_columns(filtered_df()), file, row.names = FALSE, na = ""))
        pc_bulk_server(input, output, session, store, definition, refresh = function() table_refresh(table_refresh() + 1L))
    })
}
# GuLab UI toolkit 1.8.1 installed
# GuLab task views 1.9.0 installed
# gulab_find_layout_marker


# ---- Dropdown editing for list-controlled columns (added by gulab_choice_dropdowns) ----
# Double-click a cell in any column whose values come from a Settings list (status, category, location, supplier, user ...):
# managers and administrators get a dropdown instead of a free-text box. Everyone else is unchanged.
gulab_choice_callback <- function(display, source, store, ns) {
  if (!policy_allows(store, "inventory.edit")) return("")
  id_col <- find_col(display, c("^Item ID$")); if (is.null(id_col)) return("")
  skip <- c(inventory_inline_locked_columns(names(display)), inventory_unit_column(display))
  cols <- setdiff(names(display), skip)
  choices <- tryCatch(field_choices_for_columns(store, cols, include_location_codes = TRUE), error = function(e) list())
  cols <- intersect(cols, names(choices)); if (!length(cols)) return("")
  ids <- as.character(source[[id_col]])
  cfg <- lapply(cols, function(cn) {
    ch <- choices[[cn]]
    list(column = cn, index = match(cn, names(display)) - 1L,
         options = lapply(seq_along(ch), function(i) list(value = unname(ch)[i], label = names(ch)[i])),
         originals = stats::setNames(as.list(as.character(source[[cn]])), ids))
  })
  js_cfg <- as.character(jsonlite::toJSON(stats::setNames(cfg, as.character(vapply(cfg, function(z) z$index, 1L))), auto_unbox = TRUE, na = "null"))
  paste0("var choiceCfg=", js_cfg, ",choiceId=", match(id_col, names(display)) - 1L, ",choiceInput=", jsonlite::toJSON(ns("choice_change"), auto_unbox = TRUE), ";",
    "table.off('.gulabChoice');table.on('dblclick.gulabChoice','tbody td',function(e){var cell=table.cell(this),ix=cell.index();if(!ix)return;var c=choiceCfg[String(ix.column)];if(!c)return;",
    "e.stopImmediatePropagation();e.stopPropagation();var td=$(this);if(td.find('select').length)return;var r=table.row(ix.row).data(),id=String(r[choiceId]),old=c.originals[id];old=(old===null||old===undefined)?'':String(old);",
    "var oldHtml=td.html(),s=$('<select class=\"inventory-unit-picker\"></select>'),found=false;c.options.forEach(function(o){s.append($('<option>').val(o.value).text(o.label));if(o.value===old)found=true;});",
    "if(!found&&old)s.append($('<option>').val(old).text(old+' (current)'));td.empty().append(s);s.val(old);var done=false;function cancel(){if(!done){done=true;td.html(oldHtml);}}",
    "s.on('mousedown click dblclick',function(x){x.stopPropagation();});s.on('keydown',function(x){if(x.key==='Escape')cancel();});s.on('blur',cancel);",
    "s.on('change',function(){var v=s.val();done=true;td.html(oldHtml);if(v!==old)Shiny.setInputValue(choiceInput,{record_id:id,column:c.column,old:old,value:v,nonce:Date.now()},{priority:'event'});});",
    "s.trigger('focus');try{if(s[0].showPicker)s[0].showPicker();}catch(ignore){}});")
}

