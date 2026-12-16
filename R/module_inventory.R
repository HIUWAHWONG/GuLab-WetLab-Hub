inventory_module_ui <- function(id, definitions, store = NULL) {
    ns <- NS(id)
    div(class = "gulab-inventory-workspace", page_header("Items", "Search by name, or open Locations to browse by where things are stored"), div(class = "inventory-filter-grid", div(class = "inventory-category-filter", tags$label("Category"), uiOutput(ns("category_selector"))), selectInput(ns("issue"), "Task filter", inventory_issue_choices, selected = if (is.null(store)) 
        "all"
    else isolate(store$inventory_task %||% "all"), width = "100%"), uiOutput(ns("toolbar_ui")), div(class = "inventory-loc-wrap", actionButton("open_locations", "Locations", icon = icon("location-dot"), class = "btn-light inventory-loc-btn", title = "Browse by storage location. Pick a location to see everything stored in it."))), uiOutput(ns("task_summary")), div(id = "inventory-loading-note", class = "inventory-loading-note", role = "status", style = "display:none;"), uiOutput(ns("category_ui")))
}

inventory_module_server <- function(id, store, definitions) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        lapply(names(definitions), function(key) {
            asset_module_server(paste0("asset_", key), store, definitions[[key]], active = function() {
                store$page_ready("inventory") && identical(input$category %||% "__all__", key)
            })
        })
        observeEvent(input$issue, {
            value <- input$issue %||% "all"
            if (value %in% unname(inventory_issue_choices)) 
                store$inventory_task <- value
        }, ignoreInit = TRUE)
        observe({
            req(store$page_ready("inventory"), !is.null(input$issue))
            value <- store$inventory_task %||% "all"
            if (!identical(input$issue, value)) 
                updateSelectInput(session, "issue", selected = value)
        })
        output$task_summary <- renderUI({
            req(store$page_ready("inventory"))
            ensure_all_data_loaded(store)
            mode <- store$inventory_task %||% "all"
            if (mode == "all") 
                return(NULL)
            rows <- inventory_task_records(store$sheets, active_asset_definitions(store, definitions), mode, store$inventory_task_days %||% 90L)
            counts <- table(rows$Category)
            span(class = "inventory-task-summary", paste0(nrow(rows), " matching records across categories", if (length(counts)) 
                paste0(": ", paste(paste(names(counts), counts), collapse = " · "))
            else ""))
        })
        output$category_selector <- renderUI({
            req(store$page_ready("inventory"))
            active <- active_asset_definitions(store, definitions)
            if (!length(active)) 
                return(div(class = "count-warning", "No inventory categories are enabled."))
            choices <- c(`All categories` = "__all__", setNames(names(active), vapply(active, `[[`, character(1), "title")))
            selected <- isolate(input$category)
            if (is.null(selected) || !selected %in% choices) 
                selected <- "__all__"
            selectInput(ns("category"), NULL, choices = choices, selected = selected)
        })

        # ---- All categories (global search) ----
        all_query <- debounce(reactive(trimws(input$all_search %||% "")), 300)
        all_poll <- reactivePoll(8000, session, checkFunc = function() {
            defs <- active_asset_definitions(store, definitions)
            paste(vapply(unique(vapply(defs, `[[`, character(1), "sheet")), function(sh) as.character(module_file_signature(module_disk_path(store, sh))), character(1)), collapse = "|")
        }, valueFunc = function() {
            defs <- active_asset_definitions(store, definitions)
            for (sh in unique(vapply(defs, `[[`, character(1), "sheet"))) {
                expected <- (store$signatures %||% list())[[sh]] %||% NA_character_
                current <- module_file_signature(module_disk_path(store, sh))
                if (!is.na(expected) && !is.na(current) && !identical(current, expected)) reload_sheet_from_disk(store, sh)
            }
            Sys.time()
        })
        all_data <- reactive({
            req(store$page_ready("inventory"), identical(input$category %||% "__all__", "__all__"))
            all_poll()
            ensure_all_data_loaded(store)
            inventory_all_records(store$sheets, active_asset_definitions(store, definitions), all_query(), store$inventory_task %||% "all", store$inventory_task_days %||% 90L)
        })
        output$all_summary <- renderUI({
            d <- all_data(); counts <- table(d$Category)
            div(class = "inventory-search-summary", title = if (length(counts)) paste(paste(names(counts), counts), collapse = " | ") else NULL, paste0(format(nrow(d), big.mark = ","), " record", if (nrow(d) == 1L) "" else "s", if (length(counts) > 1L) paste0(" in ", length(counts), " categories") else ""))
        })
        output$all_table <- DT::renderDT({
            d <- all_data()
            t1 <- inventory_location_code_matches(d[["Location Code"]], "LN2-TANK-1"); t2 <- inventory_location_code_matches(d[["Location Code"]], "LN2-TANK-2")
            go <- ifelse(t1, '<button type="button" class="btn btn-sm inv-go-tank" data-tank="1">Open in Tank 1</button>', ifelse(t2, '<button type="button" class="btn btn-sm inv-go-tank" data-tank="2">Open in Tank 2</button>', ""))
            d <- cbind(d[, setdiff(names(d), c(".asset_key", ".item_id")), drop = FALSE], ` ` = go, d[, c(".asset_key", ".item_id"), drop = FALSE]); n <- ncol(d)
            opts <- compact_dt_options(pageLength = 15, scrollX = TRUE, columns = names(d))
            opts$columnDefs <- c(opts$columnDefs, list(list(visible = FALSE, targets = c(n - 2L, n - 1L)), list(orderable = FALSE, searchable = FALSE, targets = n - 3L)))
            DT::datatable(d, rownames = FALSE, selection = "none", escape = seq_len(n - 3L), options = opts, class = "stripe hover",
                callback = htmlwidgets::JS(sprintf("table.on('click', 'button.inv-go-tank', function(e){ e.stopPropagation(); var r = table.row($(this).closest('tr')).data(); Shiny.setInputValue('go_tank', {tank: $(this).data('tank'), q: r[r.length-1], t: Date.now()}, {priority: 'event'}); }); table.on('dblclick', 'tbody tr', function(){ var r = table.row(this).data(); if (r) Shiny.setInputValue('%s', {key: r[r.length-2], id: r[r.length-1]}, {priority: 'event'}); });", ns("all_open"))))
        }, server = FALSE)
        output$all_export <- downloadHandler(filename = function() paste0("inventory_all_", format(Sys.Date(), "%Y%m%d"), ".csv"),
            content = function(file) { d <- all_data(); utils::write.csv(d[, setdiff(names(d), c(".asset_key", ".item_id")), drop = FALSE], file, row.names = FALSE, na = "") })
        observeEvent(input$all_reset, { updateTextInput(session, "all_search", value = "") }, ignoreInit = TRUE)
        pending_open <- reactiveVal(NULL)
        observeEvent(input$all_open, {
            o <- input$all_open; key <- as.character(o$key %||% ""); if (!key %in% names(definitions)) return()
            pending_open(list(key = key, search = as.character(o$id %||% "")))
            updateSelectInput(session, "category", selected = key)
        }, ignoreInit = TRUE)
        observe({
            p <- pending_open(); req(p, identical(input$category, p$key))
            sid <- paste0("asset_", p$key, "-search"); req(!is.null(input[[sid]]))
            updateTextInput(session, sid, value = p$search); pending_open(NULL)
        })
        output$category_ui <- renderUI({
            req(store$page_ready("inventory"))
            active <- active_asset_definitions(store, definitions)
            req(length(active))
            key <- input$category %||% "__all__"
            if (identical(key, "__all__")) 
                return(inventory_all_ui(ns))
            if (!key %in% names(active)) 
                key <- names(active)[1]
            asset_module_ui(ns(paste0("asset_", key)), active[[key]], has_permission(store, "Manage Inventory"), show_toolbar = FALSE, can_add = inventory_can_add(store))
        })
        output$toolbar_ui <- renderUI({
            req(store$page_ready("inventory"))
            active <- active_asset_definitions(store, definitions)
            req(length(active))
            key <- input$category %||% "__all__"
            if (identical(key, "__all__")) 
                return(div(class = "asset-toolbar asset-find-toolbar", div(class = "asset-find-filter", style = "flex:2 1 320px;", textInput(ns("all_search"), NULL, placeholder = "Search every category: name, ID, catalog #, sequence, location, box...", width = "100%"))))
            if (!key %in% names(active)) 
                key <- names(active)[1]
            asset_toolbar_ui(ns(paste0("asset_", key)), has_permission(store, "Manage Inventory"))
        })
    })
}
inventory_all_ui <- function(ns) {
    div(class = "gulab-asset-workspace", page_header("All categories", "One search for everything: names, IDs, locations, boxes. Double-click a row to open it. Tank items have an Open in Tank button.", div(class = "operational-actions", downloadButton(ns("all_export"), "Export CSV", class = "btn-secondary-soft"), actionButton(ns("all_reset"), "Reset", class = "btn-light"))), uiOutput(ns("all_summary")), div(class = "full-table-panel", DT::DTOutput(ns("all_table"))))
}
# GuLab task views 1.9.0 installed
