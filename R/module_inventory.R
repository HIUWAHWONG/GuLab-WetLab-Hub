inventory_module_ui <- function(id, definitions, store = NULL) {
    ns <- NS(id)
    # Phase 4: ONE toolbar row (search | Category | Task filter | Locations | More); no page title (the top bar names the page).
    div(class = "gulab-inventory-workspace p4-find",
        div(class = "inventory-filter-grid p4-toolbar",
            uiOutput(ns("toolbar_ui"), class = "p4-tb-main"),
            div(class = "inventory-category-filter p4-tb-sel", uiOutput(ns("category_selector"))),
            div(class = "p4-tb-sel", selectInput(ns("issue"), NULL, inventory_issue_choices, selected = if (is.null(store)) "all" else isolate(store$inventory_task %||% "all"), width = "100%")),
            div(class = "inventory-loc-wrap", actionButton("open_locations", "Locations", icon = icon("location-dot"), class = "btn-light inventory-loc-btn", title = "Browse by storage location. Pick a location to see everything stored in it.")),
            uiOutput(ns("more_ui"), inline = TRUE, class = "p4-more-slot")),
        uiOutput(ns("task_summary")), div(id = "inventory-loading-note", class = "inventory-loading-note", role = "status", style = "display:none;"), uiOutput(ns("category_ui")))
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
            span(class = "p4-count", title = if (length(counts)) paste(paste(names(counts), counts), collapse = " | ") else NULL, paste0(format(nrow(d), big.mark = ","), " record", if (nrow(d) == 1L) "" else "s"))
        })
        output$all_table <- DT::renderDT({
            d <- all_data(); esc <- htmltools::htmlEscape
            if (!nrow(d)) {
                q <- trimws(input$all_search %||% "")
                msg <- if (nzchar(q)) paste0('<div class="p4-empty-card"><b>No matches for \u201c', esc(q), '\u201d</b><span>Try a shorter name, an ID, a catalog number or a location.</span></div>') else '<div class="p4-empty-card"><b>No records yet</b><span>Items you add to the inventory appear here.</span></div>'
                empty <- data.frame(Item = character(), Available = character(), Location = character(), `Key Specs` = character(), `Last Updated` = character(), Actions = character(), `Item ID` = character(), check.names = FALSE, stringsAsFactors = FALSE)
                return(DT::datatable(empty, rownames = FALSE, selection = "none", escape = FALSE, class = "stripe hover",
                    options = list(dom = "t", paging = FALSE, ordering = FALSE, language = list(emptyTable = msg))))
            }
            has_tank <- inventory_location_code_matches(d[["Location Code"]], "LN2-TANK-1") | inventory_location_code_matches(d[["Location Code"]], "LN2-TANK-2")
            tank_no <- ifelse(inventory_location_code_matches(d[["Location Code"]], "LN2-TANK-1"), "1", "2")
            item <- paste0('<div class="p4-item"><b>', esc(d$Item), '</b><span class="p4-cat">', esc(d$Category), '</span></div>')
            loc <- paste0('<span class="p4-loc" title="', esc(d$Location), '">', esc(d$Location), '</span>', ifelse(has_tank, paste0(' <button type="button" class="btn btn-sm inv-go-tank p4-view" data-tank="', tank_no, '" title="Show the slots in the tank">\U0001F4CD View</button>'), ""))
            take <- ifelse(d$.can_take, paste0('<button type="button" class="btn btn-sm p4-act p4-take" data-key="', esc(d$.asset_key), '" data-id="', esc(d$.item_id), '" title="Take out one (-1)">-1</button><button type="button" class="btn btn-sm p4-act p4-add" data-key="', esc(d$.asset_key), '" data-id="', esc(d$.item_id), '" title="Add one (+1)">+1</button>'), "")
            act <- paste0('<span class="p4-actwrap">', take, '<button type="button" class="btn btn-sm p4-act p4-reorder" data-name="', esc(d$Item), '" data-id="', esc(d$.item_id), '" title="Request this item again">Re-order</button></span>')
            out <- data.frame(Item = item, Available = esc(d$Available), Location = loc, `Key Specs` = paste0('<span class="p4-clip" title="', esc(d$`Key Specs`), '">', esc(d$`Key Specs`), '</span>'), `Last Updated` = esc(d$`Last Updated`), Actions = act, `Item ID` = paste0('<span class="p4-id">', esc(d$.item_id), '</span>'), .asset_key = d$.asset_key, .item_id = d$.item_id, check.names = FALSE, stringsAsFactors = FALSE)
            n <- ncol(out)
            opts <- compact_dt_options(pageLength = 15, scrollX = TRUE, columns = names(out))
            opts$columnDefs <- c(opts$columnDefs, list(list(visible = FALSE, targets = c(n - 2L, n - 1L)), list(orderable = FALSE, searchable = FALSE, targets = 5L), list(width = "26%", targets = 0L), list(width = "104px", targets = 1L), list(width = "28%", targets = 2L, className = "p4-col-loc"), list(width = "18%", targets = 3L), list(width = "96px", targets = 4L), list(width = "132px", targets = 5L), list(width = "150px", targets = 6L)))
            DT::datatable(out, rownames = FALSE, selection = "none", escape = FALSE, options = opts, class = "stripe hover",
                callback = htmlwidgets::JS(sprintf("table.on('click', 'button.inv-go-tank', function(e){ e.stopPropagation(); var r = table.row($(this).closest('tr')).data(); Shiny.setInputValue('go_tank', {tank: $(this).data('tank'), q: r[r.length-1], t: Date.now()}, {priority: 'event'}); });
                  table.on('click', 'button.p4-take', function(e){ e.stopPropagation(); Shiny.setInputValue('inventory-asset_' + $(this).data('key') + '-quick_take', {id: String($(this).data('id')), t: Date.now()}, {priority: 'event'}); });
                  table.on('click', 'button.p4-add', function(e){ e.stopPropagation(); Shiny.setInputValue('inventory-asset_' + $(this).data('key') + '-quick_add', {id: String($(this).data('id')), t: Date.now()}, {priority: 'event'}); });
                  table.on('click', 'button.p4-reorder', function(e){ e.stopPropagation(); Shiny.setInputValue('p4_reorder', {name: String($(this).data('name')), id: String($(this).data('id')), t: Date.now()}, {priority: 'event'}); });
                  table.on('dblclick', 'tbody tr', function(){ var r = table.row(this).data(); if (r) Shiny.setInputValue('%s', {key: r[r.length-2], id: r[r.length-1]}, {priority: 'event'}); });", ns("all_open"))))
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
            asset_module_ui(ns(paste0("asset_", key)), active[[key]], policy_allows(store, "inventory.edit"), show_toolbar = FALSE, can_add = inventory_can_add(store))
        })
        output$more_ui <- renderUI({
            req(store$page_ready("inventory"))
            if (!identical(input$category %||% "__all__", "__all__")) return(NULL)
            div(class = "dropdown p4-more-dd", tags$button(type = "button", class = "btn btn-light dropdown-toggle p4-more-btn", `data-bs-toggle` = "dropdown", `aria-expanded` = "false", "More"),
                tags$ul(class = "dropdown-menu dropdown-menu-end", tags$li(downloadLink(ns("all_export"), "Export CSV", class = "dropdown-item")), tags$li(actionLink(ns("all_reset"), "Reset search", class = "dropdown-item"))))
        })
        output$toolbar_ui <- renderUI({
            req(store$page_ready("inventory"))
            active <- active_asset_definitions(store, definitions)
            req(length(active))
            key <- input$category %||% "__all__"
            if (identical(key, "__all__")) 
                return(div(class = "asset-toolbar asset-find-toolbar", div(class = "asset-find-filter p4-search", style = "flex:1 1 320px;", textInput(ns("all_search"), NULL, placeholder = "Search every category: name, ID, catalog #, sequence, location, box...", width = "100%"), uiOutput(ns("all_summary"), inline = TRUE))))
            if (!key %in% names(active)) 
                key <- names(active)[1]
            asset_toolbar_ui(ns(paste0("asset_", key)), policy_allows(store, "inventory.edit"))
        })
    })
}
inventory_all_ui <- function(ns) {
    div(class = "gulab-asset-workspace p4-find-table", div(class = "full-table-panel", DT::DTOutput(ns("all_table"))))
}
