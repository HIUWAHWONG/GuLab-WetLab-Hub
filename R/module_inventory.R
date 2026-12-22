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
            out <- data.frame(Item = item, Available = paste0(esc(d$Available), d$.on_order_html), Location = loc, `Key Specs` = paste0('<span class="p4-clip" title="', esc(d$`Key Specs`), '">', esc(d$`Key Specs`), '</span>'), `Last Updated` = esc(d$`Last Updated`), Actions = act, `Item ID` = paste0('<span class="p4-id">', esc(d$.item_id), '</span>'), .asset_key = d$.asset_key, .item_id = d$.item_id, check.names = FALSE, stringsAsFactors = FALSE)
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
            content = function(file) { d <- all_data(); utils::write.csv(d[, setdiff(names(d), c(".asset_key", ".item_id", ".on_order_html")), drop = FALSE], file, row.names = FALSE, na = "") })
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
            all_view <- identical(input$category %||% "__all__", "__all__")
            items <- c(
                if (all_view) list(tags$li(downloadLink(ns("all_export"), "Export CSV", class = "dropdown-item")), tags$li(actionLink(ns("all_reset"), "Reset search", class = "dropdown-item"))),
                if (policy_allows(store, "inventory.edit")) list(tags$li(actionLink(ns("policy_open"), "Batch Classify & Policy", class = "dropdown-item"))))
            if (!length(items)) return(NULL)
            div(class = "dropdown p4-more-dd", tags$button(type = "button", class = "btn btn-light dropdown-toggle p4-more-btn", `data-bs-toggle` = "dropdown", `aria-expanded` = "false", "More"),
                do.call(tags$ul, c(list(class = "dropdown-menu dropdown-menu-end"), items)))
        })

        # ---- v1.10.0 Batch Classify & Policy workbench -------------------------------------------------------------------
        policy_rev <- reactiveVal(0L)
        policy_defs <- function() active_asset_definitions(store, definitions)
        policy_data <- reactive({ policy_rev(); ensure_all_data_loaded(store); inv_policy_records(store$sheets, policy_defs()) })
        policy_q <- debounce(reactive(input$pol_q %||% ""), 300)
        policy_view <- reactive(inv_policy_filter(policy_data(), input$pol_cat %||% "", input$pol_mode %||% "", input$pol_temp %||% "", policy_q()))
        dup_data <- reactive({ policy_rev(); ensure_all_data_loaded(store); inv_duplicate_groups(store$sheets, policy_defs()) })
        observeEvent(input$policy_open, {
            if (!policy_allows(store, "inventory.edit")) return(showNotification("Batch Classify & Policy needs Manage Inventory permission.", type = "error"))
            ensure_all_data_loaded(store)
            cats <- vapply(policy_defs(), `[[`, character(1), "title")
            showModal(modalDialog(title = "Batch Classify & Policy", size = "xl", easyClose = TRUE,
                tabsetPanel(id = ns("pol_tabs"),
                    tabPanel("Classify & Policy",
                        div(class = "inv-policy-bar",
                            div(selectInput(ns("pol_cat"), "Category", c("All" = "", stats::setNames(unname(cats), unname(cats))), width = "100%")),
                            div(selectInput(ns("pol_mode"), "Replenishment", c("All" = "", inv_policy_modes, "Not set" = "Unset"), width = "100%")),
                            div(selectInput(ns("pol_temp"), "Temperature", c("All" = "", inv_policy_temps), width = "100%")),
                            div(textInput(ns("pol_q"), "Keyword", placeholder = "name, ID, catalog #", width = "100%")),
                            div(actionButton(ns("pol_select_all"), "Select all shown", class = "btn-light"))),
                        uiOutput(ns("pol_summary")), DT::DTOutput(ns("pol_table")),
                        div(class = "inv-policy-apply",
                            p(class = "task-note", "Leave a field empty to keep it as it is. Critical = real-time low-stock alert, Scheduled = periodic bulk order list, On-Demand = not monitored."),
                            div(class = "inv-policy-bar",
                                div(selectInput(ns("pol_set_mode"), "Replenishment Mode", c("No change" = "", inv_policy_modes), width = "100%")),
                                div(textInput(ns("pol_set_min"), "Minimum Stock", width = "100%")),
                                div(textInput(ns("pol_set_target"), "Target Max Stock", width = "100%")),
                                div(textInput(ns("pol_set_pack"), "Pack Multiplier", width = "100%")),
                                div(selectInput(ns("pol_set_temp"), "Storage Temp", c("No change" = "", inv_policy_temps), width = "100%")),
                                div(actionButton(ns("pol_apply"), "Apply to selected", class = "btn-primary"))))),
                    tabPanel("Merge Duplicates by Catalog #",
                        p(class = "task-note", "Rows in the same table with the same Catalog # are listed here. Merging adds the quantities to the first record and archives the other rows (the table is backed up first)."),
                        DT::DTOutput(ns("dup_table")), div(style = "margin-top:8px", actionButton(ns("dup_merge"), "Merge selected groups", class = "btn-primary")))),
                footer = modalButton("Close")))
        })
        output$pol_summary <- renderUI({ v <- policy_view(); sel <- length(input$pol_table_rows_selected %||% integer()); span(class = "p4-count", paste0(format(nrow(v), big.mark = ","), " item", if (nrow(v) == 1L) "" else "s", if (sel) paste0(" \u00b7 ", sel, " selected") else "")) })
        output$pol_table <- DT::renderDT({
            v <- policy_view(); show <- v[, c("Item", "Category", "Mode", "Stock", "Minimum", "Target", "Pack", "Temp", "Item ID"), drop = FALSE]
            DT::datatable(show, rownames = FALSE, selection = "multiple", class = "stripe hover", options = list(pageLength = 10, scrollX = TRUE, dom = "tip", autoWidth = FALSE))
        }, server = TRUE)
        pol_proxy <- DT::dataTableProxy("pol_table")
        observeEvent(input$pol_select_all, DT::selectRows(pol_proxy, seq_len(nrow(policy_view()))))
        observeEvent(input$pol_apply, {
            tryCatch({
                if (!policy_allows(store, "inventory.edit")) stop("You do not have permission to change inventory.")
                v <- policy_view(); sel <- input$pol_table_rows_selected %||% integer(); if (!length(sel)) stop("Select at least one item.")
                rows <- v[sel, , drop = FALSE]
                changes <- list(`Replenishment Mode` = input$pol_set_mode %||% "", `Minimum Stock` = input$pol_set_min %||% "", `Target Max Stock` = input$pol_set_target %||% "",
                                `Pack Multiplier` = input$pol_set_pack %||% "", `Storage Temp` = input$pol_set_temp %||% "")
                changes <- lapply(changes, function(x) trimws(as.character(x)))
                done <- 0L
                for (sh in unique(rows$.sheet)) {
                    assert_module_current(store, sh)
                    df <- get_sheet(store, sh); miss <- setdiff(inv_policy_cols, names(df))
                    if (length(miss)) df <- inv_policy_fill(p3_ensure_cols(df, miss), sh, miss)
                    ids <- rows[["Item ID"]][rows$.sheet == sh]
                    df <- inv_policy_apply(df, ids, changes)          # one validation + one save for the whole batch
                    set_sheet(store, sh, df); done <- done + length(ids)
                    safe_append_audit_log(store, "Batch policy", sh, paste(utils::head(ids, 20), collapse = ", "), details = paste0(length(ids), " item(s): ", paste(names(changes)[nzchar(unlist(changes))], unlist(changes)[nzchar(unlist(changes))], sep = " = ", collapse = "; ")))
                }
                policy_rev(policy_rev() + 1L); gulab_toast(session, paste0("Policy updated \u00b7 ", done, " item(s)"))
            }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 8))
        })
        output$dup_table <- DT::renderDT({
            d <- dup_data()
            DT::datatable(d[, c("Category", "Catalog #", "Items", "Rows", "Total Qty")], rownames = FALSE, selection = "multiple", class = "stripe hover",
                          options = list(pageLength = 10, scrollX = TRUE, dom = "tip", language = list(emptyTable = "No duplicate catalog numbers found.")))
        }, server = TRUE)
        observeEvent(input$dup_merge, {
            tryCatch({
                if (!policy_allows(store, "inventory.edit")) stop("You do not have permission to change inventory.")
                d <- dup_data(); sel <- input$dup_table_rows_selected %||% integer(); if (!length(sel)) stop("Select at least one duplicate group.")
                g <- d[sel, , drop = FALSE]; stamp <- format(Sys.time(), "%Y%m%d_%H%M%S"); merged <- 0L
                for (sh in unique(g$.sheet)) {
                    assert_module_current(store, sh)
                    gulab_fast_flush(); dest <- file.path(store$backup_root, "inv_merge", paste0(stamp, "_", sh)); dir.create(dest, recursive = TRUE, showWarnings = FALSE)
                    src <- module_disk_path(store, sh); if (file.exists(src)) file.copy(src, file.path(dest, basename(src)))
                    df <- get_sheet(store, sh); res <- inv_merge_duplicates(df, g$.key[g$.sheet == sh])
                    if (!res$groups) next
                    utils::write.csv(res$removed[, setdiff(names(res$removed), ".row_id"), drop = FALSE], file.path(dest, "archived_rows.csv"), row.names = FALSE, na = "")
                    set_sheet(store, sh, res$df); merged <- merged + res$groups
                    safe_append_audit_log(store, "Merge duplicates", sh, paste(res$removed[["Item ID"]], collapse = ", "), details = paste0(res$groups, " group(s) merged; ", nrow(res$removed), " duplicate row(s) archived in ", dest))
                }
                policy_rev(policy_rev() + 1L); gulab_toast(session, paste0("Merged ", merged, " group(s)"))
            }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 8))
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
