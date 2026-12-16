# ---- Super Admin can edit the workflow-managed lists (added by gulab_super_lists) ----
gulab_list_env <- environment()
gulab_list_vars <- c(`Requisition Status` = "requisition_statuses", `Requisition Priority` = "requisition_priorities", `ERP Requisition Type` = "requisition_types",
  `Project Status` = "funding_project_statuses", `Project Budget Cycle` = "funding_budget_cycles", `Project Limit Policy` = "funding_limit_policies",
  `Form Factor` = "pc_directory_types", `Class` = "pc_directory_classes")
gulab_list_core <- list(`Requisition Status` = c("Requested", "Needs Info", "Open", "Pending", "Approved", "Received", "PO(s) Completed", "Canceled", "Denied", "Merged"),
  `ERP Requisition Type` = c("Standard", "Amount Only", "Bill Only"), `Project Status` = c("Active", "Paused", "Frozen", "Closed", "Archived"),
  `Project Budget Cycle` = c("Monthly", "Quarterly", "Annual", "All time", "Custom"), `Project Limit Policy` = c("Warn", "Block new commitments"))
gulab_list_override_file <- function() file.path(if (exists("DATA_ROOT")) DATA_ROOT else "data", "system", "managed_lists.json")
gulab_read_list_overrides <- function() {
  f <- gulab_list_override_file(); if (!file.exists(f)) return(list())
  tryCatch(jsonlite::fromJSON(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), simplifyVector = TRUE), error = function(e) list())
}
gulab_apply_list_overrides <- function() {
  ov <- gulab_read_list_overrides()
  for (nm in intersect(names(ov), names(gulab_list_vars))) {
    v <- unique(trimws(as.character(ov[[nm]]))); v <- v[nzchar(v)]; if (!length(v)) next
    var <- gulab_list_vars[[nm]]
    # v1.4.47: Needs Info is a built-in status; a list saved before it existed must not hide it.
    if (identical(var, "requisition_statuses") && !"Needs Info" %in% v) v <- append(v, "Needs Info", after = if ("Requested" %in% v) match("Requested", v) else 0L)
    if (identical(var, "requisition_statuses") && exists("gulab_load_erp_statuses")) { assign("requisition_statuses_base", v, envir = gulab_list_env); gulab_load_erp_statuses() }
    else assign(var, v, envir = gulab_list_env)
  }
  invisible(TRUE)
}
gulab_save_list_override <- function(name, values) {
  v <- unique(trimws(as.character(values))); v <- v[!is.na(v) & nzchar(v)]
  ov <- gulab_read_list_overrides(); ov[[name]] <- v
  f <- gulab_list_override_file(); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines(as.character(jsonlite::toJSON(ov, auto_unbox = FALSE, pretty = TRUE)), f, useBytes = TRUE)
  if (identical(name, "Requisition Status") && exists("gulab_erp_extra_file") && file.exists(gulab_erp_extra_file())) writeLines(character(), gulab_erp_extra_file())
  invisible(TRUE)
}

lookup_lists_ui <- function(id) {
    ns <- NS(id)
    tagList(div(class = "settings-toolbar", selectInput(ns("list_type"), "Field / vocabulary", choices = character()), uiOutput(ns("vocabulary_actions")), span(class = "table-selection-hint", "Lists supply the matching dropdowns. ERP states and computer classifications follow their rules; manage Location Codes under Locations.")), div(class = "full-table-panel", DTOutput(ns("table"))), uiOutput(ns("drawer")))
}

lookup_lists_server <- function(id, store, after_change = NULL) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        is_super <- function() isTRUE(has_permission(store, "Manage Permissions"))
        list_locked <- function() managed() && !(is_super() && isTRUE(input$list_type %in% names(gulab_list_vars)))
        value_core <- function(v) isTRUE(input$list_type %in% names(gulab_list_core)) && isTRUE(trimws(as.character(v)) %in% gulab_list_core[[input$list_type]])
        managed <- function() isTRUE(input$list_type %in% c(names(requisition_managed_vocabularies()), "Form Factor", "Class"))
        output$vocabulary_actions <- renderUI({
            if (list_locked()) 
                span(class = "text-muted", "Defined by workflow / classification rules")
            else tagList(actionButton(ns("add"), "Add Option", class = "btn-primary-soft"), if (managed()) span(class = "text-muted", " Built-in workflow values cannot be renamed or deleted."))
        })
        selected_row <- reactiveVal(NULL)
        drawer_open <- reactiveVal(FALSE)
        edit_mode <- reactiveVal(NULL)
        control_data <- reactive({
            req(store$page_ready("settings"))
            gulab_settings_control_lists(store, get_sheet(store, "ControlTable"))
        })
        list_types <- reactive({ v <- setdiff(names(control_data()), c(".row_id", "Location Code", "PC Type")); v[order(tolower(v))] })
        observe({
            req(!is.null(input$list_type))
            choices <- list_types()
            selected <- input$list_type %||% choices[1]
            if (length(choices) && !selected %in% choices) 
                selected <- choices[1]
            updateSelectInput(session, "list_type", choices = choices, selected = selected)
        })
        list_values <- reactive({
            req(input$list_type)
            df <- control_data()
            values <- trimws(as.character(df[[input$list_type]]))
            keep <- !is.na(values) & nzchar(values)
            data.frame(`Allowed Value` = values[keep], .source_row = df$.row_id[keep], stringsAsFactors = FALSE, check.names = FALSE)
        })
        observeEvent(input$list_type, {
            selected_row(NULL)
            drawer_open(FALSE)
        }, ignoreInit = TRUE)
        output$table <- renderDT(datatable(list_values()["Allowed Value"], rownames = FALSE, selection = "single", options = utils::modifyList(compact_dt_options(25, scrollX = FALSE), list(order = list(list(0L, "asc")))), class = "stripe hover"), server = FALSE)
        observeEvent(input$table_rows_selected, {
            i <- input$table_rows_selected
            values <- list_values()
            if (length(i) && i <= nrow(values)) {
                selected_row(values$.source_row[i])
                drawer_open(TRUE)
            }
        })
        selected_value <- reactive({
            req(input$list_type, selected_row())
            df <- control_data()
            idx <- which(df$.row_id == selected_row())
            if (!length(idx)) 
                return(NULL)
            as.character(df[[input$list_type]][idx[1]])
        })
        output$drawer <- renderUI({
            value <- selected_value()
            if (!isTRUE(drawer_open()) || is.null(value)) 
                return(NULL)
            div(class = "drawer-backdrop", div(class = "record-drawer", div(class = "drawer-header", div(span(class = "drawer-eyebrow", "Controlled Vocabulary"), h2(input$list_type)), actionButton(ns("close_drawer"), "×", class = "drawer-close", title = "Close")), div(class = "drawer-actions", if (!list_locked()) 
                actionButton(ns("edit"), "Edit", class = "btn-primary-soft"), if (!list_locked()) 
                actionButton(ns("delete"), "Delete", class = "btn-danger-soft")), div(class = "drawer-body", div(class = "detail-field", div(class = "detail-label", "Allowed Value"), div(class = "detail-value", value)))))
        })
        observeEvent(input$close_drawer, drawer_open(FALSE))
        show_value_editor <- function(mode) {
            if (!has_permission(store, "Manage Controlled Vocabularies")) 
                return(showNotification("You do not have permission to change controlled vocabularies.", type = "error"))
            if (list_locked()) 
                return(showNotification("These options follow the requisition workflow and are read-only.", type = "message", duration = 4))
            if (identical(mode, "edit") && value_core(selected_value())) 
                return(showNotification("This built-in value is used by workflow rules and cannot be renamed. Add a new option instead.", type = "message", duration = 6))
            edit_mode(mode)
            current <- if (identical(mode, "edit")) 
                selected_value() %||% ""
            else ""
            showModal(modalDialog(title = if (identical(mode, "add")) 
                paste("Add", input$list_type, "Option")
            else paste("Edit", input$list_type, "Option"), textInput(ns("value"), "Allowed Value", value = current), footer = tagList(modalButton("Cancel"), actionButton(ns("save"), "Save", class = "btn-primary"))))
        }
        observeEvent(input$add, show_value_editor("add"))
        observeEvent(input$edit, show_value_editor("edit"))
        observeEvent(input$save, {
            if (!has_permission(store, "Manage Controlled Vocabularies")) 
                return(showNotification("You do not have permission to change controlled vocabularies.", type = "error"))
            if (list_locked()) 
                return(showNotification("These options follow the requisition workflow and are read-only.", type = "message", duration = 4))
            req(input$list_type)
            tryCatch(gulab_reconcile_refs(store), error = function(e) NULL)
            value <- trimws(input$value %||% "")
            if (!nzchar(value)) 
                return(showNotification("Allowed value is required.", type = "error"))
            df <- control_data()
            existing <- trimws(as.character(df[[input$list_type]]))
            source_idx <- if (identical(edit_mode(), "edit")) 
                which(df$.row_id == selected_row())
            else integer()
            compare <- existing
            old_value_for_sync <- ""
            if (length(source_idx)) 
                compare <- compare[-source_idx]
            if (tolower(value) %in% tolower(compare[nzchar(compare)])) {
                return(showNotification("This value already exists in the selected list.", type = "error"))
            }
            if (identical(edit_mode(), "edit")) {
                if (!length(source_idx)) 
                  return(showNotification("The selected value is no longer available.", type = "error"))
                old_value_for_sync <- trimws(as.character(df[[input$list_type]][source_idx[1]]))
                df[[input$list_type]][source_idx[1]] <- value
            }
            else {
                blank_idx <- which(is.na(existing) | !nzchar(existing))
                if (length(blank_idx)) {
                  source_idx <- blank_idx[1]
                  df[[input$list_type]][source_idx] <- value
                }
                else {
                  new_row <- as.list(rep("", length(setdiff(names(df), ".row_id"))))
                  names(new_row) <- setdiff(names(df), ".row_id")
                  new_row[[input$list_type]] <- value
                  new_row$.row_id <- if (nrow(df)) 
                    max(df$.row_id, na.rm = TRUE) + 1
                  else 1
                  df <- dplyr::bind_rows(df, as.data.frame(new_row, stringsAsFactors = FALSE, check.names = FALSE))
                  source_idx <- nrow(df)
                }
            }
            tryCatch({
                set_sheet(store, "ControlTable", df)
                if (managed()) { gulab_save_list_override(input$list_type, df[[input$list_type]]); gulab_apply_list_overrides() }
                if (nzchar(old_value_for_sync) && !identical(old_value_for_sync, value)) {
                  n_sync <- tryCatch(gulab_reconcile_refs(store), error = function(e) 0L)
                  if (n_sync > 0L) showNotification(paste0(n_sync, " related record(s) were updated to the new value."), type = "message", duration = 8)
                }
                selected_row(df$.row_id[source_idx[1]])
                removeModal()
                drawer_open(TRUE)
                saved_notice("Controlled vocabulary saved.")
                if (is.function(after_change)) 
                  after_change()
            }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = NULL))
        })
        observeEvent(input$delete, {
            if (!has_permission(store, "Manage Controlled Vocabularies")) 
                return(showNotification("You do not have permission to change controlled vocabularies.", type = "error"))
            if (list_locked()) 
                return(showNotification("These options follow the requisition workflow and are read-only.", type = "message", duration = 4))
            req(selected_value())
            if (value_core(selected_value())) 
                return(showNotification("This built-in value is used by workflow rules and cannot be deleted.", type = "message", duration = 6))
            showModal(modalDialog(title = "Delete controlled value", p("Delete this value from the selected vocabulary? Other ERP/source vocabularies and their row positions will not be changed."), footer = tagList(modalButton("Cancel"), actionButton(ns("confirm_delete"), "Delete", class = "btn-danger"))))
        })
        observeEvent(input$confirm_delete, {
            if (!has_permission(store, "Manage Controlled Vocabularies")) 
                return(showNotification("You do not have permission to change controlled vocabularies.", type = "error"))
            if (list_locked()) 
                return(showNotification("These options follow the requisition workflow and are read-only.", type = "message", duration = 4))
            df <- control_data()
            idx <- which(df$.row_id == selected_row())
            if (!length(idx)) 
                return(removeModal())
            used <- gulab_vocab_usage(store, input$list_type, trimws(as.character(df[[input$list_type]][idx[1]])))
            if (used$n > 0) {
              removeModal()
              return(showNotification(paste0("This value is still used by ", used$n, " record(s) (", paste(utils::head(used$where, 4), collapse = ", "), "). Change those records first, or rename the value instead."), type = "error", duration = 10))
            }
            df[[input$list_type]][idx[1]] <- ""
            tryCatch({
                set_sheet(store, "ControlTable", df)
                if (managed()) { gulab_save_list_override(input$list_type, df[[input$list_type]]); gulab_apply_list_overrides() }
                selected_row(NULL)
                drawer_open(FALSE)
                removeModal()
                saved_notice("Controlled vocabulary option deleted.")
                if (is.function(after_change)) 
                  after_change()
            }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = NULL))
        })
    })
}
