settings_module_ui <- function(id, store) {
    ns <- NS(id)
    menu <- function(title, ...) {
        tabs <- Filter(Negate(is.null), list(...))
        if (!length(tabs)) 
            return(NULL)
        do.call(bslib::nav_menu, c(list(title), tabs))
    }
    tabs <- list(menu("Users & access", if (has_permission(store, "Manage Users")) nav_panel("Users", tagList(div(class = "settings-info-note", "Manage lab accounts and roles. Members create their own PIN; Reset Login lets a member activate again."), generic_settings_ui(ns("users"))), value = "users"), if (has_permission(store, "Manage Permissions")) nav_panel("Roles & permissions", tagList(p(class = "text-muted", "Choose which modules each role can view or manage."), generic_settings_ui(ns("role_permissions"))), 
        value = "role_permissions")), menu("Lab setup", if (has_permission(store, "Manage Workspace")) nav_panel("Name library", tagList(tags$head(tags$link(rel = "stylesheet", href = paste0("system-ui.css?v=", tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0")))), namelib_ui(ns("namelib"))), value = "namelib"), if (has_permission(store, "Manage Workspace")) nav_panel("Alarm forms", tagList(tags$head(tags$link(rel = "stylesheet", href = paste0("system-ui.css?v=", tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0")))), alarmform_ui(ns("alarmform"))), value = "alarmform"), if (has_permission(store, "Manage Workspace")) nav_panel("Locations", generic_settings_ui(ns("locations"), allow_bulk_delete = TRUE), value = "locations"), if (has_permission(store, "Manage Controlled Vocabularies")) nav_panel("Controlled lists", lookup_lists_ui(ns("lookup_lists")), value = "controlled_vocabularies"), if (has_permission(store, "Manage Workspace")) nav_panel("Inventory Setup", generic_settings_ui(ns("workspace_config"), allow_add = FALSE), value = "workspace_setup")), if (has_permission(store, "Manage Requisitions")) nav_panel("ERP", tagList(div(class = "settings-erp-panel", h3("ERP import & update"), p("Read orders from ERP and review new records or changes before saving them in Requisitions."), actionButton(ns("open_requisitions"), "Open Requisitions", class = "btn-primary-soft"), tags$ol(class = "settings-erp-steps", 
        tags$li("Open Sync with ERP in Requisitions (Inventory Manager or Super Admin)."), tags$li("Sign in, read orders and project details."), tags$li("Review matches and changes, then save.")), tags$details(tags$summary("Field definitions and save rules"), p("Business Unit / Requisition ID identifies the ERP order. Project is the accounting funding project; it is a separate value."), p("Standard is an ERP requisition type. Canceled and denied requests contribute zero to the funding ledger. ERP status does not create a lab receipt date.")))), 
        value = "erp_connection"), if (has_permission(store, "Manage Data & Backup")) nav_panel("Data & backup", tagList(div(class = "settings-grid equal-card-grid", section_card("Automatic protection", "Every Add, Edit, Delete or imported replacement is written to its module Excel file immediately.", tags$details(tags$summary("How automatic backups work"), tags$ul(class = "backup-rule-list", 
        tags$li("The first change to each module each day copies the previous file to backups/changes/."), tags$li("Later edits on the same day keep updating the current module file without creating extra change backups."), tags$li("Manual snapshots remain available when you want a complete point-in-time copy."), tags$li("Backups older than 30 days are removed automatically."))), uiOutput(ns("backup_status"))), section_card("Manual snapshot", "Create a complete point-in-time copy of all inventory, requisition and system data files.", 
        actionButton(ns("backup_now"), "Create snapshot", class = "btn-primary-soft"), downloadButton(ns("download_bundle"), "Export data ZIP", class = "btn-secondary-soft"))), section_card("Online backup (NAS)", uiOutput(ns("online_backup_ui")), div(style = "display:flex;gap:8px;align-items:flex-end;flex-wrap:wrap;", div(style = "flex:1 1 320px;", textInput(ns("online_backup_path"), "Backup folder (network path)", value = gulab_online_backup_target(), width = "100%")), actionButton(ns("online_backup_path_save"), "Save address", class = "btn-secondary-soft"), actionButton(ns("online_backup_now"), "Back up now", class = "btn-primary-soft"))), div(class = "backup-pair", section_card("Restore a snapshot", "Restoring first creates a pre-restore snapshot of the current data, then replaces all module files.", div(class = "backup-restore-row", selectInput(ns("snapshot"), "Available snapshot", choices = character()), actionButton(ns("restore"), "Restore snapshot", class = "btn-danger-soft")), div(class = "backup-snap-scroll", DTOutput(ns("snapshot_table")))), 
        section_card("Import data", "Import a complete modular ZIP bundle or a compatible legacy all-in-one workbook. The current files are automatically snapshotted before import.", div(class = "backup-import-row", fileInput(ns("upload"), NULL, accept = c(".zip", ".xlsx")), actionButton(ns("import"), "Replace data", class = "btn-primary-soft")), div(class = "ln2-hint", "Tip: use Export data ZIP above to keep a copy first.")))), value = "data_backup"))
    tabs <- Filter(Negate(is.null), tabs)
    if (!length(tabs)) 
        return(div(class = "gulab-settings-page", page_header("Settings", "Manage the application"), p("No settings are available for this role.")))
    div(class = "gulab-settings-page", page_header("Settings", "Users, lab setup, ERP and data"), do.call(bslib::navset_card_tab, c(list(id = ns("settings_tab")), tabs)))
}



# System page: audit log, program update and update history (own sidebar page beside Settings).
system_module_ui <- function(id, store) {
    ns <- NS(id)
        can_data <- has_permission(store, "Manage Data & Backup"); can_users <- has_permission(store, "Manage Users")
        sec <- function(title, sub, ...) div(class = "sysx-sec", div(class = "sysx-h", span(class = "sysx-dot"), span(class = "sysx-t", title), span(class = "sysx-s", sub)), div(class = "sysx-body", ...))
        left <- if (can_data) div(class = "sysx-card sysx-left", sec("Audit log", "who changed what, and when", audit_log_ui(ns("audit_log"))))
        right <- if (can_users || can_data) div(class = "sysx-card sysx-right",
            if (can_users) div(class = "sysx-upd", sec("Update", "install a new version", gulab_upgrade_ui(ns))),
            if (can_data) div(class = "sysx-hist", sec("Update history", "what changed in each version", uiOutput(ns("update_history")))))
        if (is.null(left) && is.null(right)) return(NULL)
        div(class = "gulab-settings-page", page_header("System", "Audit log, updates and version history"), tags$head(tags$link(rel = "stylesheet", href = paste0("system-ui.css?v=", tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0")))), div(class = "sysx-grid", left, right))
}
system_module_server <- function(id, store) {
    moduleServer(id, function(input, output, session) {
        output$update_history <- renderUI(gulab_update_history_ui())
        gulab_upgrade_server(input, output, session, store)
        audit_log_server("audit_log", store)
    })
}

audit_log_ui <- function(id) {
    ns <- NS(id)
    tagList(div(class = "settings-toolbar", actionButton(ns("refresh"), "Refresh", class = "btn-light"), downloadButton(ns("download"), "Download CSV", class = "btn-secondary-soft"), span(class = "table-selection-hint", "Saved additions, edits, deletions and imports are recorded here.")), div(class = "full-table-panel", DTOutput(ns("table"))))
}

audit_log_server <- function(id, store) {
  moduleServer(id, function(input, output, session) {
    refresh <- reactiveVal(0)
    audit_data <- reactive({
      refresh()
      read_audit_log(store, 2000)
    })
    observeEvent(input$refresh, {
      refresh(refresh() + 1)
      showNotification("Audit log refreshed.", type = "message", duration = 2)
    })
    output$table <- renderDT({
      datatable(
        audit_data(), rownames = FALSE, selection = "none",
        options = compact_dt_options(25, columns = names(audit_data())),
        class = "stripe hover"
      )
    }, server = FALSE)
    output$download <- downloadHandler(
      filename = function() paste0("GuLab_Inventory_Audit_Log_", Sys.Date(), ".csv"),
      content = function(file) {
        req(has_permission(store, "Manage Data & Backup"))
        source <- audit_log_path(store)
        if (file.exists(source)) file.copy(source, file, overwrite = TRUE) else write.csv(read_audit_log(store), file, row.names = FALSE, na = "")
      }
    )
  })
}

generic_settings_ui <- function(id, allow_add = TRUE, allow_bulk_delete = FALSE) {
    ns <- NS(id)
    tagList(div(class = "settings-toolbar settings-table-toolbar", div(class = "settings-table-actions", if (isTRUE(allow_add)) 
        actionButton(ns("add"), "Add", class = "btn-primary-soft"), if (isTRUE(allow_bulk_delete)) 
        actionButton(ns("edit"), "Edit", class = "btn-secondary-soft", disabled = TRUE, title = "Edit the selected location"), if (isTRUE(allow_bulk_delete)) 
        actionButton(ns("delete_selected"), "Delete", class = "btn-danger-soft", disabled = TRUE, title = "Delete checked rows")), span(class = "table-selection-hint", if (isTRUE(allow_bulk_delete)) 
        "Select one row to edit, or several to delete."
    else "Select a row to view or edit.")), div(class = "full-table-panel", DTOutput(ns("table"))), uiOutput(ns("drawer")))
}

generic_settings_server <- function(id, store, sheet_name, allow_delete = TRUE, required_permission = "Settings Access", allow_bulk_delete = FALSE, after_change = NULL) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns
        selected_id <- reactiveVal(NULL)
        selected_ids <- reactiveVal(integer())
        delete_target_ids <- reactiveVal(integer())
        edit_mode <- reactiveVal(NULL)
        drawer_open <- reactiveVal(FALSE)
        pin_refresh <- reactiveVal(0L)
        df_all <- reactive({
            req(store$page_ready("settings"))
            {
                d <- get_sheet(store, sheet_name)
                if (identical(sheet_name, "Inventory_Field_Definitions")) 
                  gulab_settings_dictionary(store, d)
                else d
            }
        })
        output$table <- renderDT({
            display <- safe_display_df(df_all(), Inf)
            if (identical(sheet_name, "User_Access")) {
                pin_refresh()
                user_id_col <- find_col(display, c("^User ID$"))
                if (!is.null(user_id_col)) {
                  display[["Login Status"]] <- vapply(display[[user_id_col]], function(user_id) {
                    if (user_pin_is_set(store, user_id)) 
                      "Activated"
                    else "Not activated"
                  }, character(1))
                }
            }
            datatable(display, rownames = FALSE, selection = if (isTRUE(allow_bulk_delete)) 
                "multiple"
            else "single", options = utils::modifyList(compact_dt_options(15, scrollX = ncol(display) > 6, columns = names(display)), list(dom = "fti", order = list(list(0L, "asc")), language = list(search = "", searchPlaceholder = "Search settings..."))), class = "stripe hover", width = "100%")
        }, server = FALSE)
        observeEvent(input$table_rows_selected, {
            i <- input$table_rows_selected
            df <- df_all()
            i <- i[i >= 1 & i <= nrow(df)]
            ids <- if (length(i)) 
                df$.row_id[i]
            else integer()
            selected_ids(ids)
            if (length(ids) == 1) {
                selected_id(ids[1])
                drawer_open(!isTRUE(allow_bulk_delete))
            }
            else {
                selected_id(NULL)
                drawer_open(FALSE)
            }
        })
        selected <- reactive({
            df <- df_all()
            if (is.null(selected_id())) 
                NULL
            else df[df$.row_id == selected_id(), , drop = FALSE]
        })
        output$drawer <- renderUI({
            if (!isTRUE(drawer_open()) || is.null(selected())) 
                return(NULL)
            display_title <- switch(sheet_name, User_Access = "User Details", Locations = "Storage Location Details", ControlTable = "Controlled Value Details", Inventory_Field_Definitions = "Field Definition Details", paste(sheet_name, "Details"))
            div(class = "drawer-backdrop", div(class = "record-drawer", div(class = "drawer-header", div(span(class = "drawer-eyebrow", "Settings"), h2(display_title)), actionButton(ns("close_drawer"), "×", class = "drawer-close", title = "Close")), div(class = "drawer-actions", actionButton(ns("edit"), "Edit", class = "btn-primary-soft"), if (identical(sheet_name, "User_Access")) 
                tagList(actionButton(ns("reset_pin_default"), "Reset PIN", class = "btn-secondary-soft")), if (isTRUE(allow_delete)) 
                actionButton(ns("delete"), "Delete", class = "btn-danger-soft")), div(class = "drawer-body", record_detail_ui(selected(), display_title))))
        })
        observeEvent(input$close_drawer, drawer_open(FALSE))
        observeEvent(input$reset_login, {
            if (!identical(sheet_name, "User_Access")) 
                return()
            if (!has_permission(store, "Manage Users")) 
                return(showNotification("You do not have permission to reset user logins.", type = "error"))
            row <- selected()
            if (is.null(row)) 
                return(showNotification("Select a user first.", type = "warning"))
            user_id_col <- find_col(row, c("^User ID$"))
            user_name_col <- find_col(row, c("^User Name$"))
            user_id <- if (!is.null(user_id_col)) 
                normalize_login_name(row[[user_id_col]][1])
            else ""
            user_name <- if (!is.null(user_name_col)) 
                as.character(row[[user_name_col]][1] %||% user_id)
            else user_id
            if (!nzchar(user_id)) 
                return(showNotification("The selected user has no User ID.", type = "error"))
            if (!user_pin_is_set(store, user_id)) 
                return(showNotification("This account has not been activated yet.", type = "message"))
            showModal(modalDialog(title = paste("Reset Login -", user_name), p("This removes the current login PIN. The user's assigned role and permissions will not change."), p("The next time this user signs in, they will activate the account again and create a new 6-digit PIN."), footer = tagList(modalButton("Cancel"), actionButton(ns("confirm_reset_login"), "Reset Login", class = "btn-danger"))))
        })
        observeEvent(input$confirm_reset_login, {
            if (!identical(sheet_name, "User_Access")) 
                return()
            if (!has_permission(store, "Manage Users")) 
                return(showNotification("You do not have permission to reset user logins.", type = "error"))
            row <- selected()
            if (is.null(row)) 
                return(showNotification("Select a user first.", type = "warning"))
            user_id_col <- find_col(row, c("^User ID$"))
            user_id <- if (!is.null(user_id_col)) 
                normalize_login_name(row[[user_id_col]][1])
            else ""
            tryCatch({
                clear_user_login_pin(store, user_id)
                pin_refresh(pin_refresh() + 1L)
                safe_append_audit_log(store, "Reset Login", "User_Access", record_id = user_id, details = "Login reset; account requires activation again")
                removeModal()
                showNotification(paste("Login reset for", user_id, "- the user can activate again on the sign-in page."), type = "message", duration = 5)
            }, error = function(e) {
                showNotification(conditionMessage(e), type = "error", duration = NULL)
            })
        })
        observeEvent(input$reset_pin_default, {
            if (!identical(sheet_name, "User_Access")) return()
            if (!has_permission(store, "Manage Users")) return(showNotification("You do not have permission to reset user logins.", type = "error"))
            row <- selected(); if (is.null(row)) return(showNotification("Select a user first.", type = "warning"))
            uid_col <- find_col(row, c("^User ID$")); user_id <- if (!is.null(uid_col)) normalize_login_name(row[[uid_col]][1]) else ""
            if (!nzchar(user_id)) return(showNotification("The selected user has no User ID.", type = "error"))
            showModal(modalDialog(title = paste("Reset PIN -", user_id),
              p("The PIN will be set to 000000. The user must choose a new PIN the next time they sign in; role and permissions do not change."),
              p("Tell the user the temporary PIN in person or by a private message."),
              footer = tagList(modalButton("Cancel"), actionButton(ns("confirm_reset_pin_default"), "Reset to 000000", class = "btn-danger"))))
        })
        observeEvent(input$confirm_reset_pin_default, {
            if (!identical(sheet_name, "User_Access")) return()
            if (!has_permission(store, "Manage Users")) return(showNotification("You do not have permission to reset user logins.", type = "error"))
            row <- selected(); if (is.null(row)) return(showNotification("Select a user first.", type = "warning"))
            uid_col <- find_col(row, c("^User ID$")); user_id <- if (!is.null(uid_col)) normalize_login_name(row[[uid_col]][1]) else ""
            tryCatch({
                set_user_login_pin(store, user_id, "000000")
                pin_refresh(pin_refresh() + 1L)
                safe_append_audit_log(store, "Reset PIN", "User_Access", record_id = user_id, details = "PIN set to the temporary default; user must change it at next sign-in")
                removeModal()
                showNotification(paste("PIN for", user_id, "is now 000000. They will be asked to choose a new one at sign-in."), type = "message", duration = 8)
            }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = NULL))
        })
        show_editor <- function(mode) {
            if (!has_permission(store, required_permission)) 
                return(showNotification("You do not have permission to change this setting.", type = "error"))
            if (mode == "edit" && is.null(selected())) {
                return(showNotification("Select a record first.", type = "warning"))
            }
            edit_mode(mode)
            showModal(modalDialog(title = if (mode == "add") 
                paste("Add", sheet_name)
            else paste("Edit", sheet_name), size = "l", uiOutput(ns("form")), footer = tagList(modalButton("Cancel"), actionButton(ns("save"), "Save", class = "btn-primary"))))
        }
        observeEvent(input$add, show_editor("add"))
        observeEvent(input$edit, show_editor("edit"))
        id_column <- switch(sheet_name, Workspace_Config = "Category Key", Locations = "Location Key", User_Access = "User Key", character())
        form_select_choices <- reactive({
            if (identical(sheet_name, "User_Access")) {
                role_values <- role_choice_values(store)
                return(list(Role = role_values, Status = c("Active", "Inactive")))
            }
            if (identical(sheet_name, "Role_Permissions")) {
                permission_cols <- setdiff(names(df_all()), c(".row_id", "Role"))
                return(setNames(rep(list(c("No", "Yes")), length(permission_cols)), permission_cols))
            }
            if (identical(sheet_name, "Workspace_Config")) {
                return(list(Enabled = c("Yes", "No"), `Physical Count` = c("Yes", "No"), `Default Category` = c("Yes", "No")))
            }
            list()
        })
        output$form <- renderUI(row_form_ui(ns, df_all(), if (edit_mode() == "add") 
            NULL
        else selected(), locked_columns = id_column, select_choices = modifyList(field_choices_for_columns(store, names(df_all())), form_select_choices())))
        observeEvent(input$save, {
            if (!has_permission(store, required_permission)) 
                return(showNotification("You do not have permission to change this setting.", type = "error"))
            tryCatch(gulab_reconcile_refs(store), error = function(e) NULL)
            df <- df_all()
            row <- collect_row_form(input, df, locked_columns = id_column)
            role_rename <- NULL
            user_id_rename <- NULL
            user_name_rename <- NULL
            old_row_snapshot <- if (identical(edit_mode(), "edit") && !is.null(selected())) selected() else NULL
            if (identical(sheet_name, "User_Access")) {
                user_id_col <- find_col(df, c("^User ID$"))
                user_name_col <- find_col(df, c("^User Name$"))
                role_col <- find_col(df, c("^Role$"))
                status_col <- find_col(df, c("^Status$"))
                required_cols <- list(user_id_col, user_name_col, role_col, status_col)
                if (any(vapply(required_cols, is.null, logical(1)))) {
                  return(showNotification("The Users table is missing a required column.", type = "error"))
                }
                required_cols <- unlist(required_cols, use.names = FALSE)
                if (any(vapply(required_cols, function(col) !nzchar(trimws(as.character(row[[col]][1] %||% ""))), logical(1)))) {
                  return(showNotification("User ID, User Name, Role and Status are required.", type = "error"))
                }
                candidate <- trimws(as.character(row[[user_id_col]][1]))
                other_ids <- trimws(as.character(df[[user_id_col]]))
                if (edit_mode() == "edit") 
                  other_ids <- other_ids[df$.row_id != selected_id()]
                if (candidate %in% other_ids[nzchar(other_ids)]) {
                  return(showNotification("User ID must be unique.", type = "error"))
                }
                if (identical(edit_mode(), "edit")) {
                  old_user_id <- normalize_login_name(selected()[[user_id_col]][1] %||% "")
                  new_user_id <- normalize_login_name(candidate)
                  if (!identical(old_user_id, new_user_id)) 
                    user_id_rename <- c(old = old_user_id, new = new_user_id)
                  old_nm <- trimws(as.character(selected()[[user_name_col]][1] %||% "")); new_nm <- trimws(as.character(row[[user_name_col]][1] %||% ""))
                  if (nzchar(old_nm) && !identical(old_nm, new_nm)) user_name_rename <- c(old = old_nm, new = new_nm)
                }
                role_value <- trimws(as.character(row[[role_col]][1] %||% ""))
                if (!role_value %in% role_choice_values(store)) {
                  return(showNotification("Role must match a role defined in Role Permissions.", type = "error"))
                }
                status_value <- trimws(as.character(row[[status_col]][1] %||% ""))
                if (!status_value %in% c("Active", "Inactive")) {
                  return(showNotification("Status must be Active or Inactive.", type = "error"))
                }
            }
            if (identical(sheet_name, "Role_Permissions")) {
                if (isTRUE(yes_flag(row[["Manage Funding Projects"]])[1L]) && !isTRUE(yes_flag(row[["View Funding Projects"]])[1L])) 
                  return(showNotification("Enable View Funding Projects when granting Manage Funding Projects.", type = "error", duration = 8))
                role_col <- find_col(df, c("^Role$"))
                if (is.null(role_col) || !nzchar(trimws(as.character(row[[role_col]][1] %||% "")))) {
                  return(showNotification("Role is required.", type = "error"))
                }
                candidate <- trimws(as.character(row[[role_col]][1]))
                other_roles <- trimws(as.character(df[[role_col]]))
                if (edit_mode() == "edit") 
                  other_roles <- other_roles[df$.row_id != selected_id()]
                if (candidate %in% other_roles[nzchar(other_roles)]) {
                  return(showNotification("Role must be unique.", type = "error"))
                }
                if (edit_mode() == "edit") {
                  old_role <- trimws(as.character(selected()[[role_col]][1]))
                  if (!identical(old_role, candidate)) 
                    role_rename <- c(old = old_role, new = candidate)
                }
            }
            if (identical(sheet_name, "Locations")) {
                code_col <- find_col(df, c("^Location Code$"))
                if (!is.null(code_col)) {
                  candidate <- trimws(as.character(row[[code_col]][1] %||% ""))
                  if (identical(edit_mode(), "add") && !nzchar(candidate)) {
                    return(showNotification("Location Code is required for new storage locations.", type = "error"))
                  }
                  if (nzchar(candidate) && !is_valid_location_code(candidate) && !(identical(edit_mode(), "edit") && !is.null(selected()) && identical(candidate, trimws(as.character(selected()[[code_col]][1] %||% ""))))) {
                    return(showNotification("Location Code may contain only letters, numbers, period (.), backslash (\\) and hyphen (-).", type = "error"))
                  }
                  other_codes <- trimws(as.character(df[[code_col]]))
                  if (identical(edit_mode(), "edit")) 
                    other_codes <- other_codes[df$.row_id != selected_id()]
                  if (nzchar(candidate) && candidate %in% other_codes[nzchar(other_codes)]) {
                    return(showNotification("Location Code must be unique.", type = "error"))
                  }
                }
            }
            if (identical(sheet_name, "Workspace_Config")) {
                display_name <- trimws(as.character(row[["Display Name"]][1] %||% ""))
                display_order <- suppressWarnings(as.numeric(row[["Display Order"]][1]))
                if (!nzchar(display_name)) {
                  return(showNotification("Display Name is required.", type = "error"))
                }
                if (is.na(display_order) || display_order < 1 || display_order != floor(display_order)) {
                  return(showNotification("Display Order must be a positive whole number.", type = "error"))
                }
                other_orders <- suppressWarnings(as.numeric(df[["Display Order"]]))
                if (edit_mode() == "edit") 
                  other_orders <- other_orders[df$.row_id != selected_id()]
                if (display_order %in% other_orders[!is.na(other_orders)]) {
                  return(showNotification("Display Order must be unique.", type = "error"))
                }
                if (identical(row[["Enabled"]][1], "No")) 
                  row[["Default Category"]] <- "No"
            }
            if (edit_mode() == "edit") {
                idx <- which(df$.row_id == selected_id())
                for (nm in names(row)) df[idx, nm] <- row[[nm]][1]
            }
            else {
                if (length(id_column)) 
                  row[[id_column]] <- next_stable_id(store, sheet_name)
                row$.row_id <- if (nrow(df)) 
                  max(df$.row_id, na.rm = TRUE) + 1
                else 1
                df <- dplyr::bind_rows(df, row)
                selected_id(row$.row_id[1])
            }
            tryCatch({
                if (identical(sheet_name, "Workspace_Config") && identical(row[["Default Category"]][1], "Yes")) {
                  df[["Default Category"]] <- "No"
                  idx <- which(df$.row_id == selected_id())
                  for (nm in names(row)) df[idx, nm] <- row[[nm]][1]
                }
                set_sheet(store, sheet_name, df)
                if (!is.null(role_rename)) {
                  users <- get_sheet(store, "User_Access")
                  user_role_col <- find_col(users, c("^Role$"))
                  if (!is.null(user_role_col)) {
                    hit <- trimws(as.character(users[[user_role_col]])) == role_rename[["old"]]
                    users[[user_role_col]][hit] <- role_rename[["new"]]
                    set_sheet(store, "User_Access", users)
                  }
                }
                gulab_after_save_cascade(store, sheet_name, old_row_snapshot, row, user_id_rename, user_name_rename)
                if (!is.null(user_id_rename) && nzchar(user_id_rename[["old"]])) {
                  clear_user_login_pin(store, user_id_rename[["old"]])
                  pin_refresh(pin_refresh() + 1L)
                  safe_append_audit_log(store, "Clear Login PIN", "User_Access", record_id = user_id_rename[["old"]], details = paste("User ID changed to", user_id_rename[["new"]]))
                }
                removeModal()
                saved_notice(if (identical(sheet_name, "Locations")) 
                  "Location saved."
                else "Settings saved.")
                if (is.function(after_change)) 
                  after_change()
            }, error = function(e) {
                showNotification(conditionMessage(e), type = "error", duration = NULL)
            })
        })
        observeEvent(input$delete, {
            if (!has_permission(store, required_permission)) 
                return(showNotification("You do not have permission to change this setting.", type = "error"))
            if (!isTRUE(allow_delete)) 
                return()
            if (is.null(selected())) {
                return(showNotification("Select a record first.", type = "warning"))
            }
            delete_target_ids(selected_id())
            showModal(modalDialog(title = "Delete record", p("Delete the selected record? If this is the first change to this module today, the previous file is backed up first."), footer = tagList(modalButton("Cancel"), actionButton(ns("confirm_delete"), "Delete", class = "btn-danger"))))
        })
        observeEvent(input$delete_selected, {
            if (!has_permission(store, required_permission)) 
                return(showNotification("You do not have permission to change this setting.", type = "error"))
            if (!isTRUE(allow_delete) || !isTRUE(allow_bulk_delete)) 
                return()
            ids <- selected_ids()
            if (!length(ids)) {
                return(showNotification("Select one or more records first.", type = "warning"))
            }
            delete_target_ids(ids)
            showModal(modalDialog(title = "Delete selected records", p(sprintf("Delete %d selected records? If this is the first change to this module today, the previous file is backed up first.", length(ids))), footer = tagList(modalButton("Cancel"), actionButton(ns("confirm_delete"), "Delete", class = "btn-danger"))))
        })
        observeEvent(input$confirm_delete, {
            if (!has_permission(store, required_permission)) 
                return(showNotification("You do not have permission to change this setting.", type = "error"))
            if (!isTRUE(allow_delete)) 
                return()
            df <- df_all()
            ids <- delete_target_ids()
            if (!length(ids)) 
                return()
            if (identical(sheet_name, "Role_Permissions")) {
                role_col <- find_col(df, c("^Role$"))
                users <- get_sheet(store, "User_Access")
                user_role_col <- find_col(users, c("^Role$"))
                selected_roles <- if (!is.null(role_col)) 
                  trimws(as.character(df[[role_col]][df$.row_id %in% ids]))
                else character()
                in_use <- !is.null(user_role_col) && any(selected_roles %in% trimws(as.character(users[[user_role_col]])))
                if (isTRUE(in_use)) {
                  removeModal()
                  return(showNotification("This role is assigned to one or more users and cannot be deleted.", type = "error", duration = 8))
                }
            }
            if (identical(sheet_name, "Locations")) {
              used <- gulab_location_usage(store, df[["Location Code"]][df$.row_id %in% ids])
              if (used$n > 0) {
                removeModal()
                return(showNotification(paste0("This location is still used by ", used$n, " record(s) (", paste(utils::head(used$where, 4), collapse = ", "), "). Move those records to another location first."), type = "error", duration = 10))
              }
            }
            deleted_count <- length(ids)
            deleted_user_ids <- character()
            if (identical(sheet_name, "User_Access")) {
                user_id_col <- find_col(df, c("^User ID$"))
                if (!is.null(user_id_col)) 
                  deleted_user_ids <- normalize_login_name(df[[user_id_col]][df$.row_id %in% ids])
            }
            df <- df[!df$.row_id %in% ids, , drop = FALSE]
            tryCatch({
                set_sheet(store, sheet_name, df)
                if (length(deleted_user_ids)) {
                  for (user_id in deleted_user_ids[nzchar(deleted_user_ids)]) clear_user_login_pin(store, user_id)
                  pin_refresh(pin_refresh() + 1L)
                }
                selected_id(NULL)
                selected_ids(integer())
                delete_target_ids(integer())
                drawer_open(FALSE)
                removeModal()
                showNotification(if (identical(sheet_name, "Locations")) {
                  sprintf("%d location record(s) deleted.", deleted_count)
                }
                else {
                  sprintf("%d record(s) deleted and previous file backed up.", deleted_count)
                }, type = "message")
                if (is.function(after_change)) 
                  after_change()
            }, error = function(e) {
                showNotification(conditionMessage(e), type = "error", duration = NULL)
            })
        })
        observe({
            if (isTRUE(allow_bulk_delete)) 
                session$sendCustomMessage("gulab.pcControls", list(controls = list(list(id = ns("edit"), enabled = length(selected_ids()) == 1L, label = "Edit"), list(id = ns("delete_selected"), enabled = length(selected_ids()) > 0L, label = "Delete"))))
        })
    })
}

settings_module_server <- function(id, store) {
    moduleServer(id, function(input, output, session) {
        active_settings_tab <- reactiveVal("users")
        observe({
            req(store$page_ready("settings"))
            isolate(tryCatch(gulab_reconcile_refs(store), error = function(e) NULL))
        })
        observeEvent(input$settings_tab, {
            selected <- input$settings_tab %||% ""
            if (nzchar(selected)) 
                active_settings_tab(selected)
        }, ignoreInit = FALSE)
        restore_settings_tab <- function(value = NULL) {
            selected <- value %||% active_settings_tab()
            active_settings_tab(selected)
            session$onFlushed(function() {
                tryCatch({
                  if (exists("nav_select", envir = asNamespace("bslib"), inherits = FALSE)) {
                    bslib::nav_select(id = "settings_tab", selected = selected, session = session)
                  }
                  else {
                    updateTabsetPanel(session, "settings_tab", selected = selected)
                  }
                }, error = function(e) {
                  try(updateTabsetPanel(session, "settings_tab", selected = selected), silent = TRUE)
                })
            }, once = TRUE)
            invisible(selected)
        }
        generic_settings_server("users", store, "User_Access", required_permission = "Manage Users", after_change = function() restore_settings_tab("users"))
        generic_settings_server("role_permissions", store, "Role_Permissions", required_permission = "Manage Permissions", after_change = function() restore_settings_tab("role_permissions"))
        generic_settings_server("locations", store, "Locations", required_permission = "Manage Workspace", allow_bulk_delete = TRUE, after_change = function() restore_settings_tab("locations"))
        invisible(NULL)
        generic_settings_server("inventory_fields", store, "Inventory_Field_Definitions", required_permission = "Manage Workspace", after_change = function() restore_settings_tab("field_dictionary"))
        lookup_lists_server("lookup_lists", store, after_change = function() restore_settings_tab("controlled_vocabularies"))
        generic_settings_server("workspace_config", store, "Workspace_Config", allow_delete = FALSE, required_permission = "Manage Workspace", after_change = function() restore_settings_tab("workspace_setup"))
        namelib_server("namelib", store)
        alarmform_server("alarmform", store)
        snapshot_refresh <- reactiveVal(0)
        output$backup_status <- renderUI({
            last_saved <- if (is.null(store$last_saved)) {
                "No changes saved during this session"
            }
            else {
                paste("Last data save:", format(store$last_saved, "%Y-%m-%d %H:%M:%S"))
            }
            last_backup <- if (is.null(store$last_backup)) {
                "No backup created during this session"
            }
            else {
                paste("Last backup:", format(store$last_backup, "%Y-%m-%d %H:%M:%S"))
            }
            tagList(div(class = "backup-status-line", last_saved), div(class = "backup-status-line", last_backup), div(class = "backup-path", paste("Backup folder:", store$backup_root)))
        })
        online_refresh <- reactiveVal(0)
        output$online_backup_ui <- renderUI({
            online_refresh(); invalidateLater(60000, session)
            st <- gulab_online_backup_status()
            tagList(div(class = "backup-status-line", st$line), div(class = "backup-status-line", st$task), div(class = "backup-path", paste("Destination:", st$target)))
        })
        observeEvent(input$online_backup_path_save, {
            if (!has_permission(store, "Manage Data & Backup")) 
                return(showNotification("You do not have permission to manage backups.", type = "error"))
            res <- gulab_online_backup_set_target(input$online_backup_path %||% "")
            online_refresh(online_refresh() + 1)
            showNotification(res, type = "message", duration = 6)
            updateTextInput(session, "online_backup_path", value = gulab_online_backup_target())
        })
        observeEvent(input$online_backup_now, {
            if (!has_permission(store, "Manage Data & Backup")) 
                return(showNotification("You do not have permission to manage backups.", type = "error"))
            res <- withProgress(message = "Copying data to the NAS...", value = 0.5, gulab_online_backup_run())
            online_refresh(online_refresh() + 1)
            showNotification(res$message, type = if (isTRUE(res$ok)) "message" else "error", duration = if (isTRUE(res$ok)) 8 else NULL)
        })
        snapshot_data <- reactive({
            snapshot_refresh()
            list_snapshots(store)
        })
        observe({
            req(!is.null(input$backup_now))
            snapshots <- snapshot_data()
            choices <- snapshots$Snapshot
            selected <- input$snapshot %||% if (length(choices)) 
                choices[1]
            else character()
            if (length(choices) && !selected %in% choices) 
                selected <- choices[1]
            updateSelectInput(session, "snapshot", choices = choices, selected = selected)
        })
        output$snapshot_table <- renderDT({
            datatable(snapshot_data(), rownames = FALSE, selection = "none", options = list(paging = FALSE, scrollY = "240px", scrollX = TRUE, scrollCollapse = TRUE, dom = "ti", order = list()), class = "stripe hover", width = "100%")
        }, server = FALSE)
        observeEvent(input$backup_now, {
            if (!has_permission(store, "Manage Data & Backup")) 
                return(showNotification("You do not have permission to manage backups.", type = "error"))
            tryCatch({
                name <- create_full_snapshot(store, "manual")
                snapshot_refresh(snapshot_refresh() + 1)
                showNotification(paste("Complete snapshot created:", name), type = "message")
            }, error = function(e) {
                showNotification(conditionMessage(e), type = "error", duration = NULL)
            })
        })
        observeEvent(input$restore, {
            if (!has_permission(store, "Manage Data & Backup")) 
                return(showNotification("You do not have permission to manage backups.", type = "error"))
            req(input$snapshot)
            showModal(modalDialog(title = "Restore data snapshot", p("Restore snapshot ", tags$strong(input$snapshot), "? The current data will first be saved as a pre-restore snapshot."), footer = tagList(modalButton("Cancel"), actionButton(ns("confirm_restore"), "Restore Snapshot", class = "btn-danger"))))
        })
        observeEvent(input$confirm_restore, {
            if (!has_permission(store, "Manage Data & Backup")) 
                return(showNotification("You do not have permission to manage backups.", type = "error"))
            tryCatch({
                restore_snapshot(store, input$snapshot)
                snapshot_refresh(snapshot_refresh() + 1)
                removeModal()
                showNotification(paste("Snapshot restored:", input$snapshot), type = "message")
            }, error = function(e) {
                showNotification(conditionMessage(e), type = "error", duration = NULL)
            })
        })
        output$download_bundle <- downloadHandler(filename = function() paste0("GuLab_Inventory_Data_", Sys.Date(), ".zip"), content = function(file) {
            req(has_permission(store, "Manage Data & Backup"))
            export_split_zip(store, file)
        })
        observeEvent(input$import, {
            if (!has_permission(store, "Manage Data & Backup")) 
                return(showNotification("You do not have permission to import data.", type = "error"))
            req(input$upload$datapath)
            tryCatch({
                imported <- import_data_bundle(input$upload$datapath, isolate(store$file_map), isolate(store$data_root))
                replace_all_data(store, imported)
                snapshot_refresh(snapshot_refresh() + 1)
                showNotification("Data imported, saved and protected by a pre-import snapshot.", type = "message")
            }, error = function(e) {
                showNotification(conditionMessage(e), type = "error", duration = NULL)
            })
        })
    })
}
# GuLab task views 1.9.0 installed

# GuLab settings consistency 1.2.0
# Schema labels are aligned in memory, and persist on the next normal settings save.
gulab_settings_dictionary <- function(store,d){
  if(!all(c('Field Name','Used In')%in%names(d)))return(d)
  before<-d; renamed<-character()
  computer_use<-function(x)grepl('(^|;)\\s*(PC|Computers)\\s*(;|$)',as.character(x),ignore.case=TRUE,perl=TRUE)
  remove_pc<-function(x)paste(trimws(strsplit(as.character(x),';',fixed=TRUE)[[1]])[!tolower(trimws(strsplit(as.character(x),';',fixed=TRUE)[[1]]))%in%c('pc','computers')],collapse='; ')
  # Split a legacy shared Asset Number definition rather than changing Equipment.
  for(i in seq_len(nrow(d))){
    field<-as.character(d[['Field Name']][i]);used<-as.character(d[['Used In']][i])
    if(!computer_use(used))next
    if(field=='PC Type'){renamed<-c(renamed,'Form Factor');d[['Field Name']][i]<-'Form Factor';d[['Used In']][i]<-'Computers'}
    if(field=='Storage Location'){renamed<-c(renamed,'Location');d[['Field Name']][i]<-'Location';d[['Used In']][i]<-'Computers'}
    if(field=='Asset Number')d[['Used In']][i]<-remove_pc(used)
    if(field%in%c('Stock Quantity','Unit','Minimum Stock Level','Needs Attention'))d[['Used In']][i]<-remove_pc(used)
  }
  definitions<-list(
    list('Form Factor','Physical device shape, separate from performance class.','Laptop','Controlled list','Local classification rules / manual choice'),
    list('Class','Performance tier, independent of physical form.','Workstation','Controlled list','Local Dell rules / manual choice'),
    list('Asset Tag','Primary computer identifier; unique when provided. Defaults to Host Name when missing.','001T303400','Text','Computer asset tag'),
    list('Location','A Location Code selected from the system Locations directory.','R1160-BENCHTOP','Controlled list','Locations > Location Code'),
    list('Operating System','Full installed operating system name, read from the device report.','Microsoft Windows 11 Enterprise','Text / controlled list','Device report / Operating System list'))
  for(spec in definitions){
    idx<-which(as.character(d[['Field Name']])==spec[[1]])
    is_new<-!length(idx)
    if(is_new){
      row<-as.data.frame(stats::setNames(lapply(names(d),function(x)''),names(d)),check.names=FALSE)
      if('Order'%in%names(d)){numbers<-suppressWarnings(as.numeric(d[['Order']]));row[['Order']]<-as.character(if(any(is.finite(numbers)))max(numbers[is.finite(numbers)])+1L else 1L)}
      row$.row_id<-if(nrow(d))max(d$.row_id)+1L else 1L;d<-rbind(d,row);idx<-nrow(d)
    }
    i<-idx[1L];d[['Field Name']][i]<-spec[[1]]
    used<-as.character(d[['Used In']][i]);if(is.na(used))used<-'';other<-remove_pc(used);d[['Used In']][i]<-paste(c(other,'Computers')[nzchar(c(other,'Computers'))],collapse='; ')
    if(is_new||spec[[1]]%in%renamed)for(pair in list(c('Definition / Use',2L),c('Example',3L),c('Data Type',4L),c('Controlled Vocabulary / Source',5L)))if(pair[1]%in%names(d))d[[pair[1]]][i]<-spec[[as.integer(pair[2])]]
  }
  os<-which(as.character(d[['Field Name']])=='Operating System');if(length(os)&&'Example'%in%names(d)&&tolower(trimws(d[['Example']][os[1]]))%in%c('','windows','windows 11'))d[['Example']][os[1]]<-'Microsoft Windows 11 Enterprise'
  idx<-which(as.character(d[['Field Name']])=='Updated Time')
  if(length(idx)){
    i<-idx[1];used<-as.character(d[['Used In']][i]);if(!computer_use(used))d[['Used In']][i]<-paste(c(used,'Computers')[nzchar(c(used,'Computers'))],collapse='; ')
    if('Definition / Use'%in%names(d)&&!grepl('Computers:',d[['Definition / Use']][i],fixed=TRUE))d[['Definition / Use']][i]<-paste(d[['Definition / Use']][i],'Computers: refreshed automatically after a saved change.')
  }
  if(!identical(before,d))store$sheets[['Inventory_Field_Definitions']]<-d
  d
}
gulab_settings_control_lists <- function(store,d){
  before<-d
  if(nrow(d)<3L){n<-3L-nrow(d);rows<-d[rep(NA_integer_,n),,drop=FALSE];rows[]<-'';rows$.row_id<-if(nrow(d))max(d$.row_id)+seq_len(n)else seq_len(n);d<-rbind(d,rows)}
  for(pair in list(list('Form Factor',pc_directory_types),list('Class',pc_directory_classes))){column<-pair[[1]];values<-pair[[2]];d[[column]]<-rep('',nrow(d));d[[column]][seq_along(values)]<-values}
  if('Operating System'%in%names(d)){
    values<-unique(c(as.character(d[['Operating System']]),as.character(get_sheet(store,'INV_PC')[['Operating System']])));values<-values[!is.na(values)&nzchar(trimws(values))]
    if(length(values)>nrow(d)){n<-length(values)-nrow(d);rows<-d[rep(NA_integer_,n),,drop=FALSE];rows[]<-'';rows$.row_id<-max(d$.row_id)+seq_len(n);d<-rbind(d,rows)}
    d[['Operating System']]<-rep('',nrow(d));d[['Operating System']][seq_along(values)]<-values
  }
  if(!identical(before,d))store$sheets[['ControlTable']]<-d
  d
}


# ---- Keep references in step when a list value changes (added by gulab_assets_sync) ----
gulab_cascade_values <- function(store, sheets, columns, old, new, snap = NULL) {
  total <- 0L; if (!nzchar(old) || identical(old, new)) return(total)
  for (s in intersect(sheets, names(store$file_map))) {
    d <- tryCatch(get_sheet(store, s), error = function(e) NULL)
    if (is.null(d) || !nrow(d)) next
    changed <- FALSE
    for (col in intersect(columns, names(d))) {
      v <- as.character(d[[col]]); hit <- !is.na(v) & trimws(v) == old
      if (any(hit)) { d[[col]] <- as.character(d[[col]]); d[[col]][hit] <- new; total <- total + sum(hit); changed <- TRUE }
    }
    if (changed) { if (!is.null(snap) && is.null(snap[[s]])) snap[[s]] <- get_sheet(store, s); set_sheet(store, s, d) }
  }
  total
}
gulab_rollback <- function(store, snap) {
  for (s in ls(snap)) tryCatch(set_sheet(store, s, snap[[s]]), error = function(e) NULL)
  invisible(TRUE)
}
gulab_cascade_audit <- function(store, what, old, new, n) {
  tryCatch(safe_append_audit_log(store, "Update References", what, record_id = old, details = paste0("Changed to '", new, "'; ", n, " related record(s) updated")), error = function(e) NULL)
}
gulab_location_sheets <- function(store) {
  n <- names(store$file_map); n[grepl("^INV_", n) | n %in% c("Disposal", "Usage", "Requisitions")]
}
gulab_location_usage <- function(store, codes) {
  codes <- trimws(as.character(codes)); codes <- codes[nzchar(codes)]; n <- 0L; where <- character()
  if (!length(codes)) return(list(n = 0L, where = where))
  tryCatch(ensure_all_data_loaded(store), error = function(e) NULL)
  for (s in gulab_location_sheets(store)) {
    d <- tryCatch(get_sheet(store, s), error = function(e) NULL); if (is.null(d)) next
    for (col in intersect(c("Location Code", "Location", "Storage Location"), names(d))) {
      k <- sum(trimws(as.character(d[[col]])) %in% codes, na.rm = TRUE); if (k > 0) { n <- n + k; where <- c(where, paste0(s, " (", k, ")")) }
    }
  }
  list(n = n, where = unique(where))
}
gulab_vocab_targets <- function(store, vocab) {
  defs <- tryCatch(get_sheet(store, "Inventory_Field_Definitions"), error = function(e) NULL)
  if (is.null(defs) || !all(c("Field Name", "Used In", "Controlled Vocabulary / Source") %in% names(defs))) return(list())
  used_map <- c("Primers & Oligos" = "INV_Primers", "Plasmids" = "INV_Plasmids", "Antibodies" = "INV_Antibodies", "Cell Lines" = "INV_Cell_Lines", "PDX Models" = "INV_PDX_Models", "Cell Lines & PDXs" = c("INV_Cell_Lines", "INV_PDX_Models"),
                "Reagents" = "INV_Reagents", "Kits" = "INV_Kits", "Consumables" = "INV_Consumables", "Equipment" = "INV_Equipment", "PC" = "INV_PC", "Computers" = "INV_PC",
                "Requisitions" = "Requisitions", "Funding Projects" = "Funding_Projects")
  src <- trimws(sub("^.*(:|>)", "", as.character(defs[["Controlled Vocabulary / Source"]])))
  out <- list()
  for (i in which(!is.na(src) & src == vocab)) {
    field <- as.character(defs[["Field Name"]][i]); if (field == "PC Type") field <- "Form Factor"
    for (u in trimws(strsplit(as.character(defs[["Used In"]][i]), ";")[[1]])) if (u %in% names(used_map)) for (sh in used_map[[u]]) out[[length(out) + 1L]] <- list(sheet = sh, column = field)
  }
  out
}
gulab_cascade_vocab <- function(store, vocab, old, new, snap = new.env()) {
  ensure_all_data_loaded(store); n <- 0L
  tryCatch({
    if (identical(vocab, "Location Code")) n <- gulab_cascade_values(store, gulab_location_sheets(store), c("Location Code", "Location", "Storage Location"), old, new, snap)
    else for (t in gulab_vocab_targets(store, vocab)) n <- n + gulab_cascade_values(store, t$sheet, t$column, old, new, snap)
  }, error = function(e) { gulab_rollback(store, snap); stop(paste("Related records were restored to their previous values.", conditionMessage(e))) })
  if (n > 0L) gulab_cascade_audit(store, vocab, old, new, n)
  n
}
gulab_vocab_usage <- function(store, vocab, value) {
  n <- 0L; where <- character(); value <- trimws(value); if (!nzchar(value)) return(list(n = 0L, where = where))
  tryCatch(ensure_all_data_loaded(store), error = function(e) NULL)
  for (t in gulab_vocab_targets(store, vocab)) {
    d <- tryCatch(get_sheet(store, t$sheet), error = function(e) NULL); if (is.null(d) || !t$column %in% names(d)) next
    k <- sum(trimws(as.character(d[[t$column]])) == value, na.rm = TRUE); if (k > 0) { n <- n + k; where <- c(where, paste0(t$sheet, " / ", t$column, " (", k, ")")) }
  }
  list(n = n, where = unique(where))
}
gulab_after_save_cascade <- function(store, sheet_name, old_row, new_row, user_id_rename = NULL, user_name_rename = NULL) {
  moved <- 0L; snap <- new.env()
  tryCatch({
    ensure_all_data_loaded(store)
    one <- function(x) trimws(as.character(x[1] %||% ""))
    if (identical(sheet_name, "Locations") && !is.null(old_row) && "Location Code" %in% names(old_row)) {
      old <- one(old_row[["Location Code"]]); new <- one(new_row[["Location Code"]])
      k <- gulab_cascade_values(store, gulab_location_sheets(store), c("Location Code", "Location", "Storage Location"), old, new, snap)
      if (k > 0L) gulab_cascade_audit(store, "Locations", old, new, k); moved <- moved + k
    }
    if (identical(sheet_name, "User_Access")) {
      if (!is.null(user_id_rename)) { k <- gulab_cascade_values(store, c("Requisitions", "INV_PC", "Usage", "Disposal"), c("Requester", "Created By", "Updated By", "Assigned User", "User", "Disposed By"), user_id_rename[["old"]], user_id_rename[["new"]], snap)
        if (k > 0L) gulab_cascade_audit(store, "User_Access", user_id_rename[["old"]], user_id_rename[["new"]], k); moved <- moved + k }
      if (!is.null(user_name_rename)) { k <- gulab_cascade_values(store, names(store$file_map)[grepl("^INV_|^Requisitions$", names(store$file_map))], c("Custodian", "Authorized User", "Assigned User", "Ordered By", "Requester Name"), user_name_rename[["old"]], user_name_rename[["new"]], snap)
        if (k > 0L) gulab_cascade_audit(store, "User_Access", user_name_rename[["old"]], user_name_rename[["new"]], k); moved <- moved + k }
    }
    if (identical(sheet_name, "ControlTable") && !is.null(old_row)) {
      for (col in intersect(names(new_row), names(old_row))) {
        old <- one(old_row[[col]]); new <- one(new_row[[col]])
        if (nzchar(old) && nzchar(new) && !identical(old, new)) moved <- moved + gulab_cascade_vocab(store, col, old, new, snap)
      }
    }
  }, error = function(e) { gulab_rollback(store, snap); moved <<- 0L
    showNotification(paste("Saved, but related records could not be updated and were left unchanged:", conditionMessage(e)), type = "warning", duration = 12) })
  if (moved > 0L) showNotification(paste0(moved, " related record(s) were updated to match."), type = "message", duration = 8)
  invisible(moved)
}


# ---- Internal keys and reference registry (added by gulab_ref_keys) ----
# Locations and Users carry a permanent key (Location Key / User Key). Controlled values are tracked by list and row.
# Ref_Keys.csv remembers what each key looked like when all references were last in step. Any rename, made in the app
# or directly in Excel, is detected by comparing the current value with that memory, and every reference is moved in one
# safe operation (rolled back on failure). The memory is only advanced after the references were updated.
gulab_ref_path <- function(store) file.path(store$data_root, "system", "Ref_Keys.csv")
gulab_ref_empty <- function() data.frame(Kind = character(), Key = character(), Value = character(), stringsAsFactors = FALSE)
gulab_ref_read <- function(store) {
  p <- gulab_ref_path(store); if (!file.exists(p)) return(gulab_ref_empty())
  d <- tryCatch(utils::read.csv(p, stringsAsFactors = FALSE, colClasses = "character", na.strings = character(), fileEncoding = "UTF-8"), error = function(e) NULL)
  if (is.null(d) || !all(c("Kind", "Key", "Value") %in% names(d))) gulab_ref_empty() else d[, c("Kind", "Key", "Value"), drop = FALSE]
}
gulab_ref_write <- function(store, d) {
  p <- gulab_ref_path(store); tmp <- paste0(p, ".tmp")
  utils::write.csv(d, tmp, row.names = FALSE, fileEncoding = "UTF-8"); file.copy(tmp, p, overwrite = TRUE); unlink(tmp); invisible(TRUE)
}
gulab_ref_items <- function(store) {
  out <- list(); txt <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; trimws(x) }
  add <- function(kind, key, value) out[[length(out) + 1L]] <<- list(kind = kind, key = key, value = value)
  loc <- tryCatch(get_sheet(store, "Locations"), error = function(e) NULL)
  if (!is.null(loc) && all(c("Location Key", "Location Code") %in% names(loc))) {
    k <- txt(loc[["Location Key"]]); v <- txt(loc[["Location Code"]]); for (i in which(nzchar(k))) add("Location", k[i], v[i])
  }
  usr <- tryCatch(get_sheet(store, "User_Access"), error = function(e) NULL)
  if (!is.null(usr) && "User Key" %in% names(usr)) {
    k <- txt(usr[["User Key"]])
    if ("User ID" %in% names(usr)) { v <- txt(usr[["User ID"]]); for (i in which(nzchar(k))) add("UserID", k[i], v[i]) }
    if ("User Name" %in% names(usr)) { v <- txt(usr[["User Name"]]); for (i in which(nzchar(k))) add("UserName", k[i], v[i]) }
  }
  ct <- tryCatch(get_sheet(store, "ControlTable"), error = function(e) NULL)
  if (!is.null(ct) && ".row_id" %in% names(ct)) for (col in setdiff(names(ct), c(".row_id", "Location Code"))) {
    v <- txt(ct[[col]]); for (i in seq_along(v)) add(paste0("Vocab:", col), paste0(col, "#", ct$.row_id[i]), v[i])
  }
  out
}
gulab_cascade_kind <- function(store, kind, old, new, snap) {
  if (kind == "Location") return(gulab_cascade_values(store, gulab_location_sheets(store), c("Location Code", "Location", "Storage Location"), old, new, snap))
  if (kind == "UserID") return(gulab_cascade_values(store, c("Requisitions", "INV_PC", "Usage", "Disposal"), c("Requester", "Created By", "Updated By", "Assigned User", "User", "Disposed By"), old, new, snap))
  if (kind == "UserName") return(gulab_cascade_values(store, names(store$file_map)[grepl("^INV_|^Requisitions$", names(store$file_map))], c("Custodian", "Authorized User", "Assigned User", "Ordered By", "Requester Name"), old, new, snap))
  n <- 0L
  if (startsWith(kind, "Vocab:")) for (t in gulab_vocab_targets(store, sub("^Vocab:", "", kind))) n <- n + gulab_cascade_values(store, t$sheet, t$column, old, new, snap)
  n
}
gulab_reconcile_refs <- function(store) {
  tryCatch(ensure_all_data_loaded(store), error = function(e) NULL)
  items <- gulab_ref_items(store); reg <- gulab_ref_read(store); moved_total <- 0L; changed <- FALSE
  regk <- paste(reg$Kind, reg$Key, sep = "\r")
  cur_kind <- vapply(items, function(i) i$kind, ""); cur_val <- vapply(items, function(i) i$value, "")
  for (it in items) {
    idx <- match(paste(it$kind, it$key, sep = "\r"), regk)
    if (is.na(idx)) { reg <- rbind(reg, data.frame(Kind = it$kind, Key = it$key, Value = it$value, stringsAsFactors = FALSE)); regk <- c(regk, paste(it$kind, it$key, sep = "\r")); changed <- TRUE; next }
    old <- reg$Value[idx]; new <- it$value
    if (identical(old, new)) next
    others <- reg$Value[reg$Kind == it$kind & seq_len(nrow(reg)) != idx]
    if (!nzchar(old) || !nzchar(new) || old %in% cur_val[cur_kind == it$kind] || new %in% others) { reg$Value[idx] <- new; changed <- TRUE; next }
    snap <- new.env()
    n <- tryCatch(gulab_cascade_kind(store, it$kind, old, new, snap), error = function(e) {
      gulab_rollback(store, snap)
      showNotification(paste0("Could not update records that use '", old, "'; they were left unchanged and will be retried. ", conditionMessage(e)), type = "warning", duration = 12); NA_integer_ })
    if (is.na(n)) next
    reg$Value[idx] <- new; changed <- TRUE; moved_total <- moved_total + n
    if (n > 0L) gulab_cascade_audit(store, sub("^Vocab:", "", it$kind), old, new, n)
  }
  keep <- !(reg$Kind %in% c("Location", "UserID", "UserName")) | regk %in% paste(cur_kind, vapply(items, function(i) i$key, ""), sep = "\r")
  if (!all(keep)) { reg <- reg[keep, , drop = FALSE]; changed <- TRUE }
  if (changed) tryCatch(gulab_ref_write(store, reg), error = function(e) NULL)
  if (moved_total > 0L) showNotification(paste0(moved_total, " related record(s) were updated to match."), type = "message", duration = 8)
  invisible(moved_total)
}
gulab_after_save_cascade <- function(store, sheet_name, old_row = NULL, new_row = NULL, user_id_rename = NULL, user_name_rename = NULL) {
  invisible(tryCatch(gulab_reconcile_refs(store), error = function(e) 0L))
}


# ---- NAS (online) backup helpers (added by gulab_tips_backup) ----
gulab_online_backup_path_file <- function() file.path(DATA_ROOT, "system", "online_backup_path.txt")
gulab_online_backup_target <- function() {
  f <- gulab_online_backup_path_file()
  saved <- if (file.exists(f)) trimws(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "")) else ""
  if (nzchar(saved)) return(saved)
  Sys.getenv("GULAB_ONLINE_BACKUP", "@@nas_unc@@\\Requisitions_Inventory\\APP_backup\\GuLab_Live")
}
gulab_online_backup_set_target <- function(path) {
  path <- trimws(gsub("[\r\n]", "", as.character(path)[1L])); f <- gulab_online_backup_path_file()
  if (!nzchar(path)) { unlink(f); return("Backup address reset to the default.") }
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); writeLines(path, f, useBytes = TRUE)
  paste0("Backup address saved: ", path, ". The hourly task uses it from the next run.")
}
gulab_online_backup_log <- function() file.path(dirname(DATA_ROOT), "logs", "backup.log")
gulab_online_backup_hint <- function() {
  logs <- file.path(dirname(DATA_ROOT), "logs", c("robocopy_data.log", "robocopy_app.log", "robocopy_backups.log"))
  err <- unlist(lapply(logs[file.exists(logs)], function(f) grep("ERROR|Access is denied|being used", readLines(f, warn = FALSE), value = TRUE)))
  err <- trimws(gsub("\\s+", " ", utils::head(err, 3)))
  last <- gulab_online_backup_log(); txt <- if (file.exists(last)) utils::tail(readLines(last, warn = FALSE), 1L) else ""
  if (grepl("cannot reach", txt, fixed = TRUE)) return("- the NAS folder cannot be reached. Check the address and permissions.")
  paste("- the NAS was reached, but some files could not be copied (for example files open in Excel).", if (length(err)) paste("Details:", paste(err, collapse = " | ")) else "Details are in the logs folder: robocopy_data.log.")
}
gulab_online_backup_status <- function() {
  lg <- gulab_online_backup_log(); last <- if (file.exists(lg)) utils::tail(readLines(lg, warn = FALSE), 1L) else ""
  line <- if (!nzchar(last)) "No NAS backup has been recorded yet." else paste("Last NAS backup:", last)
  if (nzchar(last)) { when <- suppressWarnings(as.POSIXct(substr(last, 1, 19), format = "%Y-%m-%d %H:%M:%S")); if (!grepl("OK", last, fixed = TRUE)) line <- paste(line, gulab_online_backup_hint()) else if (!is.na(when) && difftime(Sys.time(), when, units = "hours") > 3) line <- paste(line, "- older than 3 hours, the hourly task may not be running.") }
  task <- if (.Platform$OS.type == "windows") { ok <- suppressWarnings(tryCatch(system2("schtasks", c("/Query", "/TN", shQuote("GuLab Online Backup")), stdout = FALSE, stderr = FALSE), error = function(e) 1L)); if (identical(as.integer(ok), 0L)) "Hourly backup task: scheduled." else "Hourly backup task: NOT found. Run GuLab_Admin.bat, option 8 (Keep GuLab running)." } else "Hourly backup task: use cron / the host scheduler (this server is not Windows)."
  list(line = line, task = task, target = gulab_online_backup_target())
}
gulab_online_backup_run <- function() {
  target <- gulab_online_backup_target(); lg <- gulab_online_backup_log(); dir.create(dirname(lg), recursive = TRUE, showWarnings = FALSE)
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S"); today <- format(Sys.Date(), "%Y-%m-%d")
  bat <- file.path(APP_ROOT, "tools", "Backup_GuLab_Online.bat"); if (!file.exists(bat)) bat <- file.path(APP_ROOT, "Backup_GuLab_Online.bat")
  if (.Platform$OS.type == "windows" && file.exists(bat)) {
    Sys.setenv(GULAB_DATA_ROOT = DATA_ROOT, GULAB_BACKUP_ROOT = BACKUP_ROOT)
    code <- suppressWarnings(tryCatch(shell(shQuote(bat), wait = TRUE, translate = FALSE), error = function(e) 1L))
    ok <- identical(as.integer(code), 0L); st <- gulab_online_backup_status()
    return(list(ok = ok, message = if (ok) "NAS backup finished." else paste("NAS backup failed. Details:", st$line)))
  }
  ok <- tryCatch({
    dir.create(target, recursive = TRUE, showWarnings = FALSE); if (!dir.exists(target)) stop("cannot reach destination")
    for (pair in list(c(DATA_ROOT, "data"), c(BACKUP_ROOT, "backups"))) {
      dest <- file.path(target, "current", pair[2]); unlink(dest, recursive = TRUE); dir.create(dest, recursive = TRUE, showWarnings = FALSE)
      file.copy(list.files(pair[1], full.names = TRUE, all.files = FALSE), dest, recursive = TRUE)
    }
    snap <- file.path(target, "snapshots", paste0("data_", today))
    if (!dir.exists(snap)) { dir.create(snap, recursive = TRUE, showWarnings = FALSE); file.copy(list.files(DATA_ROOT, full.names = TRUE), snap, recursive = TRUE) }
    TRUE
  }, error = function(e) FALSE)
  cat(now, if (ok) paste("OK: data and backups copied to", target) else paste("FAILED: cannot write to", target), "\n", file = lg, append = TRUE, sep = " ")
  list(ok = ok, message = if (ok) "NAS backup finished." else paste("NAS backup failed: cannot write to", target))
}

# gulab_sorted_settings: Settings tables open sorted A-Z by their first column (click a header to change).


# gulab_update_history: Settings > Data > Update history shows CHANGELOG.md.
gulab_update_history_ui <- function() {
  f <- file.path(APP_ROOT, "CHANGELOG.md")
  cur <- tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "")
  if (!file.exists(f)) return(p("No update history file was found."))
  x <- readLines(f, warn = FALSE, encoding = "UTF-8"); x <- x[nzchar(trimws(x))]
  blocks <- list(); b <- NULL
  for (ln in x) {
    if (grepl("^## ", ln)) { if (!is.null(b)) blocks[[length(blocks) + 1L]] <- b; b <- list(title = sub("^## +", "", ln), items = character()) }
    else if (!is.null(b)) b$items <- c(b$items, sub("^[-*] +", "", ln))
  }
  if (!is.null(b)) blocks[[length(blocks) + 1L]] <- b
  blocks <- utils::head(blocks, 40L)
  tagList(
    tags$style(HTML(".update-entry{padding:10px 14px;border:1px solid #e4e9f2;border-radius:10px;margin:10px 0;background:#fff}.update-entry h4{font-size:15px;margin:0 0 6px;display:flex;gap:8px;align-items:center}.update-current{font-size:11px;padding:2px 8px;border-radius:999px;background:#e7f6ee;color:#0a7a45}.update-entry ul{margin:0;padding-left:18px}.update-entry li{margin:2px 0}")),
    div(class = "settings-info-note", paste0("Current version: ", if (nzchar(cur)) paste0("v", cur) else "unknown", ". An administrator adds an entry with GuLab_Admin.bat, Release a new version.")),
    lapply(blocks, function(b) {
      is_cur <- nzchar(cur) && grepl(paste0("^v", gsub(".", "\\.", cur, fixed = TRUE), "([^0-9.]|$)"), b$title)
      div(class = "update-entry", h4(b$title, if (is_cur) span(class = "update-current", "Current")), tags$ul(lapply(b$items, function(t) tags$li(t))))
    }))
}
