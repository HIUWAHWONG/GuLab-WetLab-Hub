equipment_directory_ui <- function(id, store) {
    ns <- shiny::NS(id)
    manage <- has_permission(store, "Manage Inventory")
    shiny::div(class = "gulab-lab-equipment-page", page_header("Lab Equipment", "Lab assets and shared equipment resources"), shiny::tabsetPanel(id = ns("view"), shiny::tabPanel("Lab equipment", value = "lab", asset_module_ui(ns("lab"), list(title = "Lab equipment", sheet = "INV_Equipment", subtitle = "Equipment identity, responsibility and maintenance"), manage, can_add = inventory_can_add(store))), shiny::tabPanel("Freezer layouts", value = "layout", freezer_layout_ui(ns("layout"))), shiny::tabPanel("Shared and core equipment", value = "shared", shiny::div(class = "shared-directory-actions operational-actions", if (manage) 
        shiny::actionButton(ns("shared_edit"), "Edit", class = "btn-primary-soft", disabled = TRUE), shiny::actionButton(ns("shared_refresh"), "Refresh", class = "btn-light"), shiny::downloadButton(ns("export"), "Export CSV", class = "btn-secondary-soft"), shiny::span(class = "task-note", "Locally maintained directory. Select a row to edit.")), shiny::div(class = "asset-toolbar shared-directory-filters", shiny::selectInput(ns("source_type"), "Directory", c(`All resources` = "all", `Core facilities` = "Core", 
        `Shared equipment` = "Shared"), width = "100%"), shiny::uiOutput(ns("group_filter")), shiny::textInput(ns("search"), "Search", placeholder = "Equipment, manufacturer, location or usage", width = "100%")), shiny::div(class = "full-table-panel", DT::DTOutput(ns("table"))))))
}
equipment_directory_server <- function(id, store, active = function() TRUE) {
    shiny::moduleServer(id, function(input, output, session) {
        ns <- session$ns
        selected <- shiny::reactiveVal(NULL)
        editing <- shiny::reactiveVal(NULL)
        revision <- shiny::reactiveVal(0L)
        freezer_layout_server("layout", store, active = function() isTRUE(active()) && identical(input$view %||% "lab", "layout"))
        asset_module_server("lab", store, list(title = "Lab equipment", sheet = "INV_Equipment", subtitle = "Equipment identity, responsibility and maintenance"), active = function() isTRUE(active()) && identical(input$view %||% "lab", "lab"))
        directory <- shiny::reactive({
            shiny::req(isTRUE(active()))
            revision()
            get_sheet(store, "REF_Shared_Equipment")
        })
        output$group_filter <- shiny::renderUI({
            d <- directory()
            groups <- sort(unique(as.character(d[["Core / Building"]])))
            groups <- groups[!is.na(groups) & nzchar(groups)]
            value <- shiny::isolate(input$group %||% "all")
            if (!value %in% c("all", groups)) 
                value <- "all"
            shiny::selectInput(ns("group"), "Core / building", c(`All groups` = "all", stats::setNames(groups, groups)), selected = value, width = "100%")
        })
        filtered <- shiny::reactive({
            d <- directory()
            kind <- input$source_type %||% "all"
            group <- input$group %||% "all"
            query <- trimws(input$search %||% "")
            if (kind != "all") 
                d <- d[d[["Source Type"]] == kind, , drop = FALSE]
            if (group != "all") 
                d <- d[d[["Core / Building"]] == group, , drop = FALSE]
            if (nzchar(query)) 
                d <- d[inventory_search_mask(d, query), , drop = FALSE]
            d
        })
        output$table <- DT::renderDT({
            d <- strip_internal_columns(filtered())
            DT::datatable(d, rownames = FALSE, selection = "single", escape = TRUE, width = "100%", options = list(paging = FALSE, scrollY = "calc(100vh - 260px)", scrollX = TRUE, scrollCollapse = FALSE, dom = "ti", order = list(list(2, "asc")), deferRender = TRUE), class = "stripe hover")
        }, server = FALSE)
        shiny::observeEvent(input$table_rows_selected, {
            d <- filtered()
            i <- input$table_rows_selected
            if (length(i) == 1L && i > 0L && i <= nrow(d)) 
                selected(as.character(d[["Directory ID"]][i]))
            else selected(NULL)
        })
        shiny::observeEvent(list(input$source_type, input$group, input$search), selected(NULL), ignoreInit = TRUE)
        shiny::observe({
            key <- selected()
            d <- directory()
            session$sendCustomMessage("gulab.pcControls", list(controls = list(list(id = ns("shared_edit"), enabled = has_permission(store, "Manage Inventory") && !is.null(key) && sum(as.character(d[["Directory ID"]]) == key) == 1L, label = "Edit"))))
        })
        shiny::observeEvent(input$shared_refresh, {
            tryCatch({
                reload_sheet_from_disk(store, "REF_Shared_Equipment")
                selected(NULL)
                revision(revision() + 1L)
            }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error"))
        })
        shiny::observeEvent(input$shared_edit, {
            tryCatch({
                if (!has_permission(store, "Manage Inventory")) 
                  stop("You have view-only equipment access.")
                d <- directory()
                i <- which(as.character(d[["Directory ID"]]) == selected())
                if (length(i) != 1L) 
                  stop("Select one equipment record to edit.")
                row <- d[i, , drop = FALSE]
                editing(list(id = as.character(row[["Directory ID"]]), signature = module_file_signature(module_disk_path(store, "REF_Shared_Equipment"))))
                shiny::showModal(shiny::modalDialog(title = "Edit shared / core equipment", size = "l", easyClose = FALSE, row_form_ui(ns, d, row, locked_columns = "Directory ID", select_choices = list(`Source Type` = c("Core", "Shared"))), footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("shared_save"), "Save", class = "btn-primary"))))
            }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = 8))
        })
        shiny::observeEvent(input$shared_save, {
            tryCatch({
                if (!has_permission(store, "Manage Inventory")) 
                  stop("You have view-only equipment access.")
                state <- editing()
                if (is.null(state)) 
                  stop("Open an equipment record first.")
                d <- directory()
                i <- which(as.character(d[["Directory ID"]]) == state$id)
                if (length(i) != 1L) 
                  stop("This record is no longer available. Refresh the directory.")
                row <- collect_row_form(input, d, locked_columns = "Directory ID")
                if (!nzchar(trimws(as.character(row[["Equipment Name"]][1])))) 
                  stop("Equipment Name is required.")
                if (!as.character(row[["Source Type"]][1]) %in% c("Core", "Shared")) 
                  stop("Choose Core or Shared for Directory.")
                for (column in names(row)) d[[column]][i] <- row[[column]][1]
                shared_equipment_write(store, d, state$id, state$signature)
                editing(NULL)
                shiny::removeModal()
                revision(revision() + 1L)
                saved_notice("Shared equipment updated.")
            }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = 9))
        })
        output$export <- shiny::downloadHandler(filename = function() paste0("Shared_Equipment_", Sys.Date(), ".csv"), content = function(path) write.csv(strip_internal_columns(filtered()), path, row.names = FALSE, na = ""))
    })
}

pc_validate_record <- function(row,existing,exclude_row=NULL) {
  type<-trimws(as.character(row[['PC Type']][1] %||% ''))
  if(!type%in%c('Laptop','Desktop'))stop('Choose Laptop or Desktop for PC Type.')
  col<-pc_asset_column(row);asset<-if(is.na(col))'' else trimws(as.character(row[[col]][1] %||% ''))
  if(nzchar(asset)&&nrow(existing)){
    others<-existing
    if(!is.null(exclude_row)&&'.row_id'%in%names(others))others<-others[others$.row_id!=exclude_row,,drop=FALSE]
    keys<-if(is.na(col)||!col%in%names(others))character() else tolower(trimws(as.character(others[[col]])))
    if(tolower(asset)%in%keys)stop('This asset tag is already recorded. Edit the existing computer instead.')
  }
  invisible(TRUE)
}

pc_form_ui <- function(ns,template,values,store) {
  fields<-setdiff(names(template),c('Item ID','.row_id'))
  main<-intersect(c('PC Type','Application Date','Configuration Summary','Asset Tag','Asset Number','Assigned User','Storage Location'),fields)
  make<-function(group){
    mapped_ns<-function(id){
      if(grepl('^field_[0-9]+$',id)){i<-as.integer(sub('field_','',id));return(ns(paste0('field_',match(group[i],fields))))}
      ns(id)
    }
    row_form_ui(mapped_ns,template[,group,drop=FALSE],if(is.null(values))NULL else values[,group,drop=FALSE],select_choices=field_choices_for_columns(store,group))
  }
  shiny::tagList(
    shiny::p(class='task-note','Enter the request date and approximate configuration. Leave unknown asset details blank.'),
    make(main),
    shiny::tags$details(shiny::tags$summary('Model, service status and other details'),make(setdiff(fields,main))))
}

pc_asset_column <- function(x) intersect(c('Asset Tag','Asset Number'),names(x))[1L]

# One-time, backed-up rename for the computer directory: field "Asset Number" -> "Asset Tag" and category "PC" -> "Computers".
# Code accepts either column name, so a skipped or failed migration never breaks the page.
pc_asset_tag_initialize_data <- function(data_root,backup_root) {
  marker<-file.path(data_root,'system','Computers_Asset_Tag_2_1.rds')
  if(file.exists(marker))return(invisible(FALSE))
  targets<-c(pc='inventory/INV_PC.xlsx',defs='system/Inventory_Field_Definitions.xlsx',config='system/Workspace_Config.xlsx')
  sheets<-c(pc='INV_PC',defs='Inventory_Field_Definitions',config='Workspace_Config')
  if(!file.exists(file.path(data_root,targets[['pc']])))return(invisible(FALSE))
  lock<-paste0(marker,'.lock');dir.create(dirname(lock),recursive=TRUE,showWarnings=FALSE)
  if(!dir.create(lock,showWarnings=FALSE))return(invisible(FALSE))
  on.exit(unlink(lock,recursive=TRUE),add=TRUE)
  chars<-function(x){x<-strip_internal_columns(x);x[]<-lapply(x,function(v){v<-as.character(v);v[is.na(v)]<-'';v});x}
  changes<-list()
  pc<-chars(read_first_sheet(file.path(data_root,targets[['pc']])))
  if('Asset Number'%in%names(pc)&&!'Asset Tag'%in%names(pc)){names(pc)[names(pc)=='Asset Number']<-'Asset Tag';changes$pc<-pc}
  f<-file.path(data_root,targets[['defs']])
  if(file.exists(f)){
    d<-chars(read_first_sheet(f))
    if(all(c('Field Name','Used In','Definition / Use')%in%names(d))&&!'Asset Tag'%in%d[['Field Name']]){
      i<-which(d[['Field Name']]=='Asset Number'&grepl('PC',d[['Used In']],fixed=TRUE))[1L]
      if(!is.na(i)){
        text<-'Institutional asset tag of the computer; not the internal Item ID.'
        if(identical(trimws(d[['Used In']][i]),'PC')){d[['Field Name']][i]<-'Asset Tag';d[['Definition / Use']][i]<-text}
        else{
          row<-d[i,,drop=FALSE];row[['Field Name']]<-'Asset Tag';row[['Used In']]<-'PC';row[['Definition / Use']]<-text
          d[['Used In']][i]<-trimws(gsub('(^|; *)PC( *;|$)','\\1',d[['Used In']][i]));d[['Used In']][i]<-sub('^; *','',d[['Used In']][i])
          d<-rbind(d,row)
        }
        changes$defs<-d
      }
    }
  }
  f<-file.path(data_root,targets[['config']])
  if(file.exists(f)){
    d<-chars(read_first_sheet(f))
    if(all(c('Category Key','Display Name')%in%names(d))){i<-which(d[['Category Key']]=='pc'&d[['Display Name']]=='PC');if(length(i)){d[['Display Name']][i]<-'Computers';changes$config<-d}}
  }
  if(length(changes)){
    backup<-file.path(backup_root,'computers_asset_tag',paste0(format(Sys.time(),'%Y%m%d_%H%M%S'),'_',sample.int(999999,1)))
    staged<-tempfile('computers_asset_tag_');dir.create(staged);on.exit(unlink(staged,recursive=TRUE),add=TRUE)
    for(k in names(changes)){
      rel<-targets[[k]];tmp<-file.path(staged,rel);dir.create(dirname(tmp),recursive=TRUE,showWarnings=FALSE)
      write_module_file(changes[[k]],tmp,sheets[[k]])
      bk<-file.path(backup,rel);dir.create(dirname(bk),recursive=TRUE,showWarnings=FALSE)
      if(!file.copy(file.path(data_root,rel),bk))stop('Could not back up ',rel,' before renaming Asset Number.')
    }
    installed<-character()
    tryCatch({for(k in names(changes)){rel<-targets[[k]];installed<-c(installed,rel);if(!file.copy(file.path(staged,rel),file.path(data_root,rel),overwrite=TRUE))stop('Could not install ',rel)}},
      error=function(e){for(rel in rev(installed)){bk<-file.path(backup,rel);if(file.exists(bk))file.copy(bk,file.path(data_root,rel),overwrite=TRUE)};stop(conditionMessage(e),' Previous files were restored.')})
  }
  saveRDS(list(version='2.1',installed=Sys.time()),marker)
  invisible(length(changes)>0L)
}

# Register the new directories when an existing deployment uses an external data root.
# Existing inventory and financial workbooks are not replaced by the bundled snapshot.
equipment_initialize_data <- function(data_root,app_root,backup_root) {
  bundled<-normalizePath(file.path(app_root,'data'),winslash='/',mustWork=TRUE)
  data_root<-normalizePath(data_root,winslash='/',mustWork=FALSE)
  if(identical(data_root,bundled))return(invisible(FALSE))
  dir.create(data_root,recursive=TRUE,showWarnings=FALSE)
  marker<-file.path(data_root,'system','Equipment_PC_Directory_1_4.rds')
  if(file.exists(marker)&&all(file.exists(file.path(data_root,c('inventory/INV_PC.xlsx','reference/Shared_Equipment.xlsx')))))return(invisible(FALSE))
  lock<-paste0(marker,'.lock');dir.create(dirname(lock),recursive=TRUE,showWarnings=FALSE)
  if(!dir.create(lock,showWarnings=FALSE))stop('The equipment directories are being initialized by another process. Retry after it finishes.')
  on.exit(unlink(lock,recursive=TRUE),add=TRUE)
  changes<-list()
  for(rel in c('inventory/INV_PC.xlsx','reference/Shared_Equipment.xlsx'))if(!file.exists(file.path(data_root,rel)))changes[[rel]]<-list(copy=file.path(bundled,rel))
  chars<-function(x){x<-strip_internal_columns(x);x[]<-lapply(x,function(v){v<-as.character(v);v[is.na(v)]<-'';v});x}
  append_row<-function(df,row){for(n in setdiff(names(row),names(df)))df[[n]]<-rep('',nrow(df));for(n in setdiff(names(df),names(row)))row[[n]]<-'';rbind(df,row[,names(df),drop=FALSE])}
  for(name in c('Workspace_Config','ControlTable','Inventory_Field_Definitions','ID_Counters')){
    rel<-file.path('system',paste0(name,'.xlsx'));target<-file.path(data_root,rel);seed<-chars(read_first_sheet(file.path(bundled,rel)))
    old<-if(file.exists(target))chars(read_first_sheet(target))else seed[0,,drop=FALSE];d<-old
    for(n in setdiff(names(seed),names(d)))d[[n]]<-rep('',nrow(d))
    if(name=='ControlTable'){
      for(n in names(seed))for(value in unique(seed[[n]][nzchar(seed[[n]])]))if(!value%in%d[[n]]){
        slot<-which(!nzchar(d[[n]]))[1L]
        if(is.na(slot)){d<-append_row(d,as.data.frame(stats::setNames(as.list(rep('',ncol(d))),names(d)),check.names=FALSE));slot<-nrow(d)}
        d[[n]][slot]<-value
      }
    }else{
      key<-switch(name,Workspace_Config='Category Key',Inventory_Field_Definitions='Field Name',ID_Counters='Data Module')
      rows<-if(name=='Workspace_Config')which(seed[[key]]=='pc')else seq_len(nrow(seed))
      for(i in rows)if(!seed[[key]][i]%in%d[[key]])d<-append_row(d,seed[i,,drop=FALSE])
      if(name=='ID_Counters')for(i in seq_len(nrow(d))){
        module<-d[['Data Module']][i];if(!nzchar(module))next
        candidates<-file.path(data_root,c('inventory','workflow','system'),paste0(module,'.xlsx'));file<-candidates[file.exists(candidates)]
        maximum<-suppressWarnings(as.numeric(d[['Last Number']][i]));if(!is.finite(maximum))maximum<-0
        if(length(file)){values<-unlist(chars(read_first_sheet(file[1])),use.names=FALSE);pattern<-paste0('^GULAB-',d$Prefix[i],'-[0-9]{8}$');ids<-values[grepl(pattern,values)];if(length(ids))maximum<-max(maximum,as.numeric(sub('^.*-','',ids)))}
        d[['Last Number']][i]<-as.character(maximum);d[['Next ID Preview']][i]<-sprintf('GULAB-%s-%08d',d$Prefix[i],as.integer(maximum)+1L)
      }
    }
    if(!identical(old,d))changes[[rel]]<-list(data=d,sheet=name)
  }
  backup<-file.path(backup_root,'equipment_pc_setup',paste0(format(Sys.time(),'%Y%m%d_%H%M%S'),'_',sample.int(999999,1)))
  staged<-tempfile('equipment_pc_setup_');dir.create(staged);on.exit(unlink(staged,recursive=TRUE),add=TRUE)
  for(rel in names(changes)){
    tmp<-file.path(staged,rel);dir.create(dirname(tmp),recursive=TRUE,showWarnings=FALSE);entry<-changes[[rel]]
    if(!is.null(entry$copy)){if(!file.copy(entry$copy,tmp))stop('Could not prepare the new directory.')}else write_module_file(entry$data,tmp,entry$sheet)
    dest<-file.path(data_root,rel)
    if(file.exists(dest)){bk<-file.path(backup,rel);dir.create(dirname(bk),recursive=TRUE,showWarnings=FALSE);if(!file.copy(dest,bk))stop('Could not back up the existing directory settings.')}
  }
  changed<-character()
  tryCatch({for(rel in names(changes)){
    dest<-file.path(data_root,rel);dir.create(dirname(dest),recursive=TRUE,showWarnings=FALSE)
    changed<-c(changed,rel);if(!file.copy(file.path(staged,rel),dest,overwrite=TRUE))stop('Could not install ',rel)
  }},error=function(e){for(rel in rev(changed)){bk<-file.path(backup,rel);dest<-file.path(data_root,rel);if(file.exists(bk))file.copy(bk,dest,overwrite=TRUE)else unlink(dest)};stop(conditionMessage(e),' Previous settings were restored.')})
  dir.create(dirname(marker),recursive=TRUE,showWarnings=FALSE);saveRDS(list(version='1.4',installed=Sys.time()),marker)
  invisible(length(changes)>0L)
}

# GuLab locally maintained shared equipment 1.3.0
shared_equipment_write <- function(store, d, record_id, signature, copy_file = file.copy) {
    if (!has_permission(store, "Manage Inventory")) 
        stop("You have view-only equipment access.")
    path <- module_disk_path(store, "REF_Shared_Equipment")
    lock <- paste0(path, ".saving")
    if (!dir.create(lock, showWarnings = FALSE)) 
        stop("Another equipment save is in progress. Refresh and retry.")
    on.exit(unlink(lock, recursive = TRUE), add = TRUE)
    assert_module_current(store, "REF_Shared_Equipment")
    if (!identical(module_file_signature(path), signature)) 
        stop("Shared equipment changed while this form was open. Refresh and review again.")
    if (anyDuplicated(as.character(d[["Directory ID"]]))) 
        stop("Directory ID must remain unique. No equipment was saved.")
    folder <- file.path(store$backup_root, "shared_equipment_changes", paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", sample.int(999999L, 1L)))
    dir.create(folder, recursive = TRUE)
    before <- unname(tools::md5sum(path))
    backup <- file.path(folder, "Shared_Equipment.before.xlsx")
    if (!file.copy(path, backup) || !identical(before, unname(tools::md5sum(backup)))) 
        stop("Could not verify the equipment backup. Nothing was saved.")
    stage <- tempfile("shared_equipment_", dirname(path), ".xlsx")
    on.exit(unlink(stage), add = TRUE)
    write_verified_workflow_file(d, stage, "REF_Shared_Equipment")
    if (!identical(before, unname(tools::md5sum(path)))) 
        stop("Shared equipment changed during preparation. Refresh and retry.")
    tryCatch({
        if (!copy_file(stage, path, overwrite = TRUE) || !identical(unname(tools::md5sum(stage)), unname(tools::md5sum(path)))) 
            stop("Could not verify the equipment save.")
    }, error = function(e) {
        restored <- file.copy(backup, path, overwrite = TRUE) && identical(before, unname(tools::md5sum(path)))
        stop(conditionMessage(e), if (restored) 
            " Original file restored."
        else paste("Restore backup at", folder))
    })
    store$sheets[["REF_Shared_Equipment"]] <- d
    update_module_signature(store, "REF_Shared_Equipment")
    store$dirty <- FALSE
    store$last_saved <- Sys.time()
    safe_append_audit_log(store, "Edit shared equipment", "REF_Shared_Equipment", record_id, details = "Reviewed local directory edit")
    invisible(d)
}
