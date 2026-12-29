local({ f <- file.path("R", "boot_profile.R"); if (file.exists(f)) source(f, local = FALSE, encoding = "UTF-8") })
if (exists("gulab_prof_mark")) gulab_prof_mark("process start (R up)")
# Check (and silently install) missing R packages before anything is loaded; fails soft when offline. See R/deps.R.
local({ f <- file.path("R", "deps.R"); if (file.exists(f)) { source(f, local = TRUE, encoding = "UTF-8"); tryCatch(gulab_ensure_dependencies(), error = function(e) message("[deps] check skipped: ", conditionMessage(e))) } })
if (exists("gulab_prof_mark")) gulab_prof_mark("dependency check")
library(shiny)
library(bslib)
library(DT)
library(readxl)
library(openxlsx)
library(dplyr)
library(stringr)
library(lubridate)
if (exists("gulab_prof_mark")) gulab_prof_mark("library() x8")

source("R/site_config.R", local = TRUE, encoding = "UTF-8")
source("R/data_store.R", local = TRUE)
source("R/fast_store.R", local = TRUE)
source_site("R/ui_helpers.R")
source_site("R/auth.R")
source_site("R/auth_policy.R")
source_site("R/module_computers_import.R")
source_site("R/module_computers.R")
source_site("R/module_asset.R")
source_site("R/module_inventory.R")
source_site("R/module_count.R")
source_site("R/module_stock_link.R")
source_site("R/requisition_phase2.R")
source_site("R/order_service.R")
source_site("R/comp_table.R")
source_site("R/domain_requisitions.R")
source_site("R/module_requisitions.R")
source_site("R/module_help.R")  # gulab_help
source_site("R/module_erp_flow.R")
source_site("R/erp_suppliers.R")
source_site("R/erp_credentials.R")
source_site("R/erp_queue.R")
source_site("R/erp_cred_command.R")
source_site("R/module_equipment_directory.R")
source_site("R/alarmform.R")
source_site("R/module_funding_projects.R")
source_site("R/module_disposal.R")
source_site("R/module_reports.R")
source_site("R/module_settings.R")
source_site("R/module_lookup_lists.R")
source_site("R/module_notices.R")
source_site("R/ln2_slots.R")
source_site("R/cell_line_qc.R")
source_site("R/ln2_cell_link.R")
source_site("R/cell_pdx_split.R")
source_site("R/namelib.R")
source_site("R/spatial_service.R")
source_site("R/comp_grid.R")
source_site("R/module_ln2.R")
source_site("R/phase3.R")
source_site("R/phase4.R")
source_site("R/inventory_policy.R")   # v1.10.0
source_site("R/module_protocols.R")
source_site("R/module_dashboard.R")
source_site("R/xook_mount.R")
source_site("R/module_upgrade.R")
source_site("R/stay_signed_in.R")
source_site("R/startup_tuning.R")
if (exists("gulab_prof_mark")) gulab_prof_mark("source R/*.R")

options(shiny.maxRequestSize = 100 * 1024^2)

APP_TITLE <- "Gu Lab Wet Lab Hub"
APP_VERSION <- tryCatch({v <- trimws(readLines("VERSION", n = 1L, warn = FALSE)); if (length(v) && nzchar(v)) v else "1.0"}, error = function(e) "1.0")  # gulab_release_tools: read from the VERSION file

env_or_default <- function(name, default) {
  value <- trimws(Sys.getenv(name, ""))
  if (nzchar(value)) value else default
}

APP_ROOT <- normalizePath(env_or_default("GULAB_APP_ROOT", getwd()), winslash = "/", mustWork = FALSE)
DATA_ROOT <- normalizePath(env_or_default("GULAB_DATA_ROOT", file.path(APP_ROOT, "data")), winslash = "/", mustWork = FALSE)
BACKUP_ROOT <- normalizePath(env_or_default("GULAB_BACKUP_ROOT", file.path(APP_ROOT, "backups")), winslash = "/", mustWork = FALSE)
source("R/boot_guard.R", local = TRUE)
tryCatch(gulab_boot_guard(APP_ROOT, DATA_ROOT), error = function(e) NULL)   # undo a silent update that cannot start

DATA_FILES <- c(
  Requisitions = file.path("workflow", "Requisitions.xlsx"),
  Funding_Projects = file.path("system", "Funding_Projects.xlsx"),
  Usage = file.path("workflow", "Usage.xlsx"),
  Disposal = file.path("workflow", "Disposal.xlsx"),
  INV_Primers = file.path("inventory", "INV_Primers.xlsx"),
  INV_Plasmids = file.path("inventory", "INV_Plasmids.xlsx"),
  INV_Antibodies = file.path("inventory", "INV_Antibodies.xlsx"),
  INV_Cell_Lines = file.path("inventory", "INV_Cell_Lines.xlsx"),
  INV_PDX_Models = file.path("inventory", "INV_PDX_Models.xlsx"),
  INV_Reagents = file.path("inventory", "INV_Reagents.xlsx"),
  INV_Kits = file.path("inventory", "INV_Kits.xlsx"),
  INV_Consumables = file.path("inventory", "INV_Consumables.xlsx"),
  INV_Equipment = file.path("inventory", "INV_Equipment.xlsx"),
  INV_PC = file.path("inventory", "INV_PC.xlsx"),
  REF_Shared_Equipment = file.path("reference", "Shared_Equipment.xlsx"),
  ControlTable = file.path("system", "ControlTable.xlsx"),
  Inventory_Field_Definitions = file.path("system", "Inventory_Field_Definitions.xlsx"),
  Locations = file.path("system", "Locations.xlsx"),
  Item_Info = file.path("system", "Item_Info.xlsx"),
  User_Access = file.path("system", "User_Access.xlsx"),
  Role_Permissions = file.path("system", "Role_Permissions.xlsx"),
  ID_Counters = file.path("system", "ID_Counters.xlsx"),
  Workspace_Config = file.path("system", "Workspace_Config.xlsx")
)

if (exists("gulab_prof_mark")) gulab_prof_mark("config + boot guard")
tryCatch(gulab_fast_init(DATA_ROOT, DATA_FILES, BACKUP_ROOT, APP_ROOT, watch = TRUE), error = function(e) warning("Fast data store is off: ", conditionMessage(e), call. = FALSE))   # v1.7.6
if (exists("gulab_prof_mark")) gulab_prof_mark("fast store init")
equipment_initialize_data(DATA_ROOT,APP_ROOT,BACKUP_ROOT)
tryCatch(cell_pdx_split_initialize_data(DATA_ROOT,BACKUP_ROOT),error=function(e)warning("Cell Lines / PDX Models split was not applied: ",conditionMessage(e),call.=FALSE))
tryCatch(pc_asset_tag_initialize_data(DATA_ROOT,BACKUP_ROOT),error=function(e)warning("Computers / Asset Tag update was not applied: ",conditionMessage(e),call.=FALSE))
funding_initialize_registry(DATA_ROOT)
tryCatch(requisition_status_migrate(DATA_ROOT,BACKUP_ROOT),error=function(e)warning("Requested status update was not applied: ",conditionMessage(e),call.=FALSE))

if (exists("gulab_prof_mark")) gulab_prof_mark("data migrations (init_data x5)")
# Shared by sessions in one Shiny process. Excel files remain authoritative;
# a changed file stamp invalidates the overview on the next sign-in or refresh.
OVERVIEW_CACHE <- new.env(parent = emptyenv())

asset_definitions <- list(
  primers = list(
    title = "Primers & Oligos", sheet = "INV_Primers", icon = "DNA",
    subtitle = "Primers, sequencing oligos, probes and guide oligos"
  ),
  plasmids = list(
    title = "Plasmids", sheet = "INV_Plasmids", icon = "PL",
    subtitle = "Construct identity, DNA stock and storage"
  ),
  antibodies = list(
    title = "Antibodies", sheet = "INV_Antibodies", icon = "AB",
    subtitle = "Flow, WB, IF and conjugated antibody inventory"
  ),
  cell_lines = list(
    title = "Cell Lines", sheet = "INV_Cell_Lines", icon = "CL",
    subtitle = "Cell line identity, QC and cryostock",
    xenograft_default = "N"
  ),
  pdx = list(
    title = "PDXs", sheet = "INV_PDX_Models", icon = "PX",
    subtitle = "PDX samples and PDX-derived cells: mouse passage, freeze passage and available material",
    xenograft_default = "Y"
  ),
  reagents = list(
    title = "Reagents", sheet = "INV_Reagents", icon = "RG",
    subtitle = "Chemicals, buffers, enzymes, media and supplements"
  ),
  kits = list(
    title = "Kits", sheet = "INV_Kits", icon = "KT",
    subtitle = "Assay kits, remaining capacity and expiration"
  ),
  consumables = list(
    title = "Consumables", sheet = "INV_Consumables", icon = "CS",
    subtitle = "Tubes, tips, plates and disposable supplies"
  ),
  equipment = list(
    title = "Equipment", sheet = "INV_Equipment", icon = "EQ",
    subtitle = "Equipment status, maintenance and responsibility"
  ),
  pc = list(title="Computers",sheet="INV_PC",icon="PC",subtitle="Application date, configuration, asset tag, user and location")
)

tryCatch(ln2_initialize_locations(DATA_ROOT,BACKUP_ROOT),error=function(e)warning("LN2 tank locations were not updated: ",conditionMessage(e),call.=FALSE))
tryCatch(ln2_slots_seed(),error=function(e)warning("Tank box maps were not loaded: ",conditionMessage(e),call.=FALSE))
tryCatch(inventory_category_initialize_data(DATA_ROOT,BACKUP_ROOT,asset_definitions),error=function(e)warning("Category column was not added: ",conditionMessage(e),call.=FALSE))
tryCatch(cell_line_initialize_data(DATA_ROOT,BACKUP_ROOT),error=function(e)warning("Cell line columns were not added: ",conditionMessage(e),call.=FALSE))
tryCatch(requisition_category_initialize(DATA_ROOT,BACKUP_ROOT),error=function(e)warning("Requisition Category was not backfilled: ",conditionMessage(e),call.=FALSE))
tryCatch(phase3_initialize_data(DATA_ROOT,BACKUP_ROOT),error=function(e)warning("Phase 3 columns were not added: ",conditionMessage(e),call.=FALSE))

# Cross-module Quick Find used on the dashboard.
# Every space-separated term must be present somewhere in the same record.
# This allows searches such as "PAX5 CST" or a primer sequence without requiring
# colleagues to know which inventory column contains the value.
search_inventory_records <- function(sheets, definitions, query, category = "__ALL__", location = "__ALL__", stock = "any") {
  query <- str_squish(query %||% "")
  empty <- data.frame(
    Category = character(), Item = character(), Available = character(),
    Location = character(), Identifier = character(), `Matched information` = character(),
    .asset_key = character(), .row_id = integer(), .item_id = character(),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  if (!nzchar(query)) return(empty)

  keys <- names(definitions)
  if (!identical(category, "__ALL__") && category %in% keys) keys <- category

  results <- lapply(keys, function(key) {
    definition <- definitions[[key]]
    df <- sheets[[definition$sheet]]
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(NULL)
    if (!is.null(definition$row_filter)) df <- definition$row_filter(df)
    if (nrow(df) == 0) return(NULL)

    mask <- inventory_search_mask(df, query)
    if (!identical(location, "__ALL__")) {
      loc_text <- inventory_location_text(df)
      mask <- mask & grepl(tolower(location), tolower(loc_text), fixed = TRUE)
    }
    if (!identical(stock, "any")) {
      mask <- mask & inventory_stock_mask(df, stock, definition$title)
    }
    if (!any(mask)) return(NULL)

    hit_df <- df[mask, , drop = FALSE]
    labels <- tryCatch(record_label(hit_df), error = function(e) paste("Record", seq_len(nrow(hit_df))))
    id_col <- find_col(hit_df, c("^Item ID$", "^Equipment ID$"))
    item_ids <- if (!is.null(id_col)) trimws(as.character(hit_df[[id_col]])) else rep("", nrow(hit_df))

    data.frame(
      Category = definition$title,
      Item = labels,
      Available = inventory_availability_text(hit_df),
      Location = inventory_location_text(hit_df),
      Identifier = inventory_identifier_text(hit_df),
      `Matched information` = inventory_match_details(hit_df, query),
      .asset_key = rep(key, nrow(hit_df)),
      .row_id = hit_df$.row_id,
      .item_id = item_ids,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })

  out <- bind_rows(results)
  if (!nrow(out)) return(empty)
  out <- out[order(out$Category, out$Item), , drop = FALSE]
  head(out, 250)
}

location_inventory_records <- function(sheets, definitions, main_code) {
  empty <- data.frame(
    Category = character(), Item = character(), Available = character(),
    `Location Code` = character(), Identifier = character(),
    .asset_key = character(), .item_id = character(),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  results <- lapply(names(definitions), function(key) {
    definition <- definitions[[key]]
    df <- sheets[[definition$sheet]]
    if (is.null(df) || !is.data.frame(df) || !nrow(df)) return(NULL)
    if (!is.null(definition$row_filter)) df <- definition$row_filter(df)
    loc_col <- inventory_primary_location_column(df)
    if (is.null(loc_col) || !nrow(df)) return(NULL)
    df <- df[inventory_location_code_matches(df[[loc_col]], main_code), , drop = FALSE]
    if (!nrow(df)) return(NULL)
    labels <- tryCatch(record_label(df), error = function(e) paste("Record", seq_len(nrow(df))))
    id_col <- find_col(df, c("^Item ID$", "^Equipment ID$"))
    item_ids <- if (!is.null(id_col)) trimws(as.character(df[[id_col]])) else rep("", nrow(df))
    data.frame(
      Category = definition$title,
      Item = labels,
      Available = inventory_availability_text(df),
      `Location Code` = as.character(df[[loc_col]]),
      Identifier = inventory_identifier_text(df),
      .asset_key = rep(key, nrow(df)), .item_id = item_ids,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  })
  out <- dplyr::bind_rows(results)
  if (!nrow(out)) return(empty)
  out[order(out$Category, out$Item), , drop = FALSE]
}

all_inventory_locations <- function(sheets, definitions) {
  values <- unlist(lapply(definitions, function(definition) {
    df <- sheets[[definition$sheet]]
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(character())
    if (!is.null(definition$row_filter)) df <- definition$row_filter(df)
    inventory_location_filter_values(df)
  }), use.names = FALSE)
  sort(unique(values[nzchar(values) & !is.na(values)]))
}

nav_button <- function(input_id, label, page, active_page, short = NULL) {
  actionButton(
    input_id,
    label = span(class = "nav-label", label),
    class = paste(
      "nav-link-btn",
      if (identical(active_page, page)) "is-active" else ""
    )
  )
}

ui <- fluidPage(
  theme = bs_theme(
    version = 5,
    bg = "#F5F7FB",
    fg = "#182033",
    primary = "#3157D5",
    secondary = "#65718A",
    base_font = font_collection("Inter", "Segoe UI", "Arial", "sans-serif")
  ),
  tags$head(
    tags$script(src='computers-ui.js?v=1.3.0', defer=NA),
    tags$script(src = 'remember-account.js?v=2', defer = NA),
    tags$script(src = 'stay-signed-in.js?v=1', defer = NA),
    tags$style(HTML(".inventory-unit-picker{min-width:100px;max-width:180px;width:100%;padding:4px;border:1px solid #3157d5;border-radius:5px;background:white}#main_page{max-width:none!important;width:100%;margin-left:0!important;margin-right:0!important}.reports-page,.disposal-page{width:100%;min-width:0}.reports-page>.card,.reports-page>.bslib-card,.disposal-page>.full-table-panel{width:100%;min-width:0;height:auto!important}.reports-page .card-body{min-width:0}.reports-page .dataTables_wrapper,.disposal-page .dataTables_wrapper{width:100%;min-width:0}.dashboard-metric-heading{display:flex;align-items:center;justify-content:space-between;gap:8px}.dashboard-metric-preview{border:1px solid #dbe3f1;background:#f6f9ff;color:#3157d5;border-radius:5px;font-size:11px;padding:3px 8px;line-height:1.4;white-space:nowrap}.dashboard-preview-metrics .metric-card{min-height:112px}.dashboard-preview-metrics .metric-value{margin-top:5px}")), 
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(
      rel = "icon", 
      type = "image/x-icon", 
      href = "favicon.ico"
      ),
    tags$script(src="notices.js?v=1"),
    tags$script(src="req-extras.js?v=5"),
    tags$script(src="field-tips.js?v=1"),
    tags$script(src="cell-clip.js?v=1"),
    tags$script(src="settings-align.js?v=1"),
    tags$script(src="ui-polish.js?v=2"),
    tags$script(src="live-sync.js?v=1"),
    tags$script(src = "gulab-polish.js?v=1", defer = NA),
    tags$script(src = "phase3.js?v=1", defer = NA),
    tags$link(rel = "stylesheet", href = paste0("dropzone.css?v=", tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0"))),
    tags$script(src = paste0("dropzone.js?v=", tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0")), defer = NA),
    tags$link(rel = "stylesheet", href = paste0("gulab-core.css?v=", tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0"))),
    tags$script(src = paste0("gulab-core.js?v=", tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0")), defer = NA),
    tags$script(src = paste0("phase4.js?v=", tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0")), defer = NA),
    tags$script(HTML("Shiny.addCustomMessageHandler('gulab.clickWhenReady',function(id){var n=0,h=setInterval(function(){var b=document.getElementById(id);if(b||++n>50){clearInterval(h);if(b)b.click();}},100);});")),
    tags$script(src="list-focus.js?v=2",defer=NA),
    tags$script(HTML(
      "Shiny.addCustomMessageHandler('toggle-count-apply', function(x) { var el = document.getElementById(x.id); if (el) el.disabled = !x.enabled; });
       function adjustVisibleTables() {
         setTimeout(function() {
           if (window.jQuery && $.fn.dataTable) {
             $.fn.dataTable.tables({visible:true, api:true}).columns.adjust();
             installColumnResizers();
           }
         }, 80);
       }
       function installColumnResizers() {
         if (!window.jQuery) return;
         $('.dataTables_wrapper table.dataTable thead th').each(function() {
           var th = $(this);
           if (th.find('.dt-col-resizer').length) return;
           th.css('position', 'relative');
           th.append('<span class=\"dt-col-resizer\" title=\"Drag to resize column\"></span>');
         });
       }
       $(document).on('mousedown', '.dt-col-resizer', function(e) {
         e.preventDefault();
         e.stopPropagation();
         var handle = $(this);
         var th = handle.closest('th');
         var wrapper = th.closest('.dataTables_wrapper');
         var index = th.index();
         var startX = e.pageX;
         var startWidth = th.outerWidth();
         $('body').addClass('dt-resizing');
         $(document).on('mousemove.dtResize', function(ev) {
           var width = Math.max(64, startWidth + ev.pageX - startX);
           wrapper.find('table.dataTable').each(function() {
             $(this).find('tr').each(function() {
               $(this).children().eq(index).css({
                 width: width + 'px',
                 minWidth: width + 'px',
                 maxWidth: width + 'px'
               });
             });
           });
         });
         $(document).on('mouseup.dtResize', function() {
           $('body').removeClass('dt-resizing');
           $(document).off('.dtResize');
         });
       });
       $(document).on('click', '.dt-col-resizer', function(e) {
         e.preventDefault();
         e.stopPropagation();
       });
       $(document).on('shown.bs.tab shown.bs.collapse', adjustVisibleTables);
       $(document).on('shiny:value', function(event) { if ($(event.target).find('.dataTable').length || $(event.target).hasClass('datatables')) adjustVisibleTables(); });
       $(window).on('resize', adjustVisibleTables);"
    )),
    tags$script(HTML(
      "(function() {
        var categoryTimer;
        function categoryNote(message) {
          var note = document.getElementById('inventory-loading-note');
          if (note) { note.textContent = message; note.style.display = 'block'; }
        }
        function clearCategoryNote() {
          clearTimeout(categoryTimer);
          var note = document.getElementById('inventory-loading-note');
          if (note) note.style.display = 'none';
        }
        function bindLoadingHandlers() {
          if (!window.jQuery) return setTimeout(bindLoadingHandlers, 50);
          $(document).on('change', '#inventory-category', function() {
            categoryNote('Loading selected category...');
            clearTimeout(categoryTimer);
            categoryTimer = setTimeout(function() {
              categoryNote('This category is taking longer than expected. You can select it again.');
            }, 15000);
          });
          $(document).on('shiny:value shiny:error', function(event) {
            var id = event.target && event.target.id || '';
            if (id === 'main_page') {
              var initial = document.getElementById('initial-loading');
              if (initial) initial.style.display = 'none';
            }
            if (/^inventory-asset_.*-table$/.test(id)) clearCategoryNote();
          });
        }
        bindLoadingHandlers();
        setTimeout(function() {
          var initial = document.getElementById('initial-loading');
          if (initial && initial.style.display !== 'none') {
            initial.textContent = 'The sign-in page is taking longer than expected. Please check the server window.';
          }
        }, 15000);
      })();"
    ))
  ),
  div(id = "initial-loading", class = "initial-loading", role = "status", "Opening Gu Lab Wet Lab Hub..."),
  div(
    class = "app-shell",
    tags$aside(
      class = "app-sidebar",
      div(
        class = "sidebar-brand",
        span(class = "brand-mark", "GL"),
        div(
          class = "brand-copy",
          div(class = "brand-name", APP_TITLE),
          div(class = "version-label", paste("Version", APP_VERSION))
        )
      ),
      div(class = "sidebar-scroll", uiOutput("sidebar_nav")),
      div(
        class = "sidebar-footer",
        div(span(class = "status-dot"), span("Excel modules connected")),
        tags$small("Auto-save, audit history and daily first-change backups")
      )
    ),
    tags$main(
      class = "app-main",
      div(
        class = "topbar",
        div(
          class = "topbar-copy",
          span(class = "topbar-eyebrow", "GU LAB"),
          uiOutput("topbar_title", inline = TRUE)
        ),
        uiOutput("global_search_bar"),
        div(
          class = "topbar-actions",
          uiOutput("current_user", inline = TRUE),
          uiOutput("fast_sync_dot", inline = TRUE),
          span(class = "save-indicator", uiOutput("save_status", inline = TRUE))
        )
      ),
      div(class = "content-wrap", uiOutput("main_page"))
    )
  )
)

server <- function(input, output, session) {
  if (exists("gulab_prof_mark")) { gulab_prof_mark("server() entered"); session$onFlushed(function() { gulab_prof_mark("first UI flush"); gulab_prof_report() }, once = TRUE) }
  tryCatch(gulab_apply_list_overrides(), error = function(e) NULL)
  store <- create_data_store(DATA_ROOT, DATA_FILES, BACKUP_ROOT)
  if (exists("gulab_prof_mark")) gulab_prof_mark("create_data_store")
  # Date rollover (incl. New Year): a long-open session re-reads the date every minute, and date-based views refresh when it changes.
  store$today <- Sys.Date()
  observe({ invalidateLater(60000, session); d <- Sys.Date(); if (!identical(isolate(store$today), d)) store$today <- d })
  store$slots_rev <- 0L   # bumped by the LN2 module after every slot change so every other page recalculates
  observe({
    invalidateLater(15000, session)
    st <- tryCatch(store$signatures, error = function(e) NULL); if (is.null(st)) return()
    stale <- any(vapply(names(st), function(nm) { cur <- tryCatch(module_file_signature(module_disk_path(store, nm)), error = function(e) NA_character_); !is.na(cur) && !is.na(st[[nm]]) && !identical(cur, st[[nm]]) }, logical(1)))
    session$sendCustomMessage("gulab.stale", list(stale = isTRUE(stale)))
  })
  observeEvent(TRUE, tryCatch({
    d <- get_sheet(store, "Inventory_Field_Definitions"); tips <- list()
    for (i in seq_len(nrow(d))) { nm <- trimws(as.character(d[["Field Name"]][i])); df <- trimws(as.character(d[["Definition / Use"]][i])); ex <- trimws(as.character(d[["Example"]][i]))
      if (!is.na(nm) && nzchar(nm) && !is.na(df) && nzchar(df) && is.null(tips[[nm]])) tips[[nm]] <- if (!is.na(ex) && nzchar(ex)) paste0(df, "\nExample: ", ex) else df }
    session$sendCustomMessage("gulab.fieldTips", tips)
  }, error = function(e) NULL), once = TRUE)
  store$shared_cache <- OVERVIEW_CACHE
  auth_mode <- tolower(Sys.getenv("GULAB_AUTH_MODE", "app_login"))
  app_login_enabled <- identical(auth_mode, "app_login")
  session_identity <- reactiveVal(
    if (app_login_enabled) list(username = "", source = "App sign-in") else resolve_authenticated_user(session)
  )
  login_message <- reactiveVal(NULL)
  login_mode <- reactiveVal("signin")
  activation_user <- reactiveVal(NULL)
  activation_pin <- reactiveVal(NULL)
  failed_login_attempts <- reactiveVal(0L)
  pending_pin_change <- reactiveVal(NULL)
  
  current_access <- reactive({
    tryCatch(
      access_profile(store, session_identity()),
      error = function(e) list(username = "", authorized = FALSE, role = "", display_name = "", permissions = list())
    )
  })
  store$access_profile <- current_access
  page_access_profile <- reactiveVal(NULL)
  observe({
    profile <- tryCatch(current_access(), error = function(e) NULL)
    if (!is.null(profile) && !identical(isolate(page_access_profile()), profile)) page_access_profile(profile)
  }, priority = 100)
  
  active_page <- reactiveVal(if (app_login_enabled) "login" else "dashboard")
  store$page_ready <- function(page) identical(active_page(), page)
  tryCatch(gulab_auto_update_server(input, session, store), error = function(e) warning("Automatic update was not started: ", conditionMessage(e), call. = FALSE))
  overview_dirty <- reactiveVal(FALSE)
  store$overview_dirty <- overview_dirty
  store$inventory_task<-"all"
  store$inventory_task_days<-90L

  first_allowed_page <- function() {
    candidates <- c("dashboard", "inventory", "physical_count", "requisitions", "funding_projects", "reports", "settings")
    permissions <- c("View Dashboard", "View Inventory", "Perform Physical Count", "View Requisitions", "View Funding Projects", "View Reports", "Settings Access")
    allowed <- candidates[vapply(permissions, function(p) has_permission(store, p), logical(1))]
    if (length(allowed)) allowed[1] else "access_denied"
  }

  begin_activation <- function(user_id, pin = "") {
    user_id <- normalize_login_name(user_id)
    if (!nzchar(user_id)) {
      login_message("Enter your COH account name first.")
      return(FALSE)
    }
    record <- login_user_record(store, user_id)
    if (is.null(record)) {
      login_message("This COH account name is not defined by the lab administrator.")
      return(FALSE)
    }
    if (!isTRUE(record$active)) {
      login_message("This account is inactive. Contact a Super Admin.")
      return(FALSE)
    }
    profile <- access_profile(store, list(username = record$user_id, source = "Account activation"))
    if (!isTRUE(profile$authorized)) {
      login_message("This account does not have a valid active role. Contact a Super Admin.")
      return(FALSE)
    }
    if (isTRUE(record$activated)) {
      login_message("This account is already activated. Sign in with your PIN, or ask a Super Admin to reset the login if you forgot it.")
      return(FALSE)
    }
    activation_user(record)
    activation_pin(if (valid_login_pin(trimws(as.character(pin %||% "")))) trimws(as.character(pin)) else NULL)
    login_message(NULL)
    login_mode("activate")
    TRUE
  }

  observeEvent(input$login_activate_start, {
    req(app_login_enabled)
    begin_activation(input$login_user_id %||% "", input$login_pin %||% "")
  }, ignoreInit = TRUE)

  observeEvent(input$activation_cancel, {
    req(app_login_enabled)
    login_mode("signin")
    activation_user(NULL)
    activation_pin(NULL)
    login_message(NULL)
  }, ignoreInit = TRUE)

  observeEvent(input$activation_submit, {
    req(app_login_enabled)
    record <- activation_user()
    if (is.null(record)) {
      login_mode("signin")
      login_message("Start activation again with your COH account name.")
      return()
    }
    pin1 <- activation_pin() %||% trimws(as.character(input$activation_pin %||% ""))
    pin2 <- trimws(as.character(input$activation_pin_confirm %||% ""))
    if (!valid_login_pin(pin1)) {
      login_message("PIN must be exactly 6 digits.")
      return()
    }
    if (!identical(pin1, pin2)) {
      login_message("PIN entries do not match.")
      return()
    }
    activated <- tryCatch({
      activate_user_login(store, record$user_id, pin1)
      TRUE
    }, error = function(e) {
      login_message(conditionMessage(e))
      FALSE
    })
    if (!isTRUE(activated)) return()

    session$sendCustomMessage("gulab.rememberAccount", list(username = record$user_id))
    session_identity(list(username = record$user_id, source = "App sign-in"))
    safe_append_audit_log(
      store, "Activate Account", "User_Access",
      record_id = record$user_id,
      details = paste("Self-activated predefined account with role", record$role)
    )
    failed_login_attempts(0L)
    activation_user(NULL)
    activation_pin(NULL)
    login_mode("signin")
    login_message(NULL)
    active_page(first_allowed_page())
  }, ignoreInit = TRUE)

  observeEvent(input$login_submit, {
    req(app_login_enabled)
    user_id <- normalize_login_name(input$login_user_id %||% "")
    pin <- trimws(as.character(input$login_pin %||% ""))
    record <- login_user_record(store, user_id)
    if (!is.null(record) && isTRUE(record$active) && !isTRUE(record$activated)) {
      begin_activation(user_id, pin)
      return()
    }
    if (!nzchar(user_id) || !valid_login_pin(pin)) {
      login_message("Enter your COH account name and 6-digit PIN.")
      return()
    }
    login_ok <- tryCatch(
      verify_user_login_pin(store, user_id, pin),
      error = function(e) {
        login_message(conditionMessage(e))
        FALSE
      }
    )
    if (isTRUE(login_ok) && identical(pin, "000000")) {
      pending_pin_change(user_id); login_message(NULL)
      showModal(modalDialog(title = "Choose your own PIN", easyClose = FALSE,
        p("Your PIN was reset to a temporary one. Choose a new 6-digit PIN to continue."),
        passwordInput("new_pin", "New PIN", placeholder = "6 digits"), passwordInput("new_pin_confirm", "Confirm new PIN", placeholder = "6 digits"),
        footer = tagList(actionButton("new_pin_cancel", "Cancel"), actionButton("new_pin_save", "Save PIN and sign in", class = "btn-primary"))))
      return()
    }
    if (isTRUE(login_ok)) {
      session$sendCustomMessage("gulab.rememberAccount", list(username = user_id))
      session_identity(list(username = user_id, source = "App sign-in"))
      failed_login_attempts(0L)
      login_message(NULL)
      active_page(first_allowed_page())
      updateTextInput(session, "login_user_id", value = "")
      updateTextInput(session, "login_pin", value = "")
    } else {
      attempts <- failed_login_attempts() + 1L
      failed_login_attempts(attempts)
      if (is.null(login_message()) || !nzchar(login_message())) {
        login_message("COH account name or PIN is incorrect, or this account is inactive.")
      }
    }
  }, ignoreInit = TRUE)

  observeEvent(input$new_pin_cancel, { pending_pin_change(NULL); removeModal() }, ignoreInit = TRUE)
  observeEvent(input$new_pin_save, {
    user_id <- pending_pin_change(); req(app_login_enabled, !is.null(user_id))
    p1 <- trimws(as.character(input$new_pin %||% "")); p2 <- trimws(as.character(input$new_pin_confirm %||% ""))
    if (!valid_login_pin(p1)) return(showNotification("PIN must be exactly 6 digits.", type = "error"))
    if (!identical(p1, p2)) return(showNotification("The two PIN entries do not match.", type = "error"))
    if (identical(p1, "000000")) return(showNotification("Please choose a PIN other than the temporary 000000.", type = "error"))
    ok <- tryCatch({ set_user_login_pin(store, user_id, p1); TRUE }, error = function(e) { showNotification(conditionMessage(e), type = "error"); FALSE })
    if (!isTRUE(ok)) return()
    safe_append_audit_log(store, "Change PIN", "User_Access", record_id = user_id, details = "User replaced the temporary PIN")
    pending_pin_change(NULL); removeModal()
    session$sendCustomMessage("gulab.rememberAccount", list(username = user_id))
    session_identity(list(username = user_id, source = "App sign-in"))
    failed_login_attempts(0L); login_message(NULL); active_page(first_allowed_page())
    updateTextInput(session, "login_user_id", value = ""); updateTextInput(session, "login_pin", value = "")
  }, ignoreInit = TRUE)

  # stay signed in: issue a token after every sign-in, restore the person from it when the page (re)connects
  signin_token <- reactiveVal(""); restoring <- FALSE
  observeEvent(session_identity(), {
    u <- session_identity()$username
    if (!app_login_enabled || !nzchar(u)) return()
    if (restoring) { restoring <<- FALSE; return() }
    tok <- tryCatch(gulab_token_issue(u), error = function(e) "")
    if (nzchar(tok)) { signin_token(tok); session$sendCustomMessage("gulab.keepSignedIn", list(token = tok)) }
  }, ignoreInit = TRUE)
  observeEvent(input$gulab_token, {
    req(app_login_enabled)
    tok <- trimws(as.character(input$gulab_token %||% "")); if (!nzchar(tok) || nzchar(isolate(session_identity())$username)) return()
    u <- tryCatch(gulab_token_check(tok), error = function(e) "")
    if (!nzchar(u)) return(session$sendCustomMessage("gulab.clearSignIn", list()))
    restoring <<- TRUE
    session_identity(list(username = u, source = "App sign-in"))
    if (!isTRUE(current_access()$authorized)) { restoring <<- FALSE; session_identity(list(username = "", source = "App sign-in")); tryCatch(gulab_token_revoke(tok), error = function(e) NULL); return(session$sendCustomMessage("gulab.clearSignIn", list())) }
    signin_token(tok); failed_login_attempts(0L); login_message(NULL); active_page(first_allowed_page())
  }, ignoreInit = FALSE)
  observeEvent(input$logout, {
    req(app_login_enabled)
    tryCatch(gulab_token_revoke(signin_token()), error = function(e) NULL); signin_token(""); session$sendCustomMessage("gulab.clearSignIn", list())
    session_identity(list(username = "", source = "App sign-in"))
    login_message(NULL)
    login_mode("signin")
    activation_user(NULL)
    failed_login_attempts(0L)
    active_page("login")
  }, ignoreInit = TRUE)

  output$sidebar_nav <- renderUI({
    page <- active_page()
    profile <- current_access()
    if (!isTRUE(profile$authorized)) return(NULL)
    tagList(
      if (policy_allows(store, "dashboard.view")) nav_button("go_dashboard", "Dashboard", "dashboard", page, "DB"),
      if (policy_allows(store, "inventory.view")) nav_button("go_inventory", "Find", "inventory", page, "FI"),

      if (policy_allows(store, "inventory.view")) tagList(
        div(class = "nav-section-label", "STORAGE & CRYO"),
        nav_button("go_ln2_1", "Tank 1", "ln2_1", page, "L1"),
        nav_button("go_ln2_2", "Tank 2", "ln2_2", page, "L2")
      ),

      if (policy_allows(store, "purchase.view") || policy_allows(store, "funding.view")) tagList(
        div(class="nav-section-label","PURCHASING"),
        if(policy_allows(store, "purchase.view")) nav_button("go_requisitions","Requisitions","requisitions",page),
        if(policy_allows(store, "funding.view")) nav_button("go_funding_projects","Funding Projects","funding_projects",page,"FP")
      ),

      if (policy_allows(store, "inventory.view") || policy_allows(store, "inventory.count") || policy_allows(store, "inventory.dispose") || policy_allows(store, "reports.view")) tagList( # gulab_equip_open
        div(class = "nav-section-label", "ASSETS & STOCK"),
        if (policy_allows(store, "inventory.view")) nav_button("go_equipment_directory", "Lab Equipment", "equipment_directory", page, "EQ"),
        if (policy_allows(store, "inventory.view") && policy_allows(store, "inventory.edit")) nav_button("go_asset_pc", "Computers", "asset_pc", page, "PC"),
        if (policy_allows(store, "inventory.count")) nav_button("go_count", "Stock Count", "physical_count", page, "PC"),
        if (policy_allows(store, "inventory.dispose")) nav_button("go_disposal", "Disposal", "disposal", page, "DS"),
        if (policy_allows(store, "reports.view")) nav_button("go_reports", "Reports", "reports", page, "RP")
      ),

      if (policy_allows(store, "inventory.view")) tagList(
        div(class = "nav-section-label", "PROCEDURES & TOOLS"),
        nav_button("go_protocols", "Protocols", "protocols", page, "PR"),
        xook_nav_link()
      ),

      if (policy_allows(store, "settings.access")) tagList(
        div(class = "nav-section-label", "ADMIN"),
        nav_button("go_settings", "Settings", "settings", page, "ST"),
        if (policy_allows(store, "users.manage") || policy_allows(store, "data.manage")) nav_button("go_system", if (!is.null(update_ver())) tagList("System", span(class = "nav-badge", "NEW")) else "System", "system", page, "SY")
      ),

      div(class = "nav-section-label", "HELP"),
      nav_button("go_help", "Help", "help", page, "HL")
    )
  })

  gulab_shortcut_file <- function(file) {
    cd <- shiny::isolate(shiny::reactiveValuesToList(session$clientData))
    port <- if (nzchar(as.character(cd$url_port %||% ""))) paste0(":", cd$url_port) else ""
    url <- paste0(cd$url_protocol %||% "http:", "//", cd$url_hostname %||% "localhost", port, cd$url_pathname %||% "/")
    writeLines(c("<!doctype html><html><head><meta charset=\"utf-8\"><title>GuLab Wet Lab Hub</title>",
                 paste0("<meta http-equiv=\"refresh\" content=\"0; url=", url, "\"></head><body style=\"font-family:Segoe UI,Arial\">"),
                 paste0("<p>Opening GuLab Inventory... <a href=\"", url, "\">click here if nothing happens</a></p></body></html>")), file, useBytes = TRUE)
  }
  output$gulab_shortcut <- downloadHandler(filename = function() "GuLab Inventory.html", content = gulab_shortcut_file, contentType = "text/html")
  output$gulab_shortcut_modal <- downloadHandler(filename = function() "GuLab Inventory.html", content = gulab_shortcut_file, contentType = "text/html")
  gulab_shortcut_modal <- function() showModal(modalDialog(
    title = "Add GuLab to your desktop", easyClose = TRUE, size = "s",
    p("Download it, then drag the file from your browser's download list onto the desktop. Double-click it any time to open GuLab."),
    p(class = "login-help", "Chrome: menu > Cast, save and share > Create shortcut (tick Open as window)."),
    footer = tagList(
      downloadButton("gulab_shortcut_modal", "Download shortcut", class = "btn-primary",
                     onclick = "setTimeout(function(){$('#shiny-modal').modal('hide');},900);"),
      modalButton("Not now"))))

  output$current_user <- renderUI({
    profile <- current_access()
    if (!isTRUE(profile$authorized)) {
      if (app_login_enabled) return(span(class = "user-badge user-badge-denied", "Not signed in"))
      return(span(class = "user-badge user-badge-denied", profile$username %||% "Unknown user"))
    }
    tagList(
      span(class = "user-badge", paste(profile$display_name, "·", profile$role)),
      notices_ui_bell(),
      downloadLink("gulab_shortcut", "Desktop shortcut", class = "btn btn-sm btn-outline-secondary logout-btn"),
      if (app_login_enabled) actionButton("logout", "Sign out", class = "btn btn-sm btn-outline-secondary logout-btn")
    )
  })

  output$topbar_title <- renderUI({
    page <- active_page()
    title <- switch(
      page,
      dashboard = "Dashboard",
      inventory = "Find",
      equipment_directory = "Lab Equipment", protocols = "Protocols",
      locations = "Locations", ln2_1 = "Liquid Nitrogen Tank 1", ln2_2 = "Liquid Nitrogen Tank 2",
      physical_count = "Stock Count",
      requisitions = "Requisitions",
      funding_projects = "Funding Projects",
      disposal = "Disposal",
      reports = "Reports",
      settings = "Settings", system = "System", help = "Help",
      login = "Sign In",
      access_denied = "Access",
      {
        if (startsWith(page, "asset_")) {
          key <- sub("^asset_", "", page)
          asset_definitions[[key]]$title %||% "Inventory"
        } else "Dashboard"
      }
    )
    span(class = "topbar-title", title)
  })

  # v1.10.0: a tiny grey dot; the background .xlsx export is invisible unless it is running.
  output$fast_sync_dot <- renderUI({
    if (!isTRUE(.gulab_fast$on)) return(NULL)
    invalidateLater(3000, session)
    n <- tryCatch(length(gulab_fast_pending()), error = function(e) 0L)
    span(class = paste("fast-sync-dot", if (n > 0L) "is-syncing"), title = if (n > 0L) "Writing the latest changes to the .xlsx files in the background" else "All changes are saved in the .xlsx files",
         span(class = "fast-sync-pip"), if (n > 0L) "Syncing .xlsx..." else "Synced to Excel")
  })

  output$save_status <- renderUI({
    if (isTRUE(store$dirty)) {
      span(class = "dirty-status", "Unsaved changes")
    } else if (!is.null(store$last_saved)) {
      span(class = "clean-status", paste("Auto-saved", format(store$last_saved, "%I:%M %p")))
    } else {
      span(class = "clean-status", "Data loaded")
    }
  })

  go_to_page <- function(page) {
    required <- switch(
      page,
      dashboard = "View Dashboard",
      inventory = "View Inventory", equipment_directory = "View Inventory", protocols = "View Inventory",
      locations = "View Inventory",
      physical_count = "Perform Physical Count",
      requisitions = "View Requisitions", funding_projects = "View Funding Projects",
      disposal = "Dispose Items",
      reports = "View Reports",
      settings = "Settings Access", system = "Settings Access", help = "Help",
      if (startsWith(page, "asset_")) "Manage Inventory" else if (startsWith(page, "ln2_")) "View Inventory" else "View Dashboard"
    )
    if (!identical(required, "Help") && !has_permission(store, required)) {
      showNotification("You do not have permission to open this page.", type = "error")
      return(invisible(FALSE))
    }
    active_page(page)
    invisible(TRUE)
  }

  update_ver <- reactiveVal(NULL)
  store$update_ver_set <- function(v) update_ver(v)
  session_started <- Sys.time()
  update_notice_done <- reactiveVal(FALSE)
  observe({   # Administrators: once per sign-in, tell them when a newer version is on GitHub
    if (isolate(update_notice_done())) return()
    prof <- current_access(); if (!isTRUE(prof$authorized)) return()
    age <- as.numeric(difftime(Sys.time(), session_started, units = "secs"))   # v1.13.0: the GitHub check can block for seconds on a restricted network, so it never runs during sign-in
    if (age < 20) { invalidateLater(ceiling((20 - age) * 1000), session); return() }
    if (!isTRUE(tryCatch(policy_allows(store, "users.manage") || policy_allows(store, "data.manage"), error = function(e) FALSE))) return()
    update_notice_done(TRUE)
    r <- tryCatch(gulab_update_check(), error = function(e) NULL)
    if (is.null(r) || !identical(r$status, "new")) return()
    update_ver(r$latest)
    showNotification(id = "gulab_update_avail", duration = NULL, type = "message",
      tagList(tags$b(paste0("New version ", r$latest, " is available")), tags$span(paste0("  (installed ", gulab_current_version(), ")")), tags$br(),
        actionButton("gulab_open_update", "Open System page", class = "btn-primary btn-sm", style = "margin-top:6px")))
  })
  observeEvent(input$gulab_open_update, { removeNotification("gulab_update_avail"); go_to_page("system") })
  observe({
    profile <- current_access()
    if (!isTRUE(profile$authorized)) {
      return(active_page(if (app_login_enabled) "login" else "access_denied"))
    }
    page <- active_page()
    required <- switch(
      page,
      dashboard = "View Dashboard", inventory = "View Inventory", equipment_directory = "View Inventory", protocols = "View Inventory", locations = "View Inventory",
      physical_count = "Perform Physical Count", requisitions = "View Requisitions", funding_projects = "View Funding Projects",
      disposal = "Dispose Items", reports = "View Reports", settings = "Settings Access", system = "Settings Access", help = "Help",
      if (startsWith(page, "asset_")) "Manage Inventory" else if (startsWith(page, "ln2_")) "View Inventory" else "View Dashboard"
    )
    if (!identical(required, "Help") && !has_permission(store, required)) {
      fallback <- c("dashboard", "inventory", "physical_count", "requisitions", "funding_projects", "reports", "settings")
      perms <- c("View Dashboard", "View Inventory", "Perform Physical Count", "View Requisitions", "View Funding Projects", "View Reports", "Settings Access")
      allowed <- fallback[vapply(perms, function(p) has_permission(store, p), logical(1))]
      active_page(if (length(allowed)) allowed[1] else "access_denied")
    }
  })

  observeEvent(input$go_dashboard, go_to_page("dashboard"))
  observeEvent(input$go_inventory, go_to_page("inventory"))
  observeEvent(input$go_equipment_directory, go_to_page("equipment_directory"))
  observeEvent(input$go_protocols, go_to_page("protocols"))
  notices_server(input, output, session, store)
  observeEvent(input$notice_go, { pg <- as.character(input$notice_go); if (pg %in% c("protocols", "requisitions", "inventory", "ln2_1", "ln2_2")) go_to_page(pg) }, ignoreInit = TRUE)
  observeEvent(input[["inventory-open_equipment"]], go_to_page("equipment_directory"), ignoreInit = TRUE)
  observeEvent(input[["inventory-open_pc"]], go_to_page("asset_pc"), ignoreInit = TRUE)
  observeEvent(input$go_locations, go_to_page("locations"))
  show_locations_popup <- function() showModal(modalDialog(title = "Locations - where things are stored", size = "l", easyClose = TRUE, footer = modalButton("Close"),
    div(class = "loc-pop-hint", tags$b("Type"), " to find a location or an item stored in it.  ", tags$b("Double-click"), " a location to see everything inside it (its boxes and positions included)."),
    uiOutput("locations_ui")))
  observeEvent(input$open_locations, { if (!policy_allows(store, "inventory.view")) return(); show_locations_popup() }, ignoreInit = TRUE)
  observeEvent(input$go_ln2_1, go_to_page("ln2_1"))
  observeEvent(input$go_ln2_2, go_to_page("ln2_2"))
  observeEvent(input$go_count, go_to_page("physical_count"))

  lapply(names(asset_definitions), function(key) {
    local({
      asset_key <- key
      observeEvent(input[[paste0("go_asset_", asset_key)]], {
        go_to_page(paste0("asset_", asset_key))
      }, ignoreInit = TRUE)
    })
  })

  observeEvent(input$go_requisitions, go_to_page("requisitions"))
  observeEvent(input$go_funding_projects, go_to_page("funding_projects"))
  observeEvent(input[["requisitions-open_funding"]],go_to_page("funding_projects"))
  observeEvent(input$go_disposal, go_to_page("disposal"))
  observeEvent(input$go_reports, go_to_page("reports"))
  observeEvent(input$go_help, go_to_page("help"))
  observeEvent(input$go_settings, go_to_page("settings"))
  observeEvent(input$go_system, go_to_page("system"))

  observeEvent(input$dashboard_open_purchase, go_to_page("inventory"))
  observeEvent(input$dashboard_open_requisitions, {store$task_request_target<-list(queue=if(policy_allows(store, "purchase.manage"))"Unfulfilled requisitions"else"My unfulfilled requisitions",days=14L,nonce=as.numeric(Sys.time()));go_to_page("requisitions")})
  observeEvent(input$dashboard_open_reports, go_to_page("reports"))

  # v1.13.0: page modules start the first time their page is opened (not all at sign-in). Each module still reads its data lazily.
  # While modules are being created the R byte-compiler is paused until the next flush: compiling every fresh observer closure
  # of a session cost several seconds, and the closures that are used again are still compiled afterwards.
  modules_started <- reactiveVal(character())
  modules_warmed <- reactiveVal(FALSE)
  page_module_start <- list(
    requisitions = function() requisitions_module_server("requisitions", store),
    funding_projects = function() funding_projects_module_server("funding_projects", store),
    inventory = function() inventory_module_server("inventory", store, asset_definitions),
    equipment_directory = function() equipment_directory_server("equipment_directory", store, active = function() store$page_ready("equipment_directory")),
    protocols = function() protocols_server("protocols", store, active = function() store$page_ready("protocols")),
    physical_count = function() physical_count_module_server("physical_count", store, asset_definitions),
    disposal = function() disposal_module_server("disposal", store),
    reports = function() reports_module_server("reports", store, asset_definitions),
    settings = function() settings_module_server("settings", store),
    system = function() system_module_server("system", store)
  )
  for (key in names(asset_definitions)) local({
    k <- key
    page_module_start[[paste0("asset_", k)]] <<- function() asset_module_server(paste0("asset_", k), store, asset_definitions[[k]], active = function() store$page_ready(paste0("asset_", k)))
  })
  for (tk in names(ln2_tanks)) local({
    tcode <- tk; pg <- paste0("ln2_", sub("^.*-", "", tcode))
    page_module_start[[pg]] <<- function() ln2_server(pg, store, asset_definitions, tcode, ln2_tanks[[tcode]], active = function() store$page_ready(pg))
  })
  start_page_module <- function(page) {
    starter <- page_module_start[[page]]
    if (is.null(starter) || page %in% isolate(modules_started())) return(invisible(FALSE))
    modules_started(c(isolate(modules_started()), page))
    gulab_jit_pause(session)
    starter()
    gulab_prof_mark(paste("module started:", page))
    invisible(TRUE)
  }
  store$start_page_module <- start_page_module
  observe({
    req(isTRUE(current_access()$authorized))
    start_page_module(active_page())
  }, priority = 1000)

  overview_data <- reactiveVal(NULL)
  overview_status <- reactiveVal("idle")

  overview_stamp <- function() {
    modules <- unique(c("Requisitions", "Locations", "Workspace_Config",
      vapply(asset_definitions, `[[`, character(1), "sheet")))
    paths <- file.path(DATA_ROOT, unname(DATA_FILES[modules]))
    sigs <- vapply(paths, function(p) { x <- tryCatch(module_file_signature(p), error = function(e) NA_character_); if (is.na(x)) "" else x }, character(1))
    paste(DATA_ROOT, paste(modules, sigs, collapse = "|"), sep = "::")
  }

  calculate_overview <- function() {
    stamp <- overview_stamp()
    if (!isTRUE(isolate(overview_dirty())) && identical(OVERVIEW_CACHE$stamp, stamp) &&
        !is.null(OVERVIEW_CACHE$result)) return(OVERVIEW_CACHE$result)
    withProgress(message = "Preparing inventory overview", value = 0, {
    ensure_all_data_loaded(store)
    incProgress(0.3, detail = "Reading inventory")
    sheets <- store$sheets

    active_definitions <- active_asset_definitions(store, asset_definitions)
    inv_summary <- inventory_summary(sheets, active_definitions)
    req_df <- get_sheet(store, "Requisitions")
    open_req <- open_requisitions(req_df)
    purchase_df <- need_to_purchase(sheets, active_definitions)
    funding_summary <- funding_source_summary(req_df)
    incProgress(0.3, detail = "Calculating dashboard")
    fulfilled_amount <- if (nrow(funding_summary)) {
      sum(funding_summary$`Fulfilled Amount`, na.rm = TRUE)
    } else 0

    dashboard <- list(
      inventory_summary = inv_summary,
      inventory_records = dashboard_inventory_records(sheets,active_definitions),
      open_requisitions = open_req,
      purchase = purchase_df,
      funding_summary = funding_summary,
      fulfilled_amount = fulfilled_amount
    )
    loc <- get_sheet(store, "Locations")
    if (nrow(loc)) {
      usage <- task_location_counts(sheets,active_definitions,loc[["Location Code"]])
      loc[["Items"]] <- usage
    }
    incProgress(0.4, detail = "Matching storage locations")
    result <- list(dashboard = dashboard, locations = loc)
    cached_names <- unique(c("Requisitions", "Locations", "Workspace_Config",
      vapply(asset_definitions, `[[`, character(1), "sheet")))
    OVERVIEW_CACHE$sheets <- sheets[intersect(cached_names, names(sheets))]
    OVERVIEW_CACHE$signatures <- store$signatures[intersect(cached_names, names(sheets))]
    OVERVIEW_CACHE$result <- result
    OVERVIEW_CACHE$stamp <- stamp
    result
    })
  }

  start_overview <- function() {
    overview_status("loading")
    session$onFlushed(function() {
      later::later(function() {
        shiny::withReactiveDomain(session, tryCatch({
          acc <- isolate(current_access())
          if (!isTRUE(acc$authorized)) return()
          overview_data(isolate(calculate_overview()))
          overview_dirty(FALSE)
          overview_status("ready")
          if (!isTRUE(isolate(modules_warmed()))) { modules_warmed(TRUE); gulab_idle_warmup(session, store) }
          if (exists("gulab_prof_mark")) { gulab_prof_mark("overview ready (deferred)"); gulab_prof_report(force = TRUE) }
        }, error = function(e) {
          if (grepl("destroyed", conditionMessage(e), fixed = TRUE)) return()
          overview_status("error")
          showNotification(paste("Could not prepare inventory overview:", conditionMessage(e)), type = "error", duration = NULL)
        }))
      }, delay = 0.2)
    }, once = TRUE)
  }
  

  observeEvent(session_identity(), {
    if (isTRUE(current_access()$authorized)) start_overview()
    else {
      overview_data(NULL)
      overview_status("idle")
    }
  })

  observeEvent(input$overview_refresh, {
    req(isTRUE(current_access()$authorized))
    start_overview()
  }, ignoreInit = TRUE)

  observeEvent(active_page(), {
    if (active_page() %in% c("dashboard", "locations") &&
        isTRUE(overview_dirty()) && identical(overview_status(), "ready")) {
      start_overview()
    }
  })

  dashboard_data <- reactive({
    req(identical(overview_status(), "ready"))
    overview_data()$dashboard
  })

  task_days <- reactive({ x<-suppressWarnings(as.integer(input$task_order_days %||% 14L));if(!length(x)||is.na(x))14L else max(1L,min(365L,x)) })
  task_expiry_days <- reactive(as.integer(input$task_expiry_days %||% 90L))
  task_requests <- reactive({
    dashboard_data()
    df<-ensure_requisition_columns(get_sheet(store,"Requisitions"))
    if(!policy_allows(store, "purchase.manage")) {
      keep<-task_request_queue(df,"My requests",requisition_actor(store))
      if(is.null(keep))keep<-normalize_login_name(df$Requester)==requisition_actor(store) | normalize_login_name(df[["Created By"]])==requisition_actor(store)
      keep[is.na(keep)]<-FALSE;df<-df[keep,,drop=FALSE]
    }
    df
  })
  task_budget <- reactive({
    req(policy_allows(store, "funding.view"));dashboard_data()
    funding_budget_summary(funding_get_projects(store),get_sheet(store,"Requisitions"),store$today)
  })
  output$dashboard_ui <- renderUI({
    if(!identical(overview_status(),"ready"))return(div(class="p4-card p4-loading",if(identical(overview_status(),"error"))"Could not load data. Use Refresh."else"Reading inventory and requests…"))
    admin <- p4_is_admin(store)
    find_bar <- if(policy_allows(store, "inventory.view"))div(class="dash-find p4-findbar", div(class="dash-find-in", textInput("dash_find",NULL,placeholder="Find anything: item, ID, catalog #, location, box, tank position...",width="100%")), tags$button(type="button",class="btn btn-primary",onclick="Shiny.setInputValue('dash_find_enter',document.getElementById('dash_find').value,{priority:'event'})","Find"), actionButton("dash_find_loc","Browse locations",icon=icon("location-dot"),class="btn-light"), actionButton("overview_refresh","Refresh",icon=icon("rotate"),class="btn-light",title="Recalculate the summaries now (they also update by themselves after every change)"), tags$script(HTML("$(document).off('keydown.dfind').on('keydown.dfind','#dash_find',function(e){if(e.key==='Enter'){Shiny.setInputValue('dash_find_enter',e.target.value,{priority:'event'});}});")))
    quick <- dash_quick_action_strip(store)
    if(!admin) return(tagList(find_bar, quick, dash_board_layout(store, FALSE)))
    budget_ui <- if(policy_allows(store, "funding.view"))div(class="p4-card",div(class="p4-card-h","Project budgets"),uiOutput("task_budget_bars"))
    tagList(find_bar, quick, dash_board_layout(store, TRUE, budget_ui = budget_ui, action_ui = dash_cards_ui()),
      if(policy_allows(store, "inventory.view"))tags$details(class="req-form-section p4-more",tags$summary("Inventory coverage"),DTOutput("dashboard_categories"),
        if(policy_allows(store, "inventory.edit"))tags$details(tags$summary("Storage location ranking"),DTOutput("task_locations"))),
      if(policy_allows(store, "purchase.manage"))tags$details(class="req-form-section p4-more",tags$summary("Delivery lead times by supplier"),DTOutput("task_delivery")),
      if(policy_allows(store, "data.manage"))tags$details(class="req-form-section p4-more",tags$summary("Changes in the last 7 days"),DTOutput("task_audit")))
  })
  # Admin: one compact Action Items card (label + count badge per row, the whole row is the button).
  p4_action_row <- function(id, key, label, tone) {
    tags$button(type = "button", id = id, class = "btn action-button p4-action-row",
      span(class = "p4-action-label", label), uiOutput(paste0("p4_badge_", key), inline = TRUE, class = paste("p4-badge", tone)))
  }
  dash_cards_ui <- function() {
    div(class = "p4-card p4-actions", div(class = "p4-card-h", "Action Items"),
      if (policy_allows(store, "purchase.view")) p4_action_row("task_open_requests", "open", "Open requests", "amber"),
      if (policy_allows(store, "purchase.view")) p4_action_row("task_followup", "follow", "Delivery follow-up", "blue"),
      if (policy_allows(store, "inventory.view")) p4_action_row("task_expiry", "expiry", "Due / expiry", "red"),
      if (policy_allows(store, "inventory.edit")) p4_action_row("task_missing_locations", "missing", "Missing locations", "gray"),
      if (policy_allows(store, "funding.view")) p4_action_row("task_near_budget", "budget", "Budgets ≥80%", "amber"))
  }
  task_card_values <- reactive({
    dat <- dashboard_data(); defs <- active_asset_definitions(store, asset_definitions)
    requests <- if (policy_allows(store, "purchase.view")) task_requests() else data.frame()
    ledger <- requisition_cost_ledger(requests); admin <- policy_allows(store, "purchase.manage")
    pending <- if (admin) sum(requests$Status %in% c("Open", "Pending")) else sum(!ledger$Cancelled & !ledger$Fulfilled)
    expected <- funding_parse_dates(task_values(requests, c("^Expected Delivery$"))); outstanding <- !ledger$Cancelled & !ledger$Fulfilled
    unknown <- sum(outstanding & is.na(expected)); follow <- sum(task_followup_mask(requests, task_days()))
    expiry <- inventory_task_records(store$sheets, defs, "expiry", task_expiry_days())
    missing <- inventory_task_records(store$sheets, defs, "missing_location")
    budget <- if (policy_allows(store, "funding.view")) task_budget() else data.frame()
    near <- if (nrow(budget)) sum(budget$Status == "Active" & !is.na(budget$Utilization) & budget$Utilization >= .8) else 0L
    list(
      open = list(title = if (admin) "Open / pending requests" else "My unfulfilled requests", n = pending,
                  detail = if (admin) "Waiting for purchasing action" else "Ordered or requested, not yet received"),
      follow = list(title = "Delivery follow-up", n = follow,
                    detail = paste0("Past expected date, or ordered long ago. ", unknown, " have no expected date.")),
      expiry = list(title = "Due / expiry", n = nrow(expiry), detail = "Expiry or service dates coming up, including overdue"),
      missing = list(title = "Missing locations", n = nrow(missing), detail = "Records with no storage location"),
      budget = list(title = "Budgets \u226580%", n = near, detail = "Active projects in the current budget cycle"))
  })
  for (dash_key in c("open", "follow", "expiry", "missing", "budget")) local({
    k <- dash_key
    output[[paste0("p4_badge_", k)]] <- renderUI({ n <- task_card_values()[[k]]$n; span(class = if (n > 0) "p4-n is-on" else "p4-n", format(n, big.mark = ",")) })
  })
  output$task_budget_bars <- renderUI({
    data<-task_budget();data<-data[data$Status=="Active",,drop=FALSE]
    if(!nrow(data))return(ui_empty_card("No active funding projects yet.", icon = "\u25CE"))
    tagList(lapply(seq_len(nrow(data)),function(i){row<-data[i,,drop=FALSE]
      lim<-suppressWarnings(as.numeric(row[["Cycle Limit"]]));sp<-suppressWarnings(as.numeric(row$Fulfilled));co<-suppressWarnings(as.numeric(row$Pending))
      seg<-dash_budget_segments(lim,sp,co); rem<-if(is.finite(lim))max(0,lim-sum(c(sp,co),na.rm=TRUE))else NA_real_
      left<-if(is.na(seg$remaining_pct))"n/a" else paste0(as.integer(round(seg$remaining_pct)),"% left")
      div(class="p4-budget-row is-split",title=paste("Spent",currency_text(sp),"| Committed",currency_text(co),"|",row[["Counted Lines"]],"lines"),
        strong(row[["Project ID"]]),
        div(class="bud-bar",div(class="bud-spent",style=sprintf("width:%.1f%%",seg$spent)),div(class="bud-committed",style=sprintf("width:%.1f%%",seg$committed))),
        span(class=paste("bud-pill",if(!is.na(seg$remaining_pct)&&seg$remaining_pct<=20)"is-low"),left),
        span(class="p4-budget-sub",paste0("Spent ",currency_text(sp)," \u00b7 Committed ",currency_text(co)," \u00b7 Available ",if(is.finite(rem))currency_text(rem)else"n/a")))}),
      div(class="bud-legend",span(class="k-spent","Spent"),span(class="k-comm","Committed"),span(class="k-free","Available")),
      div(class="p4-card-foot",actionButton("task_all_budgets","All projects \u2192",class="dash-card-link")))
  })
  output$p4_lab_pulse_card <- renderUI({
    req(p4_is_admin(store)); dashboard_data()
    req_df <- if (policy_allows(store, "purchase.view")) task_requests() else data.frame()
    led <- tryCatch(stock_ledger_normalize(get_sheet(store, "Usage")), error = function(e) data.frame())
    k <- dash_lab_pulse_counts(req_df, led)
    pulse <- function(n, label) {
      tags$div(class = paste("pulse-tile", if (n == 0L) "is-zero"), span(class = "pulse-n", n), span(class = "pulse-l", label)) }
    acts <- tryCatch({ a <- read_audit_log(store, 4L); a[seq_len(min(4L, nrow(a))), , drop = FALSE] }, error = function(e) NULL)
    feed <- if (is.data.frame(acts) && nrow(acts)) lapply(seq_len(nrow(acts)), function(i)
      div(class = "pulse-feed-row", span(class = "pulse-who", acts$User[i]), span(class = "pulse-what", acts$Action[i]), span(class = "pulse-when", acts$Time[i]))) else
      ui_gentle_hint("Quiet week so far \u2014 new requests, tank take-outs and stock changes will show up here.", icon = "\u263C")
    div(class = "p4-card pulse-card", div(class = "p4-card-h", "Lab Pulse", span(class = "pulse-sub", "last 7 days")),
      div(class = "pulse-tiles", pulse(k$new, "New requests"), pulse(k$ln2, "LN2 used"), pulse(k$stock, "To stock")),
      div(class = "pulse-feed-h", "Recent activity"), div(class = "pulse-feed", feed))
  })
  output$task_funnel <- renderUI({
    req(policy_allows(store, "purchase.view"));df<-task_requests();status<-task_values(df,c("^Status$"))
    stages<-c("Open / Pending"=sum(status%in%c("Open","Pending")),"Approved"=sum(status=="Approved"),"Dispatched / Partial"=sum(status%in%c("PO(s) Created","PO(s) Dispatched","Partially Dispatched","Partially Received","PO(s) Partially Completed")),"Received / Completed"=sum(status%in%c("Received","PO(s) Completed")))
    outstanding<-requisition_cost_ledger(df);unknown<-sum(!outstanding$Cancelled & !outstanding$Fulfilled & is.na(funding_parse_dates(task_values(df,c("^Expected Delivery$")))))
    tagList(lapply(seq_along(stages),function(i)div(class="task-funnel-row",span(class="task-funnel-label",names(stages)[i]),div(class="task-funnel-track",div(class=paste("task-funnel-fill",c("pending","progress","progress","complete")[i]),style=paste0("width:",100*stages[i]/max(1,stages),"%"))),strong(stages[i]))),
      if(unknown>0)div(class="task-coverage",p(class="task-note",paste0(unknown," unfulfilled requests have no expected delivery date yet."))))
  })
  # Member view: my active requests (count + link) and my LN2 boxes (name, occupancy, one-click jump).
  output$p4_my_requests_card <- renderUI({
    dashboard_data(); n <- 0L
    if (policy_allows(store, "purchase.view")) { l <- requisition_cost_ledger(task_requests()); n <- sum(!l$Cancelled & !l$Fulfilled) }
    tags$button(type = "button", id = "dashboard_open_requisitions", class = "btn action-button p4-card p4-myreq", span(class = "p4-card-h", "My active requests"), span(class = if (n > 0) "p4-bignum" else "p4-bignum is-zero", n), span(class = "p4-link", "Open my requests →"))
  })
  p4_my_boxes <- reactive({
    dashboard_data(); store$slots_rev
    me <- tryCatch(stock_user(store), error = function(e) ""); keys <- ln2_owner_keys(store, me); out <- list()
    sl_all <- ln2_slots_read(); bx_all <- ln2_boxes_read()
    for (tk in names(ln2_tanks)) {
      sl <- sl_all[sl_all$Tank == tk, , drop = FALSE]; if (!nrow(sl)) next
      own <- ln2_box_owners(sl, bx_all[bx_all$Tank == tk, , drop = FALSE]); mine <- names(own)[ln2_is_mine(own, keys)]
      for (k in mine) { rb <- strsplit(k, "|", fixed = TRUE)[[1]]; n <- sum(sl$Rack == rb[1] & sl$Box == rb[2])
        out[[length(out) + 1L]] <- list(tank = tk, rack = rb[1], box = rb[2], n = n, pct = as.integer(round(100 * n / 81))) }
    }
    out
  })
  output$p4_my_boxes_card <- renderUI({
    bx <- p4_my_boxes()
    rows <- if (!length(bx)) div(class = "dash-empty", strong("No LN2 box is registered to you yet"), span("Boxes you fill in the tanks appear here with a one-click shortcut.")) else
      lapply(bx, function(b) tags$button(type = "button", class = "btn p4-boxrow", onclick = sprintf("Shiny.setInputValue('p4_open_box',{tank:'%s',rack:'%s',box:'%s',t:Date.now()},{priority:'event'})", b$tank, b$rack, b$box),
        span(class = "p4-box-name", paste0("Tank ", sub("^.*-", "", b$tank), " · Rack ", b$rack, " · Box ", b$box)),
        div(class = "p4-bar", div(class = paste("p4-bar-fill", if (b$pct >= 90L) "is-high"), style = sprintf("width:%d%%", b$pct))), span(class = "p4-budget-n", paste0(b$n, "/81 · ", b$pct, "%")), span(class = "p4-link", "Open")))
    div(class = "p4-card", div(class = "p4-card-h", "My LN2 Boxes"), div(class = "p4-boxlist", rows))
  })
  observeEvent(input$p4_reorder, {
    if (!policy_allows(store, "purchase.view")) return(showNotification("You do not have access to Requisitions.", type = "warning"))
    name <- as.character(input$p4_reorder$name %||% ""); id <- as.character(input$p4_reorder$id %||% "")
    # v1.10.0: gentle duplicate-order reminder when the item is already on order
    lines <- tryCatch({ ensure_all_data_loaded(store); inv_on_order_lines(store$sheets[["Requisitions"]], store$sheets, active_asset_definitions(store, asset_definitions), id) }, error = function(e) NULL)
    if (!is.null(lines) && nrow(lines)) {
      reorder_pending(name)
      return(showModal(modalDialog(title = "This item is already on order", size = "m", easyClose = TRUE,
        p(class = "task-note", paste0(name, " already has an order on the way. Please check with your labmates before ordering it again.")),
        tags$ul(lapply(seq_len(nrow(lines)), function(i) tags$li(tags$b(lines$id[i]), paste0(" \u00b7 ", lines$status[i], " \u00b7 ", format(lines$left[i], trim = TRUE), " left to receive", if (nzchar(lines$eta[i])) paste0(" \u00b7 ETA ", lines$eta[i]) else "")))),
        footer = tagList(modalButton("Cancel"), actionButton("p4_reorder_go", "Order again anyway", class = "btn-primary")))))
    }
    go_to_page("requisitions"); session$sendCustomMessage("gulab.p4.reorder", list(name = name))
  }, ignoreInit = TRUE)
  reorder_pending <- reactiveVal("")
  observeEvent(input$p4_reorder_go, {
    removeModal(); go_to_page("requisitions"); session$sendCustomMessage("gulab.p4.reorder", list(name = reorder_pending()))
  }, ignoreInit = TRUE)
  observeEvent(input$p4_open_box, { o <- input$p4_open_box; store$layout_focus <- list(tank = as.character(o$tank), rack = as.character(o$rack), box = as.character(o$box), slot = as.character(o$slot %||% ""), t = as.numeric(Sys.time()), item_id = ""); go_to_page(paste0("ln2_", sub("^.*-", "", as.character(o$tank)))) }, ignoreInit = TRUE)
  # Single source of truth: every write marks the overview dirty; while the Dashboard is open it is recalculated at once (no manual Refresh).
  observeEvent(overview_dirty(), {
    if (isTRUE(overview_dirty()) && identical(overview_status(), "ready") && identical(active_page(), "dashboard") && isTRUE(current_access()$authorized)) {
      overview_data(isolate(calculate_overview())); overview_dirty(FALSE)
    }
  }, ignoreInit = TRUE)
  dash_view <- reactiveVal("all")
  dash_view_title <- function(v) {
    admin <- policy_allows(store, "purchase.manage")
    switch(v, open = if (admin) "Open / pending requests" else "My unfulfilled requests", follow = "Delivery follow-up",
           expiry = "Due / expiry", missing = "Missing locations", if (admin) "Requisitions still waiting" else "My Requisitions")
  }
  dash_view_data <- reactive({
    v <- dash_view()
    if (v %in% c("expiry", "missing")) {
      req(policy_allows(store, "inventory.view")); dashboard_data()
      r <- inventory_task_records(store$sheets, active_asset_definitions(store, asset_definitions), if (v == "expiry") "expiry" else "missing_location", task_expiry_days())
      return(list(kind = "inventory", df = r[, setdiff(names(r), ".key"), drop = FALSE]))
    }
    req(policy_allows(store, "purchase.view")); df <- task_requests()
    keep <- switch(v,
      open = if (policy_allows(store, "purchase.manage")) task_values(df, c("^Status$")) %in% c("Open", "Pending") else { l <- requisition_cost_ledger(df); !l$Cancelled & !l$Fulfilled },
      follow = task_followup_mask(df, task_days()), NULL)
    raw <- if (is.null(keep)) open_requisitions(df) else strip_internal_columns(df[which(keep), , drop = FALSE])
    list(kind = "requisitions", df = raw)
  })
  output$dashboard_requisitions_panel <- renderUI({
    v <- dash_view(); d <- dash_view_data(); admin <- policy_allows(store, "purchase.manage")
    head <- div(class = "dash-list-head",
      div(h3(dash_view_title(v)), span(class = "dash-list-count", paste0(nrow(d$df), if (nrow(d$df) == 1) " record" else " records"))),
      div(class = "dash-list-actions", if (v != "all") actionButton("dash_show_all", "Show all", class = "dash-card-link"),
          actionButton("dash_full_page", paste("Open full page", intToUtf8(8594L)), class = "dash-card-link")))
    if (!nrow(d$df)) return(tagList(head, div(class = "dash-empty",
      strong(if (v != "all") "Nothing to show here" else if (admin) "Nothing is waiting for purchasing action" else "You have no open requests"),
      span(if (v != "all") "No records match this card right now." else if (admin) "Every requisition is received, completed or closed." else "Everything you asked for has arrived. Need something for the lab?"),
      if (v == "all" && !admin && policy_allows(store, "purchase.view")) actionButton("dashboard_new_request", "Request an item", class = "btn-primary"))))
    tagList(head, DTOutput("dashboard_requisitions"))
  })
  observeEvent(input$dash_qa_new,{if(policy_allows(store, "purchase.view")){go_to_page("requisitions");session$sendCustomMessage("gulab.clickWhenReady","requisitions-add")}})
  observeEvent(input$dash_qa_ln2, go_to_page("ln2_1"))
  observeEvent(input$dash_qa_inventory, go_to_page("inventory"))
  observeEvent(input$dash_qa_protocols, go_to_page("protocols"))
  observeEvent(input$dashboard_new_request,{if(policy_allows(store, "purchase.view")){go_to_page("requisitions");session$sendCustomMessage("gulab.clickWhenReady","requisitions-add")}})
  output$dashboard_requisitions <- renderDT({
    d <- dash_view_data(); df <- if (d$kind == "requisitions") requisition_dashboard_display(d$df, store) else d$df
    h <- if (policy_allows(store, "funding.view")) "max(200px, calc(100vh - 660px))" else "max(240px, calc(100vh - 300px))"
    datatable(df, rownames = FALSE, class = "stripe hover", callback = htmlwidgets::JS(paste0(task_status_callback(df), if (d$kind == "requisitions") paste0(requisition_erp_cell_callback(df), dash_waiting_js(df)) else "")),
              options = list(paging = FALSE, scrollX = FALSE, autoWidth = FALSE, scrollY = h, scrollCollapse = FALSE, dom = "ti", columnDefs = local({ w <- c(PO = "110px", Status = "125px", `ERP Order` = "190px", Waiting = "86px", `Expected Delivery` = "135px", `Request Date` = "100px", `Order Date` = "100px", `Received Date` = "110px", `Total Price` = "90px")
                w <- w[names(w) %in% names(df)]; lapply(seq_along(w), function(k) list(targets = which(names(df) == names(w)[k]) - 1L, width = w[[k]], className = "req-nowrap")) }))) # po_col_width / v1.7.0 fixed widths so dates and status are never clipped
  })
  output$dashboard_categories <- renderDT({
    req(policy_allows(store, "inventory.view"));dashboard_data()
    df<-inventory_coverage_summary(store$sheets,active_asset_definitions(store,asset_definitions))
    datatable(df,rownames=FALSE,options=list(paging=FALSE,scrollX=TRUE,dom="t"),class="stripe hover")
  })
  output$task_locations<-renderDT({
    req(policy_allows(store, "inventory.view"));data<-overview_data()$locations
    keep<-intersect(c("Location Code","Location Name","Items"),names(data));data<-data[order(-data$Items),keep,drop=FALSE]
    datatable(data,rownames=FALSE,options=list(pageLength=10,paging=TRUE,scrollX=TRUE,dom="tip"),class="stripe hover")
  })
  output$task_delivery<-renderDT({req(policy_allows(store, "purchase.view"));data<-task_delivery_summary(task_requests());datatable(data,rownames=FALSE,options=list(pageLength=10,dom="tip",language=list(emptyTable="No measured deliveries yet. Record actual receipt dates to build this summary.")),class="stripe hover")})
  output$task_audit<-renderDT({req(policy_allows(store, "data.manage"));dashboard_data();data<-read_audit_log(store,10000);date<-funding_parse_dates(substr(data$Time,1,10));data<-data[!is.na(date)&date>=Sys.Date()-6L,intersect(c("Time","User","Action","Module","Item ID","Field"),names(data)),drop=FALSE];datatable(data,rownames=FALSE,options=list(pageLength=10,order=list(list(0,"desc")),dom="tip",scrollX=TRUE),class="stripe hover")})
  task_go_requests<-function(queue){if(!policy_allows(store, "purchase.view"))return();store$task_request_target<-list(queue=queue,days=task_days(),nonce=as.numeric(Sys.time()));go_to_page("requisitions")}
  task_go_inventory<-function(mode){if(!policy_allows(store, "inventory.view"))return();ensure_all_data_loaded(store);defs<-active_asset_definitions(store,asset_definitions);records<-inventory_task_records(store$sheets,defs,mode,task_expiry_days());store$inventory_task<-mode;store$inventory_task_days<-task_expiry_days();go_to_page("inventory");if(nrow(records))session$onFlushed(function()updateSelectInput(session,"inventory-category",selected=records$.key[1]),once=TRUE)}
observeEvent(input$task_open_requests, dash_view("open"))
observeEvent(input$task_followup, dash_view("follow"))
  observeEvent(input$task_missing_expected,task_go_requests("Missing expected delivery"))
observeEvent(input$task_expiry, dash_view("expiry"))
observeEvent(input$task_missing_locations, dash_view("missing"))
  observeEvent(input$dash_show_all, dash_view("all"))
  observeEvent(input$dash_full_page, { v <- dash_view(); admin <- policy_allows(store, "purchase.manage")
    switch(v, open = task_go_requests(if (admin) c("Requested","Open","Pending") else "My unfulfilled requisitions"), follow = task_go_requests("Delivery follow-up"),
           expiry = task_go_inventory("expiry"), missing = task_go_inventory("missing_location"),
           task_go_requests(if (admin) "Unfulfilled requisitions" else "My unfulfilled requisitions")) })
  observeEvent(input$task_near_budget,{if(policy_allows(store, "funding.view")){store$task_funding_target<-list(view="Near / over limit",nonce=as.numeric(Sys.time()));go_to_page("funding_projects")}})
  observeEvent(input$task_all_budgets,{if(policy_allows(store, "funding.view")){store$task_funding_target<-list(view="Active",nonce=as.numeric(Sys.time()));go_to_page("funding_projects")}})

  output$global_search_bar <- renderUI({
    profile <- current_access()
    if (!isTRUE(profile$authorized) || !policy_allows(store, "inventory.view")) return(NULL)
    return(NULL)  # search now lives inside each page
    tagList(
      div(
        class = "global-search-bar",
        textInput(
          "global_search",
          label = NULL,
          value = "",
          placeholder = "Search all inventory...",
          width = "100%"
        ),
        actionButton("global_search_go", "Search", class = "btn btn-sm btn-outline-primary global-search-button")
      )
    )
  })

  global_search_query <- reactiveVal("")

  lapply(names(asset_definitions), function(key) {
    observeEvent(input[[paste0("inventory-asset_", key, "-clear_search")]], {
      updateTextInput(session, "global_search", value = "")
      global_search_query("")
    }, ignoreInit = TRUE)
  })

  global_search_data <- reactive({
    q <- str_squish(global_search_query())
    req(nchar(q) >= 2)
    ensure_all_data_loaded(store)
    search_inventory_records(
      store$sheets,
      active_asset_definitions(store, asset_definitions),
      q,
      category = "__ALL__",
      location = "__ALL__",
      stock = "any"
    )
  })

  observeEvent(input$global_search_go, {
    q <- str_squish(input$global_search %||% "")
    if (nchar(q) < 2) {
      return(showNotification("Enter at least 2 characters to search inventory.", type = "warning"))
    }
    global_search_query(q)
    results <- withProgress(message = "Searching inventory", value = 0, {
      incProgress(0.2, detail = "Reading inventory categories")
      found <- global_search_data()
      incProgress(0.8, detail = "Matching records")
      found
    })
    result_categories <- unique(as.character(results$.asset_key))
    if (length(result_categories) == 1L) {
      updateSelectInput(session, "inventory-category", selected = result_categories[[1]])
    }
    showModal(
      modalDialog(
        title = paste0("Search inventory — ", q),
        size = "l",
        easyClose = TRUE,
        footer = tagList(
          modalButton("Close"),
          actionButton("global_open_result", "Open selected item", class = "btn btn-primary")
        ),
        uiOutput("global_search_summary"),
        DTOutput("global_search_results")
      )
    )
  }, ignoreInit = TRUE)

  output$global_search_summary <- renderUI({
    results <- global_search_data()
    locations <- unique(results$Location[nzchar(results$Location)])
    div(
      class = "inventory-search-summary global-search-summary",
      paste0(
        format(nrow(results), big.mark = ","), " matching item", if (nrow(results) == 1) "" else "s",
        if (length(locations)) paste0(" · ", length(locations), " location", if (length(locations) == 1) "" else "s") else ""
      )
    )
  })

  output$global_search_results <- renderDT({
    results <- global_search_data()
    display <- results[, c("Item", "Category", "Available", "Location", "Identifier", "Matched information"), drop = FALSE]
    datatable(
      display,
      rownames = FALSE,
      selection = "single",
      escape = TRUE,
      options = compact_dt_options(pageLength = 10, scrollX = TRUE, columns = names(display)),
      class = "stripe hover"
    )
  }, server = FALSE)

  observeEvent(input$global_search_results_rows_selected, {
    idx <- input$global_search_results_rows_selected
    results <- global_search_data()
    if (length(idx) != 1L || idx < 1L || idx > nrow(results)) return()
    updateSelectInput(session, "inventory-category", selected = as.character(results$.asset_key[idx]))
  }, ignoreInit = TRUE)

  pending_inventory_item <- reactiveVal(NULL)

  open_inventory_item <- function(key, search_value) {
    if (!key %in% names(active_asset_definitions(store, asset_definitions))) {
      return(showNotification("This inventory category is unavailable.", type = "warning"))
    }
    pending_inventory_item(list(key = key, search = search_value))
    removeModal()
    go_to_page("inventory")
    session$onFlushed(function() {
      updateSelectInput(session, "inventory-category", selected = key)
    }, once = TRUE)
  }

  observe({
    target <- pending_inventory_item()
    req(target, identical(active_page(), "inventory"))
    req(identical(input[["inventory-category"]], target$key))
    session$onFlushed(function() {
      updateTextInput(session, paste0("inventory-asset_", target$key, "-search"), value = target$search)
      pending_inventory_item(NULL)
    }, once = TRUE)
  })

  observeEvent(input$global_open_result, {
    idx <- input$global_search_results_rows_selected
    results <- global_search_data()
    if (!length(idx) || idx < 1L || idx > nrow(results)) {
      return(showNotification("Select one search result first.", type = "warning"))
    }
    row <- results[idx[1], , drop = FALSE]
    key <- as.character(row$.asset_key[1])
    search_value <- trimws(as.character(row$.item_id[1] %||% ""))
    if (!nzchar(search_value)) search_value <- as.character(row$Item[1] %||% "")
    open_inventory_item(key, search_value)
  }, ignoreInit = TRUE)

  locations_data <- reactive({
    req(identical(overview_status(), "ready"))
    overview_data()$locations
  })

  output$locations_ui <- renderUI({
    if (!identical(overview_status(), "ready")) {
      return(section_card("Storage Locations", if (identical(overview_status(), "error"))
        "Could not load location counts. Click Refresh summaries to try again."
        else "Loading storage location counts. Please wait..."))
    }
    df <- locations_data()
    tagList(
      div(class = "asset-toolbar asset-find-toolbar gulab-loc-toolbar",
        div(class = "asset-find-filter", style = "flex:2 1 320px;", textInput("locations_search", NULL, placeholder = "Search locations and the items stored in them (name, ID, catalog #, box...)", width = "100%")),
        div(class = "asset-find-filter", style = "flex:0 0 190px;", selectInput("locations_usage", NULL, c("All locations" = "all", "In use" = "used", "Not in use" = "unused"), width = "100%")),
        downloadButton("locations_export", "Export CSV", class = "btn-secondary-soft"),
        actionButton("locations_reset", "Reset", class = "btn-light"),
        actionButton("overview_refresh", "Refresh", class = "btn-light")
      ),
      DTOutput("locations_table")
    )
  })

  locations_filtered <- reactive({
    df <- locations_data()
    lq <- tolower(trimws(input$locations_search %||% ""))
    if (nzchar(lq)) {
      by_text <- Reduce(`|`, lapply(intersect(c("Location Code", "Location Name", "Description"), names(df)), function(cn) grepl(lq, tolower(as.character(df[[cn]])), fixed = TRUE)), FALSE)
      ensure_all_data_loaded(store)
      cnt <- locations_item_matches(store$sheets, active_asset_definitions(store, asset_definitions), lq, as.character(df[["Location Code"]]))
      mi <- as.integer(unname(cnt[as.character(df[["Location Code"]])])); mi[is.na(mi)] <- 0L
      df[["Matching items"]] <- mi; by_text[is.na(by_text)] <- FALSE
      df <- df[by_text | mi > 0L, , drop = FALSE]
    }
    use <- input$locations_usage %||% "all"
    if ("Items" %in% names(df) && use == "used") df <- df[!is.na(df$Items) & df$Items > 0, , drop = FALSE]
    if ("Items" %in% names(df) && use == "unused") df <- df[is.na(df$Items) | df$Items <= 0, , drop = FALSE]
    df
  })
  output$locations_export <- downloadHandler(filename = function() paste0("locations_", format(Sys.Date(), "%Y%m%d"), ".csv"), content = function(file) utils::write.csv(locations_filtered(), file, row.names = FALSE, na = ""))
  observeEvent(input$locations_reset, { updateTextInput(session, "locations_search", value = ""); updateSelectInput(session, "locations_usage", selected = "all") }, ignoreInit = TRUE)
  output$locations_table <- renderDT({
    df <- locations_data()
    df <- locations_filtered()
    lq <- ""
    if (nzchar(lq)) df <- df[Reduce(`|`, lapply(intersect(c("Location Code", "Location Name", "Description"), names(df)), function(cn) grepl(lq, tolower(as.character(df[[cn]])), fixed = TRUE)), FALSE), , drop = FALSE]
    keep <- intersect(c("Location Code", "Location Name", "Description", "Items", "Matching items"), names(df))
    datatable(
      df[, keep, drop = FALSE],
      rownames = FALSE,
      selection = "none",
      options = compact_dt_options(pageLength = 15, scrollX = FALSE, columns = keep),
      callback = htmlwidgets::JS(
        "table.on('dblclick', 'tbody tr', function() { var row = table.row(this).data(); if (row && row[0]) Shiny.setInputValue('locations_row_dblclick', row[0], {priority: 'event'}); });"
      ),
      class = "stripe hover"
    )
  }, server = FALSE)

  selected_location_code <- reactiveVal(NULL)

  location_inventory_data <- reactive({
    req(selected_location_code())
    ensure_all_data_loaded(store)  # gulab_loc_detail_fix: load the inventory even when the counts came from the shared cache
    location_inventory_records(store$sheets, active_asset_definitions(store, asset_definitions), selected_location_code())
  })

  observeEvent(input$locations_row_dblclick, {
    code <- trimws(as.character(input$locations_row_dblclick %||% ""))
    if (!nzchar(code) || !code %in% as.character(locations_data()[["Location Code"]])) return()
    selected_location_code(code)
    showModal(modalDialog(
      title = paste("Inventory at", code),
      size = "l", easyClose = TRUE,
      uiOutput("location_inventory_summary"),
      DTOutput("location_inventory_table"),
      div(class = "loc-pop-hint", "Click a row, then Open selected item to jump to it. Use Show in Items list to keep this location as the search."),
      footer = tagList(actionButton("location_back", "Back to locations", class = "btn-light"), actionButton("location_to_list", "Show in Items list", class = "btn-light"), modalButton("Close"), actionButton("location_open_item", "Open selected item", class = "btn btn-primary"))
    ))
  }, ignoreInit = TRUE)

  observeEvent(input$location_back, show_locations_popup(), ignoreInit = TRUE)
  observeEvent(input$dash_find_loc, show_locations_popup(), ignoreInit = TRUE)
  go_find <- function(q) { pending_items_search(trimws(q)); go_to_page("inventory"); session$onFlushed(function() updateSelectInput(session, "inventory-category", selected = "__all__"), once = TRUE) }
  observeEvent(input$dash_find_go, go_find(input$dash_find %||% ""), ignoreInit = TRUE)
  observeEvent(input$dash_find_enter, go_find(input$dash_find_enter %||% ""), ignoreInit = TRUE)
  pending_tank_search <- reactiveVal(NULL)
  pending_tank_vsearch <- reactiveVal(NULL)
  observeEvent(input$go_tank, {
    g <- input$go_tank; pending_tank_search(list(page = paste0("ln2_", g$tank), q = as.character(g$q %||% ""))); go_to_page(paste0("ln2_", g$tank))
  }, ignoreInit = TRUE)
  observeEvent(store$layout_focus, {   # Phase 3: "View in Layout" from an inventory list or drawer
    f <- store$layout_focus; req(!is.null(f), nzchar(as.character(f$tank %||% "")))
    pg <- paste0("ln2_", sub("^.*-", "", f$tank)); pending_tank_vsearch(list(page = pg, q = as.character(f$name %||% ""))); go_to_page(pg)
  }, ignoreInit = TRUE)
  observe({   # highlight the vials in the box map once the tank page has been drawn
    t <- pending_tank_vsearch(); req(t, identical(active_page(), t$page), !is.null(input[[paste0(t$page, "-vsearch")]]))
    session$onFlushed(function() updateTextInput(session, paste0(t$page, "-vsearch"), value = t$q), once = TRUE); pending_tank_vsearch(NULL)
  })
  observe({
    t <- pending_tank_search(); req(t, identical(active_page(), t$page), !is.null(input[[paste0(t$page, "-search")]]))
    session$onFlushed(function() updateTextInput(session, paste0(t$page, "-search"), value = t$q), once = TRUE); pending_tank_search(NULL)
  })
  pending_items_search <- reactiveVal(NULL)
  observeEvent(input$location_to_list, {
    code <- selected_location_code(); req(code); pending_items_search(code); removeModal(); go_to_page("inventory")
    session$onFlushed(function() updateSelectInput(session, "inventory-category", selected = "__all__"), once = TRUE)
  }, ignoreInit = TRUE)
  observe({
    v <- pending_items_search(); req(v, identical(active_page(), "inventory"), identical(input[["inventory-category"]], "__all__"), !is.null(input[["inventory-all_search"]]))
    session$onFlushed(function() updateTextInput(session, "inventory-all_search", value = v), once = TRUE); pending_items_search(NULL)
  })
  output$location_inventory_summary <- renderUI({
    results <- location_inventory_data()
    div(class = "inventory-search-summary",
        paste0(format(nrow(results), big.mark = ","), " inventory item", if (nrow(results) == 1L) "" else "s",
               " at this location or its detailed positions"))
  })

  output$location_inventory_table <- renderDT({
    results <- location_inventory_data()
    display <- results[, c("Category", "Item", "Available", "Location Code", "Identifier"), drop = FALSE]
    datatable(display, rownames = FALSE, selection = "single", escape = TRUE,
              options = compact_dt_options(pageLength = 15, scrollX = TRUE, columns = names(display)),
              class = "stripe hover")
  }, server = FALSE)

  observeEvent(input$location_open_item, {
    results <- location_inventory_data()
    idx <- input$location_inventory_table_rows_selected
    if (length(idx) != 1L || idx < 1L || idx > nrow(results)) {
      return(showNotification("Select an inventory item first.", type = "warning"))
    }
    row <- results[idx, , drop = FALSE]
    key <- as.character(row$.asset_key[1])
    search_value <- trimws(as.character(row$.item_id[1] %||% ""))
    if (!nzchar(search_value)) search_value <- as.character(row$Item[1] %||% "")
    open_inventory_item(key, search_value)
  }, ignoreInit = TRUE)

  main_page_body <- reactive({
    page <- active_page()
    profile <- page_access_profile()
    req(!is.null(profile))
    if (app_login_enabled && (!isTRUE(profile$authorized) || identical(page, "login"))) {
      return(app_login_ui(login_message(), mode = login_mode(), activation_user = activation_user(), pin_carried = !is.null(activation_pin())))
    }
    if (!isTRUE(profile$authorized) || identical(page, "access_denied")) {
      return(permission_denied_ui(profile))
    }

    if (identical(page, "dashboard")) {
      return(uiOutput("dashboard_ui"))
    }
    if (identical(page, "funding_projects")) {
      return(funding_projects_module_ui("funding_projects", policy_allows(store, "funding.manage")))
    }
    if (identical(page, "requisitions")) {
      return(requisitions_module_ui("requisitions", isTRUE(profile$permissions[["Manage Requisitions"]])))
    }
    if (identical(page, "inventory")) {
      return(shiny::isolate(inventory_module_ui("inventory", asset_definitions, store)))
    }
    if (identical(page, "equipment_directory")) return(shiny::isolate(equipment_directory_ui("equipment_directory", store)))
    if (identical(page, "protocols")) return(shiny::isolate(protocols_ui("protocols", store)))
    if (page %in% c("ln2_1", "ln2_2")) { tcode <- paste0("LN2-TANK-", sub("^ln2_", "", page)); return(shiny::isolate(ln2_ui(page, tcode, ln2_tanks[[tcode]]))) }
    if (identical(page, "locations")) {
      return(div(class = "gulab-inventory-workspace gulab-location-workspace", page_header("Locations", "Pick a storage location to see what is stored there"), uiOutput("locations_ui")))
    }
    if (identical(page, "physical_count")) {
      return(physical_count_module_ui("physical_count", asset_definitions))
    }
    if (identical(page, "disposal")) {
      return(disposal_module_ui("disposal"))
    }
    if (identical(page, "reports")) {
      return(reports_module_ui("reports",store))
    }
    if (identical(page, "help")) return(gulab_help_ui(current_access(), store))
    if (identical(page, "settings")) {
      return(shiny::isolate(settings_module_ui("settings", store)))
    }
    if (identical(page, "system")) return(shiny::isolate(system_module_ui("system", store)))
    if (startsWith(page, "asset_")) {
      key <- sub("^asset_", "", page)
      req(key %in% names(asset_definitions))
      return(asset_module_ui(
        paste0("asset_", key),
        asset_definitions[[key]],
        policy_allows(store, "inventory.edit"),
        can_add = inventory_can_add(store)
      ))
    }

    uiOutput("dashboard_ui")
  })
  # v1.8.3: one quiet line at the top of each workspace: what this page is for and the first click.
  output$main_page <- renderUI({
    body <- main_page_body()
    hint <- gulab_page_hint(active_page())
    if (is.null(hint)) body else tagList(hint, body)
  })
  observeEvent(input[["settings-open_requisitions"]], {
    if(policy_allows(store, "purchase.manage")) go_to_page("requisitions")
  }, ignoreInit = TRUE)
}

tryCatch(gulab_apply_list_overrides(), error = function(e) NULL)
later::later(function() tryCatch(gulab_boot_confirm(APP_ROOT), error = function(e) NULL), 60)   # the program survived its first minute: an automatic update is confirmed
tryCatch(erp_queue_host_start(), error = function(e) NULL)
tryCatch(erp_cmd_host_start(), error = function(e) NULL)   # host timer: one-time SET_CREDENTIALS commands from the web (R/erp_cred_command.R)   # host-side worker for queued "Sync via host" jobs (R/erp_queue.R)
shiny::onStop(function() tryCatch(gulab_fast_flush(30), error = function(e) NULL))   # v1.10.0: nothing stays only in the fast copy when the service stops
gulab_prof_mark("ui + server defined")
gulab_prewarm_ui(ui)
shinyApp(xook_wrap_ui(ui), server, uiPattern = ".*")
# GuLab UI toolkit 1.8.1 installed
# GuLab task views 1.9.0 installed
