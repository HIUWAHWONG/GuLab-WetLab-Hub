# Gu Lab Requisitions 1.3 - managed funding projects, budgets and inline project selection.
# Based on the supplied COH ERP training material; this module records manual
# updates. One record represents one item/service line. It never submits to ERP.
GULAB_REQUISITIONS_VERSION <- "1.0"

requisition_priorities <- c("Low","Medium","High")
requisition_statuses <- c("Requested","Needs Info","Open","Pending","Approved","PO(s) Created","PO(s) Dispatched","Partially Dispatched","Partially Received","Received","PO(s) Partially Completed","PO(s) Completed","Canceled","Denied","Merged")
# ERP is the source of truth: a status the app does not know yet is added to the list (and remembered), never rejected.
requisition_statuses_base <- requisition_statuses
gulab_load_erp_statuses()

requisition_channels <- c("Buyer to determine", "COH Item Master", "Preferred Hosted Catalog",
  "Web Catalog / Punchout", "Special Request")
requisition_channel_choices <- stats::setNames(requisition_channels, c("Not sure - buyer to decide",
  "COH Item Master", "Preferred Hosted Catalog", "Web Suppliers (punchout)", "Special Request (non-catalog)"))
requisition_channel_help <- c(
  "Buyer to determine" = "Not sure where to buy? Describe the item or add a product link; the buyer will choose the channel.",
  "COH Item Master" = "An item already listed in COH's internal item catalog, including stocked supplies. Add the COH Item Master ID if known; it is different from this app's Record ID.",
  "Preferred Hosted Catalog" = "Pre-approved hosted products in GHX with negotiated pricing, for example eligible Fisher or VWR items. Select the hosted product entry when available.",
  "Web Catalog / Punchout" = "Shop a supplier catalog opened from ERP / GHX, such as Fisher, Staples or Amazon. An ordinary supplier purchase is not automatically a Special Request.",
  "Special Request" = "For an item or service that cannot be found in COH Item Master or the available hosted / web catalogs. The buyer will complete the supplier, item or quote details needed for the non-catalog request.")
requisition_types <- c("Standard", "Amount Only", "Bill Only")
requisition_completed <- c("Received","PO(s) Completed")
requisition_operator_manual <- "Zhilian Jia"   # v1.6.6: web / manual form saves
requisition_operator_erp <- "Xiaohua Huang"    # v1.6.6: Sync with ERP creates and updates
requisition_tracking_columns <- c("Category","Request Operator","Linked Orders","Lead Time Days","Lead Time Basis","ERP Buyer","ERP Ship To","ERP Item Category","ERP Requisition Date","ERP Requisition Name","ERP Requester","ERP Budget Status","ERP Requisition Total","Total Price", "Import Key", "Import Source", "Imported At", "ERP Business Unit", "Created By", "History Revisions", "Request Category", "Supplier", "Physical State", "Approval Date",
  "Status Updated At", "Status Note", "Status History", "Item Type", "Purchase Channel",
  "Item Master ID", "Package / Specification", "Needed By", "Deliver To", "Delivery Location",
  "Ship To", "Quote / Document Link", "Rush Requested", "Rush Reason", "ERP Requisition ID",
  "ERP Line", "Supplier Order Number", "Purchase Order(s)", "Attachments", "PO Date", "PO Status", "PO Supplier ID", "PO Supplier Name", "Supplier ID", "Supplier Name", "PO Dispatched At", "Received At",
  "Expected Delivery", "Quantity Received", "GL Business Unit", "Account", "Fund", "Department",
  "Operating Unit", "PC Business Unit", "Project", "Activity", "Contract ID", "Serial Number",
  # v1.4.47 (Phase 2): read-only original-request snapshot, split / merge links and the stock-in link. All are added to old workbooks automatically.
  "Original Item Description", "Original Supplier Item", "Original Quantity", "Original Requester", "Original Request Date",
  "Split From ID", "Merged Group", "Stocked Flag", "Stock Table", "Stock Item ID")


requisition_queue_views <- c("My requests","Orders handled by me","Project needs review","Legacy records","Unfulfilled requisitions","My unfulfilled requisitions","Delivery follow-up","Missing expected delivery")

requisition_option_defaults <- list(
  "Request Category" = c("Special Item Request", "Inventory", "Service Request"),
  "Supplier / Vendor" = c("1 PLUS CARES INC (0000026880)", "1000 BULBS.COM (0000012261)", "10056807 MANITOBA INC OA WEB WIZARDS (0000007921)", "10X GENOMICS INC (0000017369)", "1105 MEDIA INC (0000028856)", "125 EMS HOTEL LLC (0000025001)", "19TH HOLE GOLF PRODUCTIONS (0000026254)", "1CLICK CHEMISTRY INC (0000022630)", "1ST RESPONSE SAFETY & COMPLIANCE LLC (0000028125)", "2010 OFFICE FURNITURE INC (0000027905)", "22 MILES INC (0000020670)", "24 CARROTS LLC (0000000005)", "24 HOUR FITNESS USA LLC (0000023614)", "270 ARTS INC (0000000008)", "2-90 SIGN SYSTEMS (0000000002)", "2BIND GMBH (0000029540)", "340B HEALTH (0000008698)", "3500 KELVIN LC (0000029388)", "3BRAIN US LLC (0000029727)", "3D IMAGING DRUG DESIGN & DEVELOPMENT LLC (0000000012)", "3DR LABS LLC (0000021937)", "3M CORPORATION (0000000015)"),
  "Supplier Location" = character(),
  "UNSPSC Category" = c("Med/surg instrument maintenance/repair - 85161503", "Sequenced delivery service - 73151505", "Glutaraldehyde antiseptic - 51472002", "Human tissue dressing or skin grafts - 42312702", "General surgical instruments - 42296802", "Surgical robotic systems - 42296219", "Surgical Clamp/Forcep/Ligator Access - 42291808", "Needle/sharps disposal containers/carts - 42192802", "APPAREL - APPAREL", "BENEFITS- DISABILITY - BEN- DISABILITY", "BENEFITS- EMPLOYEE - BEN- EMPLOYEE", "BENEFITS- INSURANCE HEALTH - BEN- INS HEALTH", "BENEFITS- INSURANCE LIFE - BEN- INS LIFE", "BENEFITS- PENSION & RETIREMENT - BEN- PENSION & RET", "BENEFITS- RELOCATION - BEN- RELOCATION", "BENEFITS- WORKERS COMPENSATION INS - BEN- WKRS COMP INS", "CAPITAL EQUIPMENT DISCRETE - CAPITAL EQUIPMENT", "CLEANING SUPPLIES - CLEANING SUPPLIES", "COMMEMORATIVE ITEM - COMMEMORATIVE ITEM", "CONSULTING - CONSULTING", "CONTRACT SERVICES - PRINT - CONTRACT SVC-PRINT", "CONTRACT SERVICES - CONTRACT SVCS", "DUES/SUBSCRIPTIONS - DUES-SUBSCRIPTIONS", "EVENT SERVICES - EVENT SERVICES", "IMPLANTS - IMPLANTS", "INSURANCE - INSURANCE", "LAB SUPPLIES - LAB SUPPLIES", "LEASES AND RENTALS - LEASES AND RENTALS", "LEGAL FEES - LEGAL FEES", "LICENSES/TAXES - LICENSES-TAXES", "MARKETING - MARKETING", "MEDICAL GASES - MEDICAL GASES", "MEDICAL SUPPLIES - MEDICAL SUPPLIES", "MINOR EQUIPMENT - MINOR EQUIPMENT", "OFFICE SUPPLIES - OFFICE SUPPLIES", "PHARMACEUTICALS - PHARMACEUTICALS", "POSTAGE/COURIER - POSTAGE-COURIER", "PRINTED MATERIALS - PRINTED MATERIALS", "PROFESSIONAL FEES-REGISTRY - PROF FEES-REGISTRY", "PROFESSIONAL FEES - PROFESSIONAL FEES", "RADIOACTIVE MATERIALS - RADIOACTIVE MATLS", "RECRUITMENT - RECRUITMENT", "REGISTRY/STAFFING - REGISTRY-STAFFING", "REPAIRS AND MAINTENANCE - REPAIRS AND MAINT", "SERVICE FEES - SERVICE FEES", "SOFTWARE/HARDWARE - SOFTWARE-HARDWARE", "ACTIVITY COMMITTEE - ACTIVITY COMMITTEE", "ASSIST PROGRAM - EAP - ASSIST PROG - EAP", "INSURANCE - GROUP LIFE - INS- GROUP LIFE", "LONG TERM DISABILITY - LT DISABILITY", "OUTSOURCED PRINTING - OUTSOURCED PRINTIN", "ART/DESIGN/GRAPHIC - ART-DESIGN-GRAPHIC", "CONTRACT SERVICES - OTHER - CONTRACT SVC-OTHER", "OUTSIDE LAB - OUTSIDE LAB", "PATIENT SERVICES - PATIENT SERVICES", "PHOTO/VIDEO - PHOTO-VIDEO", "PROFESSIONAL SERVICES - OTHER - PROF SVCS - OTHER", "TRANSPORTATION - TRANSPORTATION"),
  "UOM" = c("BX - Box", "CA - Case", "PC - Piece", "EA - Each", "BO - Bottle", "KT - Kit", "PK - Cello Pack", "PR - Pair", "CT - Carton", "5I - Standard Cubic Foot", "AM - Ampule", "BC - Bucket", "BD - Bundle", "BG - Bag", "BK - Book", "BL - Bale", "BR - Barrels", "CC - Cubic Centimeter", "CD - Carat", "CI - Cubic Inches", "CM - Centimeters", "CN - Can", "CO - Container", "CR - Cubic Meter", "CTR - Centiliter", "CYD - Cone Yard", "DA - Days", "DH - Miles", "DK - Kilometers", "DMR - Decimeter", "DP - Dozen Pair", "DR - Drum", "DZ - Dozen", "FO - Fluid Ounce", "FT - Feet", "GA - Gallon", "GJ - Dozen Pair", "GR - Gram", "GS - Gross", "H3 - Head Count", "HA - Hectare", "HF - Hundred Feet", "IN - Inches", "JR - Jar", "K6 - Kiloliter", "KG - Keg", "KI - Crate", "KN - Cone", "LB - Pound", "LF - Linear Foot", "LH - Labor Hours", "LI - Linear Inch", "LO - Lot", "LT - Long Tons", "LY - Layer UOM", "M2 - Square Meter", "MC - Master Carton", "ME - Milligram", "MI - Micrometer", "ML - Milliliters", "MM - Millimeters", "MO - Months", "MR - Meter", "NP - Inner Pack", "O1 - Master Case Purchasing", "OZ - Ounce - Av", "PD - Pad", "PF - Pallet (Lift)", "PP - Plate", "PT - Pint", "QT - Quart", "RE - Reel", "RL - Roll", "SE - Section", "SF - Square Feet", "SH - Sheet", "SL - Sleeve", "SO - Spool", "SP - Self Package", "ST - Short Tons", "SY - Square Yard", "T - Tonne (metric ton)", "TB - Tube", "TH - Thousand", "TO - Troy Ounces", "TT - Tote", "TY - Tray", "UN - Unit", "US - Dose", "V1 - Flat", "VI - Vial", "WK - Week", "WP - Pennyweight", "YD - Yard", "YR - Years"),
  "Physical State" = c("Liquid", "Powder", "Solid", "Tablets"),
  "Supplier" = c("Acros Organics", "Bio-Rad Laboratories, Inc.", "Boston BioProducts", "Cardinal Health, Inc.", "Fisher Scientific", "Invitrogen", "PharmCo Laboratories", "Roche Diagnostics", "Sigma-Aldrich Corporation", "The Clorox Company", "Thermo Fisher Scientific")
)



requisition_request_form <- function(ns, prefix = "request", row = NULL, recipient = "", requester = "", store = NULL) {
  id <- function(key) ns(paste0(prefix, "_", key))
  val <- function(name, default = "") if (is.null(row)) default else requisition_value(row, name)
  kind <- val("Item Type", "Goods"); type <- val("Request Type", "Standard")
  channel <- val("Purchase Channel", "Buyer to determine")
  category <- requisition_request_category(row)
  category_choices <- requisition_dropdown_choices(c("Buyer to determine", requisition_option_values(store, "Request Category")), category, blank = FALSE)
  names(category_choices)[unname(category_choices) == "Buyer to determine"] <- "Not sure / catalog purchase"
  service_condition <- sprintf("input['%s'] === 'Service Request' || (input['%s'] === 'Buyer to determine' && input['%s'] === 'Service')", id("category"), id("category"), id("kind"))
  goods_condition <- paste0("!(", service_condition, ")")
  special_condition <- sprintf("input['%s'] === 'Special Item Request' || input['%s'] === 'Service Request'", id("category"), id("category"))
  general_condition <- paste0("!(", special_condition, ")")
  tagList(
    p(class = "text-muted", "One request = one item or service. Only the item name (or a pasted product link) is needed; everything else is optional and the buyer can complete it."),
    div(class = "record-form-grid",
      requisition_person_input(id("requester"), "Requester / end user", val("Requester", requester), store),
      requisition_person_input(id("operator"), "Order operator", val("Requisition Originator", site_cfg("default_operator","")), store,optional=TRUE),
      requisition_date_input(id("request_date"), "Request date", val("Request Date", as.character(Sys.Date()))),
      textInput(id("item"), "Item / service description (or paste a product link below)", val("Item Description")),
      selectInput(id("item_category"), "Category", c(requisition_categories), selected = { c0 <- val("Category"); if (nzchar(c0)) c0 else if (is.null(row)) "Reagents" else requisition_guess_category(val("Item Description")) }),
      selectInput(id("category"), "Request type", category_choices, selected = category),
      conditionalPanel(sprintf("input['%s'] === 'Buyer to determine'", id("category")),
        selectInput(id("kind"), "Item type", requisition_choices(c("Goods", "Service"), kind, !is.null(row)), selected = kind)),
      conditionalPanel(sprintf("input['%s'] === 'Buyer to determine'", id("category")),
        selectInput(id("channel"), "Purchase category (choose Not sure if unknown)",
          requisition_choices(requisition_channel_choices, channel, !is.null(row)), selected = channel, width = "100%"),
        lapply(names(requisition_channel_help), function(category) conditionalPanel(
          sprintf("input['%s'] === '%s'", id("channel"), category),
          p(class = "text-muted", style = "margin:4px 0 8px", requisition_channel_help[[category]]))),
        conditionalPanel(sprintf("!input['%s']", id("channel")),
          p(class = "text-muted", "This legacy record has no purchase category. Select a category or Not sure when you can identify it."))),
      conditionalPanel(goods_condition,
        numericInput(id("quantity"), "Quantity to buy", value = requisition_num(val("Quantity", "1")), min = 0.001),
        requisition_option_input(id("unit"), "Order unit / UOM", "UOM", val("Unit of Measure (UOM)", "EA"), store),
        requisition_option_input(id("physical_state"), "Physical state (if relevant)", "Physical State", val("Physical State"), store),
        class = "record-form-grid", style = "grid-column:1 / -1"),
      conditionalPanel(service_condition,
        selectInput(id("service_unit"), "Order unit / UOM", choices = c("EA" = "EA"), selected = "EA"),
        p(class = "text-muted", "Services are tracked as 1 EA. Describe scope and duration in the specifications; enter the entire service cost in Total price if known."),
        style = "grid-column:1 / -1"),
      textInput(id("spec"), "Package size / specifications", val("Package / Specification"), placeholder = "Example: 500 tips / box; 10 boxes / case"),
      conditionalPanel(general_condition,
        textInput(id("suggested_vendor"), "Suggested supplier (if known)", val("Supplier / Vendor"))),
      conditionalPanel(special_condition,
        requisition_option_input(id("vendor"), "Supplier / Vendor", "Supplier / Vendor", val("Supplier / Vendor"), store),
        textInput(id("supplier_location"), "Supplier location (if known)", val("Supplier Location")),
        requisition_option_input(id("category_name"), "UNSPSC / Category name", "UNSPSC Category", val("UNSPSC Category"), store),
        requisition_option_input(id("supplier"), "Supplier", "Supplier", val("Supplier"), store),
        class = "record-form-grid", style = "grid-column:1 / -1"),
      textInput(id("catalog"), "Supplier catalog / part number (if known)", val("Supplier Item #")),
      textInput(id("link"), "Product link", val("Item Link")),
      selectInput(id("priority"), "Priority", requisition_choices(requisition_priorities,val("Priority","Medium")), selected = val("Priority", "Medium")),
      textInput(id("recipient"), "Deliver to / contact name", val("Deliver To", recipient)),
      requisition_shipto_input(id("ship"), "Ship to", val("Ship To"), store, requester),
      numericInput(id("price"), "Total price (USD, entire item or service line)",
        value = if (is.null(row) || !nzchar(val("Total Price")) && !nzchar(val("Price Per UOM"))) NA_real_ else requisition_amounts(row)[1L], min = 0, step = .01),
      textInput(id("delivery"), "Lab / room / delivery location", val("Delivery Location")),
      funding_project_input(id("project"), requisition_project_default(row), store),
      p(class = "text-muted", "Used for project cost tracking. This is the Project in ChartFields3, not the 5-digit Fund. Historical FundingSource project numbers remain included.")),
    tags$details(tags$summary("Quotes and notes (optional)"),
      div(class = "record-form-grid",
        textInput(id("document"), "Quote / supporting document link or shared path", val("Quote / Document Link")),
        textAreaInput(id("purpose"), "Purpose / justification / special instructions", val("Header Comments"), rows = 2),
        textAreaInput(id("notes"), "Other notes", val("Notes"), rows = 2))),
    tags$details(tags$summary("ERP request options (optional; the buyer can complete these)"),
      div(class = "record-form-grid",
        selectInput(id("type"), "ERP requisition type", requisition_choices(requisition_types, type, !is.null(row)), selected = type),
        textInput(id("master"), "COH Item Master ID", val("Item Master ID")),
        textInput(id("manufacturer"), "Manufacturer", val("Manufacturer")),
        textInput(id("manufacturer_item"), "Manufacturer part number", val("Manufacturer Item #")),
        textInput(id("name"), "Request group / requisition name (optional)", val("Requisition Name / Internal P_ID"))),
      p(class = "text-muted", "Standard covers most purchases. Amount Only is for services with invoices over time. Bill Only is for supplier-provided items already consumed and requires appropriate ERP access.")))
}


requisition_progress_fields <- c(originator="Requisition Originator",erp="ERP Requisition ID",erp_line="ERP Line",
  supplier_order="Supplier Order Number",po="Purchase Order(s)",contract="Contract ID",serial="Serial Number",gl="GL Business Unit",
  account="Account",fund="Fund",department="Department",operating="Operating Unit",pc="PC Business Unit",activity="Activity")




requisitions_module_ui <- function(id, can_manage = TRUE) {
  ns <- NS(id)
  # GuLab UI layout 1.8.1: filters and actions share one responsive toolbar.
  tagList(funding_project_styles(), requisition_capture_assets(),
    NULL,
    page_header("Requisitions", NULL, actions = tags$small(class="req-workflow-version", `data-workflow-version`=GULAB_REQUISITIONS_VERSION,paste("Requisitions",GULAB_REQUISITIONS_VERSION))),
    # Phase 4: two slim layers. Layer 1 = status chips + to-stock badge (+ project budgets for admins). Layer 2 = search + status filter | actions.
    div(class = "req-p4-bar1", uiOutput(ns("p4_chips"), inline = TRUE), uiOutput(ns("stock_banner"), inline = TRUE), uiOutput(ns("p4_budgets"), inline = TRUE)),
    div(class = "asset-toolbar requisition-toolbar req-layout-toolbar req-p4-bar2",
      div(class = "req-toolbar-filters",
        textInput(ns("search"), NULL, placeholder = "Search all request details"),
        requisition_queue_input(ns("queue"))),
      div(class = "req-p4-actions",
        actionButton(ns("add"), "+ New request", class = "btn-primary"),
        actionButton(ns("copy_request"),"Order again",class="btn-light",title="Start a new request using the item, supplier and cost of the selected request (or your latest one)"),
        if (isTRUE(can_manage)) actionButton(ns("capture_open"), "Sync with ERP", class = "btn-primary-soft"),
        div(class = "dropdown req-more-dd", tags$button(type = "button", class = "btn btn-light dropdown-toggle", `data-bs-toggle` = "dropdown", `data-bs-auto-close` = "outside", `aria-expanded` = "false", "More"),
          div(class = "dropdown-menu dropdown-menu-end req-more-menu",
            uiOutput(ns("column_chooser")),
            downloadLink(ns("export"), "Export CSV", class = "dropdown-item"),
            actionLink(ns("refresh"), "Refresh", class = "dropdown-item"), uiOutput(ns("bulk_delete_ui"), inline = TRUE))))),
    div(class = "full-table-panel req-main-table", DTOutput(ns("table"))), uiOutput(ns("drawer")))
}

requisitions_module_server <- function(id, store) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    selected_id <- reactiveVal(NULL)
    drawer_open <- reactiveVal(FALSE)
    history_snapshot <- reactiveVal(NULL)
    review_snapshot <- reactiveVal(NULL)
    att_n <- reactiveVal(0L)
    df_all <- reactive({ req(store$page_ready("requisitions")); ensure_requisition_columns(get_sheet(store, "Requisitions")) })
    duplicate_review<-requisition_duplicate_review_server(input,output,session,store,df_all)
    requisition_capture_server(input,output,session,store,df_all,duplicate_review)
    requisition_erp_sync_server(input,output,session,store,df_all)
    selected <- reactive({
      df <- df_all(); id <- selected_id()
      if (is.null(id)) return(NULL)
      idx <- which(df$.row_id == id)
      if (length(idx) == 1L) df[idx, , drop = FALSE] else NULL
    })
    task_target_seen<-reactiveVal(NULL)
    observe({target<-store$task_request_target;req(store$page_ready("requisitions"),target)
      if(!identical(isolate(task_target_seen()),target$nonce)){task_target_seen(target$nonce);updateTextInput(session,"search",value="");updateSelectizeInput(session,"queue",choices=requisition_queue_choices(),selected=target$queue,server=FALSE)}})
    filtered <- reactive({
      df <- df_all()
      if (!nrow(df)) return(df)
      query <- requisition_text(input$search)
      if (nzchar(query)) {
        txt <- apply(strip_internal_columns(df), 1, function(x) paste(x[!is.na(x)], collapse = " | "))
        df <- df[grepl(tolower(query), tolower(txt), fixed = TRUE), , drop = FALSE]
      }
      status <- as.character(df$Status); status[is.na(status)] <- ""
      actor <- requisition_actor(store)
      picked <- setdiff(as.character(input$queue %||% character()), c("", "All requests"))
      keep <- rep(TRUE, nrow(df))
      if (length(picked)) {
        keep <- rep(FALSE, nrow(df))
        for (one in picked) {
          part <- if (one %in% requisition_statuses) status == one else switch(one,
            `My requests` = normalize_login_name(df$Requester)==actor | normalize_login_name(df[["Created By"]])==actor,
            `Orders handled by me` = normalize_login_name(df[["Requisition Originator"]])==actor,
            `Project needs review` = nzchar(requisition_project_info(df)[["Project Issue"]]),
            `Legacy records` = !status %in% requisition_statuses,
            task_request_queue(df, one, actor, (store$task_request_target %||% list())$days %||% 14L))
          if (is.null(part)) part <- rep(FALSE, nrow(df))
          part[is.na(part)] <- FALSE
          keep <- keep | part
        }
      }
      keep[is.na(keep)] <- FALSE
      requisition_order_newest(df[keep, , drop = FALSE])
    })
    output$metrics <- renderUI({
      status <- as.character(df_all()$Status)
      tagList(metric_card("Requested / pending",sum(status %in% c("Requested","Needs Info","Open","Pending")),"Requested in the Hub or awaiting ERP action","amber"),
        metric_card("In progress",sum(status %in% c("Approved","PO(s) Created","PO(s) Dispatched","Partially Dispatched","Partially Received","PO(s) Partially Completed")),"Approved, dispatched or partially fulfilled","blue"),
        requisition_project_usage_card(store,df_all(),ns))
    })
    # Received orders that are not in inventory yet: a light banner above the table (admins with inventory rights only).
    output$stock_banner <- renderUI({
      status_refresh()
      if (!requisition_is_admin(store) || !policy_allows(store, "inventory.edit")) return(NULL)
      p <- requisition_stock_pending(df_all()); if (!nrow(p)) return(NULL)
      unlinked <- sum(!vapply(seq_len(nrow(p)), function(i) requisition_stock_linked(p[i, , drop = FALSE]), logical(1)))
      actionButton(ns("stock_banner_open"), paste0(nrow(p), " to stock \u2192"), class = "req-stock-badge", title = paste0(nrow(p), if (nrow(p) == 1L) " received order is" else " received orders are", " not in inventory yet", if (unlinked) paste0(" (", unlinked, " not linked to an inventory item). Click to link and add to inventory.") else ". Click to add to inventory."))
    })
    # Layer 1: status chips that filter the table; the highlighted chip follows the Status filter.
    p4_groups <- list(requested = c("Requested", "Needs Info", "Open", "Pending"),
      progress = c("Approved", "PO(s) Created", "PO(s) Dispatched", "Partially Dispatched", "Partially Received", "PO(s) Partially Completed"))
    output$p4_chips <- renderUI({
      st <- as.character(df_all()$Status); sel <- sort(setdiff(as.character(input$queue %||% character()), "All requests"))
      same <- function(x) identical(sel, sort(x))
      chip <- function(key, txt, n, on) tags$button(type = "button", class = paste("req-chip", if (on) "is-on"), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("p4_chip"), key), txt, if (!is.null(n)) span(class = "req-chip-n", n))
      adm <- requisition_is_admin(store)
      div(class = "req-chips",
        if (!adm) chip("mine", "My requests", NULL, same("My requests")),
        if (adm) chip("active", "Active", sum(st %in% c(p4_groups$requested, p4_groups$progress)), same(c(p4_groups$requested, p4_groups$progress))),
        chip("requested", "Requested", sum(st %in% p4_groups$requested), same(p4_groups$requested)),
        chip("progress", "In progress", sum(st %in% p4_groups$progress), same(p4_groups$progress)),
        chip("all", if (adm) "All" else "All requests", NULL, !length(sel)))
    })
    observeEvent(input$p4_chip, {
      v <- switch(as.character(input$p4_chip), mine = "My requests", requested = p4_groups$requested, progress = p4_groups$progress, active = c(p4_groups$requested, p4_groups$progress), character())
      updateSelectizeInput(session, "queue", choices = requisition_queue_choices(), selected = v, server = FALSE)
    }, ignoreInit = TRUE)
    # Default view: members start on "My requests", admins on Active (Requested + In progress). A Dashboard shortcut wins.
    p4_default_done <- reactiveVal(FALSE)
    observe({
      req(store$page_ready("requisitions")); if (isolate(p4_default_done())) return(); p4_default_done(TRUE)
      if (!is.null(isolate(store$task_request_target))) return()
      v <- if (requisition_is_admin(store)) c(p4_groups$requested, p4_groups$progress) else "My requests"
      updateSelectizeInput(session, "queue", choices = requisition_queue_choices(), selected = v, server = FALSE)
    })
    output$p4_budgets <- renderUI({
      if (!requisition_is_admin(store) || !policy_allows(store, "funding.view")) return(NULL)
      sm <- tryCatch(funding_budget_summary(funding_get_projects(store), df_all(), Sys.Date()), error = function(e) NULL)
      act <- if (!is.null(sm) && nrow(sm)) sm[sm$Status == "Active", , drop = FALSE] else NULL
      if (is.null(act) || !nrow(act)) return(NULL)
      div(class = "req-budgets", lapply(seq_len(nrow(act)), function(i) { pct <- suppressWarnings(as.numeric(act$Utilization[i])); if (is.na(pct)) pct <- 0
        lvl <- if (pct > .9) "red" else if (pct >= .7) "amber" else "blue"
        span(class = paste("req-budget req-budget-bar", paste0("lvl-", lvl), if (pct >= 1) "is-over" else if (pct >= .8) "is-high"), style = sprintf("--pct:%d%%", as.integer(min(100, max(0, round(100 * pct))))), title = paste(act$Period[i], "- fulfilled + pending, canceled excluded"),
          span(class = "req-budget-fill"),
          span(class = "req-budget-txt", paste0(act[["Project ID"]][i], ": ", currency_text(act[["Used / committed"]][i]), " / ", currency_text(act[["Cycle Limit"]][i]), " (", as.integer(round(100 * pct)), "%)"))) }))
    })
    output$metrics <- renderUI({
      status <- as.character(df_all()$Status)
      tagList(metric_card("Requested / pending",sum(status %in% c("Requested","Needs Info","Open","Pending")),"Requested in the Hub or awaiting ERP action","amber"),
        metric_card("In progress",sum(status %in% c("Approved","PO(s) Created","PO(s) Dispatched","Partially Dispatched","Partially Received","PO(s) Partially Completed")),"Approved, dispatched or partially fulfilled","blue"),
        requisition_project_usage_card(store,df_all(),ns))
    })
    # Received orders that are not in inventory yet: a light banner above the table (admins with inventory rights only).
    output$stock_banner <- renderUI({
      status_refresh()
      if (!requisition_is_admin(store) || !policy_allows(store, "inventory.edit")) return(NULL)
      p <- requisition_stock_pending(df_all()); if (!nrow(p)) return(NULL)
      unlinked <- sum(!vapply(seq_len(nrow(p)), function(i) requisition_stock_linked(p[i, , drop = FALSE]), logical(1)))
      div(class = "req-stock-banner", style = "display:flex;align-items:center;gap:12px;flex-wrap:wrap;margin:8px 0;padding:8px 14px;border:1px solid #f0d7a3;border-radius:10px;background:#fff8e6;font-size:13px",
        span(strong(nrow(p)), if (nrow(p) == 1L) " received order is" else " received orders are", " not in inventory yet",
             if (unlinked) paste0(" (", unlinked, " not linked to an inventory item).") else "."),
        actionButton(ns("stock_banner_open"), "Link & add to inventory", class = "btn-primary-soft btn-sm"))
    })
    output$column_chooser <- renderUI({
      columns<-names(requisition_display(df_all(),store));mandatory<-c("Record ID","Item Description")
      options<-setdiff(columns,mandatory);selected<-isolate(input$visible_columns)
      if(is.null(selected))selected<-setdiff(requisition_default_columns(columns),mandatory)
      labels<-options;labels[options=="Unit of Measure (UOM)"]<-"Unit / UOM"
      tags$details(class="req-column-chooser",tags$summary("Columns"),
        div(class="req-column-panel",
          checkboxGroupInput(ns("visible_columns"),NULL,choices=stats::setNames(options,labels),selected=intersect(selected,options)),
          div(class="req-column-foot",actionButton(ns("columns_default"),"Default",class="btn-light"),actionButton(ns("columns_all"),"Show all",class="btn-light")),
          tags$small("Record ID and Item Description are always shown.")))
    })
    observeEvent(input$columns_default,{columns<-names(requisition_display(df_all(),store));updateCheckboxGroupInput(session,"visible_columns",selected=setdiff(requisition_default_columns(columns),c("Record ID","Item Description")))})
    observeEvent(input$columns_all,{columns<-names(requisition_display(df_all(),store));updateCheckboxGroupInput(session,"visible_columns",selected=setdiff(columns,c("Record ID","Item Description")))})

    output$summary_note <- renderUI({
      legacy <- sum(!as.character(df_all()$Status) %in% requisition_statuses)
      project_issues <- sum(nzchar(requisition_project_info(df_all())[["Project Issue"]]))
      tagList(p(class = "text-muted", "Each row is one item or service, tracked by its internal Record ID. Purchase category explains where to buy; an ERP requisition ID is an optional lookup reference."),
        if (legacy) p(class = "text-muted", paste(legacy, "historical records have an unspecified or legacy status; they remain in All requests / Legacy records.")),
        if (project_issues) p(class = "text-warning", paste(project_issues, "records need a project number or project conflict review. Use Project needs review to find them.")))
    })
    output$table <- DT::renderDT({
      # GULAB_REQ_TABLE_FIX_V2: no positional column rules or shared date formatter.
      stage <- "load and filter"
      withCallingHandlers({
        status_refresh()
        df <- filtered(); stage <- "prepare display"; display <- requisition_display(df, store)
        stage <- "build table"
        DT::datatable(display, rownames = FALSE, selection = "single", escape = TRUE, class = "stripe hover",
          callback = DT::JS(paste0(as.character(funding_inline_callback(df, display, store, ns)),requisition_priority_callback(df,display,store,ns),task_status_callback(display),requisition_inline_admin_callback(df,display,store,ns),requisition_status_flag_callback(df,display))),
          options = list(order=list(),paging = FALSE, lengthChange = FALSE, info = TRUE, scrollX = TRUE,
            columnDefs = c(requisition_column_rules(display,input$visible_columns),list(
              list(targets=which(names(display)=="Item Description")-1L,width="200px",className="req-desc"),
              list(targets=which(names(display)=="Project")-1L,width="80px"),list(targets=which(names(display)=="Total Price")-1L,width="86px"),
              list(targets=which(names(display)=="Status")-1L,width="140px"),list(targets=which(names(display)=="Priority")-1L,width="92px"),
              list(targets=which(names(display)=="ERP Requisition")-1L,width="140px"),list(targets=which(names(display)=="Quantity")-1L,width="62px"),
              list(targets=which(names(display)=="Requester")-1L,width="110px"),
              list(targets=which(names(display) %in% c("Record ID","Project","Total Price","ERP Requisition","Request Date","Order Date","Needed By","Expected Delivery","Received Date","Quantity","Requester","Order operator"))-1L,className="req-nowrap"))),
            scrollY = "clamp(240px, calc(100vh - 300px), 900px)", scrollCollapse = TRUE, autoWidth = FALSE, dom = "ti",
            drawCallback = DT::JS("function(){ $(this.api().table().body()).find('td.req-desc').each(function(){ this.title = this.textContent; }); }")))
      }, error = function(e) {
        if (inherits(e, "shiny.silent.error")) return(invisible(NULL))
        root <- tryCatch(store$backup_root, error = function(ignore) "backups")
        if (!nzchar(requisition_text(root))) root <- "backups"
        log <- file.path(root, "requisition_table_errors.log")
        details <- c(as.character(Sys.time()), paste("Stage:", stage), conditionMessage(e),
          vapply(sys.calls(), function(cl) paste(deparse(cl), collapse = " "), character(1)), "")
        tryCatch({ dir.create(dirname(log), recursive = TRUE, showWarnings = FALSE)
          cat(paste(details, collapse = "\n"), "\n", file = log, append = TRUE) }, error = function(ignore) NULL)
        message("Requisitions table error at ", stage, "; see ", log)
      })
    }, server = FALSE)
    observeEvent(input$project_inline_change, {
      event <- input$project_inline_change
      if (!policy_allows(store, "purchase.view") || is.null(event$record_id)) return()
      tryCatch({
        assert_module_current(store, "Requisitions")
        df <- df_all(); index <- which(as.character(df[["Record ID"]]) == as.character(event$record_id))
        if (length(index) != 1L) stop("Request no longer available. Refresh the table.")
        old <- df[index, , drop = FALSE]
        if (!requisition_is_admin(store) && !requisition_can_edit(old, store)) stop("Only the requester/creator of an editable request or purchasing management can change its project.")
        if (!identical(as.character(event$token), funding_inline_token(old))) stop("This request changed after the table loaded. Refresh before changing its project.")
        project <- requisition_text(event$project)
        if (nzchar(project) && !grepl("^[0-9]{7}$", project)) stop("Select a registered 7-digit project number.")
        fields <- funding_align_request_fields(old, list(Project = project))
        row <- requisition_set_fields(old, fields)
        warning <- funding_validate_request_change(store, row, old, historical = requisition_is_admin(store))
        before_total <- sum(requisition_amounts(df), na.rm = TRUE)
        df[index, names(row)] <- row
        if (!isTRUE(all.equal(before_total, sum(requisition_amounts(df), na.rm = TRUE), tolerance = 1e-10))) stop("Amount verification failed; no changes saved.")
        row <- funding_note_reassignment(row, old, requisition_actor(store), "Project changed from the requisitions table")
        df[index, names(row)] <- row
        funding_save_requisitions(store, df)
        safe_append_audit_log(store, "Change Funding Project", "Requisitions", funding_value(row, "Record ID"),
          field = "Funding project", old_value = funding_request_project(old), new_value = funding_request_project(row), details = "Explicit inline project reassignment; amount unchanged")
        saved_notice(paste("Project updated to", if (nzchar(project)) project else "Unassigned"))
        if (length(warning)) showNotification(warning, type = "warning", duration = 10)
      }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
    })

    observeEvent(input$admin_inline_change,{
      if(!requisition_is_admin(store))return(showNotification("Purchasing management permission is required.",type="error",duration=5))
      event<-input$admin_inline_change
      tryCatch({
        assert_module_current(store,"Requisitions")
        df<-df_all();index<-which(as.character(df[["Record ID"]])==as.character(event$record_id))
        if(length(index)!=1L)stop("Request is no longer available. Refresh the table.")
        old<-df[index,,drop=FALSE]
        if(!identical(as.character(event$token),requisition_row_token(old)))stop("This request changed after the table loaded. Refresh before editing.")
        row<-old;warning<-character();field<-requisition_text(event$field)
        if(field=="total") {
          row<-requisition_prepare_inline_total(old,event$value)
          if(identical(row,old))return()
          warning<-funding_validate_request_change(store,row,old,historical=TRUE)
          before<-currency_text(requisition_amounts(old));after<-currency_text(requisition_amounts(row))
          details<-paste0("Total Price corrected from ",before," to ",after," (entire line; not quantity multiplied). Unit price aligned; quantity and project unchanged.")
          audit_field<-"Total Price"
        }else if(field=="erp") {
          raw<-requisition_text(event$value)
          reference<-requisition_capture_reference(raw,if(nzchar(raw))requisition_value(old,"ERP Business Unit")else"")
          row[["ERP Business Unit"]]<-reference$unit;row[["ERP Requisition ID"]]<-reference$id
          if(identical(row,old))return()
          duplicates<-requisition_capture_duplicate(df,row)
          if(length(duplicates$exact))stop("This ERP requisition is already linked to the same item/line: ",paste(duplicates$exact,collapse=", "),". Check the existing record.")
          if(length(duplicates$related))warning<-paste("This ERP reference or item also appears in",paste(duplicates$related,collapse=", "),"— check that these are separate items/lines.")
          before<-requisition_capture_reference(requisition_value(old,"ERP Requisition ID"),requisition_value(old,"ERP Business Unit"))$display;after<-reference$display
          details<-paste0("ERP requisition corrected from ",if(nzchar(before))before else "blank"," to ",if(nzchar(after))after else "blank",". Amount and project unchanged.")
          audit_field<-"ERP Requisition"
          if(!identical(requisition_amounts(old),requisition_amounts(row)))stop("Reference edit would change the amount. No change saved.")
        }else stop("Unsupported inline field.")
        if(!identical(funding_request_project(old),funding_request_project(row))||!identical(old$Quantity,row$Quantity)||!identical(old$Status,row$Status))stop("Inline edit would change unrelated tracking fields.")
        row<-requisition_add_history(row,requisition_actor(store),details)
        df[index,names(row)]<-row;funding_save_requisitions(store,df)
        safe_append_audit_log(store,"Inline requisition correction","Requisitions",requisition_value(row,"Record ID"),field=audit_field,old_value=before,new_value=after,details=details)
        saved_notice(if(field=="total")"Total Price saved. Project usage updated."else"ERP requisition saved.")
        if(length(warning))showNotification(warning,type="warning",duration=8)
      },error=function(e)showNotification(conditionMessage(e),type="error",duration=8))
    })
    status_snapshot <- reactiveVal(NULL)
    status_refresh <- reactiveVal(0L)
    status_current <- function(event) {
      if(!requisition_is_admin(store)) stop("Purchasing management permission is required to update status.")
      assert_module_current(store,"Requisitions")
      df <- df_all();index <- which(as.character(df[["Record ID"]])==as.character(event$record_id))
      if(length(index)!=1L) stop("Request no longer available. Refresh the table.")
      row <- df[index,,drop=FALSE]
      if(!identical(as.character(event$token),requisition_row_token(row))) stop("This request changed after the table loaded. Refresh before updating its status.")
      list(df=df,index=index,row=row)
    }
    save_status <- function(event,note=NULL,received=NULL,received_date=NULL,operator=NULL,po=NULL,linked=NULL) {
      current <- status_current(event)
      update <- requisition_prepare_status(store,current$row,requisition_text(event$status),note,received,received_date,operator,linked)
      if(!is.null(po)&&nzchar(trimws(requisition_text(po)))) update$row[["Purchase Order(s)"]] <- trimws(requisition_text(po))
      df <- current$df;df[current$index,names(update$row)] <- update$row
      if(identical(requisition_text(event$status),"Merged")){ # v1.6.7: target orders inherit Requester / Request Operator from the original request
        keys<-requisition_link_split(linked);ok<-requisition_order_key(df);tgt<-which(ok%in%keys&seq_len(nrow(df))!=current$index)
        if(length(tgt)){
          rq<-requisition_value(update$row,"Requester");op<-requisition_value(update$row,"Request Operator")
          for(f in c("Requester","Request Operator"))if(!f%in%names(df))df[[f]]<-""
          if(nzchar(rq))df[["Requester"]][tgt]<-rq
          if(nzchar(op))df[["Request Operator"]][tgt]<-op
        }
      }
      funding_save_requisitions(store,df)
      safe_append_audit_log(store,"Update Request Status","Requisitions",requisition_value(update$row,"Record ID"),
        field="Status",old_value=requisition_value(current$row,"Status"),new_value=requisition_value(update$row,"Status"),details="Requisitions status dropdown")
      saved_notice("Status saved.")
      if(length(update$warning)) showNotification(update$warning,type="warning",duration=8)
      requisition_stock_after_change(store,requisition_value(update$row,"Record ID"),requisition_value(current$row,"Status"))
      status_refresh(isolate(status_refresh())+1L)
    }
    observeEvent(input$status_inline_change, {
      event <- input$status_inline_change
      tryCatch({
        current <- status_current(event);row <- current$row;status <- requisition_text(event$status)
        if(!status %in% requisition_statuses) stop("Select a supported tracking status.")
        if(status==requisition_value(row,"Status")) return()
        receipt <- status %in% c("Partially Received","Received","PO(s) Partially Completed","PO(s) Completed")
        if(identical(status,"Merged")) {status_snapshot(event);merge_modal(row);return()}
        reason <- status %in% requisition_reason_statuses
        operator_needed <- status %in% c("Pending","Approved","PO(s) Created","PO(s) Dispatched","Partially Dispatched","Partially Received","Received","PO(s) Partially Completed","PO(s) Completed") && !nzchar(requisition_value(row,"Requisition Originator"))
        if(receipt || reason || operator_needed || status=="PO(s) Created") {
          status_snapshot(event)
          received <- requisition_num(requisition_value(row,"Quantity Received"))
          showModal(modalDialog(title=paste("Update status:",status),size="m",
            p(requisition_value(row,"Item Description")),
            if(status=="PO(s) Created") textInput(ns("status_po"),"Purchase order number(s) (optional)",requisition_value(row,"Purchase Order(s)"),placeholder="e.g. 3000340223"),
            if(operator_needed) requisition_person_input(ns("status_operator"),"Order operator",requisition_value(row,"Requisition Originator"),store),
            if(status %in% c("Partially Received","Received")) numericInput(ns("status_received"),"Received quantity (optional)",value=if(is.finite(received)) received else NA,min=0,step=1),
            if(status %in% c("Received","PO(s) Completed")) requisition_date_input(ns("status_received_date"),"Actual receipt / service completion date (optional)",requisition_value(row,"Received Date")),
            textAreaInput(ns("status_note"),if(identical(status,"Needs Info")) "Question for the requester *" else if(reason) "Reason *" else "Note (optional)",
              value=if(reason) requisition_value(row,"Status Note") else "",rows=2,width="100%"),
            footer=tagList(actionButton(ns("cancel_status"),"Cancel"),actionButton(ns("save_status"),"Save status",class="btn-primary"))))
        } else save_status(event)
      },error=function(e) {status_refresh(isolate(status_refresh())+1L);showNotification(conditionMessage(e),type="error",duration=8)})
    })
    merge_modal <- function(row) {
      choices <- tryCatch(requisition_order_choices(df_all(), requisition_value(row, "Record ID")), error = function(e) character())
      cur <- requisition_link_split(requisition_value(row, "Linked Orders"))
      choices <- c(choices, stats::setNames(setdiff(cur, choices), setdiff(cur, choices)))
      showModal(modalDialog(title = "Mark request handled / merged into orders", size = "m", easyClose = FALSE,
        p(tags$b(requisition_value(row, "Item Description")), tags$br(), tags$small(class = "text-muted", "The request stays on record. Pick every order it went into - one request can be split across several orders (for example one order per project).")),
        selectizeInput(ns("merge_orders"), "Linked orders *", choices = choices, selected = cur, multiple = TRUE, width = "100%",
          options = list(create = TRUE, persist = FALSE, plugins = list("remove_button"), placeholder = "Pick the order(s) or type BU/requisition number")),
        textAreaInput(ns("merge_note"), "Note (optional)", value = "", rows = 2, width = "100%"),
        footer = tagList(actionButton(ns("cancel_status"), "Cancel"), actionButton(ns("merge_save"), "Save", class = "btn-primary"))))
    }
    observeEvent(input$merge_req_open, {
      row <- selected(); if (is.null(row) || !requisition_is_admin(store)) return()
      status_snapshot(list(record_id = requisition_value(row, "Record ID"), token = requisition_row_token(row), status = "Merged"))
      merge_modal(row)
    })
    observeEvent(input$merge_save, {
      event <- status_snapshot(); req(!is.null(event))
      tryCatch({
        save_status(event, note = input$merge_note, linked = input$merge_orders)
        removeModal(); status_snapshot(NULL)
      }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 8))
    })

    # ---- Split Request (Phase 2): one Requested / Needs Info request -> several independent requests ----
    split_target <- reactiveVal(NULL)
    split_modal <- function(row) {
      q <- requisition_num(requisition_value(row, "Quantity"))
      showModal(modalDialog(title = "Split request", size = "l", easyClose = FALSE,
        p(tags$b(requisition_value(row, "Record ID")), " - ", requisition_value(row, "Item Description"),
          tags$br(), tags$small(class = "text-muted", "The request is closed as Canceled ('Split into ...') and replaced by the parts below. Every part keeps the original requester, snapshot and project, starts as Requested and records the mother ID in Split From ID.")),
        numericInput(ns("split_n"), "Number of parts", value = 2L, min = 2L, max = 8L, step = 1L, width = "160px"),
        checkboxInput(ns("split_by_qty"), if (is.finite(q)) paste0("Split by quantity (the parts must add up to ", format(q, trim = TRUE), ")") else "Split by quantity", value = is.finite(q)),
        uiOutput(ns("split_rows")),
        p(class = "text-muted", "Leave a part's price blank to share the original total by quantity. Prices you type must add up to the original total."),
        footer = tagList(modalButton("Cancel"), actionButton(ns("split_confirm"), "Split request", class = "btn-primary"))))
    }
    output$split_rows <- renderUI({
      target <- split_target(); req(!is.null(target))
      df <- df_all(); row <- df[which(as.character(df[["Record ID"]]) == target$id), , drop = FALSE]; req(nrow(row) == 1L)
      n <- suppressWarnings(as.integer(input$split_n)); if (is.na(n)) n <- 2L; n <- max(2L, min(8L, n))
      q <- requisition_num(requisition_value(row, "Quantity"))
      keep <- function(id, default) { v <- isolate(input[[id]]); if (is.null(v)) default else v }
      div(class = "record-form-grid", style = "grid-template-columns:3fr 1fr 1fr", lapply(seq_len(n), function(i) tagList(
        textInput(ns(paste0("split_desc_", i)), paste("Part", i, "- item / description"), keep(paste0("split_desc_", i), requisition_value(row, "Item Description"))),
        numericInput(ns(paste0("split_qty_", i)), "Quantity", keep(paste0("split_qty_", i), if (is.finite(q) && q %% n == 0) q / n else NA_real_), min = 0.001),
        numericInput(ns(paste0("split_price_", i)), "Total price (USD)", keep(paste0("split_price_", i), NA_real_), min = 0, step = .01))))
    })
    observeEvent(input$split_open, {
      row <- selected(); if (is.null(row) || !requisition_is_admin(store)) return()
      if (!requisition_split_allowed(row)) return(showNotification("Only a Requested / Needs Info request that is not in ERP yet can be split.", type = "warning"))
      split_target(list(id = requisition_value(row, "Record ID"), token = requisition_row_token(row))); split_modal(row)
    })
    observeEvent(input$review_stock_table, {
      snap <- review_snapshot(); row <- if (is.null(snap)) NULL else { d <- df_all(); d[which(as.character(d[["Record ID"]]) == snap$id), , drop = FALSE] }
      keep <- if (!is.null(row) && nrow(row) == 1L && identical(requisition_value(row, "Stock Table"), requisition_text(input$review_stock_table))) requisition_value(row, "Stock Item ID") else ""
      updateSelectizeInput(session, "review_stock_item", choices = requisition_stock_item_choices(store, requisition_text(input$review_stock_table)), selected = keep, server = FALSE)
    }, ignoreInit = TRUE)
    observeEvent(input$review_split, {
      snap <- review_snapshot(); if (is.null(snap) || !requisition_is_admin(store)) return()
      df <- df_all(); row <- df[which(as.character(df[["Record ID"]]) == snap$id), , drop = FALSE]; if (nrow(row) != 1L) return()
      if (!requisition_split_allowed(row)) return(showNotification("Only a Requested / Needs Info request that is not in ERP yet can be split.", type = "warning"))
      review_snapshot(NULL); split_target(list(id = snap$id, token = requisition_row_token(row))); split_modal(row)
    })
    observeEvent(input$split_confirm, {
      target <- split_target(); req(!is.null(target))
      tryCatch({
        if (!requisition_is_admin(store)) stop("Purchasing management permission is required to split a request.")
        assert_module_current(store, "Requisitions")
        df <- df_all(); idx <- which(as.character(df[["Record ID"]]) == target$id)
        if (length(idx) != 1L) stop("Request no longer available. Refresh the table.")
        if (!identical(target$token, requisition_row_token(df[idx, , drop = FALSE]))) stop("This request changed after you opened the split window. Reopen it.")
        n <- max(2L, min(8L, suppressWarnings(as.integer(input$split_n))))
        parts <- data.frame(desc = vapply(seq_len(n), function(i) requisition_text(input[[paste0("split_desc_", i)]]), ""),
          qty = vapply(seq_len(n), function(i) requisition_num(input[[paste0("split_qty_", i)]]), 0),
          price = vapply(seq_len(n), function(i) requisition_num(input[[paste0("split_price_", i)]]), 0), stringsAsFactors = FALSE)
        by_qty <- isTRUE(input$split_by_qty)
        requisition_split_parts(df[idx, , drop = FALSE], parts, by_qty)  # validate before any ID is used
        ids <- vapply(seq_len(n), function(i) next_stable_id(store, "Requisitions"), "")
        actor <- requisition_actor(store)
        built <- requisition_split_build(df, target$id, parts, ids, actor, by_qty)
        funding_save_requisitions(store, built$df)
        safe_append_audit_log(store, "Split Request", "Requisitions", target$id, details = paste("Split into", paste(ids, collapse = ", ")))
        removeModal(); split_target(NULL); drawer_open(FALSE)
        saved_notice(paste0("Request split into ", n, " requests: ", paste(ids, collapse = ", "), "."))
      }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
    })
    observeEvent(input$cancel_req_open, {
      row <- selected(); if (is.null(row) || !requisition_is_admin(store)) return()
      showModal(modalDialog(title = "Cancel request", size = "m", easyClose = TRUE,
        p(requisition_value(row, "Item Description")),
        p(class = "text-muted", "The request stays in the list as Canceled with your reason and is not counted in project totals. If it is already in ERP, cancel it there as well."),
        textAreaInput(ns("cancel_req_reason"), "Reason *", value = "", rows = 2, width = "100%"),
        footer = tagList(modalButton("Keep request"), actionButton(ns("cancel_req_ok"), "Cancel request", class = "btn-danger"))))
    })
    observeEvent(input$cancel_req_ok, {
      tryCatch({
        row <- selected(); req(!is.null(row))
        reason <- trimws(requisition_text(input$cancel_req_reason))
        if (!nzchar(reason)) stop("Enter the reason for canceling.")
        save_status(list(record_id = requisition_value(row, "Record ID"), token = requisition_row_token(row), status = "Canceled"), note = reason)
        removeModal()
      }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 8))
    })
    observeEvent(input$cancel_status, {removeModal();status_snapshot(NULL);status_refresh(isolate(status_refresh())+1L)})
    observeEvent(input$save_status, {
      event <- status_snapshot();req(!is.null(event))
      tryCatch({
        status <- requisition_text(event$status);current <- status_current(event)
        save_status(event,note=input$status_note,
          received=if(status %in% c("Partially Received","Received")) input$status_received else NULL,
          received_date=if(status %in% c("Received","PO(s) Completed")) input$status_received_date else NULL,
          operator=if(!nzchar(requisition_value(current$row,"Requisition Originator"))) input$status_operator else NULL,
          po=if(status=="PO(s) Created") input$status_po else NULL)
        removeModal();status_snapshot(NULL)
      },error=function(e)showNotification(conditionMessage(e),type="error",duration=8))
    })

    observeEvent(input$table_rows_selected, {
      idx <- input$table_rows_selected; df <- filtered()
      if (length(idx) == 1L && !is.na(idx) && idx >= 1L && idx <= nrow(df)) {
        selected_id(df$.row_id[idx]); drawer_open(TRUE)
      }
    })
    output$drawer <- renderUI({
      row <- selected()
      if (!isTRUE(drawer_open()) || is.null(row)) return(NULL)
      div(class = "drawer-backdrop", div(class = "record-drawer",
        div(class = "drawer-header", div(span(class = "drawer-eyebrow", requisition_value(row, "Record ID")), h2("Request details")),
          actionButton(ns("close_drawer"), "\u00d7", class = "drawer-close", title = "Close")),
        div(class = "drawer-actions",
          req_folder_button(row, ns, store),
          if (requisition_can_edit(row, store)) actionButton(ns("edit_request"), "Update my request", class = "btn-primary-soft"),
          if (requisition_is_admin(store)) actionButton(ns("review"), "Edit main details", class = "btn-primary-soft"),
          if (requisition_is_admin(store) && requisition_split_allowed(row))
            actionButton(ns("split_open"), "Split request", class = "btn-light", title = "Split into two or more independent requests"),
          if (requisition_is_admin(store) && !requisition_value(row, "Status") %in% c("Canceled", "Denied", "Received", "PO(s) Completed"))
            actionButton(ns("cancel_req_open"), "Cancel request", class = "btn-light"),
          if (requisition_is_admin(store) && !requisition_value(row, "Status") %in% c("Canceled", "Denied", "Received", "PO(s) Completed") && !nzchar(requisition_value(row, "ERP Requisition ID")))
            actionButton(ns("merge_req_open"), if (identical(requisition_value(row, "Status"), "Merged")) "Edit linked orders" else "Mark handled / merge", class = "btn-primary-soft"),
          if (requisition_is_admin(store) && policy_allows(store, "inventory.edit") &&
              requisition_value(row, "Status") %in% c("Partially Received", "Received", "PO(s) Completed", "PO(s) Partially Completed"))
            actionButton(ns("stock_open"), "Add to inventory", class = "btn-primary-soft"),
          if (requisition_can_delete(store)) actionButton(ns("delete_request"), "Delete request", class = "btn-danger-soft")),
        div(class = "drawer-body",
          p("Reporting project: ", requisition_project_info(row)$Project,
            if (nzchar(requisition_project_info(row)[["Project Issue"]])) paste0(" - ", requisition_project_info(row)[["Project Issue"]])),
          h3("Files"), uiOutput(ns("req_files")), req_att_drawer(ns, row, store),
          h3("Request"), requisition_detail_fields(row, c("Item Description", "Category", "Request Category", "Item Type", "Purchase Channel", "Request Type", "Quantity", "Unit of Measure (UOM)",
            "Package / Specification", "Total Price", "Price Per UOM", "Requester", "Priority",
            "Supplier / Vendor", "Supplier ID", "Supplier Name", "Supplier", "Physical State", "Supplier Item #", "Item Link", "Quote / Document Link", "Header Comments", "Notes"), store),
          if (any(!requisition_blank(unlist(row[1L, intersect(requisition_snapshot_columns, names(row)), drop = TRUE]))))
            tagList(h3("Original Request (read-only snapshot)"),
              p(class = "text-muted", style = "margin:0 0 6px", "Exactly what was submitted. Later ERP syncs and edits never change this."),
              requisition_detail_fields(row, requisition_snapshot_columns, store)),
          { s <- requisition_stock_summary(store, row)
            if (s$received > 0 || s$stocked > 0) p(class = "task-note", paste0("Inventory: received ", s$received, " | added to stock ", s$stocked, " | left to add ", s$left)) },
          h3("Purchasing and delivery"), requisition_detail_fields(row, c("Status", "Requisition Originator", "Item Master ID",
            "ERP Business Unit", "ERP Requisition ID", "ERP Requisition Name", "ERP Requisition Date", "ERP Requester", "ERP Budget Status", "ERP Requisition Total", "ERP Line", "Supplier Order Number",
            "Order Date", "Expected Delivery", "Lead Time Days", "Lead Time Basis", "ERP Buyer", "ERP Ship To", "ERP Item Category", "Quantity Received", "Received Date", "Deliver To", "Delivery Location", "Ship To", "Status Note", "Linked Orders", "Split From ID", "Merged Group", "Stock Table", "Stock Item ID", "Stocked Flag"), store),
          { lr <- tryCatch(requisition_linked_requests(df_all(), row), error = function(e) NULL)
            if (!is.null(lr) && nrow(lr)) div(class = "detail-inline", tags$span(class = "detail-inline-item wide", tags$b("Linked requests:"), " ", paste0(lr[["Record ID"]], " (", lr[["Item Description"]], ")", collapse = "; "))) },
          tags$details(tags$summary("Accounting and additional details"), requisition_detail_fields(row, c("Funding Source", "GL Business Unit", "Account", "Fund", "Department", "Operating Unit",
            "PC Business Unit", "Project", "Activity", "Contract ID", "Supplier Location", "UNSPSC Category", "Serial Number",
            "Manufacturer", "Manufacturer Item #", "Requisition Name / Internal P_ID", "Batch", "Created By", "Request Date", "Approval Date"), store)),
          h3("History"),
          if (requisition_is_admin(store)) actionButton(ns("edit_history"), "Edit / add history", class = "btn-secondary-soft"),
          tags$pre(style = "white-space:pre-wrap", requisition_value(row, "Status History")),
          if (nzchar(requisition_value(row, "History Revisions")))
            tags$details(tags$summary("Previous history versions"),
              tags$pre(style = "white-space:pre-wrap", requisition_value(row, "History Revisions"))))))
    })
    observeEvent(input$close_drawer, drawer_open(FALSE))
    req_files_tick <- reactiveVal(0L)
    req_dl_n <- 0L
    observeEvent(input$req_file_pick, {
      row <- selected(); req(!is.null(row))
      nm <- as.character(input$req_file_pick)[1]
      fl <- tryCatch(req_file_list(row), error = function(e) NULL)
      if (is.null(fl) || !nm %in% fl$name) return(showNotification("That file is not in the request folder.", type = "error"))
      req_dl_n <<- req_dl_n + 1L
      full <- file.path(req_folder_path(row), nm)
      hr <- getFromNamespace("httpResponse", "shiny")
      url <- session$registerDataObj(paste0("reqfile", req_dl_n), list(path = full, name = basename(nm)), function(data, req) {
        if (!file.exists(data$path)) return(hr(404L, "text/plain", "File not found"))
        mt <- tryCatch(mime::guess_type(data$name), error = function(e) "application/octet-stream")
        hr(200L, mt, readBin(data$path, "raw", file.size(data$path)), list("Content-Disposition" = paste0("attachment; filename*=UTF-8''", utils::URLencode(data$name, reserved = TRUE))))
      })
      session$sendCustomMessage("gulab.reqdl", list(url = url, name = basename(nm)))
    })
    observeEvent(input$req_upload, {
      row <- selected(); req(!is.null(row))
      if (!requisition_is_admin(store)) return(showNotification("Only requisition managers can add files.", type = "error"))
      p <- req_folder_path(row)
      if (!nzchar(p)) return(showNotification("Enter the ERP business unit and requisition ID first.", type = "warning"))
      up <- input$req_upload; req(is.data.frame(up), nrow(up) > 0)
      res <- tryCatch({
        if (!dir.exists(p) && !isTRUE(dir.create(p, showWarnings = FALSE))) stop("Could not create the folder. Check that the lab drive is reachable from the PC that runs the app.")
        saved <- character()
        for (i in seq_len(nrow(up))) {
          nm <- gsub('[<>:"/\\\\|?*]', "_", basename(as.character(up$name[i]))); if (!nzchar(nm)) next
          dest <- file.path(p, nm); k <- 1L
          while (file.exists(dest)) {
            ext <- tools::file_ext(nm); stem <- tools::file_path_sans_ext(nm)
            dest <- file.path(p, paste0(stem, " (", k, ")", if (nzchar(ext)) paste0(".", ext) else "")); k <- k + 1L
          }
          if (!isTRUE(file.copy(up$datapath[i], dest))) stop("Could not save ", nm, ".")
          saved <- c(saved, basename(dest))
        }
        safe_append_audit_log(store, "Add Files", "Requisitions", record_id = requisition_value(row, "Record ID"), details = paste(saved, collapse = "; "))
        paste("Added:", paste(saved, collapse = ", "))
      }, error = function(e) paste("Error:", conditionMessage(e)))
      showNotification(res, type = if (startsWith(res, "Error:")) "error" else "message", duration = 6)
      req_files_tick(req_files_tick() + 1L)
    })
    output$req_files <- renderUI({
      req_files_tick(); row <- selected(); if (is.null(row)) return(NULL)
      p <- req_folder_path(row)
      if (!nzchar(p)) return(div(class = "task-note", "Files appear here once the request has an ERP business unit and requisition ID."))
      js <- "if(window.Shiny&&!window.gulabReqDlReg){window.gulabReqDlReg=1;Shiny.addCustomMessageHandler('gulab.reqdl',function(m){var a=document.createElement('a');a.href=m.url;a.download=m.name||'';a.style.display='none';document.body.appendChild(a);a.click();document.body.removeChild(a);});}"
      fl <- tryCatch(req_file_list(row), error = function(e) NULL)
      body <- if (is.null(fl)) div(class = "task-note", "Could not read the folder. Check that the lab drive is reachable from the PC that runs the app.")
      else if (!nrow(fl)) div(class = "task-note", if (isTRUE(tryCatch(dir.exists(p), error = function(e) FALSE))) "No files in the folder yet." else "The folder does not exist yet. A manager can add files or use Create folder.")
      else tags$table(style = "width:100%;font-size:13px;border-collapse:collapse", tags$tbody(lapply(seq_len(nrow(fl)), function(i)
        tags$tr(style = "border-bottom:1px solid rgba(128,128,128,.25)",
          tags$td(style = "padding:6px 8px 6px 0;word-break:break-all", fl$name[i]),
          tags$td(style = "white-space:nowrap;padding:6px 8px;opacity:.7", req_fmt_size(fl$size[i])),
          tags$td(style = "white-space:nowrap;padding:6px 8px;opacity:.7", format(fl$mtime[i], "%Y-%m-%d")),
          tags$td(style = "text-align:right", tags$button(type = "button", class = "btn btn-secondary-soft", style = "padding:2px 10px;font-size:12px", `data-name` = fl$name[i],
            onclick = sprintf("Shiny.setInputValue('%s', this.getAttribute('data-name'), {priority:'event'})", ns("req_file_pick")), "Download"))))))
      tagList(tags$script(HTML(js)), body,
        if (requisition_is_admin(store)) div(style = "margin-top:10px", shiny::fileInput(ns("req_upload"), NULL, multiple = TRUE, width = "100%", buttonLabel = "Add files", placeholder = "Quotes, PO, delivery papers")))
    })
    observeEvent(input$create_req_folder, {
      row <- selected(); req(!is.null(row))
      if (!requisition_is_admin(store)) return(showNotification("Only requisition managers can create folders.", type = "error"))
      p <- req_folder_path(row)
      if (!nzchar(p)) return(showNotification("Enter the ERP business unit and requisition ID first.", type = "warning"))
      msg <- tryCatch({
        if (dir.exists(p)) "The folder already exists."
        else if (isTRUE(dir.create(p, showWarnings = FALSE))) {
          safe_append_audit_log(store, "Create Folder", "Requisitions", record_id = requisition_value(row, "Record ID"), details = p)
          "Folder created."
        } else "Could not create the folder. Check that the lab drive is reachable from the PC that runs the app."
      }, error = function(e) paste("Could not create the folder:", conditionMessage(e)))
      showNotification(paste0(msg, " ", p), type = if (grepl("^Could not", msg)) "error" else "message", duration = 8)
    })

    lapply(1:30, function(i) local({k <- i
      output[[paste0("att_dl_", k)]] <- downloadHandler(
        filename = function() { f <- req_att_files(selected()); if (length(f) >= k) f[k] else "file" },
        content = function(file) { f <- req_att_files(selected()); if (length(f) < k) stop("Attachment not found.")
          p <- req_att_path(store, selected(), f[k]); if (!file.exists(p)) stop("The file is missing on the server."); file.copy(p, file, overwrite = TRUE) })
    }))
    requisition_stock_server(input, output, session, store, selected, asset_definitions, on_saved = function() status_refresh(status_refresh() + 1L), df_all = df_all)
    observeEvent(input$edit_history, {
      row <- selected()
      if (!requisition_is_admin(store) || is.null(row)) return()
      previous <- as.character(row[["Status History"]][1L])
      if (is.na(previous)) previous <- ""
      history_snapshot(list(id = requisition_value(row, "Record ID"), text = previous))
      showModal(modalDialog(title = "Edit / add history", size = "l",
        requisition_form_panel(tagList(
          textAreaInput(ns("history_text"), "History", value = previous, rows = 14, width = "100%"),
          textInput(ns("history_reason"), "Reason for this correction or addition *"))),
        footer = tagList(modalButton("Cancel"), actionButton(ns("save_history"), "Save history", class = "btn-primary"))))
    })
    observeEvent(input$save_history, {
      snapshot <- history_snapshot()
      if (!requisition_is_admin(store) || is.null(snapshot)) return()
      tryCatch({
        assert_module_current(store, "Requisitions")
        df <- df_all()
        idx <- which(as.character(df[["Record ID"]]) == snapshot$id)
        if (length(idx) != 1L) stop("Request no longer available. Refresh the page.")
        old <- df[idx, , drop = FALSE]
        current <- as.character(old[["Status History"]][1L])
        if (is.na(current)) current <- ""
        if (!identical(current, snapshot$text))
          stop("History changed after you opened the editor. Close it and reopen to use the latest version.")
        revised <- input$history_text
        if (is.null(revised) || length(revised) != 1L || is.na(revised)) stop("Enter valid history text.")
        revised <- as.character(revised)
        if (identical(revised, current)) {
          removeModal(); history_snapshot(NULL); saved_notice("History is unchanged.")
          return()
        }
        reason <- requisition_text(input$history_reason)
        if (!nzchar(reason)) stop("Add a reason for this history correction or addition.")
        actor <- requisition_actor(store)
        stamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        revision <- paste0(stamp, " | ", actor, " | History edited | ", gsub("[\r\n]+", " ", reason),
          "\nPrevious history:\n", current)
        archive <- as.character(old[["History Revisions"]][1L])
        if (is.na(archive)) archive <- ""
        row <- old
        row[["History Revisions"]] <- if (nzchar(archive)) paste0(archive, "\n\n", revision) else revision
        row[["Status History"]] <- revised
        row <- requisition_add_history(row, actor, paste0("History edited: ", reason))
        df[idx, ] <- row
        funding_save_requisitions(store, df, check_projects = FALSE)
        safe_append_audit_log(store, "Edit Request History", "Requisitions", snapshot$id,
          field = "Status History", old_value = current, new_value = requisition_value(row, "Status History"), details = reason)
        removeModal(); history_snapshot(NULL); saved_notice("History saved. The previous version is retained.")
      }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
    })


    output$request_form <- renderUI({
      input$add
      isolate(requisition_request_form(ns, recipient = requisition_text(store$access_profile()$display_name),
        requester = requisition_actor(store), store = store))
    })
    observeEvent(input$copy_request,{
      if(!policy_allows(store, "purchase.view"))return()
      row<-selected();df<-df_all()
      if(is.null(row)) {
        actor<-requisition_actor(store);mine<-normalize_login_name(df$Requester)==actor|normalize_login_name(df[["Created By"]])==actor;mine[is.na(mine)]<-FALSE
        own<-df[mine,,drop=FALSE];if(!nrow(own))return(showNotification("Select an earlier request to order again, or create your first request.",type="message",duration=4))
        dates<-funding_parse_dates(own[["Request Date"]]);order<-order(dates,own$.row_id,na.last=FALSE);row<-own[tail(order,1),,drop=FALSE]
      }
      seed<-requisition_copy_seed(row,store)
      showModal(modalDialog(title="Order this item again",size="l",p(class="task-note","The item, supplier and cost are filled in from the earlier request. Please check the quantity, project and total price, then submit. It is saved as a new request; the earlier one is not changed."),requisition_form_panel(requisition_request_form(ns,row=seed,store=store)),
        footer=tagList(modalButton("Cancel"),actionButton(ns("submit_request"),"Submit new request",class="btn-primary"))))
    })
    observeEvent(input$add, {
      if (!policy_allows(store, "purchase.view")) return()
      funding_get_projects(store, fresh = TRUE)
      showModal(modalDialog(title = "New lab request", size = "l", requisition_form_panel(
        requisition_request_form(ns, recipient = requisition_text(store$access_profile()$display_name), requester = requisition_actor(store), store = store)),
        footer = tagList(modalButton("Cancel"), actionButton(ns("submit_request"), "Submit request", class = "btn-primary"))))
    })
    observeEvent(input$submit_request, {
      if (!policy_allows(store, "purchase.view")) return()
      tryCatch({
        fields <- requisition_collect_request(input)
        assert_module_current(store, "Requisitions")
        df <- df_all(); actor <- requisition_actor(store)
        if (!nzchar(requisition_text(fields[["Requester"]]))) fields[["Requester"]] <- actor
        row <- as.data.frame(as.list(setNames(rep("", ncol(df)), names(df))), stringsAsFactors = FALSE, check.names = FALSE)
        row <- requisition_set_fields(row, fields)
        duplicates<-duplicate_review$check("request",row,df)
        row[["Record ID"]] <- next_stable_id(store, "Requisitions")
        row[["Request Date"]] <- if(nzchar(fields[["Request Date"]])) fields[["Request Date"]] else as.character(Sys.Date()); row[["Created By"]] <- actor
        row[["Status"]] <- "Requested"
        row[["Request Operator"]] <- requisition_operator_manual
        row <- requisition_snapshot_fill(row)  # read-only "Original Request" snapshot, written once
        row[[".row_id"]] <- if (nrow(df)) max(df$.row_id, na.rm = TRUE) + 1L else 1L
        budget_warning <- funding_validate_request_change(store, row)
        row <- requisition_add_history(row, actor, paste0("Request created: Open",if(length(duplicates$related))paste0("; repeat purchase reviewed against ",paste(duplicates$related,collapse=", "))else""))
        funding_save_requisitions(store, dplyr::bind_rows(df, row))
        safe_append_audit_log(store, "Submit Request", "Requisitions", requisition_value(row, "Record ID"), details = fields[["Item Description"]])
        removeModal(); saved_notice("Request submitted to the lab purchasing queue.")
        if (length(budget_warning)) showNotification(budget_warning, type = "warning", duration = 10)
      }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
    })
    output$edit_request_form <- renderUI({
      row <- selected(); req(row, requisition_can_edit(row, store))
      requisition_request_form(ns, "edit", row, store = store)
    })
    observeEvent(input$edit_request, {
      if (!requisition_can_edit(selected(), store)) return()
      showModal(modalDialog(title = "Update my request", size = "l", requisition_form_panel(uiOutput(ns("edit_request_form"))),
        footer = tagList(modalButton("Cancel"), actionButton(ns("save_request"), "Save request", class = "btn-primary"))))
    })
    observeEvent(input$save_request, {
      if (!requisition_can_edit(selected(), store)) return()
      tryCatch({
        assert_module_current(store, "Requisitions")
        df <- df_all(); idx <- which(df$.row_id == selected_id())
        if (length(idx) != 1L) stop("Request no longer available. Refresh the page.")
        old <- df[idx, , drop = FALSE]
        if (!requisition_can_edit(old, store)) stop("This request is no longer editable by its requester or tracker creator.")
        fields <- funding_align_request_fields(old, requisition_collect_request(input, "edit", old))
        row <- requisition_set_fields(old, fields)
        row$Status <- "Requested"
        budget_warning <- funding_validate_request_change(store, row, old)
        row <- funding_note_reassignment(row, old, requisition_actor(store))
        row <- requisition_add_history(row, requisition_actor(store), if (identical(requisition_value(old, "Status"), "Needs Info")) paste0("Requester answered the Needs Info question and resubmitted. Question: ", requisition_value(old, "Status Note")) else "End user / tracker creator updated the request")
        row[["Request Operator"]] <- requisition_operator_manual
        df[idx, ] <- row
        funding_save_requisitions(store, df)
        safe_append_audit_log(store, "Update Own Request", "Requisitions", requisition_value(row, "Record ID"),
          details = paste(names(row)[vapply(names(row), function(nm) !identical(old[[nm]], row[[nm]]), logical(1))], collapse = ", "))
        removeModal(); saved_notice("Request updated and returned to the review queue.")
        if (length(budget_warning)) showNotification(budget_warning, type = "warning", duration = 10)
      }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
    })

    observeEvent(input$review, {
      row <- selected()
      if(!requisition_is_admin(store) || is.null(row)) return()
      funding_get_projects(store,fresh=TRUE)
      review_snapshot(list(id=requisition_value(row,"Record ID"),token=requisition_row_token(row)))
      att_n(att_n()+1L);showModal(modalDialog(title="Edit request",size="l",requisition_form_panel(requisition_review_form(ns,row,store,paste0("review_files_",att_n()))),
        footer=tagList(modalButton("Cancel"),actionButton(ns("save_review"),"Save update",class="btn-primary"))))
    })
    observeEvent(input$save_review, {
      snapshot <- review_snapshot()
      if (!requisition_is_admin(store) || is.null(snapshot)) return()
      tryCatch({
        assert_module_current(store, "Requisitions")
        df <- df_all(); idx <- which(as.character(df[["Record ID"]]) == snapshot$id)
        if (length(idx) != 1L) stop("Request no longer available. Refresh the page.")
        old <- df[idx, , drop = FALSE]
        if(!identical(snapshot$token,requisition_row_token(old))) stop("This request changed after you opened the editor. Reopen it before saving.")
        request_fields <- funding_align_request_fields(old, requisition_collect_main(input, old))
        progress_fields <- requisition_collect_progress(input, old)
        if (!is.null(input$review_stock_table)) {
          tb <- requisition_text(input$review_stock_table); it <- requisition_text(input$review_stock_item)
          if (nzchar(tb) != nzchar(it)) stop("Choose both the inventory table and the item, or leave both empty.")
          if (nzchar(it) && !it %in% requisition_stock_item_choices(store, tb)) stop("That inventory item is not in the chosen table.")
          if (identical(toupper(requisition_value(old, "Stocked Flag")), "TRUE") && (!identical(tb, requisition_value(old, "Stock Table")) || !identical(it, requisition_value(old, "Stock Item ID"))))
            stop("This order is already in inventory; its inventory link can no longer be changed.")
          request_fields[["Stock Table"]] <- tb; request_fields[["Stock Item ID"]] <- it
        }
        row <- requisition_set_fields(requisition_set_fields(old, request_fields), progress_fields)
        row <- req_att_apply(store, row, input[[paste0("review_files_", att_n())]], input$review_att_remove)
        requisition_validate_progress(row, old)
        ordering <- requisition_value(row,"Status") %in% c("Pending","PO(s) Created","PO(s) Dispatched","Partially Dispatched") && !requisition_value(old,"Status") %in% c("Pending","Approved","PO(s) Created","PO(s) Dispatched","Partially Dispatched","Partially Received","Received","PO(s) Partially Completed","PO(s) Completed")
        budget_warning <- funding_validate_request_change(store, row, old, historical=!ordering, ordering = ordering)
        row <- funding_note_reassignment(row, old, requisition_actor(store))
        row <- requisition_add_history(row, requisition_actor(store), paste(requisition_value(row,"Status Note"),
          if(!identical(requisition_value(row,"Expected Delivery"),requisition_value(old,"Expected Delivery"))) paste0("Expected Delivery updated to ",requisition_value(row,"Expected Delivery"),". Lead time: ",requisition_value(row,"Lead Time Days")," ",requisition_value(row,"Lead Time Basis"),"; order date: ",requisition_value(row,"Order Date"),". Reviewed date; actual receipt unchanged.") else ""))
        row[["Request Operator"]] <- requisition_operator_manual
        df[idx, ] <- row
        funding_save_requisitions(store, df)
        changed <- names(row)[vapply(names(row), function(nm) !identical(old[[nm]], row[[nm]]), logical(1))]
        for (nm in changed) safe_append_audit_log(store, "Update Request", "Requisitions", requisition_value(row, "Record ID"),
          field = nm, old_value = requisition_value(old, nm), new_value = requisition_value(row, nm))
        removeModal(); review_snapshot(NULL); saved_notice("Request updated.")
        if (length(budget_warning)) showNotification(budget_warning, type = "warning", duration = 10)
        requisition_stock_after_change(store, requisition_value(row, "Record ID"), requisition_value(old, "Status"))
      }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
    })
    # gulab_req_delete: Super Admin can delete requests (one or many). A CSV copy of every deleted row is kept in backups/deleted_requisitions.
    output$bulk_delete_ui <- renderUI(if (requisition_can_delete(store)) actionButton(ns("bulk_delete"), "Delete...", class = "btn-danger-soft", title = "Delete one or many requests (Super Admin)"))
    req_delete_ids <- function(ids) {
      if (!requisition_can_delete(store)) stop("Only a Super Admin can delete requests.")
      assert_module_current(store, "Requisitions")
      df <- df_all(); hit <- as.character(df[["Record ID"]]) %in% as.character(ids)
      if (!any(hit)) stop("These requests no longer exist. Refresh the page.")
      rows <- df[hit, , drop = FALSE]
      root <- tryCatch(store$backup_root, error = function(e) "backups"); if (!nzchar(requisition_text(root))) root <- "backups"
      dir <- file.path(root, "deleted_requisitions"); dir.create(dir, recursive = TRUE, showWarnings = FALSE)
      if (all(hit)) stop("At least one request must remain. Deleting every request at once is not supported.")
      copy <- file.path(dir, paste0("Deleted_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"))
      utils::write.csv(rows[, setdiff(names(rows), ".row_id"), drop = FALSE], copy, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      tryCatch(funding_save_requisitions(store, df[!hit, , drop = FALSE], check_projects = FALSE), error = function(e) { unlink(copy); stop(e) })
      for (i in seq_len(nrow(rows))) safe_append_audit_log(store, "Delete Request", "Requisitions", requisition_value(rows[i, , drop = FALSE], "Record ID"),
        old_value = requisition_value(rows[i, , drop = FALSE], "Item Description"), details = "Deleted by Super Admin")
      nrow(rows)
    }
    observeEvent(input$delete_request, {
      row <- selected(); if (is.null(row) || !requisition_can_delete(store)) return()
      showModal(modalDialog(title = "Delete this request?", easyClose = TRUE, size = "m",
        p(strong(requisition_value(row, "Record ID")), " - ", requisition_value(row, "Item Description")),
        p("The request is removed from the list and from project totals. A copy is saved in backups/deleted_requisitions, and the deletion is recorded in the Audit Log. Files in the request folder are not touched."),
        footer = tagList(modalButton("Cancel"), actionButton(ns("confirm_delete_request"), "Delete request", class = "btn-danger"))))
    })
    observeEvent(input$confirm_delete_request, {
      row <- selected(); if (is.null(row)) return()
      tryCatch({ n <- req_delete_ids(requisition_value(row, "Record ID")); selected_id(NULL); drawer_open(FALSE); removeModal(); saved_notice(paste0(n, " request deleted.")) },
        error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
    })
    bulk_data <- reactiveVal(NULL)
    observeEvent(input$bulk_delete, {
      if (!requisition_can_delete(store)) return()
      df <- df_all(); cols <- intersect(c("Record ID", "Item Description", "Status", "Requester", "Project", "Supplier / Vendor", "Total Price", "Request Date"), names(df))
      d <- as.data.frame(lapply(df[, cols, drop = FALSE], function(v) { v <- as.character(v); v[is.na(v)] <- ""; v }), check.names = FALSE, stringsAsFactors = FALSE)
      bulk_data(d)
      showModal(modalDialog(title = "Delete requests", size = "l", easyClose = FALSE,
        p(class = "text-muted", "Search to narrow the list, click rows to select (Ctrl / Shift for several), or use Select all shown. Deleted rows are saved to a CSV copy and recorded in the Audit Log."),
        div(class = "bulk-del-tools", actionButton(ns("bulk_select_all"), "Select all shown", class = "btn-light"), actionButton(ns("bulk_clear"), "Clear selection", class = "btn-light")),
        DT::DTOutput(ns("bulk_table")), uiOutput(ns("bulk_summary")),
        textInput(ns("bulk_confirm"), NULL, placeholder = "Type DELETE to confirm", width = "260px"),
        footer = tagList(modalButton("Cancel"), actionButton(ns("bulk_do"), "Delete selected", class = "btn-danger"))))
    })
    output$bulk_table <- DT::renderDT({ d <- bulk_data(); req(d)
      DT::datatable(d, rownames = FALSE, selection = "multiple", class = "stripe hover compact", options = list(pageLength = 10, lengthChange = FALSE, dom = "ftip", scrollX = TRUE, language = list(search = "", searchPlaceholder = "Search requests")))
    }, server = FALSE)
    bulk_proxy <- DT::dataTableProxy("bulk_table")
    observeEvent(input$bulk_select_all, DT::selectRows(bulk_proxy, input$bulk_table_rows_all))
    observeEvent(input$bulk_clear, DT::selectRows(bulk_proxy, NULL))
    output$bulk_summary <- renderUI({ n <- length(input$bulk_table_rows_selected); m <- nrow(bulk_data() %||% data.frame())
      p(class = if (n) "text-danger" else "text-muted", style = "margin:8px 0", paste0(n, " selected of ", m, " requests")) })
    observeEvent(input$bulk_do, {
      idx <- input$bulk_table_rows_selected; d <- bulk_data()
      if (!length(idx)) return(showNotification("Select at least one request.", type = "warning"))
      if (!identical(toupper(trimws(input$bulk_confirm %||% "")), "DELETE")) return(showNotification("Type DELETE in the box to confirm.", type = "warning"))
      tryCatch({ n <- req_delete_ids(d[["Record ID"]][idx]); removeModal(); selected_id(NULL); drawer_open(FALSE); saved_notice(paste0(n, " requests deleted.")) },
        error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
    })
    observeEvent(input$refresh, {
      tryCatch({ reload_sheet_from_disk(store, "Requisitions"); reload_sheet_from_disk(store, "Funding_Projects"); saved_notice("Requests and project choices refreshed from the shared files.") },
        error = function(e) showNotification(conditionMessage(e), type = "error"))
    })
    output$export <- downloadHandler(filename = function() paste0("Requisitions_", Sys.Date(), ".csv"),
      content = function(file) {
        data <- strip_internal_columns(filtered())
        data[["Total Price"]] <- requisition_amounts(data)
        data <- data[, setdiff(names(data), c("Assigned To","Needed By")), drop = FALSE]
        write.csv(data, file, row.names = FALSE, na = "")
      })
  })
}






# Local ERP capture: parsing never writes; only the explicit reviewed Save adds a line.
requisition_lead_bases <- c("Calendar days", "Working days (Mon-Fri)")
requisition_capture_labels <- list(
  `Business Unit/Requisition ID`=c("Business Unit/Requisition ID","Business Unit / Requisition ID"),
  `ERP Requisition ID`=c("ERP Requisition ID","Requisition ID"), `ERP Business Unit`=c("ERP Business Unit","Business Unit"),
  `Record ID`=c("Record ID","Internal Record ID"),`Requisition Name / Internal P_ID`=c("Requisition Name / Internal P_ID","Internal P_ID","Legacy Requisition ID"),
  `ERP Header State`=c("ERP Header State"),`ERP Line`=c("Requisition Line","ERP Line","Line Number"),
  `Item Description`=c("Item Description","Service Description","Description"),
  `ERP Requisition Name`=c("Requisition Name"), `ERP Requisition Date`=c("Requisition Date"),
  `Request Date`=c("Request Date","RequestDate"), `Order Date`=c("Order Date","OrderDate"),
  `Received Date`=c("Received Date","ReceivedDate"), `Expected Delivery`=c("Expected Delivery","Expected Delivery Date","Due Date"),
  Requester=c("Requester","Requested By","Requested For"), `Requisition Originator`=c("Order Operator","Requisition Originator","Entered By"),
  Priority=c("Priority"), Status=c("Request State","ERP Request State","Status"), `ERP Budget Status`=c("Budget Status","Budget Check Status"), `ERP Requisition Type`=c("Requisition Type","ERP Requisition Type"),
  `Header Total`=c("Total Amount","Requisition Total"), `Total Price`=c("Total Price","Line Total","Extended Price","Merchandise Amount","Cost of Service","Total"),
  `Unit Price`=c("Price Per UOM","Unit Price","Price"), Quantity=c("Quantity","Qty"),
  `Unit of Measure (UOM)`=c("Unit of Measure (UOM)","Unit of Measure","UOM"),
  `Supplier / Vendor`=c("Supplier/Vendor","Supplier / Vendor","Supplier Name","Supplier/Vendor Name","Supplier"),
  `Supplier Location`=c("Supplier Location"), `Supplier Item #`=c("Supplier Item ID","Supplier Item #","Supplier Item Number"),
  Manufacturer=c("Manufacturer"), `Manufacturer Item #`=c("Manufacturer's Item ID","Manufacturer’s Item ID","Manufacturer Item ID","Manufacturer Item #","Manufacturer Item Number"),
  `Lead Time Days`=c("Lead Time Days","Lead Time (Days)"), `ERP Buyer`=c("Buyer"), `ERP Ship To`=c("Ship To"),
  `Deliver To`=c("Attention To","Deliver To"), `Item Master ID`=c("Item ID","COH Item Master ID"),
  `ERP Item Category`=c("Item Category"), `UNSPSC Category`=c("UNSPSC/Category Name","UNSPSC Category","UNSPSC/Category"),
  Project=c("Funding Source/Project","Funding Source / Project","FundingSource","Funding Source","Funding Project","Funding Project ID","Project ID","Project Number","Project #","Project No.","Project"),
  `Item Link`=c("Item Link","Product Link"), `Request Category`=c("Request Type"),
  Fund=c("Fund"),Department=c("Department","Dept"),`Operating Unit`=c("Operating Unit","Oper Unit"),`PC Business Unit`=c("PC Business Unit","PC Bus Unit"),Activity=c("Activity"),`Delivery Location`=c("Delivery Location"))
requisition_capture_ocr_mode <- function() gulab_ocr_status()$mode
requisition_capture_ocr_plain <- function(path,name,size) {
  mode<-requisition_capture_ocr_mode()
  if(!nzchar(mode))stop("Screenshot uploaded, but OCR is not ready. Click Enable screenshot OCR, then Retry screenshot. Pasted ERP text remains available.")
  gulab_ocr_run_text(mode,path,3L)
}
requisition_capture_server <- function(input,output,session,store,df_all,duplicate_review=NULL) {
  if(is.null(duplicate_review))duplicate_review<-requisition_duplicate_review_server(input,output,session,store,df_all)
  ns<-session$ns;draft<-shiny::reactiveVal(NULL);busy<-FALSE
  ocr_refresh<-shiny::reactiveVal(0L);ocr_result<-shiny::reactiveVal("");ocr_setup_busy<-FALSE
  output$capture_ocr_status<-shiny::renderUI({
    ocr_refresh();status<-gulab_ocr_status()
    tags$div(class=paste("capture-ocr-status",if(status$ready)"is-ready"else"needs-setup"),
      tags$strong(if(status$ready)"Screenshot OCR ready"else"Screenshot OCR needs setup"),
      tags$p(status$detail),
      tags$div(class="capture-ocr-actions",
        if(!status$ready&&requisition_is_admin(store))shiny::actionButton(ns("capture_setup_ocr"),"Enable screenshot OCR",class="btn-primary"),
        if(!status$ready&&!requisition_is_admin(store))tags$small("Ask a purchasing administrator to enable local OCR."),
        shiny::actionButton(ns("capture_check_ocr"),"Check OCR",class="btn-light"),
        if(status$ready&&!is.null(input$capture_image))shiny::actionButton(ns("capture_retry_ocr"),"Retry screenshot",class="btn-light")),
      if(nzchar(ocr_result()))tags$p(class="capture-ocr-result",role="status",ocr_result()))
  })
  extract_screenshot<-function() {
    if(!policy_allows(store, "purchase.view"))return()
    file<-input$capture_image;if(is.null(file))return()
    is_pdf<-tolower(tools::file_ext(file$name[1L]))=="pdf"
    if(is_pdf&&!gulab_pdf_status()$ready){ocr_result("PDF uploaded. Click Enable PDF import before reading it.");return()}
    if(!is_pdf&&!gulab_ocr_status()$ready){ocr_result("Image uploaded. Recognition has not run: enable local OCR first.");return()}
    session$sendCustomMessage("gulabCaptureBusy",list(id=ns("capture_parse"),busy=TRUE))
    on.exit(session$sendCustomMessage("gulabCaptureBusy",list(id=ns("capture_parse"),busy=FALSE)),add=TRUE)
    tryCatch({
      text<-shiny::withProgress(message=if(is_pdf)"Reading PDF text"else"Reading screenshot",value=.2,if(is_pdf)requisition_capture_pdf(file$datapath[1L],file$name[1L],file$size[1L])else requisition_capture_ocr(file$datapath[1L],file$name[1L],file$size[1L]))
      shiny::updateTextAreaInput(session,"capture_text",value=text)
      ocr_result(if(is_pdf)"PDF original text extracted without OCR. Choose Read and prefill."else"Screenshot recognized. Review the extracted text, then choose Read and prefill.")
    },error=function(e){ocr_result(paste("Screenshot recognition failed:",conditionMessage(e)));shiny::showNotification(conditionMessage(e),type="error",duration=8)})
  }
  shiny::observeEvent(input$capture_check_ocr,{
    if(!policy_allows(store, "purchase.view"))return()
    gulab_ocr_status(refresh=TRUE);ocr_refresh(ocr_refresh()+1L)
  })
  shiny::observeEvent(input$capture_setup_ocr,{
    if(!requisition_is_admin(store))return(shiny::showNotification("Purchasing management permission is required to set up local OCR.",type="error"))
    if(ocr_setup_busy)return();ocr_setup_busy<<-TRUE;on.exit({ocr_setup_busy<<-FALSE;ocr_refresh(shiny::isolate(ocr_refresh())+1L)},add=TRUE)
    tryCatch({
      shiny::withProgress(message="Enabling local screenshot OCR",value=0,{
        gulab_ocr_install(progress=function(value,detail)shiny::setProgress(value=value,detail=detail))
      })
      ocr_result("OCR ready: the English image test passed.");extract_screenshot()
    },error=function(e){ocr_result(paste("OCR setup did not finish:",conditionMessage(e)));shiny::showNotification(conditionMessage(e),type="error",duration=12)})
  })
  shiny::observeEvent(input$capture_retry_ocr,extract_screenshot())
  output$capture_pdf_status<-shiny::renderUI({
    ocr_refresh();status<-gulab_pdf_status()
    if(status$ready)tags$p(class="task-note","PDF text import is ready. Print directly from ERP; the PDF should contain selectable text.")else div(class="capture-ocr-status needs-setup",strong("PDF import needs setup"),p(status$detail),if(requisition_is_admin(store))actionButton(ns("capture_setup_pdf"),"Enable PDF import",class="btn-light"))
  })
  observeEvent(input$capture_setup_pdf,{
    if(!requisition_is_admin(store))return()
    tryCatch({withProgress(message="Enabling local PDF text import",value=.3,gulab_pdf_install());ocr_refresh(ocr_refresh()+1L);extract_screenshot()},error=function(e)showNotification(conditionMessage(e),type="error",duration=10))
  })
  start<-function(text="") {
    force(text)
    draft(NULL)
    shiny::showModal(shiny::modalDialog(title="Sync with ERP: paste text or PDF",size="l",
      tags$p("Recommended: in ERP, expand the item and Accounting Lines > More Details, copy the page, then paste below. You can also upload a PDF printed directly from ERP. Import one item at a time."),
      tags$div(class="capture-drop",tabindex="0",`data-file-input`=ns("capture_image"),
        tags$strong("PDF or screenshot: choose a file, or paste an image here"),
        shiny::fileInput(ns("capture_image"),NULL,accept=c("application/pdf",".pdf","image/png","image/jpeg"))),
      shiny::uiOutput(ns("capture_pdf_status")),
      tags$details(tags$summary("Screenshot OCR (optional)"),shiny::uiOutput(ns("capture_ocr_status"))),
      shiny::textAreaInput(ns("capture_text"),"Paste copied ERP webpage or text",text,rows=12,width="100%",placeholder="Copy the expanded ERP page with Ctrl+C, then paste here. PDF text or recognized screenshot text will also appear here."),
      footer=shiny::tagList(shiny::modalButton("Cancel"),shiny::actionButton(ns("capture_parse"),"Read and prefill",class="btn-primary",`data-capture-source`=ns("capture_text"),`data-capture-action`=ns("capture_parse_payload")))))
  }
  shiny::observeEvent(input$capture_open,{NULL}) # ERP sync is for purchasing managers only
  shiny::observeEvent(input$erp_sync_manual,{if(requisition_is_admin(store))start()})
  shiny::observeEvent(input$capture_back,{if(policy_allows(store, "purchase.view")&&!is.null(draft()))start(draft()$text)})
  shiny::observeEvent(input$capture_image,extract_screenshot())
  original_import<-shiny::reactiveVal(NULL);pending_update<-shiny::reactiveVal(NULL)
  output$capture_save_action<-shiny::renderUI(shiny::actionButton(ns("capture_save"),if(requisition_text(input$capture_target,"__NEW__")=="__NEW__")"Save new requisition"else"Compare changes",class="btn-primary"))
  show_capture_review<-function(parsed,target=NULL,keep_fields=NULL) {
    targets<-parsed$targets
    if(is.null(target))target<-if(requisition_is_admin(store))requisition_import_default_target(targets)else"__NEW__"
    parsed$selected_target<-target
    if(target!="__NEW__") {
      old<-df_all()[as.character(df_all()[["Record ID"]])==target,,drop=FALSE]
      if(nrow(old)!=1L)stop("The matched record is no longer available. Re-import after refreshing.")
      parsed<-requisition_import_seed(parsed,old)
    }
    if(!is.null(keep_fields))parsed<-requisition_import_review_fields(parsed,keep_fields)
    draft(parsed)
    labels<-c("Create a new requisition"="__NEW__")
    if(requisition_is_admin(store)&&nrow(targets))labels<-c(labels,stats::setNames(targets[["Record ID"]],paste("Update",targets[["Record ID"]],"·",substr(targets[["Item Description"]],1,65),"·",targets$Reason)))
    shiny::showModal(shiny::modalDialog(title="Review imported requisition",size="l",requisition_form_panel(div(`data-capture-token`=parsed$token,
      p(class="task-note",paste0("ERP import · ",requisition_text(parsed$values[["Item Description"]],"Description not read")," · ",requisition_capture_reference(requisition_text(parsed$values[["ERP Requisition ID"]]),requisition_text(parsed$values[["ERP Business Unit"]]))$display)),
      div(class="capture-target-panel",selectInput(ns("capture_target"),"Import action / matched record",labels,selected=target,width="100%"),
        if(nrow(targets)>1L)p(class="text-warning","Several records match the identifiers. Check the ERP line and item before choosing a record to update."),
        if(nrow(targets))tags$details(tags$summary(paste("Matched records:",nrow(targets))),tags$table(class="table table-sm",tags$thead(tags$tr(lapply(c("Record ID","ERP Requisition","ERP Line","Item Description","Reason"),tags$th))),tags$tbody(lapply(seq_len(nrow(targets)),function(i)tags$tr(lapply(c("Record ID","ERP Requisition","ERP Line","Item Description","Reason"),function(n)tags$td(targets[[n]][i]))))))),
        p(class="task-note","Existing records are changed only after a field comparison and confirmation. Missing source fields are preserved by default.")),
      requisition_capture_form(ns,parsed,store))),
      footer=shiny::tagList(shiny::actionButton(ns("capture_back"),"Back to source",class="btn-light"),shiny::modalButton("Cancel"),shiny::uiOutput(ns("capture_save_action"),inline=TRUE))))
    session$sendCustomMessage("gulabCaptureFresh",list(token=parsed$token,values=requisition_capture_primary_values(parsed,store,ns)))
  }
  shiny::observeEvent(input$capture_parse_payload,{
    if(!policy_allows(store, "purchase.view"))return()
    on.exit(session$sendCustomMessage("gulabCaptureReadDone",list(id=ns("capture_parse"))),add=TRUE)
    tryCatch({
      payload<-input$capture_parse_payload;text<-payload$text
      if(length(payload$web_rows))text<-requisition_capture_web_text(payload$web_rows,text)
      parsed<-requisition_capture_parse(text);parsed$token<-paste0("read",as.integer(payload$nonce%%1000000000))
      parsed$targets<-requisition_import_targets(df_all(),parsed)
      parsed$target_tokens<-stats::setNames(lapply(parsed$targets[["Record ID"]],function(id)requisition_row_token(df_all()[as.character(df_all()[["Record ID"]])==id,,drop=FALSE])),parsed$targets[["Record ID"]])
      original_import(parsed);pending_update(NULL);funding_get_projects(store,fresh=TRUE);show_capture_review(parsed)
    },error=function(e)shiny::showNotification(conditionMessage(e),type="error",duration=10))
  })
  shiny::observeEvent(input$capture_target,{
    parsed<-original_import();current<-draft();if(is.null(parsed)||is.null(current))return()
    target<-requisition_text(input$capture_target,"__NEW__");if(identical(target,current$selected_target))return()
    if(target!="__NEW__"&&(!requisition_is_admin(store)||!target%in%parsed$targets[["Record ID"]]))return()
    if(target!="__NEW__")parsed<-requisition_import_seed(parsed,df_all()[as.character(df_all()[["Record ID"]])==target,,drop=FALSE])
    parsed$selected_target<-target;draft(parsed);pending_update(NULL)
    session$sendCustomMessage("gulabCaptureFresh",list(token=parsed$token,values=requisition_capture_primary_values(parsed,store,ns)))
    dates<-c(request_date="Request Date",order_date="Order Date",erp_date="ERP Requisition Date",expected="Expected Delivery",received_date="Received Date")
    for(key in names(dates))shiny::updateDateInput(session,paste0("capture_",key),value={value<-requisition_text(parsed$values[[dates[[key]]]]);if(nzchar(value))as.Date(value)else NA})
  },ignoreInit=TRUE)
  prepare_import_update<-function(parsed,reviewed,df,target) {
    if(!requisition_is_admin(store))stop("Purchasing management permission is required to update existing records by import.")
    if(!target%in%parsed$targets[["Record ID"]])stop("Choose one of the records matched by the source identifiers.")
    index<-which(as.character(df[["Record ID"]])==target);if(length(index)!=1L)stop("Matched record is no longer available.")
    old<-df[index,,drop=FALSE]
    if(!identical(requisition_row_token(old),parsed$target_tokens[[target]]))stop("This record changed after import. Refresh and import again before comparing changes.")
    changes<-requisition_import_diff(old,reviewed$fields,parsed)
    if(!nrow(changes))return(shiny::showNotification("The imported values match this record. No changes are needed.",duration=5))
    nonce<-paste0(as.integer(Sys.time()),sample.int(999999L,1L));fields_key<-paste0("capture_apply_fields_",nonce);confirm_key<-paste0("capture_confirm_update_",nonce)
    reason_key<-paste0("capture_cancel_reason_",nonce)
    pending_update(list(parsed=parsed,reviewed=reviewed,id=target,token=requisition_row_token(old),changes=changes,old=old,fields_key=fields_key,confirm_key=confirm_key,reason_key=reason_key))
    shiny::showModal(shiny::modalDialog(title=paste("Compare changes ·",target),size="l",requisition_form_panel(tagList(
      p("Only the fields you select below will be updated. Unselected fields, the Record ID and earlier history remain unchanged."),
      div(class="capture-comparison-scroll",tags$table(class="table table-striped capture-comparison",tags$thead(tags$tr(lapply(c("Field","Existing","Imported","Source"),tags$th))),tags$tbody(lapply(seq_len(nrow(changes)),function(i)tags$tr(lapply(c("Field","Existing","Imported","Source"),function(n)tags$td(changes[[n]][i]))))))),
      checkboxGroupInput(ns(fields_key),"Fields to update",choices=changes$Field,selected=changes$Field[changes$Suggested],inline=TRUE),
      p(class="task-note","Fields read from the import are selected by default. Defaults and fields absent from the source are not selected. Unit price is recalculated consistently if total price or quantity changes."),
      uiOutput(ns("capture_update_impact")),
      uiOutput(ns("capture_cancel_reason")),
      checkboxInput(ns(confirm_key),paste("I reviewed this comparison and want to update",target),FALSE))),
      footer=tagList(actionButton(ns("capture_compare_back"),"Back to edit",class="btn-light"),modalButton("Cancel"),actionButton(ns("capture_update_confirm"),"Apply selected changes",class="btn-primary"))))
  }
  capture_becomes_canceled<-function(pending,selected) {
    row<-tryCatch(requisition_import_apply(pending$old,pending$reviewed$fields,selected),error=function(e)NULL)
    if(is.null(row))return(NULL)
    st<-requisition_value(row,"Status")
    if(st%in%c("Canceled","Denied")&&!identical(st,requisition_value(pending$old,"Status")))st else NULL
  }
  output$capture_cancel_reason<-renderUI({
    pending<-pending_update();if(is.null(pending))return(NULL)
    st<-capture_becomes_canceled(pending,as.character(input[[pending$fields_key]]));if(is.null(st))return(NULL)
    textInput(ns(pending$reason_key),paste0("Reason for ",st," * (saved in Note and shown on the Status)"),value=isolate(input[[pending$reason_key]])%||%"",width="100%")
  })
  output$capture_update_impact<-renderUI({
    pending<-pending_update();if(is.null(pending))return(NULL)
    selected<-as.character(input[[pending$fields_key]])
    tryCatch({row<-requisition_import_apply(pending$old,pending$reviewed$fields,selected)
      amount<-function(x)if(requisition_cost_ledger(x)$Cancelled[1L])0 else requisition_amounts(x)[1L]
      p(class="capture-total",strong("Funding impact: "),currency_text(amount(pending$old))," → ",currency_text(amount(row))," counted; project ",funding_request_project(pending$old)," → ",funding_request_project(row))
    },error=function(e)p(class="task-note","Select valid changes to preview the funding impact."))
  })
  shiny::observeEvent(input$capture_compare_back,{
    pending<-pending_update();if(is.null(pending))return()
    show_capture_review(pending$parsed,pending$id,pending$reviewed$fields)
  })
  shiny::observeEvent(input$capture_update_confirm,{
    pending<-pending_update();if(is.null(pending)||!requisition_is_admin(store))return()
    tryCatch({
      if(!isTRUE(input[[pending$confirm_key]]))stop("Confirm that you reviewed the comparison before updating.")
      assert_module_current(store,"Requisitions");df<-df_all();index<-which(as.character(df[["Record ID"]])==pending$id)
      if(length(index)!=1L)stop("This record is no longer available. Refresh and import again.")
      old<-df[index,,drop=FALSE]
      if(!identical(requisition_row_token(old),pending$token))stop("This record changed while the comparison was open. Refresh and compare again; no changes were saved.")
      selected<-as.character(input[[pending$fields_key]])
      if(any(!selected%in%pending$changes$Field))stop("Choose fields from the displayed comparison only.")
      row<-requisition_import_apply(old,pending$reviewed$fields,selected)
      cancel_state<-capture_becomes_canceled(pending,selected)
      if(!is.null(cancel_state)){
        reason<-trimws(requisition_text(input[[pending$reason_key]]))
        if(!nzchar(reason))stop("Enter the reason for the ",cancel_state," status.")
        row[["Status Note"]]<-reason
      }
      requisition_validate_progress(row,old)
      duplicate<-requisition_capture_duplicate(df,row)
      if(length(duplicate$exact))stop("The selected changes would duplicate another ERP item/line: ",paste(duplicate$exact,collapse=", "))
      warning<-funding_validate_request_change(store,row,old,historical=TRUE)
      changed<-names(row)[!vapply(names(row),function(n)identical(old[[n]],row[[n]]),logical(1))]
      if(!length(changed))stop("No changed fields were selected.")
      details<-paste0("Confirmed ERP import update (",requisition_text(pending$parsed$source_kind,"text / screenshot"),"). ",paste(vapply(changed,function(n)paste0(n,": ",requisition_value(old,n)," -> ",requisition_value(row,n)),character(1)),collapse="; "))
      row[["Request Operator"]]<-requisition_operator_manual;row<-requisition_add_history(row,requisition_actor(store),details);df[index,names(row)]<-row
      funding_save_requisitions(store,df)
      safe_append_audit_log(store,"Update Requisition from Reviewed Import","Requisitions",pending$id,details=details)
      pending_update(NULL);draft(NULL);shiny::removeModal();saved_notice("Existing requisition updated. Funding usage refreshed.")
      if(length(warning))shiny::showNotification(warning,type="warning",duration=10)
    },error=function(e)shiny::showNotification(conditionMessage(e),type="error",duration=10))
  })

  output$capture_total<-shiny::renderUI({shiny::req(draft());amount<-requisition_num(input$capture_amount);qty<-requisition_num(input$capture_quantity);basis<-requisition_text(input$capture_price_basis)
    total<-if(basis=="Unit price")amount*qty else amount
    tags$p(class="capture-total",strong("Line total: "),if(is.finite(total))currency_text(round(total,2))else "Enter an amount",if(basis=="Unit price")" (unit price × quantity)" else " (counted once; not multiplied by quantity)")})
  shiny::observeEvent(list(input$capture_estimate,input$capture_lead,input$capture_lead_basis,input$capture_order_date,input$capture_request_date),{
    if(is.null(draft())||!isTRUE(input$capture_estimate)||is.null(input$capture_lead_basis)) return()
    tryCatch({order<-requisition_date(input$capture_order_date);if(!nzchar(order))order<-requisition_date(input$capture_request_date)
      date<-requisition_estimate_delivery(order,input$capture_lead,requisition_text(input$capture_lead_basis))
      if(nzchar(date)) shiny::updateDateInput(session,"capture_expected",value=as.Date(date))
    },error=function(e)NULL)
  },ignoreInit=TRUE)
  output$capture_estimate_note<-shiny::renderUI({shiny::req(draft());if(!isTRUE(input$capture_estimate))return(NULL)
    tryCatch({order<-requisition_date(input$capture_order_date);fallback<-!nzchar(order);if(fallback)order<-requisition_date(input$capture_request_date)
      date<-requisition_estimate_delivery(order,input$capture_lead,requisition_text(input$capture_lead_basis));tags$p(class="text-muted","Expected Delivery is filled from the order date and lead time. Turn this option off to use a manually chosen date.")
    },error=function(e)tags$p(class="text-warning",conditionMessage(e)))})
  shiny::observeEvent(input$priority_inline_change,{
    event<-input$priority_inline_change
    if(!policy_allows(store, "purchase.view"))return()
    tryCatch({assert_module_current(store,"Requisitions");df<-df_all();index<-which(as.character(df[["Record ID"]])==as.character(event$record_id));if(length(index)!=1L)stop("Refresh the request table.")
      old<-df[index,,drop=FALSE];if(!requisition_is_admin(store)&&!requisition_can_edit(old,store))stop("Only purchasing management or the owner of an Open or Pending request can change its priority.")
      if(!identical(as.character(event$token),requisition_row_token(old)))stop("This request changed. Refresh before changing priority.")
      priority<-requisition_text(event$priority);if(!priority %in% requisition_priorities)stop("Choose Low, Medium or High.")
      if(priority==requisition_value(old,"Priority"))return()
      row<-old;row$Priority<-priority;row<-requisition_add_history(row,requisition_actor(store),paste0("Priority changed: ",requisition_value(old,"Priority")," -> ",priority))
      if(!identical(requisition_amounts(old),requisition_amounts(row))||!identical(funding_request_project(old),funding_request_project(row)))stop("Priority change would alter accounting; no changes saved.")
      df[index,names(row)]<-row;funding_save_requisitions(store,df);safe_append_audit_log(store,"Change Requisition Priority","Requisitions",requisition_value(row,"Record ID"),field="Priority",old_value=requisition_value(old,"Priority"),new_value=priority);saved_notice("Priority saved.")
    },error=function(e)shiny::showNotification(conditionMessage(e),type="error",duration=8))
  })
  shiny::observeEvent(input$capture_save,{
    if(!policy_allows(store, "purchase.view")||is.null(draft())||busy)return()
    busy<<-TRUE;on.exit(busy<<-FALSE,add=TRUE)
    tryCatch({
      parsed<-draft();reviewed<-requisition_capture_collect(input,parsed,store);assert_module_current(store,"Requisitions");df<-df_all()
      target<-requisition_text(input$capture_target,"__NEW__")
      if(target!="__NEW__")return(prepare_import_update(parsed,reviewed,df,target))
      row<-as.data.frame(as.list(stats::setNames(rep("",ncol(df)),names(df))),stringsAsFactors=FALSE,check.names=FALSE)
      row<-requisition_set_fields(row,reviewed$fields)
      for(nm in intersect(c("FundingSource","Funding Source"),names(row)))row[[nm]]<-reviewed$fields$Project
      duplicates<-duplicate_review$check("capture",row,df)
      # Match the internal numeric row key before the shared prospective-budget bind.
      row$.row_id<-if(nrow(df))max(df$.row_id,na.rm=TRUE)+1L else 1L
      # Validate before allocating an ID; the shared ledger and project limits are reused.
      warning<-funding_validate_request_change(store,row,ordering=!reviewed$fields$Status %in% c("Requested","Open"))
      row[["Record ID"]]<-"pending-reviewed-import";old<-row;old$Status<-"Requested";requisition_validate_progress(row,old)
      row[["Record ID"]]<-next_stable_id(store,"Requisitions");row[["Created By"]]<-requisition_actor(store)
      row$.row_id<-if(nrow(df))max(df$.row_id,na.rm=TRUE)+1L else 1L
      row[["Import Source"]]<-paste("Reviewed ERP import:",requisition_text(parsed$source_kind,"text / screenshot"));row[["Imported At"]]<-format(Sys.time(),"%Y-%m-%d %H:%M:%S")
      details<-paste0("Reviewed ERP capture. Source amount=",reviewed$source_amount," USD; basis=",reviewed$price_basis,"; line total=",reviewed$total,
        ". ",reviewed$estimate_note,if(reviewed$order_fallback)". Order date used Request date fallback."else "",if(length(duplicates$related))paste0(". User confirmed a distinct purchase/line despite possible matches: ",paste(duplicates$related,collapse=", "))else "")
      row<-requisition_add_history(row,requisition_actor(store),details)
      row[["Request Operator"]]<-requisition_operator_manual;funding_save_requisitions(store,dplyr::bind_rows(df,row));safe_append_audit_log(store,"Import Reviewed ERP Item","Requisitions",requisition_value(row,"Record ID"),details=details)
      draft(NULL);shiny::removeModal();saved_notice("Requisition added from ERP.");if(length(warning))shiny::showNotification(warning,type="warning",duration=10)
    },error=function(e)shiny::showNotification(conditionMessage(e),type="error",duration=10))
  })
  # Existing editor: estimate only on explicit click, never overwrite a date on load.
  shiny::observeEvent(input$review_apply_lead,{
    if(!requisition_is_admin(store))return()
    tryCatch({order<-requisition_date(input$review_order_date);if(!nzchar(order))order<-requisition_date(input$review_request_date)
      date<-requisition_estimate_delivery(order,input$review_lead,requisition_text(input$review_lead_basis));if(!nzchar(date))stop("Choose an order/request date and Lead Time Days.")
      shiny::updateDateInput(session,"review_expected",value=as.Date(date))
    },error=function(e)shiny::showNotification(conditionMessage(e),type="error",duration=8))
  })
}
requisition_capture_assets <- function() tagList(requisition_capture_snapshot_assets(),
  tags$script(HTML("(function(){if(window.gulabCapturePaste)return;window.gulabCapturePaste=true;document.addEventListener('paste',function(e){var zone=e.target.closest('.capture-drop');if(!zone)return;var items=e.clipboardData&&e.clipboardData.items;if(!items)return;for(var i=0;i<items.length;i++){if(items[i].type.indexOf('image/')===0){var f=items[i].getAsFile(),input=document.getElementById(zone.getAttribute('data-file-input'));if(!input||!f)return;try{var dt=new DataTransfer();dt.items.add(new File([f],'clipboard.'+(f.type==='image/jpeg'?'jpg':'png'),{type:f.type}));input.files=dt.files;input.dispatchEvent(new Event('change',{bubbles:true}));e.preventDefault();}catch(err){zone.setAttribute('title','Choose the screenshot file, or paste extracted text below.');}break;}}});})();")))
# GuLab UI toolkit 1.8.1 installed

requisition_request_form_full <- requisition_request_form
requisition_request_form <- function(ns,prefix="request",row=NULL,recipient="",requester="",store=NULL) {
  form <- requisition_request_form_full(ns,prefix,row,recipient,requester,store)
  main <- form[[2L]]
  ids <- vapply(c("requester","item","category","quantity","unit","service_unit","kind","price","project","link","ship"),function(x)ns(paste0(prefix,"_",x)),character(1))
  core <- vapply(main$children,task_node_has_id,logical(1),ids=ids)
  essential <- main; essential$children <- main$children[core];essential$attribs$class<-"record-form-grid req-form-essential"
  optional <- main;optional$children<-main$children[!core]
  tagList(
    p(class="task-note","Enter the item name or paste a product link; that is enough to submit. Quantity, project and price are optional and help the buyer and budget checks."),
    if(prefix=="request")uiOutput(ns("request_duplicate_notice")),
    essential,
    tags$details(class="req-form-section",tags$summary("Supplier, priority and delivery"),optional),
    if(length(form)>2L)form[-(1:2)])
}
# GuLab task views 1.9.0 installed

requisition_duplicate_review_server <- function(input,output,session,store,df_all) {
  ns<-session$ns;states<-list();acks<-list()
  preview_row<-function(prefix) {
    get<-function(name)requisition_text(input[[paste0(prefix,"_",name)]])
    date<-function(x)tryCatch(requisition_date(x),error=function(e)"")
    ref<-if(prefix=="capture")tryCatch(requisition_capture_reference(get("erp"),get("business_unit")),error=function(e)list(unit="",id=""))else list(unit="",id="")
    fields<-list(`Item Description`=get("item"),`Supplier Item #`=get("catalog"),`Supplier / Vendor`=if(prefix=="capture")get("vendor")else if(get("category")%in%c("Special Item Request","Service Request"))get("vendor")else get("suggested_vendor"),
      `Request Date`=date(get("request_date")),`Order Date`=if(prefix=="capture")date(get("order_date"))else"",`ERP Requisition ID`=ref$id,`ERP Business Unit`=ref$unit,`ERP Line`=get("line"),`Record ID`=if(prefix=="capture"&&get("target")!="__NEW__")get("target")else"")
    ensure_requisition_columns(as.data.frame(fields,check.names=FALSE,stringsAsFactors=FALSE))
  }
  for(prefix in c("capture","request"))local({
    p<-prefix;ack<-shiny::reactiveVal(NULL);acks[[p]]<<-ack
    state<-shiny::reactive({
      row<-preview_row(p);days<-suppressWarnings(as.integer(input[[paste0(p,"_duplicate_days")]] %||% 30L));if(length(days)!=1L||is.na(days)||!days%in%c(7L,30L,90L,180L))days<-30L
      df<-df_all();matches<-requisition_capture_duplicate(df,row,days)
      list(row=row,matches=matches,days=days,signature=requisition_duplicate_signature(row,df,matches,days))
    });states[[p]]<<-state
    output[[paste0(p,"_duplicate_notice")]]<-shiny::renderUI({
      data<-state();matches<-data$matches
      if(!nzchar(requisition_value(data$row,"Item Description"))&&!nzchar(requisition_value(data$row,"ERP Requisition ID")))return(NULL)
      tags$div(class="capture-duplicate-review",style="border:1px solid #dce4f1;border-left:3px solid #d4890c;border-radius:7px;padding:12px;margin:10px 0 16px",
        shiny::selectInput(ns(paste0(p,"_duplicate_days")),"Check similar purchases within",c("7 days"=7,"30 days"=30,"90 days"=90,"180 days"=180),selected=data$days,width="220px"),
        if(length(matches$exact))tags$p(class="text-danger",tags$strong("Already recorded: "),paste(matches$exact,collapse=", "),". Edit the existing record; another copy cannot be saved."),
        if(nrow(matches$matches))tags$div(tags$strong(paste(nrow(matches$matches),"possible existing records")),tags$p(class="task-note","Compare purchase dates, item details, status and ERP requisition. Same items with unknown dates are shown separately for review."),DT::DTOutput(ns(paste0(p,"_duplicate_table"))))else tags$p(class="task-note","No matching purchases found in this date window. Older purchases or different descriptions may still exist."),
        if(length(matches$related))shiny::checkboxInput(ns(paste0(p,"_allow_related")),"I reviewed these matches; this is a separate purchase or a different ERP item/line.",FALSE))
    })
    output[[paste0(p,"_duplicate_table")]]<-DT::renderDT({
      data<-state()$matches$matches
      DT::datatable(data,rownames=FALSE,selection="none",escape=TRUE,class="stripe hover",options=list(pageLength=5,paging=TRUE,scrollX=TRUE,scrollY="220px",scrollCollapse=TRUE,dom="tip"))
    },server=FALSE)
    shiny::observeEvent(input[[paste0(p,"_allow_related")]],{
      if(isTRUE(input[[paste0(p,"_allow_related")]]))ack(state()$signature)else ack(NULL)
    },ignoreInit=TRUE)
  })
  list(check=function(prefix,row,df) {
    current<-states[[prefix]]();matches<-requisition_capture_duplicate(df,row,current$days)
    if(length(matches$exact))stop("This ERP item/line is already recorded: ",paste(matches$exact,collapse=", "),". Edit that record instead; no duplicate was added.")
    signature<-requisition_duplicate_signature(row,df,matches,current$days)
    if(length(matches$related)&&(!isTRUE(input[[paste0(prefix,"_allow_related")]])||!identical(acks[[prefix]](),signature)))stop("Possible repeat purchase: ",paste(matches$related,collapse=", "),". Review the date/item matches and confirm this separate purchase before saving.")
    matches
  })
}


# ERP capture and repeat-purchase review 1.9.1


requisition_capture_snapshot_assets <- function() tags$script(HTML("(function(){\n  if(window.gulabCaptureReadSnapshot)return;\n  window.gulabCaptureReadSnapshot=true;\n  var pending=null;\n  function applyFresh(){\n    if(!pending)return;\n    var node=document.querySelector('[data-capture-token=\"'+pending.token+'\"]');if(!node)return;\n    var ids=Object.keys(pending.values);\n    if(!ids.every(function(id){var e=document.getElementById(id);return e&&e.classList.contains('shiny-bound-input');}))return;\n    var message=pending;pending=null;\n    ids.forEach(function(id){var e=document.getElementById(id),v=message.values[id];if(e.type==='checkbox')e.checked=!!v;else if(e.selectize)e.selectize.setValue(v,true);else e.value=v==null?'':v;$(e).trigger('change');});\n    node.setAttribute('data-capture-ready','true');\n  }\n  Shiny.addCustomMessageHandler('gulabCaptureFresh',function(v){pending=v;applyFresh();});\n  Shiny.addCustomMessageHandler('gulabCaptureBusy',function(v){var b=document.getElementById(v.id);if(b)b.disabled=!!v.busy;});\n  Shiny.addCustomMessageHandler('gulabCaptureReadDone',function(v){var b=document.getElementById(v.id);if(b)b.disabled=false;});\n  $(document).on('shiny:bound.gulabCaptureFresh',applyFresh);\n  document.addEventListener('paste',function(event){\n    var target=event.target;if(!target.matches('textarea[id$=\"-capture_text\"]'))return;\n    var data=event.clipboardData;if(!data)return;\n    var html=data.getData('text/html'),plain=data.getData('text/plain');target._gulabWebCopy=null;\n    if(!html||html.length>500000)return;\n    // Parse in a detached document. Never insert copied markup into the app.\n    var doc=new DOMParser().parseFromString(html,'text/html');doc.querySelectorAll('script,style,iframe,object,embed').forEach(function(x){x.remove();});\n    var rows=[];\n    doc.querySelectorAll('table').forEach(function(table){\n      var span=[];\n      Array.from(table.querySelectorAll('tr')).filter(function(tr){return tr.closest('table')===table;}).forEach(function(tr){\n        var cells=Array.from(tr.children).filter(function(x){return /^(TD|TH)$/.test(x.tagName);});\n        if(cells.some(function(x){return x.querySelector('table');}))return;\n        var row=[],at=0;\n        function fillSpan(){while(span[at]&&span[at].n>0){row[at]=span[at].text;span[at].n--;at++;}}\n        cells.forEach(function(cell){\n          fillSpan();var text=(cell.textContent||'').replace(/\\s+/g,' ').trim();\n          if(/\\.\\.\\.|\u2026/.test(text)){var titled=cell.querySelector('[title]');var full=cell.getAttribute('title')||(titled&&titled.getAttribute('title'));if(full&&full.length>text.length)text=full;}\n          var count=Math.min(30,Math.max(1,Number(cell.getAttribute('colspan'))||1)),height=Math.min(30,Math.max(1,Number(cell.getAttribute('rowspan'))||1));\n          for(var i=0;i<count;i++){row[at]=i===0?text:'';if(height>1)span[at]={n:height-1,text:row[at]};at++;}\n        });fillSpan();if(row.some(function(x){return x;}))rows.push(row.map(function(x){return x||'';}));\n      });\n    });\n    if(!rows.length)return;\n    if(!plain)plain=rows.map(function(r){return r.join('\\t');}).join('\\n');\n    event.preventDefault();target.value=plain;target._gulabWebCopy={text:plain,rows:rows};$(target).trigger('input').trigger('change');\n    var notice=target.parentElement.querySelector('.capture-web-notice');if(!notice){notice=document.createElement('small');notice.className='capture-web-notice';target.parentElement.appendChild(notice);}notice.textContent='Webpage table copied. Original text and column positions will be used.';\n  },true);\n  document.addEventListener('click',function(event){\n    var button=event.target.closest('button[data-capture-source]');if(!button)return;\n    var textarea=document.getElementById(button.getAttribute('data-capture-source'));if(!textarea)return;\n    event.preventDefault();event.stopImmediatePropagation();event.stopPropagation();button.disabled=true;\n    var copy=textarea._gulabWebCopy;\n    Shiny.setInputValue(button.getAttribute('data-capture-action'),{text:textarea.value,web_rows:copy&&copy.text===textarea.value?copy.rows:null,nonce:Date.now()},{priority:'event'});\n  },true);\n})();\n"))
# Clipboard capture and admin inline corrections 1.9.2

# Local OCR retains word positions so empty table cells cannot shift Project
# into Fund or Department. No screenshot or text is sent to a remote service.
requisition_capture_word_boxes <- function(path) {
  mode<-requisition_capture_ocr_mode()
  if(mode=="tesseract executable") {
    base<-tempfile();on.exit(unlink(paste0(base,c(".tsv",".log"))),add=TRUE)
    status<-system2(gulab_ocr_executable(),c(shQuote(path),shQuote(base),"-l","eng","--psm","3","tsv"),stdout=FALSE,stderr=paste0(base,".log"),timeout=30)
    if(status!=0L||!file.exists(paste0(base,".tsv")))return(NULL)
    words<-read.delim(paste0(base,".tsv"),quote="",comment.char="",fill=TRUE,stringsAsFactors=FALSE,check.names=FALSE)
  }else if(mode=="R tesseract"&&"ocr_data"%in%getNamespaceExports("tesseract")) {
    data<-tesseract::ocr_data(path,engine=tesseract::tesseract("eng",options=list(tessedit_pageseg_mode=3)))
    boxes<-strsplit(as.character(data$bbox),",",fixed=TRUE)
    if(!length(boxes)||any(lengths(boxes)!=4L))return(NULL)
    boxes<-matrix(as.numeric(unlist(boxes)),ncol=4L,byrow=TRUE)
    words<-data.frame(text=data$word,conf=data$confidence,left=boxes[,1],top=boxes[,2],width=boxes[,3]-boxes[,1],height=boxes[,4]-boxes[,2],stringsAsFactors=FALSE)
  }else return(NULL)
  required<-c("text","left","top","width","height")
  if(!all(required%in%names(words)))return(NULL)
  words$text<-trimws(as.character(words$text));words<-words[!is.na(words$text)&nzchar(words$text)&words$width>0&words$height>0,,drop=FALSE]
  if(!nrow(words))return(NULL)
  words
}
requisition_capture_layout_text <- function(words,origin="Screenshot OCR",strict_items=FALSE) {
  if(is.null(words)||!nrow(words))return("")
  key<-function(x)tolower(gsub("[^A-Za-z0-9]","",x))
  words$cy<-words$top+words$height/2;words$cx<-words$left+words$width/2
  words<-words[order(words$cy,words$left),,drop=FALSE]
  tolerance<-max(6,median(words$height)*1.1)
  group<-integer(nrow(words));centers<-numeric()
  for(i in seq_len(nrow(words))) {
    if(!length(centers)||abs(words$cy[i]-tail(centers,1))>tolerance)centers<-c(centers,words$cy[i])
    group[i]<-length(centers)
    centers[group[i]]<-median(words$cy[group==group[i]])
  }
  rows<-lapply(split(words,group),function(row)row[order(row$left),,drop=FALSE])
  row_text<-vapply(rows,function(row)paste(row$text,collapse=" "),character(1))
  if(!any(grepl("Requisition Name",row_text,ignore.case=TRUE))||!any(grepl("Item Description",row_text,ignore.case=TRUE)))return("")
  # Match complete header phrases; choose the longest at each word position.
  headings<-function(row,aliases) {
    lookup<-unlist(aliases,use.names=FALSE);owners<-rep(names(aliases),lengths(aliases))
    out<-list();i<-1L
    while(i<=nrow(row)) {
      found<-FALSE
      for(count in rev(seq_len(min(5L,nrow(row)-i+1L)))) {
        at<-match(key(paste(row$text[seq.int(i,i+count-1L)],collapse=" ")),key(lookup))
        if(!is.na(at)) {
          out[[length(out)+1L]]<-list(name=owners[at],first=i,last=i+count-1L,left=row$left[i],right=max(row$left[seq.int(i,i+count-1L)]+row$width[seq.int(i,i+count-1L)]))
          i<-i+count;found<-TRUE;break
        }
      }
      if(!found)i<-i+1L
    }
    out
  }
  values<-list();put<-function(name,value) {
    value<-trimws(value);if(!nzchar(value)||startsWith(name,"."))return()
    if(name%in%c("ERP Requisition ID","ERP Business Unit","Requester","PC Business Unit","Department","Fund","Project","Activity"))value<-sub("[.,:;]+$","",value)
    if(name=="Project"&&!is.null(values[[name]])&&nzchar(values[[name]]))values[[name]]<<-paste(values[[name]],value,sep=" / ")else if(is.null(values[[name]])||!nzchar(values[[name]]))values[[name]]<<-value
  }
  summary_aliases<-list(`ERP Business Unit`="Business Unit",`ERP Requisition ID`="Requisition ID",`ERP Requisition Name`="Requisition Name",`ERP Requisition Date`="Date",Status="Request State",Requester="Requested For",`ERP Requisition Type`=c("Requisition Type","Req n Type","Req Type"),`Header Total`="Total Amount",`.balance`="Pre-Encumbrance Balance",`.custom`="Header Custom Fields")
  line_at<-which(grepl("Item Description",row_text,ignore.case=TRUE))[1L]
  for(row in rows[seq_len(max(0L,line_at-1L))]) {
    heads<-headings(row,summary_aliases)
    for(j in seq_along(heads)) {
      h<-heads[[j]];end<-if(j<length(heads))heads[[j+1L]]$first-1L else nrow(row)
      if(end>h$last)put(h$name,paste(row$text[seq.int(h$last+1L,end)],collapse=" "))
    }
  }
  line_aliases<-list(`ERP Line`="Line",`Item Description`="Item Description",`.source`="Source Status",`.amount_only`="Amount Only",Quantity="Quantity",`Unit Price`="Price",Status="Status",`Total Price`="Total")
  line_heads<-headings(rows[[line_at]],line_aliases)
  if(!all(c("Item Description","Quantity","Total Price")%in%vapply(line_heads,`[[`,character(1),"name")))return("")
  extract_cells<-function(row,heads) {
    left<-vapply(heads,`[[`,numeric(1),"left");right<-vapply(heads,`[[`,numeric(1),"right")
    edges<-if(length(heads)>1L)(head(right,-1L)+tail(left,-1L))/2 else numeric()
    bounds<-c(-Inf,edges,Inf)
    out<-list()
    for(j in seq_along(heads)) {
      cell<-row[row$cx>=bounds[j]&row$cx<bounds[j+1L],,drop=FALSE]
      cell<-cell[!grepl("^[=|]+$",cell$text),,drop=FALSE]
      if(heads[[j]]$name=="ERP Line"&&("conf"%in%names(cell))&&any(cell$conf<70))next
      out[[heads[[j]]$name]]<-paste(cell$text,collapse=" ")
    }
    out
  }
  next_rows<-seq.int(line_at+1L,length(rows))
  if(strict_items) {
    candidates<-lapply(rows[next_rows],extract_cells,heads=line_heads)
    count<-sum(vapply(candidates,function(x)grepl("^[0-9]+$",requisition_text(x[["ERP Line"]]))&&nzchar(requisition_text(x[["Item Description"]]))&&is.finite(requisition_capture_number(x$Quantity))&&is.finite(requisition_capture_number(x[["Total Price"]]))&&requisition_text(x$Status)%in%requisition_statuses,logical(1)))
    if(count>1L)stop("This PDF contains several item lines. Print one expanded item and its accounting details at a time.")
  }
  stops<-next_rows[grepl("Line Custom Fields|Shipping Line|Accounting Lines",row_text[next_rows],ignore.case=TRUE)]
  end<-if(length(stops))stops[1L]-1L else line_at+1L
  candidates<-if(end>line_at)seq.int(line_at+1L,end)else integer()
  item_rows<-list()
  for(i in candidates) {
    cells<-extract_cells(rows[[i]],line_heads)
    if(nzchar(requisition_text(cells[["Item Description"]]))&&is.finite(requisition_capture_number(cells$Quantity)))item_rows[[length(item_rows)+1L]]<-cells
  }
  if(length(item_rows)>1L)stop("This screenshot contains several item lines. Import one item line at a time, keeping its accounting details visible.")
  if(length(item_rows)!=1L)return("")
  continuation<-vapply(candidates,function(i){cell<-extract_cells(rows[[i]],line_heads);if(!is.finite(requisition_capture_number(cell$Quantity))&&!nzchar(requisition_text(cell$Status))&&!nzchar(requisition_text(cell[["ERP Line"]])))requisition_text(cell[["Item Description"]])else""},character(1))
  if(any(nzchar(continuation)))item_rows[[1L]][["Item Description"]]<-paste(c(item_rows[[1L]][["Item Description"]],continuation[nzchar(continuation)]),collapse=" ")
  header_state<-requisition_text(values$Status)
  for(name in names(item_rows[[1L]]))put(name,item_rows[[1L]][[name]])
  line_state<-requisition_normalize_status(requisition_text(item_rows[[1L]]$Status));if(nzchar(line_state)&&!line_state%in%requisition_statuses)gulab_register_erp_status(line_state)
  if(line_state%in%requisition_statuses)values$Status<-if(header_state=="Canceled"||line_state=="Canceled")"Canceled"else if(header_state=="Denied"||line_state=="Denied")"Denied"else line_state
  if(nzchar(header_state)&&header_state!=requisition_text(values$Status))values[["ERP Header State"]]<-header_state
  accounting_aliases<-list(`Operating Unit`="Oper Unit",Fund="Fund",Department="Dept",`PC Business Unit`="PC Bus Unit",Project="Project",Activity="Activity",`.source_type`="Source Type",`.category`="Category",`.subcategory`="Subcategory",`.cost_share`="Cost Share")
  account_at<-which(grepl("Project",row_text,ignore.case=TRUE)&grepl("Fund|PC Bus Unit",row_text,ignore.case=TRUE))
  for(at in account_at) {
    heads<-headings(rows[[at]],accounting_aliases)
    if(!"Project"%in%vapply(heads,`[[`,character(1),"name")||at>=length(rows))next
    for(i in seq.int(at+1L,length(rows))) {
      cells<-extract_cells(rows[[i]],heads)
      if(!grepl("(?<![0-9])[0-9]{7}(?![0-9])",requisition_text(cells$Project),perl=TRUE))next
      for(name in names(cells))put(name,cells[[name]])
    }
  }
  delivery_aliases<-list(`ERP Ship To`=c("Ship To","ShipTo"),`Deliver To`="Attention To",`Expected Delivery`="Due Date",`.quantity`="Quantity",`.price`="Price",`.adjust`="Price Adjustment",`.comments`="Ship To Comments")
  for(i in next_rows) {
    row<-rows[[i]];heads<-headings(row,delivery_aliases)
    for(j in seq_along(heads)) {
      h<-heads[[j]];end<-if(j<length(heads))heads[[j+1L]]$first-1L else nrow(row)
      if(end>h$last)put(h$name,paste(row$text[seq.int(h$last+1L,end)],collapse=" "))
    }
    if(grepl("^Comment 1:",row_text[i]))put("Delivery Location",sub("^Comment 1:[ ]*","",row_text[i]))
  }
  aliases<-c(`ERP Business Unit`="Business Unit",`ERP Requisition ID`="Requisition ID",`ERP Requisition Name`="Requisition Name",`ERP Requisition Date`="Requisition Date",`Header Total`="Total Amount",`Unit Price`="Unit Price",`ERP Line`="ERP Line",`ERP Ship To`="Ship To",`Deliver To`="Attention To")
  canonical<-vapply(names(values),function(name)paste0(if(name%in%names(aliases))aliases[[name]]else name,": ",values[[name]]),character(1))
  paste(c(paste("ERP import source:",origin),canonical,"Original page text (for review):",row_text),collapse="\n")
}
requisition_capture_ocr <- function(path,name,size) {
  if(!is.finite(size)||size<=0||size>8*1024^2)stop("Use a PNG/JPEG screenshot smaller than 8 MB.")
  if(!tolower(tools::file_ext(name))%in%c("png","jpg","jpeg"))stop("Use a PNG or JPEG screenshot, or paste text.")
  words<-tryCatch(requisition_capture_word_boxes(path),error=function(e)NULL)
  positioned<-requisition_capture_layout_text(words)
  if(nzchar(positioned))return(positioned)
  requisition_capture_ocr_plain(path,name,size)
}

# Local OCR capability and setup shared by the app and standalone updater.
# Downloads contain software/language data only. Screenshots remain local.
gulab_ocr_cache <- new.env(parent=emptyenv())
gulab_ocr_user_library <- function(create=FALSE) {
  version<-paste(R.version$major,strsplit(R.version$minor,".",fixed=TRUE)[[1L]][1L],sep=".")
  paths<-strsplit(Sys.getenv("R_LIBS_USER",""),.Platform$path.sep,fixed=TRUE)[[1L]]
  paths<-paths[nzchar(paths)&!grepl("%",paths,fixed=TRUE)]
  if(!length(paths))paths<-if(.Platform$OS.type=="windows")file.path(Sys.getenv("LOCALAPPDATA",tempdir()),"R","win-library",version)else file.path(path.expand("~"),"R",paste0("library-",version))
  path<-path.expand(paths[1L])
  if(create&&!dir.exists(path))dir.create(path,recursive=TRUE,showWarnings=FALSE)
  if(dir.exists(path)).libPaths(unique(c(path,.libPaths())))
  path
}
gulab_ocr_executable <- function() {
  roots<-Sys.getenv(c("ProgramFiles","ProgramFiles(x86)","LOCALAPPDATA"),"")
  candidates<-unique(c(Sys.getenv("GULAB_TESSERACT_EXE",""),unname(Sys.which("tesseract")),file.path(roots[nzchar(roots)],"Tesseract-OCR","tesseract.exe"),file.path(Sys.getenv("LOCALAPPDATA",""),"Programs","Tesseract-OCR","tesseract.exe")))
  candidates<-candidates[nzchar(candidates)&file.exists(candidates)&!dir.exists(candidates)]
  if(length(candidates))normalizePath(candidates[1L],winslash="/",mustWork=TRUE)else""
}
gulab_ocr_run_text <- function(mode,path,psm=3L) {
  if(mode=="R tesseract")return(tesseract::ocr(path,engine=tesseract::tesseract("eng",options=list(tessedit_pageseg_mode=as.integer(psm)))))
  exe<-gulab_ocr_executable();if(!nzchar(exe))stop("The local OCR executable was not found.")
  log<-tempfile();on.exit(unlink(log),add=TRUE)
  value<-system2(exe,c(shQuote(path),"stdout","-l","eng","--psm",as.character(as.integer(psm))),stdout=TRUE,stderr=log,timeout=30)
  status<-attr(value,"status")
  if(!is.null(status)&&status!=0L)stop(paste(c("The local OCR engine could not read an English image.",head(readLines(log,warn=FALSE),4L)),collapse=" "))
  paste(value,collapse="\n")
}
gulab_ocr_self_test <- function(mode) {
  image<-tempfile(fileext=".png");on.exit(unlink(image),add=TRUE)
  grDevices::png(image,width=1200,height=180,res=120)
  device<-grDevices::dev.cur();on.exit(if(device%in%grDevices::dev.list())grDevices::dev.off(device),add=TRUE)
  graphics::par(mar=rep(0,4));graphics::plot.new();graphics::text(.5,.5,"GULAB OCR 12345",cex=3,font=2)
  grDevices::dev.off(device)
  text<-toupper(gsub("[^A-Za-z0-9]","",gulab_ocr_run_text(mode,image,7L)))
  if(!grepl("GULAB",text,fixed=TRUE)||!grepl("12345",text,fixed=TRUE))stop("OCR image self-test failed. English text/numbers were not recognized correctly.")
  TRUE
}
gulab_ocr_status <- function(refresh=FALSE) {
  if(!refresh&&!is.null(gulab_ocr_cache$status))return(gulab_ocr_cache$status)
  gulab_ocr_user_library()
  engines<-character();errors<-character()
  if(nzchar(gulab_ocr_executable()))engines<-c(engines,"tesseract executable")
  if(requireNamespace("tesseract",quietly=TRUE))engines<-c(engines,"R tesseract")
  for(mode in engines) {
    result<-tryCatch(gulab_ocr_self_test(mode),error=function(e){errors<<-c(errors,conditionMessage(e));FALSE})
    if(isTRUE(result)) {
      status<-list(ready=TRUE,mode=mode,detail="English image self-test passed. Screenshot OCR is ready.",checked_at=as.character(Sys.time()))
      gulab_ocr_cache$status<-status;return(status)
    }
  }
  detail<-if(length(errors))paste(unique(errors),collapse=" ")else"No usable local screenshot OCR engine is installed."
  status<-list(ready=FALSE,mode="",detail=detail,checked_at=as.character(Sys.time()))
  gulab_ocr_cache$status<-status;status
}
gulab_ocr_install <- function(progress=function(value,detail)message(detail),install_packages=utils::install.packages,download_language=NULL,package_info=function()tesseract::tesseract_info()) {
  current<-gulab_ocr_status(refresh=TRUE)
  if(current$ready){progress(1,current$detail);return(current)}
  if(.Platform$OS.type!="windows"&&!requireNamespace("tesseract",quietly=TRUE))stop("Automatic binary setup is provided for Windows. On this system install the local Tesseract engine with English language data, then click Check OCR.")
  lib<-gulab_ocr_user_library(create=TRUE)
  probe<-tempfile(tmpdir=lib);if(!file.create(probe))stop("Cannot write to the R user library: ",lib);unlink(probe)
  old<-options(timeout=max(300,getOption("timeout",60)));on.exit(options(old),add=TRUE)
  if(!requireNamespace("tesseract",quietly=TRUE)) {
    progress(.15,"Downloading and installing the Windows OCR package and required dependencies. Keep this window open.")
    install_packages("tesseract",lib=lib,repos="https://cloud.r-project.org",dependencies=NA,type="binary",quiet=FALSE)
  }
  if(!requireNamespace("tesseract",quietly=TRUE))stop("OCR package setup did not finish. Check the R console download error or your network connection, then retry. R user library: ",lib)
  progress(.65,"Checking English OCR language data.")
  info<-package_info()
  if(!"eng"%in%info$available) {
    if(is.null(download_language))tesseract::tesseract_download("eng")else download_language("eng")
  }
  progress(.85,"Recognizing a local English test image.")
  result<-gulab_ocr_status(refresh=TRUE)
  if(!result$ready)stop("OCR setup is incomplete: ",result$detail," Restart R if an existing package was locked, then retry.")
  progress(1,"OCR READY: English image self-test passed.")
  result
}
gulab_ocr_user_library()

gulab_pdf_cache<-new.env(parent=emptyenv())
gulab_pdf_executable<-function(){x<-unname(Sys.which("pdftotext"));if(length(x)&&nzchar(x))x else""}
gulab_pdf_native_text<-function(path) {
  if(requireNamespace("pdftools",quietly=TRUE))return(paste(suppressMessages(pdftools::pdf_text(path)),collapse="\n"))
  exe<-gulab_pdf_executable();if(!nzchar(exe))stop("PDF reading needs setup. Click Enable PDF import.")
  out<-tempfile();log<-tempfile();on.exit(unlink(c(out,log)),add=TRUE)
  code<-system2(exe,c("-layout",shQuote(path),shQuote(out)),stdout=FALSE,stderr=log,timeout=30)
  if(code!=0L||!file.exists(out))stop("Could not read this PDF. Use an unencrypted PDF printed directly from ERP.")
  paste(readLines(out,encoding="UTF-8",warn=FALSE),collapse="\n")
}
gulab_pdf_status<-function(refresh=FALSE) {
  if(!refresh&&!is.null(gulab_pdf_cache$status))return(gulab_pdf_cache$status)
  result<-tryCatch({
    if(!requireNamespace("pdftools",quietly=TRUE)&&!nzchar(gulab_pdf_executable()))stop("Local PDF text reader is not installed.")
    path<-tempfile(fileext=".pdf");on.exit(unlink(path),add=TRUE)
    grDevices::pdf(path,width=6,height=2);device<-grDevices::dev.cur();on.exit(if(device%in%grDevices::dev.list())grDevices::dev.off(device),add=TRUE)
    graphics::plot.new();graphics::text(.5,.5,"GULAB PDF 12345");grDevices::dev.off(device)
    if(!grepl("12345",gulab_pdf_native_text(path),fixed=TRUE))stop("PDF text reader self-test failed.")
    list(ready=TRUE,detail="PDF text reader self-test passed.")
  },error=function(e)list(ready=FALSE,detail=conditionMessage(e)))
  gulab_pdf_cache$status<-result;result
}
gulab_pdf_install<-function() {
  status<-gulab_pdf_status(TRUE);if(status$ready)return(status)
  if(.Platform$OS.type!="windows")stop("Install pdftools or the local pdftotext program, then retry PDF import.")
  lib<-gulab_ocr_user_library(TRUE);old<-options(timeout=max(300,getOption("timeout",60)));on.exit(options(old),add=TRUE)
  utils::install.packages("pdftools",lib=lib,repos="https://cloud.r-project.org",type="binary",dependencies=NA)
  status<-gulab_pdf_status(TRUE);if(!status$ready)stop("PDF setup did not finish: ",status$detail)
  status
}
requisition_capture_pdf_words<-function(path) {
  if(requireNamespace("pdftools",quietly=TRUE)&&isTRUE(pdftools::poppler_config()$has_pdf_data)) {
    pages<-suppressMessages(pdftools::pdf_data(path));if(length(pages)>20L)stop("Use a PDF with at most 20 pages for one requisition item.")
    out<-list();offset<-0
    for(page in pages)if(nrow(page)){
      out[[length(out)+1L]]<-data.frame(text=page$text,left=page$x,top=page$y+offset,width=page$width,height=page$height,conf=100,stringsAsFactors=FALSE)
      offset<-offset+max(page$y+page$height)+50
    }
    return(dplyr::bind_rows(out))
  }
  exe<-gulab_pdf_executable()
  if(nzchar(exe)) {
    out<-tempfile(fileext=".html");log<-tempfile();on.exit(unlink(c(out,log)),add=TRUE)
    code<-system2(exe,c("-bbox",shQuote(path),shQuote(out)),stdout=FALSE,stderr=log,timeout=30)
    if(code!=0L||!file.exists(out))stop("PDF positions could not be read.")
    lines<-readLines(out,encoding="UTF-8",warn=FALSE);offset<-0;bottom<-0;page_count<-0L;words<-list()
    decode<-function(x){for(k in c('&quot;','&apos;','&lt;','&gt;','&amp;'))x<-gsub(k,switch(k,'&quot;'='"','&apos;'="'",'&lt;'='<','&gt;'='>','&amp;'='&'),x,fixed=TRUE);x}
    for(line in lines) {
      if(grepl('<page ',line,fixed=TRUE)){page_count<-page_count+1L;if(page_count>20L)stop("Use a PDF with at most 20 pages.");offset<-bottom+50}
      if(!grepl('<word ',line,fixed=TRUE))next
      attr<-function(name)as.numeric(sub(paste0('.*',name,'="([0-9.-]+)".*'),'\\1',line))
      x<-attr('xMin');y<-attr('yMin');right<-attr('xMax');end<-attr('yMax')
      text<-decode(sub('.*<word[^>]*>(.*)</word>.*','\\1',line))
      words[[length(words)+1L]]<-data.frame(text=text,left=x,top=y+offset,width=right-x,height=end-y,conf=100,stringsAsFactors=FALSE)
      bottom<-max(bottom,end+offset)
    }
    return(dplyr::bind_rows(words))
  }
  # Native text fallback retains physical character positions, without OCR.
  lines<-strsplit(gulab_pdf_native_text(path),"\n",fixed=TRUE)[[1L]];out<-list()
  for(i in seq_along(lines)) {
    at<-gregexpr("\\S+",lines[i],perl=TRUE)[[1L]];if(at[1L]<0)next
    size<-attr(at,"match.length")
    out[[length(out)+1L]]<-data.frame(text=regmatches(lines[i],list(at))[[1L]],left=at*8,top=i*20,width=size*8,height=12,conf=100,stringsAsFactors=FALSE)
  }
  dplyr::bind_rows(out)
}
requisition_capture_pdf<-function(path,name,size) {
  if(!is.finite(size)||size<=0||size>20*1024^2)stop("Use a PDF smaller than 20 MB.")
  if(!gulab_pdf_status()$ready)stop("PDF reading needs setup. Click Enable PDF import.")
  plain<-gulab_pdf_native_text(path)
  if(nchar(gsub("\\s+","",plain))<25L)stop("This PDF has no selectable text. Print directly from the ERP webpage instead of printing a screenshot.")
  refs<-regmatches(plain,gregexpr("(?i)Requisition ID[ :\\t\\r\\n]*[0-9]{8,12}",plain,perl=TRUE))[[1L]]
  refs<-gsub("[^0-9]","",refs);if(length(unique(refs))>1L)stop("This PDF contains several requisitions. Import one requisition item at a time.")
  text<-requisition_capture_layout_text(requisition_capture_pdf_words(path),origin="PDF text",strict_items=TRUE)
  if(!nzchar(text))text<-paste("ERP import source: PDF text",plain,sep="\n")
  text
}
requisition_capture_web_text<-function(rows,plain="") {
  if(length(rows)>1000L)stop("Copy one expanded item and its accounting details, rather than many orders.")
  labels<-c(requisition_capture_labels,list(`ERP Requisition Date`="Date",`ERP Line`="Line",`.source`="Source Status",`.amount`="Amount Only",`.balance`="Pre-Encumbrance Balance",`.cost`="Cost Share",`.category`="Category",`.subcategory`="Subcategory",`.type`="Source Type"))
  keys<-unlist(labels,use.names=FALSE);owners<-rep(names(labels),lengths(labels))
  key<-function(x)tolower(gsub("[^[:alnum:]]","",x))
  lookup<-function(x){i<-match(key(x),key(keys));if(is.na(i))""else owners[i]}
  values<-list();header<-NULL;items<-list()
  put<-function(n,v){v<-trimws(v);if(!nzchar(v)||!nzchar(n)||startsWith(n,"."))return();if(n=="Project"&&!is.null(values[[n]]))values[[n]]<<-paste(values[[n]],v,sep=" / ")else if(is.null(values[[n]])||!nzchar(values[[n]]))values[[n]]<<-v}
  for(row in rows) {
    cells<-as.character(unlist(row,use.names=FALSE));cells[is.na(cells)]<-"";cells<-gsub("[\\r\\n\\t]+"," ",cells,perl=TRUE)
    if(!length(cells))next
    names<-vapply(cells,lookup,character(1))
    is_header<-sum(nzchar(names))>=3L&&(("Item Description"%in%names&&"Quantity"%in%names)||("Project"%in%names&&any(c("Fund","Department","PC Business Unit")%in%names)))
    if(is_header){header<-names;next}
    if(!is.null(header)&&length(cells)>=length(header)-1L&&sum(nzchar(names))<2L) {
      part<-list();for(i in which(nzchar(header)))if(i<=length(cells))part[[header[i]]]<-cells[i]
      if("Item Description"%in%header&&is.finite(requisition_capture_number(part$Quantity))&&nzchar(requisition_text(part[["Item Description"]]))) {
        at<-which(header=="Quantity")[1L]
        if(at<length(cells)&&at<length(header)&&!nzchar(header[at+1L])&&grepl("^[A-Za-z]+$",cells[at+1L]))part$Quantity<-paste(part$Quantity,cells[at+1L])
        items[[length(items)+1L]]<-part
      }else if("Project"%in%header&&grepl("^[0-9]{7}$",requisition_text(part$Project)))for(n in names(part))put(n,part[[n]])
      next
    }
    header<-NULL
    for(i in seq_along(cells))if(nzchar(names[i])&&i<length(cells)&&!nzchar(names[i+1L]))put(names[i],cells[i+1L])
  }
  if(length(items)>1L)stop("The copied table contains several items. Copy one item line with its requisition header and accounting details.")
  header_state<-requisition_text(values$Status)
  if(length(items)) {
    for(n in names(items[[1L]]))put(n,items[[1L]][[n]])
    line_state<-requisition_normalize_status(requisition_text(items[[1L]]$Status))
    if(line_state%in%requisition_statuses)values$Status<-if(header_state=="Canceled"||line_state=="Canceled")"Canceled"else if(header_state=="Denied"||line_state=="Denied")"Denied"else line_state
    if(nzchar(header_state)&&header_state!=requisition_text(values$Status))values[["ERP Header State"]]<-header_state
  }
  if(!length(values))return(plain)
  aliases<-c(`ERP Requisition Name`="Requisition Name",`ERP Requisition Date`="Requisition Date",`ERP Business Unit`="Business Unit",`ERP Requisition ID`="Requisition ID",`Header Total`="Total Amount",`ERP Line`="ERP Line")
  fields<-vapply(names(values),function(n)paste0(if(n%in%names(aliases))aliases[[n]]else n,": ",values[[n]]),character(1))
  paste(c("ERP import source: Web page copy",fields,"Original page text (for review):",plain),collapse="\n")
}



# ERP browser sync 1.9.6: per-session authenticated reader; no ERP mutations.
gulab_erp_xfer_js <- "(function(){\n  if(window.__gulabReviewSimple)return;window.__gulabReviewSimple=true;\n  const esc=x=>String(x==null?'':x).replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;').replace(/\"/g,'&quot;');\n  function build(g){\n    g.dataset.simpleReview='1';g.style.display='none';\n    const ui=document.createElement('div');ui.className='erp-simple-transfer';\n    ui.innerHTML='<section class=\"erp-simple-side\"><div class=\"erp-simple-side-title\"><b>Available</b><span class=\"erp-count-left\"></span></div><p>Not selected. Unchanged records stay here.</p><input class=\"erp-simple-search form-control\" placeholder=\"Find an order…\" aria-label=\"Find available orders\"><div class=\"erp-simple-list\" data-side=\"0\"></div></section><div class=\"erp-simple-moves\"><button type=\"button\" data-action=\"add\" title=\"Add highlighted orders to the selection\">Add →</button><button type=\"button\" data-action=\"remove\" title=\"Remove highlighted orders from the selection\">← Remove</button></div><section class=\"erp-simple-side is-selected\"><div class=\"erp-simple-side-title\"><b>Selected to import / update</b><span class=\"erp-count-right\"></span></div><p>Highlighted field changes will be saved.</p><input class=\"erp-simple-search form-control\" placeholder=\"Find an order…\" aria-label=\"Find selected orders\"><div class=\"erp-simple-list\" data-side=\"1\"></div></section>';\n    g.parentNode.insertBefore(ui,g);\n    let picked={},signature='',opened=new Set();\n    const boxes=()=>Array.from(g.querySelectorAll('input[type=checkbox]'));\n    function model(){const panel=g.closest('.erp-sync-simple'),node=panel&&panel.querySelector('.erp-simple-model');if(!node)return {};try{return JSON.parse(node.getAttribute('data-model')||'{}');}catch(_){return {};}}\n    const changeLine=c=>'<div class=\"erp-simple-change\"><b>'+esc(c.field)+'</b><span class=\"old\">'+esc(c.before)+'</span><span class=\"arrow\" aria-label=\"changes to\">→</span><strong>'+esc(c.after)+'</strong></div>';\n    function render(force){\n      const data=model(),filters=Array.from(ui.querySelectorAll('.erp-simple-search')).map(x=>x.value.toLowerCase());\n      const bs=boxes(),next=JSON.stringify(data)+'|'+filters.join('|')+'|'+bs.map(b=>b.value+':'+b.checked+':'+!!picked[b.value]).join('|');\n      if(!force&&next===signature)return;signature=next;\n      ui.querySelectorAll('details[open]').forEach(x=>opened.add(x.dataset.key));\n      const html=['',''],totals=[0,0];\n      bs.forEach(b=>{\n        const e=data[b.value],side=b.checked?1:0;totals[side]++;if(!e)return;\n        const searchable=[e.item,e.erp,e.note,...(e.changes||[]).map(c=>c.field+' '+c.before+' '+c.after)].join(' ').toLowerCase();if(filters[side]&&!searchable.includes(filters[side]))return;\n        const diffs=e.changes||[],details=e.details||[],title=e.category==='update'?'Update':e.category==='new'?'New':e.category==='same'?'Unchanged':e.kind==='New'?'New · needs review':'Needs review';\n        const info=e.kind==='New'?'<div class=\"erp-simple-new-values\">'+esc(e.new_summary)+'</div><div class=\"erp-simple-note\">'+esc(e.note)+'</div>':e.category==='same'?'<div class=\"erp-simple-note\">'+esc(e.note)+'</div>':diffs.slice(0,2).map(changeLine).join('');\n        const more=details.length?'<details data-key=\"'+esc(b.value)+'\" '+(opened.has(b.value)?'open':'')+'><summary>'+(e.kind==='New'?'View new record':diffs.length===1?'View 1 field change':'View all '+diffs.length+' field changes')+'</summary><table><thead><tr><th>Field</th>'+(e.kind==='New'?'':'<th>Current</th>')+'<th>'+(e.kind==='New'?'Import value':'ERP replacement')+'</th></tr></thead><tbody>'+details.map(c=>'<tr><td>'+esc(c.field)+'</td>'+(e.kind==='New'?'':'<td>'+esc(c.before)+'</td>')+'<td>'+esc(c.after)+'</td></tr>').join('')+'</tbody></table></details>':'';\n        html[side]+='<article class=\"erp-simple-order is-'+esc(e.category)+(picked[b.value]?' is-picked':'')+'\" data-key=\"'+esc(b.value)+'\" tabindex=\"0\" role=\"group\" aria-label=\"'+esc(title+' '+e.item)+'\"><div class=\"erp-simple-order-heading\"><span class=\"erp-simple-badge is-'+esc(e.category)+'\">'+title+'</span><strong>'+esc(e.item)+'</strong></div><div class=\"erp-simple-reference\">'+esc(e.erp)+(e.line?' · Line '+esc(e.line):'')+(e.record?' · '+esc(e.record):'')+'</div>'+info+(e.category==='review'?'<div class=\"erp-simple-warning\">'+esc(e.note)+(e.kind==='New'?' <button type=\"button\" data-action=\"settings\">New order settings</button>':'')+'</div>':'')+(e.price_note?'<div class=\"erp-simple-price-note\">'+esc(e.price_note)+'</div>':'')+more+'</article>';\n      });\n      ui.querySelectorAll('.erp-simple-list').forEach((x,i)=>x.innerHTML=html[i]||'<div class=\"erp-simple-empty\">'+(i?'No orders selected.':'No other orders.')+'</div>');\n      ui.querySelector('.erp-count-left').textContent=totals[0];ui.querySelector('.erp-count-right').textContent=totals[1];\n    }\n    function move(on){let changed=false;boxes().forEach(b=>{if(picked[b.value]&&b.checked!==on){b.checked=on;changed=true;}});picked={};if(changed)g.dispatchEvent(new Event('change',{bubbles:true}));render(true);}\n    ui.addEventListener('click',e=>{\n      const bt=e.target.closest('button');if(bt){if(bt.dataset.action==='settings'){const d=g.closest('.erp-sync-simple').querySelector('.erp-simple-new');if(d){d.open=true;d.scrollIntoView({block:'nearest',behavior:'smooth'});}return;}move(bt.dataset.action==='add');return;}\n      if(e.target.closest('details'))return;const card=e.target.closest('.erp-simple-order');if(card){picked[card.dataset.key]=!picked[card.dataset.key];render(true);}\n    });\n    ui.addEventListener('dblclick',e=>{if(e.target.closest('details,button'))return;const card=e.target.closest('.erp-simple-order');if(!card)return;picked={};picked[card.dataset.key]=true;move(card.parentNode.dataset.side==='0');});\n    ui.addEventListener('keydown',e=>{if(e.key!==' '&&e.key!=='Enter')return;const card=e.target.closest('.erp-simple-order');if(!card||e.target!==card)return;e.preventDefault();picked[card.dataset.key]=!picked[card.dataset.key];render(true);});\n    ui.addEventListener('input',()=>render(true));\n    ui.addEventListener('toggle',e=>{if(e.target.tagName==='DETAILS'&&!e.target.open)opened.delete(e.target.dataset.key);},true);\n    g.addEventListener('change',()=>render(false));\n    const timer=setInterval(()=>{if(!document.body.contains(g)){clearInterval(timer);return;}render(false);},300);\n    render(true);\n  }\n  function scan(){document.querySelectorAll('.erp-sync-simple .shiny-input-checkboxgroup[id*=\"erp_sync_selected_\"]:not([data-simple-review])').forEach(build);}\n  new MutationObserver(scan).observe(document.body,{childList:true,subtree:true});scan();\n})();\n"
gulab_erp_sync_url <- "https://@@erp_host@@/psc/@@erp_site@@/EMPLOYEE/ERP/c/PV_MOB_MENU.PV_MOB_855_MNG.GBL"
gulab_erp_sync_extractor <- "(() => {\n  const allowed = '@@erp_host@@';\n  const norm = x => String(x || '').normalize('NFKC').toLowerCase().replace(/[^a-z0-9]/g, '');\n  const clean = x => String(x || '').replace(/\\u00a0/g, ' ').replace(/\\s+/g, ' ').trim();\n  const keys = {\n    description: ['requisitionname'],\n    reference: ['businessunitrequisitionid', 'businessunitreqid', 'erprequisition'],\n    date: ['requisitiondate', 'requestdate'],\n    requester: ['requester', 'requestedfor'],\n    status: ['requeststate', 'requisitionstatus'],\n    budget: ['budgetstatus', 'budgetcheckstatus'],\n    amount: ['totalamount'],\n    project: ['project', 'projectid', 'fundingproject']\n  };\n  const result = {allowed: location.hostname === allowed && location.protocol === 'https:',\n    rows: [], frames: 0, inaccessibleFrames: 0, tables: 0, invalidRows: 0,\n    limitReached: false, conflicts: 0, details: []};\n  if (!result.allowed) return result;\n  const seen = new Map();\n  const docs = new Set();\n  function visible(el) {\n    const w = el.ownerDocument.defaultView;\n    return !!el.getClientRects().length && w.getComputedStyle(el).visibility !== 'hidden' &&\n      w.getComputedStyle(el).display !== 'none';\n  }\n  function visit(doc, depth) {\n    if (!doc || docs.has(doc) || depth > 8) return;\n    docs.add(doc);\n    try {\n      if (doc.location.hostname !== allowed || doc.location.protocol !== 'https:') return;\n      const tables = Array.from(doc.querySelectorAll('table')).filter(visible);\n      const groups = tables.map(t => Array.from(t.rows).filter(r => r.closest('table') === t && visible(r)));\n      // Read visible summary labels and native table cells, including the\n      // My Requisitions Details dialog. No form input values or cookies are read.\n      const summaryAliases = {name:['requisitionname'], business:['businessunit'],\n        id:['requisitionid'], date:['requisitiondate','date'], status:['requeststate'],\n        requester:['requester','requestedfor'], entered_by:['enteredby'],\n        type:['requisitiontype'], budget:['budgetcheckstatus','budgetstatus'],\n        header_amount:['totalamount'], priority:['priority']};\n      const summary = {};\n      const amount = x => {\n        const s=clean(x);\n        return /^(?:USD\\s*)?\\$?\\s*(?:\\d{1,3}(?:,\\d{3})+|\\d+)(?:\\.\\d+)?(?:\\s*USD)?$/i.test(s)\n          ? Number(s.replace(/USD|\\$|,|\\s/gi,'')) : null;\n      };\n      const allSummaryLabels = Object.values(summaryAliases).flat();\n      function putSummary(label,value) {\n        const key=Object.keys(summaryAliases).find(k=>summaryAliases[k].includes(norm(label)));\n        const v=clean(value);\n        if(!key||!v||v.length>400||allSummaryLabels.includes(norm(v)))return;\n        if(key==='business'&&!/^\\d{5}$/.test(v))return;\n        if(key==='id'&&!/^\\d{8,12}$/.test(v))return;\n        if(key==='header_amount'&&amount(v)===null)return;\n        if(key==='date'&&!/^(?:\\d{1,2}\\/\\d{1,2}\\/\\d{4}|\\d{4}-\\d{2}-\\d{2})$/.test(v))return;\n        if(summary[key]===undefined)summary[key]=key==='header_amount'?amount(v):v;\n      }\n      groups.forEach(rows=>rows.forEach(row=>{\n        const cells=Array.from(row.cells).map(c=>clean(c.innerText));\n        for(let i=0;i+1<cells.length;i++)putSummary(cells[i],cells[i+1]);\n      }));\n      Array.from(doc.querySelectorAll('label,td,th,span')).filter(visible).forEach(el=>{\n        if(!allSummaryLabels.includes(norm(el.innerText)))return;\n        const td=el.closest('td,th');\n        const candidates=[el.nextElementSibling,el.parentElement&&el.parentElement.nextElementSibling,td&&td.nextElementSibling];\n        candidates.filter(Boolean).filter(visible).forEach(candidate=>putSummary(el.innerText,candidate.innerText));\n      });\n      const projects=new Set(),accounting={};\n      groups.forEach(rows=>{\n        for(let i=0;i<rows.length;i++){\n          const labels=Array.from(rows[i].cells).map(c=>norm(c.innerText));\n          const p=labels.findIndex(x=>x==='project'||x==='projectid');\n          if(p<0||!labels.some(x=>['fund','dept','pcbusunit'].includes(x)))continue;\n          for(const row of rows.slice(i+1)){\n            const cells=Array.from(row.cells).map(c=>clean(c.innerText));\n            if(!/^\\d{7}$/.test(cells[p]||''))continue;\n            projects.add(cells[p]);\n            for(const [key,label] of Object.entries({fund:'fund',department:'dept',pc_unit:'pcbusunit',activity:'activity'})){\n              const at=labels.indexOf(label);if(at>=0&&cells[at])accounting[key]=cells[at];\n            }\n          }\n        }\n      });\n      if(summary.id&&summary.business){\n        groups.forEach(rows=>{\n          for(let i=0;i<rows.length;i++){\n            const labels=Array.from(rows[i].cells).map(c=>norm(c.innerText));\n            const desc=labels.findIndex(x=>x==='description'||x==='itemdescription');\n            const qty=labels.indexOf('quantity');\n            const total=labels.findIndex(x=>x==='total'||x==='totalamount');\n            if(desc<0||qty<0||total<0)continue;\n            const unit=labels.findIndex(x=>['uom','unitofmeasure','unit'].includes(x));\n            const lineAt=labels.indexOf('line');\n            const statusAt=labels.findIndex(x=>x==='linestate'||x==='status');\n            const shipAt=labels.indexOf('shipto');\n            for(const row of rows.slice(i+1)){\n              if(Array.from(row.cells).some(c=>c.querySelector('table')))continue;\n              const c=Array.from(row.cells).map(cell=>clean(cell.innerText));\n              const q=amount(c[qty]),a=amount(c[total]);\n              if(q===null||q<=0||a===null||!c[desc])continue;\n              const prefix=/^Line\\s*(\\d+)\\s*[-:\u2013]\\s*/i.exec(c[desc]);\n              const line=lineAt>=0&&/^\\d+$/.test(c[lineAt])?c[lineAt]:prefix?prefix[1]:'';\n              if(!line){result.invalidRows++;continue;}\n              const lineState=statusAt>=0?c[statusAt]:'';\n              const known=['Open','Pending','Approved','PO(s) Dispatched','Partially Dispatched','Partially Received','Received','PO(s) Partially Completed','PO(s) Completed','Canceled','Denied'];\n              const state=summary.status==='Canceled'||lineState==='Canceled'?'Canceled':summary.status==='Denied'||lineState==='Denied'?'Denied':known.includes(lineState)?lineState:summary.status||lineState;\n              const item={...summary,...accounting,erp:summary.business+'/'+summary.id,line,\n                description:prefix?c[desc].slice(prefix[0].length):c[desc],\n                status:state,quantity:String(q),amount:a,unit:unit>=0?c[unit]:'',\n                project:projects.size===1?Array.from(projects)[0]:'',project_conflict:projects.size>1,\n                ship:shipAt>=0?c[shipAt]:'',raw_line_state:lineState};\n              result.details.push(item);\n            }\n          }\n        });\n      }\n      const headers = [];\n      groups.forEach(rows => rows.forEach(row => {\n        const cells = Array.from(row.cells).map(c => clean(c.innerText));\n        const labels = cells.map(norm);\n        const map = {};\n        Object.entries(keys).forEach(([key, aliases]) => {\n          const i = labels.findIndex(label => aliases.includes(label));\n          if (i >= 0) map[key] = i;\n        });\n        if (map.reference !== undefined && map.status !== undefined && map.description !== undefined)\n          headers.push({map, count: cells.length, table: row.closest('table')});\n      }));\n      groups.forEach(rows => rows.forEach(row => {\n        const cells = Array.from(row.cells).map(c => clean(c.innerText));\n        // Reject wrapper tables and nested rows; only leaf data cells are eligible.\n        if (Array.from(row.cells).some(c => c.querySelector('table'))) return;\n        const refIndex = cells.findIndex(x => /^\\d{5}\\s*\\/\\s*\\d{8,12}$/.test(x));\n        if (refIndex < 0) return;\n        const candidates = headers.filter(h => h.count === cells.length && h.map.reference === refIndex);\n        const local = candidates.filter(h => h.table === row.closest('table'));\n        const choices = local.length ? local : candidates;\n        if (!choices.length) { result.invalidRows++; return; }\n        const signatures = new Set(choices.map(h => JSON.stringify(h.map)));\n        if (signatures.size !== 1) { result.invalidRows++; return; }\n        const map = choices[0].map;\n        const value = key => map[key] === undefined ? '' : cells[map[key]];\n        const rawAmount = value('amount');\n        let amount = null;\n        if (/^(?:USD\\s*)?\\$?\\s*(?:\\d{1,3}(?:,\\d{3})+|\\d+)(?:\\.\\d{1,2})?(?:\\s*USD)?$/i.test(rawAmount))\n          amount = Number(rawAmount.replace(/USD|\\$|,|\\s/gi, ''));\n        const out = {erp: cells[refIndex].replace(/\\s/g, ''),\n          description: value('description'), date: value('date'),\n          requester: value('requester'), status: value('status'),\n          budget: value('budget'), amount, project: value('project')};\n        if (!out.description || !out.status) { result.invalidRows++; return; }\n        const old = seen.get(out.erp);\n        if (old && JSON.stringify(old) !== JSON.stringify(out)) {\n          result.conflicts++; return;\n        }\n        if (old) return;\n        if (result.rows.length >= 1000) { result.limitReached = true; return; }\n        seen.set(out.erp, out); result.rows.push(out);\n      }));\n      result.tables += tables.length;\n      Array.from(doc.querySelectorAll('iframe,frame')).filter(visible).forEach(frame => {\n        result.frames++;\n        try {\n          const child = frame.contentDocument;\n          if (!child || !child.location || child.location.hostname !== allowed) result.inaccessibleFrames++;\n          else visit(child, depth + 1);\n        } catch (_) { result.inaccessibleFrames++; }\n      });\n    } catch (_) { result.inaccessibleFrames++; }\n  }\n  visit(document, 0);\n  return result;\n})()\n"
gulab_erp_sync_setup <- function(install=FALSE) {
  if(!requireNamespace("chromote",quietly=TRUE)&&install) {
    lib<-gulab_ocr_user_library(TRUE)
    utils::install.packages("chromote",lib=lib,repos="https://cloud.r-project.org",dependencies=NA,
      type=if(.Platform$OS.type=="windows")"binary"else getOption("pkgType"))
  }
  if(!requireNamespace("chromote",quietly=TRUE))stop("Enable ERP browser support first (chromote).")
  path<-tryCatch(chromote::find_chrome(),error=function(e)"")
  if(!length(path)||is.na(path)||!nzchar(path)||!file.exists(path)) {
    roots<-Sys.getenv(c("PROGRAMFILES","PROGRAMFILES(X86)","LOCALAPPDATA"),"");roots<-roots[nzchar(roots)]
    candidates<-unlist(lapply(roots,function(root)file.path(root,c("Google/Chrome/Application/chrome.exe","Microsoft/Edge/Application/msedge.exe"))))
    path<-candidates[file.exists(candidates)][1L]
  }
  if(!length(path)||is.na(path)||!file.exists(path))stop("Chrome/Edge was not found on the Shiny host. Set CHROMOTE_CHROME to its executable path.")
  path
}
gulab_erp_sync_open <- function() {
  path<-gulab_erp_sync_setup()
  old<-options(chromote.headless="new",chromote.launch.echo_cmd=FALSE);on.exit(options(old),add=TRUE)
  owner<-chromote::Chromote$new(browser=chromote::Chrome$new(path=path,args=unique(c(chromote::get_chrome_args(),"--remote-debugging-address=127.0.0.1"))))
  complete<-FALSE;on.exit(if(!complete)try(owner$close(),silent=TRUE),add=TRUE)
  owner$debug_messages(FALSE);tab<-owner$new_session(width=1360,height=900)
  tryCatch(tab$Page$navigate(url=gulab_erp_sync_url,timeout_=20),error=function(e)NULL)
  tab$view();complete<-TRUE
  list(owner=owner,tab=tab,attached=stats::setNames(list(tab),tab$get_target_id()))
}
gulab_erp_sync_read <- function(browser) {
  targets<-browser$owner$Target$getTargets()$targetInfos
  targets<-Filter(function(x)identical(x$type,"page")&&grepl("^https://@@erp_host_rx@@(?::443)?(?:/|$)",x$url,perl=TRUE),targets)
  if(!length(targets))stop("ERP page not found. Complete login/MFA and open My Requisitions on the Shiny host.")
  records<-list()
  for(target in targets) {
    id<-target$targetId
    browser$attached[[id]]<-gulab_erp_project_tab(browser,id)
    result<-browser$attached[[id]]$Runtime$evaluate(expression=gulab_erp_sync_extractor,returnByValue=TRUE,timeout_=20)
    if(!is.null(result$exceptionDetails)||is.null(result$result$value))stop("Could not read this ERP page. No previous preview will be saved.")
    x<-result$result$value
    if(!isTRUE(x$allowed))next
    if(x$inaccessibleFrames>0||x$invalidRows>0||x$conflicts>0||isTRUE(x$limitReached))
      stop("This page was only partly readable or contains conflicting rows. Open the ERP order list/details again and retry; nothing was saved.")
    candidates<-if(length(x$details))x$details else x$rows
    for(row in candidates) {
      row$kind<-if(nzchar(requisition_text(row$line)))"line"else"header"
      row$key<-paste(requisition_text(row$erp),if(row$kind=="line")requisition_text(row$line)else"header",sep="::")
      row$read_at<-format(Sys.time(),"%Y-%m-%d %H:%M:%S")
      if(!grepl("^[0-9]{5}/[0-9]{8,12}$",requisition_text(row$erp))||!nzchar(requisition_text(row$description)))stop("An ERP identifier or item name could not be read. Nothing was saved.")
      row$status<-requisition_normalize_status(requisition_text(row$status))
      if(!row$status%in%requisition_statuses)gulab_register_erp_status(row$status)
      if(is.null(row$amount)||!is.finite(as.numeric(row$amount))||as.numeric(row$amount)<0)stop("An ERP amount was not readable. Nothing was saved.")
      if(!nzchar(tryCatch(requisition_date(row$date),error=function(e)"")))stop("An ERP requisition date was not readable. Nothing was saved.")
      duplicate<-Filter(function(x)x$key==row$key,records)
      if(length(duplicate)) {
        before<-duplicate[[1L]];before$read_at<-NULL;after<-row;after$read_at<-NULL
        if(!identical(before,after))stop("Two ERP tabs show conflicting values for the same order/line. Close the older tab and read again.")
      }else records[[length(records)+1L]]<-row
    }
  }
  if(!length(records))stop("No visible ERP orders were found. Finish login and open My Requisitions, or open an order's details, then read again.")
  list(browser=browser,records=records)
}
gulab_erp_project_js <- r"------((async()=>{
const sleep=ms=>new Promise(r=>setTimeout(r,ms));
const $$=(s,r)=>Array.from((r||document).querySelectorAll(s));
const nb=String.fromCharCode(160);
const clean=t=>String(t||"").split(nb).join(" ").trim();
const txt=id=>{const e=document.getElementById(id);return e?clean(e.innerText):""};
const busy=()=>$$(".PTCPWAITDIV").some(e=>{const c=getComputedStyle(e);return c.display!=="none"&&c.visibility!=="hidden"});
const t0=Date.now(),over=()=>Date.now()-t0>45000,seen={};
const settle=async()=>{await sleep(500);for(let i=0;i<20&&busy();i++)await sleep(200);await sleep(300)};
const out={ok:location.hostname==="@@erp_host@@"&&location.protocol==="https:",bu:"",req:"",state:"",lines:[],clicks:0,partial:false};
if(!out.ok)return out;
const click=async el=>{const k=el.id||el.name||"?";seen[k]=(seen[k]||0)+1;if(seen[k]>2||over())return false;out.clicks++;el.click();await settle();return true};
for(let n=0;n<40&&out.clicks<150;n++){
  const a=$$('a[id^="PV_REQ_DTLS_WRK_COLLAPSE_SECT$"]').find(x=>{const i=x.querySelector("img");return i&&/expand/i.test((i.getAttribute("title")||"")+(i.getAttribute("alt")||""))});
  if(!a||!(await click(a)))break;
}
for(let n=0;n<40&&out.clicks<150;n++){
  const a=$$('a[id^="PV_REQ_SCH_WRK_GROUP_BOX_1$"]').find(x=>x.getAttribute("aria-expanded")==="false");
  if(!a||!(await click(a)))break;
}
for(let n=0;n<40&&out.clicks<150;n++){
  const a=$$('a[id^="ICTAB_"]').find(x=>x.getAttribute("aria-label")==="More Details"&&x.getAttribute("aria-selected")==="false");
  if(!a||!(await click(a)))break;
}
const hasP=()=>$$('span[id^="PROJECT_ID$"]').some(e=>/^[0-9]{7}$/.test(clean(e.innerText)));
if(!hasP()){const h=$$('a[id^="ICTAB_HIDE_"]').find(x=>{const i=x.querySelector("img");return i&&/show all columns/i.test((i.getAttribute("alt")||"")+(i.getAttribute("title")||""))});if(h)await click(h);}
out.inactive=/tab is inactive/i.test(document.body.innerText||"");out.tabs=$$('a[id^="ICTAB_"]').map(x=>clean(x.innerText)+(x.getAttribute("aria-selected")==="true"?"*":"")).join("|");
out.bu=txt("BUSINESS_UNIT");out.req=txt("REQ_ID");out.state=txt("PSXLATITEM_XLATLONGNAME");
$$('div[id*="divPV_REQ_DTLS_WRK_GROUP_BOX$"]').forEach(g=>{
  const ln=g.querySelector('span[id^="REQ_LINE_VW_LINE_NBR$"]');if(!ln)return;
  const rows=[];
  $$('span[id^="PROJECT_ID$"]',g).forEach(p=>{
    const v=clean(p.innerText);if(!/^[0-9]{7}$/.test(v))return;
    const tr=p.closest("tr");
    const f=pre=>{const e=tr&&tr.querySelector('span[id^="'+pre+'"]');return e?clean(e.innerText):""};
    rows.push({project:v,fund:f("FUND_CODE$"),department:f("DEPTID$"),pc_unit:f("BUSINESS_UNIT_PC$"),activity:f("ACTIVITY_ID$")});
  });
  if($$('select[id^="PV_REQ_DIST_VW$hpage$"]',g).some(s=>s.options.length>1))out.partial=true;
  out.lines.push({line:clean(ln.innerText),rows:rows});
});
return out;
})())------"
gulab_erp_sync_projects <- function(browser,records,limit=30L) {
  need<-Filter(function(r)!grepl("^[0-9]{7}$",requisition_text(r$project)),records)
  orders<-unique(vapply(need,function(r)requisition_text(r$erp),character(1)))
  orders<-orders[grepl("^[0-9]{5}/[0-9]{8,12}$",orders)]
  if(!length(orders))return(list(records=records,read=0L,found=0L,failed=character(),partial=character()))
  orders<-utils::head(orders,limit)
  targets<-Filter(function(x)identical(x$type,"page")&&grepl("^https://@@erp_host_rx@@(?::443)?(?:/|$)",x$url,perl=TRUE),browser$owner$Target$getTargets()$targetInfos)
  if(!length(targets))stop("ERP page not found. Open ERP and complete login/MFA first.")
  base<-sub("^(https://@@erp_host_rx@@/ps[cp]/[^/]+/EMPLOYEE/ERP/c/).*$","\\1",targets[[1L]]$url)
  if(!grepl("^https://@@erp_host_rx@@/ps[cp]/[^/]+/EMPLOYEE/ERP/c/$",base))base<-"https://@@erp_host@@/psc/@@erp_site@@/EMPLOYEE/ERP/c/"
  session<-browser$owner$new_session(width=1360,height=900);on.exit({try(session$close(),silent=TRUE);try(browser$tab$Page$bringToFront(),silent=TRUE)},add=TRUE)
  failed<-character();partial<-character();found<-0L;read<-0L;why<-"";readok<-character();info<-list()
  pick<-function(rows){p<-unique(vapply(rows,function(z)as.character(z$project),character(1)));list(project=if(length(p)==1L)p else "",conflict=length(p)>1L,row=if(length(p)==1L&&length(rows)==1L)rows[[1L]]else NULL)}
  for(o in orders){
    try(shiny::incProgress(.7/length(orders),detail=o),silent=TRUE);why<-"no response"
    part<-strsplit(o,"/",fixed=TRUE)[[1L]]
    site<-sub("_[0-9]+$","",sub("^https://@@erp_host_rx@@/ps[cp]/([^/]+)/EMPLOYEE/ERP/c/$","\\1",base));mk<-function(node,code)paste0("https://@@erp_host@@/psc/",node,"/EMPLOYEE/ERP/c/PV_MAIN_MENU.PV_REQ_PO_DTLS.GBL?Page=PV_REQ_PO_DTLS&Action=U&BUSINESS_UNIT=",part[1L],"&REQ_ID=",part[2L],"&REQSTATUS=",code,"&FLUID=TRUE");sts<-vapply(Filter(function(r)requisition_text(r$erp)==o,records),function(r)requisition_text(r$status),character(1));codes<-utils::head(unique(c(stats::na.omit(unname(c(Approved="A",Pending="P",Open="O",Canceled="C",Denied="D")[sts])),"A","P","O")),3L);urls<-unique(c(mk(paste0(site,"_",sample(40:99,1L)),codes[1L]),mk(site,codes[1L]),mk(paste0(site,"_",sample(40:99,1L)),codes[2L]),mk(paste0(site,"_",sample(40:99,1L)),codes[3L])));x<-NULL;for(url in urls){x<-tryCatch({
      session$Page$navigate(url=url,timeout_=30);try(session$Page$bringToFront(),silent=TRUE)
      ready<-FALSE
      for(i in 1:40){Sys.sleep(.5);v<-tryCatch(session$Runtime$evaluate(expression="Boolean(document.readyState==='complete'&&document.getElementById('REQ_ID'))",returnByValue=TRUE,timeout_=10)$result$value,error=function(e)FALSE);if(isTRUE(v)){ready<-TRUE;break}}
      if(!ready)stop("page not ready")
      r<-session$Runtime$evaluate(expression=gulab_erp_project_js,awaitPromise=TRUE,returnByValue=TRUE,timeout_=180)
      if(!is.null(r$exceptionDetails)||is.null(r$result$value))stop("page not readable")
      r$result$value},error=function(e){why<<-conditionMessage(e);NULL});if(!is.null(x)&&isTRUE(x$ok)&&identical(as.character(x$req),part[2L]))break}
    if(is.null(x)||!isTRUE(x$ok)||!identical(as.character(x$req),part[2L])||!identical(as.character(x$bu),part[1L])){failed<-c(failed,paste0(o," [",if(!is.null(x)&&!isTRUE(x$ok))"not on ERP site" else if(!is.null(x))paste("page shows",x$bu,x$req) else why,"]"));next}
    read<-read+1L;readok<-c(readok,o);info[[o]]<-paste0(length(x$lines)," lines, ",x$clicks," clicks, tabs: ",x$tabs,if(isTRUE(x$inactive))" [PAGE SHOWS TAB INACTIVE]" else "");if(isTRUE(x$partial))partial<-c(partial,o)
    lines<-x$lines;allrows<-unlist(lapply(lines,function(l)l$rows),recursive=FALSE)
    for(key in names(records)){
      r<-records[[key]]
      if(requisition_text(r$erp)!=o||grepl("^[0-9]{7}$",requisition_text(r$project)))next
      rows<-if(identical(r$kind,"line")){m<-Filter(function(l)identical(as.character(l$line),requisition_text(r$line)),lines);if(length(m))m[[1L]]$rows else list()}else allrows
      pk<-pick(rows)
      if(pk$conflict){r$project_conflict<-TRUE}else if(nzchar(pk$project)){
        r$project<-pk$project;found<-found+1L
        if(!is.null(pk$row))for(f in c("fund","department","pc_unit","activity"))if(!nzchar(requisition_text(r[[f]]))&&nzchar(pk$row[[f]]))r[[f]]<-pk$row[[f]]
      }
      records[[key]]<-r
    }
  }
  nofound<-Filter(function(o)!any(vapply(records,function(r)requisition_text(r$erp)==o&&grepl("^[0-9]{7}$",requisition_text(r$project)),logical(1))),readok)
  list(records=records,read=read,found=found,failed=failed,partial=partial,nofound=nofound,info=info)
}
gulab_erp_sync_plan <- function(df,records,defaults,store) {
  df<-ensure_requisition_columns(df);entries<-list();preview<-list();working<-df
  for(source in records) {
    ix<-gulab_erp_sync_match(df,source);item<-list(source=source,key=source$key,fields=gulab_erp_sync_fields(source),index=ix,ready=FALSE,related=character())
    note<-"";record_id<-"";kind<-if(!length(ix))"New"else if(length(ix)==1L)"Existing"else"Ambiguous"
    missing_line_collision<-source$kind=="line"&&length(ix)==1L&&!nzchar(requisition_value(df[ix,,drop=FALSE],"ERP Line"))&&
      sum(vapply(records,function(x)x$erp==source$erp&&x$kind=="line",logical(1)))>1L
    if(missing_line_collision)kind<-"Ambiguous"
    if(kind=="Existing") {
      old<-df[ix,,drop=FALSE];record_id<-requisition_value(old,"Record ID");item$old<-old;item$id<-record_id;item$token<-requisition_row_token(old)
      # v1.4.10: a one-line requisition whose ERP total was changed (e.g. PO increased after a final quote) -> offer the new line total.
      if(source$kind=="header"&&is.finite(suppressWarnings(as.numeric(source$amount)))) {
        cur<-requisition_amounts(old)[1L];prev<-suppressWarnings(requisition_num(requisition_value(old,"ERP Requisition Total")))
        single<-!nzchar(requisition_value(old,"ERP Line"))  # header-level record (no ERP line tracked): the order total is this item's total
        if(single&&is.finite(cur)&&abs(as.numeric(source$amount)-cur)>.005)item$fields[["Total Price"]]<-as.character(as.numeric(source$amount))
      }
      item$changes<-names(item$fields)[!vapply(names(item$fields),function(n)requisition_import_same(n,requisition_value(old,n),item$fields[[n]]),logical(1))]
      item$ready<-TRUE
      note<-if(length(item$changes))paste(length(item$changes),"possible field changes")else"Already up to date"
      if(source$kind=="header"&&abs(as.numeric(source$amount)-requisition_amounts(old)[1L])>.005)if(!"Total Price"%in%names(item$fields))note<-paste(note,"· Header total differs from the recorded line total; line price is retained (multi-line requisition).")else note<-paste(note,"· ERP total changed; new Total Price offered.")
    } else if(kind=="Ambiguous")note<-"Several tracker lines match this ERP ID. Use the item details / reviewed import; no automatic update."
    else {
      result<-tryCatch(gulab_erp_sync_new(working,source,defaults,store),error=function(e)e)
      if(inherits(result,"error"))note<-conditionMessage(result)else {
        duplicates<-requisition_capture_duplicate(working,result)
        item$related<-duplicates$related
        if(length(duplicates$exact))note<-paste("Exact duplicate; skipped:",paste(duplicates$exact,collapse=", "))else {
          item$row<-result;item$ready<-TRUE
          note<-if(length(item$related))paste("Possible repeat purchase:",paste(item$related,collapse=", "))else"Ready to import"
          working<-rbind(working,result)
        }
      }
    }
    item$kind<-kind;item$note<-note;entries[[source$key]]<-item
    preview[[length(preview)+1L]]<-data.frame(`ERP Requisition`=source$erp,Line=requisition_text(source$line),Action=kind,`Record ID`=record_id,
      `Item Description`=source$description,Status=source$status,`ERP amount`=as.numeric(source$amount),Project=if(kind=="New"&&item$ready)funding_request_project(item$row)else requisition_text(source$project,if(kind=="Existing")funding_request_project(item$old)else defaults$project),
      Note=note,check.names=FALSE,stringsAsFactors=FALSE)
  }
  list(entries=entries,preview=if(length(preview))do.call(rbind,preview)else data.frame())
}
gulab_erp_diff<-new.env()

gulab_erp_review_default_fields <- c("Item Description","Status","ERP Business Unit","ERP Requisition ID","ERP Line","ERP Requisition Name","ERP Requisition Date","ERP Requester","ERP Budget Status","ERP Requisition Total","Total Price","Quantity","Unit of Measure (UOM)","Project","Expected Delivery","Lead Time Days","ERP Ship To","Supplier / Vendor","Supplier Item #","Manufacturer","Manufacturer Item #","Fund","Department","PC Business Unit","Activity","Purchase Order(s)","PO Date","PO Status","Supplier ID","Supplier Name","ERP Buyer")

gulab_erp_options_css <- r"---(.erp-simple-read-buttons>.erp-opts{flex:1 1 100%;width:100%;margin-top:4px}
.erp-opts>summary{cursor:pointer;font-weight:600;font-size:13px;color:var(--primary,#3157d5);padding:4px 0}
.erp-opts-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(210px,1fr));gap:10px;margin-top:8px}
.erp-opts-group{display:flex;flex-direction:column;align-items:stretch;gap:7px;background:#fff;border:1px solid var(--line,#e4e9f2);border-radius:10px;padding:10px 12px}
.erp-opts-group h6{margin:0;font-size:11px;letter-spacing:.05em;text-transform:uppercase;color:var(--muted,#667085)}
.erp-opts-group small{font-size:11.5px;line-height:1.4;color:var(--muted,#667085)}
.erp-opts-group .btn{width:100%}
.erp-opts-danger{border-color:#f0c4c4;background:#fffafa}
.erp-opts-danger h6{color:#b42318}
.erp-opts-danger .btn{border-color:#f0c4c4;color:#b42318}
.erp-opts-danger .btn:hover{background:#fdecec}
.erp-simple-connection{background:#eef3ff;border-left:3px solid #3157d5;border-radius:6px;padding:8px 12px!important;font-size:13px!important;color:#243b6b!important;margin:8px 0 12px!important}
.erp-report{background:#fff;border:1px solid #dfe6f1;border-radius:10px;padding:10px 12px;margin:0 0 12px;max-height:34vh;overflow:auto}
.erp-report-head{display:flex;align-items:baseline;gap:12px;flex-wrap:wrap;margin-bottom:6px}.erp-report-head small{color:#52627c;font-size:12px}.erp-report-head a{margin-left:auto;font-size:12px}
.erp-report table{width:100%;font-size:12px;border-collapse:collapse}.erp-report th{text-align:left;color:#667790;font-weight:600;padding:5px 8px;border-bottom:1px solid #e3e9f3}.erp-report td{padding:5px 8px;border-bottom:1px solid #f0f3f8;vertical-align:top;overflow-wrap:anywhere}
.erp-pill{padding:2px 8px;border-radius:10px;font-size:11px;font-weight:600;white-space:nowrap}.erp-pill.ok{background:#e7f7f0;color:#0c8669}.erp-pill.wait{background:#fff3da;color:#9f6f10}.erp-pill.bad{background:#fdecec;color:#b42318}
.erp-simple-read{display:block!important}
.erp-simple-read>div:first-child{display:flex;align-items:baseline;gap:10px;flex-wrap:wrap}
.erp-simple-read small{display:inline!important;margin-top:0!important}
.erp-simple-read-buttons{margin-top:8px;align-items:center}
.erp-simple-read-buttons>.btn{height:34px;padding:0 14px;font-size:13px;white-space:nowrap;display:inline-flex;align-items:center}
.erp-inline-scope{display:flex;align-items:center;gap:12px;margin-left:6px}
.erp-inline-scope .form-group,.erp-inline-scope .shiny-input-container{margin:0!important}
.erp-inline-scope .checkbox{margin:0!important;white-space:nowrap}.erp-inline-scope .checkbox label{font-size:13px;white-space:nowrap}.erp-inline-scope .shiny-input-container:has(.checkbox){width:auto!important;min-width:max-content}
.erp-inline-scope select,.erp-inline-scope .selectize-input{height:34px!important;min-height:34px!important;font-size:13px;padding-top:5px}
.erp-opts-row{display:flex;flex-wrap:wrap;gap:8px;margin-top:8px}
.erp-opts-row .btn{height:32px;padding:0 12px;font-size:12px}
.erp-opts .erp-danger{border-color:#f0c4c4!important;color:#b42318!important}
.erp-opts .erp-danger:hover{background:#fdecec!important}
)---"
gulab_erp_review_css <- "/* ERP review: show what will be added or replaced at the point of selection. */\n#shiny-modal:has(.erp-sync-simple) .modal-dialog{width:min(1450px,96vw);max-width:1450px}\n#shiny-modal:has(.erp-sync-simple) .modal-header{padding:16px 24px}\n#shiny-modal:has(.erp-sync-simple) .modal-body{padding:16px 24px;background:#f6f8fc}\n#shiny-modal:has(.erp-sync-simple) .modal-footer{padding:12px 24px;background:#fff;display:block}\n.erp-sync-simple.erp-sync-panel{max-height:72vh;overflow:auto;font-size:13px}\n.erp-sync-simple>.task-note{display:none!important}\n.erp-simple-read{display:flex;align-items:center;justify-content:space-between;gap:12px;padding:0 0 12px;border-bottom:1px solid #dce4f0;margin-bottom:10px}\n.erp-simple-read strong{font-size:15px}.erp-simple-read small{display:block;color:#73819a;margin-top:3px}\n.erp-simple-read-buttons{display:flex;align-items:center;gap:8px;flex-wrap:wrap}\n.erp-sync-simple .erp-simple-options{padding:0!important;margin:0!important;border:0!important;background:transparent!important;box-shadow:none!important}\n.erp-simple-options>summary{font-size:12px!important;font-weight:500!important;cursor:pointer}\n.erp-simple-options>div{padding:10px;margin:8px 0;background:white;border:1px solid #dfe6f1;border-radius:8px;display:flex;gap:8px;flex-wrap:wrap}\n.erp-simple-connection{font-size:12px;color:#6a7890;margin:6px 0 12px}\n.erp-simple-summary{display:flex;flex-wrap:wrap;gap:8px 20px;align-items:center;font-size:13px;margin:12px 0}.erp-simple-summary strong{color:#172c50}\n.erp-sync-simple .erp-simple-tools{display:flex;align-items:center;justify-content:space-between;gap:10px;padding:0 0 10px;background:transparent!important;position:static!important;box-shadow:none!important}\n.erp-simple-tools .btn{font-size:12px!important;padding:5px 12px!important}\n.erp-simple-tools small{color:#73819a}\n.erp-simple-transfer{display:grid;grid-template-columns:minmax(0,1fr) 82px minmax(0,1fr);gap:12px;align-items:stretch}\n.erp-simple-side{min-width:0;background:#fff;border:1px solid #dce4f1;border-radius:10px;padding:12px}\n.erp-simple-side.is-selected{border-color:#91a8f4;background:#fbfcff}\n.erp-simple-side-title{display:flex;justify-content:space-between;align-items:center;font-size:13px}\n.erp-simple-side-title>span{background:#edf2ff;color:#3157d5;border-radius:12px;padding:1px 8px}\n.erp-simple-side>p{font-size:11px;color:#758199;margin:4px 0 10px}\n.erp-simple-search{height:32px!important;font-size:12px!important;margin-bottom:8px}\n.erp-simple-list{min-height:200px;max-height:43vh;overflow:auto;padding:1px 3px}\n.erp-simple-order{padding:10px;margin:0 0 7px;border:1px solid #e3e9f3;border-left:3px solid #94a3b8;border-radius:7px;background:#fff;cursor:pointer;outline-offset:1px}\n.erp-simple-order.is-update{border-left-color:#3157d5}.erp-simple-order.is-new{border-left-color:#159477}.erp-simple-order.is-review{border-left-color:#e4a534}\n.erp-simple-order.is-picked{background:#eef3ff;border-color:#7c9aef}\n.erp-simple-order-heading{display:flex;align-items:center;gap:7px;min-width:0}.erp-simple-order-heading>strong{font-size:13px;font-weight:600;overflow-wrap:anywhere}\n.erp-simple-badge{display:inline-block;font-size:10px;font-weight:600;padding:2px 6px;border-radius:4px;white-space:nowrap;color:#607089;background:#f0f3f7;flex-shrink:0}\n.erp-simple-badge.is-update{color:#3157d5;background:#edf1ff}.erp-simple-badge.is-new{color:#0c8669;background:#e7f7f0}.erp-simple-badge.is-review{color:#9f6f10;background:#fff3da}\n.erp-simple-reference{font-size:11px;color:#8490a5;margin:4px 0 6px;overflow-wrap:anywhere}\n.erp-simple-change{display:flex;align-items:baseline;flex-wrap:wrap;gap:4px 6px;margin-top:4px;font-size:12px;line-height:1.5}\n.erp-simple-change>b{font-weight:500;color:#53647c}.erp-simple-change .old{color:#8b95a6}.erp-simple-change .arrow{color:#8998b5}.erp-simple-change>strong{font-weight:600;color:#274fb6;overflow-wrap:anywhere}\n.erp-simple-note,.erp-simple-price-note{font-size:11px;color:#76849b;line-height:1.5}.erp-simple-price-note{margin-top:4px}\n.erp-simple-new-values{font-size:12px;font-weight:500;color:#27634f;margin:4px 0}\n.erp-simple-warning{font-size:11px;color:#946b1c;background:#fff8e9;border-radius:4px;padding:6px 7px;margin-top:7px;line-height:1.5}.erp-simple-warning button{font:inherit;color:#3157d5;border:0;background:transparent;text-decoration:underline;padding:0;cursor:pointer}\n.erp-sync-simple .erp-simple-order details{background:transparent;border:0;border-radius:0;box-shadow:none;padding:0;margin:7px 0 0}\n.erp-simple-order details>summary{font-size:11px!important;font-weight:500!important;color:#3157d5!important;cursor:pointer}\n.erp-simple-order table{width:100%;font-size:10px;margin-top:7px;table-layout:fixed}.erp-simple-order th,.erp-simple-order td{text-align:left;vertical-align:top;padding:5px 6px;border-bottom:1px solid #edf1f6;overflow-wrap:anywhere}.erp-simple-order th{font-weight:600;color:#667790}.erp-simple-order td:last-child{color:#244da9}\n.erp-simple-moves{display:flex;flex-direction:column;justify-content:center;gap:10px}\n.erp-simple-moves button{font-size:11px;border:1px solid #d9e3f4;border-radius:7px;padding:8px 4px;background:#fff;color:#3157d5;cursor:pointer}\n.erp-simple-empty{text-align:center;color:#8c97a9;font-size:12px;padding:32px 5px}\n.erp-simple-model{display:none!important}\n.erp-sync-simple .erp-simple-new,.erp-sync-simple .erp-simple-advanced{margin:12px 0;padding:9px 12px;background:#fff;border:1px solid #dfe6f1;border-radius:8px}\n.erp-simple-new>summary,.erp-simple-advanced>summary{font-size:12px!important;font-weight:600!important;cursor:pointer}\n.erp-simple-new .record-form-grid{gap:8px 14px;margin-top:10px}.erp-simple-new .shiny-input-container{width:100%!important;margin-bottom:8px}.erp-simple-new .control-label{font-size:11px!important}.erp-simple-new .form-control,.erp-simple-new .selectize-input{font-size:12px!important}\n.erp-simple-footer{display:flex;align-items:center;justify-content:space-between;gap:15px}.erp-simple-footer strong{font-size:13px;display:block}.erp-simple-footer small{color:#76849b;font-size:11px}.erp-simple-footer>div:last-child{display:flex;gap:8px}.erp-simple-footer .btn{font-size:12px;padding:8px 16px}\n@media(max-width:820px){.erp-simple-transfer{grid-template-columns:1fr}.erp-simple-moves{flex-direction:row}.erp-simple-list{max-height:33vh}.erp-simple-read{display:block}.erp-simple-read-buttons{margin-top:10px}.erp-simple-footer{align-items:flex-start}.erp-simple-tools{flex-wrap:wrap}.erp-simple-order-heading{align-items:flex-start}}\n\n/* v1.4.33 keep the Import / Update button always visible: the dialog fits the window, only its middle scrolls */\n#shiny-modal:has(.erp-sync-simple) .modal-dialog{margin:2vh auto;max-height:96vh}\n#shiny-modal:has(.erp-sync-simple) .modal-content{max-height:96vh;display:flex;flex-direction:column}\n#shiny-modal:has(.erp-sync-simple) .modal-body{flex:1 1 auto;min-height:0;overflow:auto}\n#shiny-modal:has(.erp-sync-simple) .modal-footer{flex:0 0 auto;border-top:1px solid #dce4f0;box-shadow:0 -6px 14px rgba(16,24,40,.06)}\n#shiny-modal:has(.erp-sync-simple) .erp-sync-simple.erp-sync-panel{max-height:none;overflow:visible}\n#shiny-modal:has(.erp-sync-simple) .erp-simple-list{max-height:calc(96vh - 400px);min-height:160px}\n#shiny-modal:has(.erp-sync-simple) .erp-simple-footer{display:flex;align-items:center;justify-content:space-between;gap:16px}\n#shiny-modal:has(.erp-sync-simple) .erp-simple-footer .btn-primary{min-width:150px;height:40px;font-weight:600}"
requisition_erp_sync_server <- function(input,output,session,store,df_all) {
  ns<-session$ns;browser<-NULL;browser_actor<-"";batch<-list();busy<-FALSE
  draft<-shiny::reactiveVal(NULL);connection<-shiny::reactiveVal("Press Auto Sync ERP. If it cannot connect, open Manual / Fallback.")
  close<-function(){if(!is.null(browser))try(browser$owner$close(),silent=TRUE);browser<<-NULL;browser_actor<<-"";batch<<-list();draft(NULL)}
  session$onSessionEnded(close)
  authorized<-function(){if(!policy_allows(store, "purchase.view")||!requisition_is_admin(store))stop("Manage Requisitions permission is required.");if(nzchar(browser_actor)&&browser_actor!=requisition_actor(store)){close();stop("The tracker account changed. Reopen ERP for this account.")};TRUE}
  shiny::observe({store$access_profile();if(!requisition_is_admin(store))close()})
  output$erp_sync_button<-shiny::renderUI({if(requisition_is_admin(store))shiny::actionButton(ns("erp_sync_open"),"Sync from ERP",class="btn-primary-soft")})
  output$erp_sync_connection<-shiny::renderUI(shiny::div(class="erp-simple-connection",connection()))
  show<-function() {
    shiny::showModal(shiny::modalDialog(title="Sync with ERP",size="l",easyClose=FALSE,
      shiny::tags$style(shiny::HTML(gulab_erp_review_css)),shiny::tags$style(shiny::HTML(gulab_erp_options_css)),
      shiny::div(class="erp-sync-panel erp-sync-simple",
        shiny::div(class="erp-simple-read",
          shiny::tags$style(shiny::HTML(".erp-toolbar{display:flex;flex-wrap:wrap;align-items:center;gap:6px 8px}.erp-toolbar .btn{white-space:nowrap}.erp-toolbar .erp-sec{display:flex;flex-wrap:wrap;align-items:center;gap:6px;margin-left:auto;padding-left:10px;border-left:1px solid #dfe5f0}.erp-toolbar .erp-sec .btn{font-size:12px;padding:4px 9px}.erp-toolbar .erp-inline-scope{display:flex;align-items:center;gap:10px;margin:0}.erp-toolbar .erp-inline-scope .form-group,.erp-toolbar .erp-inline-scope .checkbox{margin:0}.erp-toolbar .erp-inline-scope label{margin:0;white-space:nowrap}.erp-sec .form-group.shiny-input-container{margin:0;width:auto}.erp-sec .checkbox{margin:0}.erp-sec .checkbox label{font-size:12px;white-space:nowrap;color:#42506b}")),
          shiny::div(class="erp-mainbar",
            if(policy_allows(store,"erp.remote_trigger"))shiny::actionButton(ns("erp_queue_go"),"\u26A1 Auto Sync ERP",class="btn-primary erp-auto",title="Asks the host PC to read ERP for you (no need to log in here). It signs in with credentials stored on the host; nothing secret is sent from here.")
            else shiny::actionButton(ns("erp_auto_local"),"\u26A1 Auto Sync ERP",class="btn-primary erp-auto",title="Opens ERP (sign in / MFA once), then reads orders, project numbers and PO numbers and lists what can be updated."),
            shiny::div(class="erp-mainbar-r",shiny::uiOutput(ns("erp_cred_btn"),inline=TRUE),
              shiny::tags$button(type="button",class="btn btn-light erp-fb-toggle","aria-expanded"="false",onclick="var p=document.querySelector('.erp-fallback');var o=p.classList.toggle('is-open');this.setAttribute('aria-expanded',o);this.querySelector('.erp-fb-caret').textContent=o?'\u25B4':'\u25BE';","Manual / Fallback ",shiny::span(class="erp-fb-caret","\u25BE")))),
          shiny::div(class="erp-fallback",
            shiny::div(class="erp-fb-note","Use these only if Auto Sync cannot connect (login / MFA problems, no host, or a PDF / pasted list)."),
            shiny::div(class="erp-fb-row",
              shiny::actionButton(ns("erp_sync_start"),"Open ERP",class="btn-light",title="Open the ERP browser (sign in / MFA), or bring it to the front if it is already open"),
              shiny::actionButton(ns("erp_sync_read"),"Read ERP updates",class="btn-light",title="Reads orders, project numbers and PO numbers, then lists what can be updated. Blank PO numbers are saved automatically when Auto-save PO numbers is on; everything else is saved only when you press Update."),
              shiny::actionButton(ns("erp_sync_manual"),"Paste / PDF",class="btn-light",title="Use this when the ERP browser cannot be used"),
              shiny::actionButton(ns("erp_sync_viewer"),"ERP window",class="btn-light",title="Bring the ERP browser window to the front"),
              shiny::actionButton(ns("erp_sync_orders"),"Orders page",class="btn-light",title="Go to the ERP orders page after signing in"),
              shiny::actionButton(ns("erp_sync_reconnect"),"Reconnect",class="btn-light",title="Start a fresh ERP session and keep the pending preview"),
              if(!requireNamespace("chromote",quietly=TRUE))shiny::actionButton(ns("erp_sync_setup"),"Enable browser",class="btn-light"),
              shiny::actionButton(ns("erp_sync_clear"),"Clear",class="btn-light erp-danger",title="Removes the unsaved preview. Records already saved are not affected."),
              shiny::actionButton(ns("erp_sync_close"),"Disconnect",class="btn-light erp-danger",title="Disconnects the ERP browser. Records already saved are not affected."),
              shiny::span(title="When on, PO numbers that are still blank are saved straight after Read ERP updates. Existing PO numbers are never changed.",shiny::checkboxInput(ns("erp_sync_po_auto"),"Auto-save PO numbers",value=gulab_po_autosave_on(),width="auto"))))),
        shiny::tags$style(shiny::HTML(".erp-mainbar{display:flex;align-items:center;justify-content:space-between;gap:10px}.erp-mainbar .erp-auto{height:38px;padding:0 20px;font-weight:600}.erp-mainbar-r{display:flex;align-items:center;gap:8px}.erp-fb-toggle{height:34px}.erp-fallback{display:none;margin-top:10px;padding:10px 12px;border:1px solid #e2e8f0;border-radius:10px;background:#f8fafc}.erp-fallback.is-open{display:block}.erp-fb-note{font-size:12px;color:#64748b;margin-bottom:8px}.erp-fb-row{display:flex;flex-wrap:wrap;align-items:center;gap:8px}.erp-fb-row .btn{height:32px;padding:0 12px;font-size:12px}.erp-fb-row .checkbox{margin:0}.erp-fb-row .shiny-input-container{width:auto!important}")),
        shiny::uiOutput(ns("erp_sync_connection")),
        shiny::uiOutput(ns("erp_queue_status")),
        shiny::tags$style(shiny::HTML(".erp-readsum{margin:6px 0 2px}.erp-chips{display:flex;flex-wrap:wrap;gap:8px}.erp-chip{display:inline-flex;align-items:baseline;gap:6px;padding:6px 12px;border:1px solid #dfe5f0;border-radius:999px;background:#fff;font-size:13px}.erp-chip strong{font-size:15px}.erp-chip.ok strong{color:#0a7a45}.erp-chip.warn{background:#fff7e6;border-color:#f0d7a3}.erp-chip.warn strong{color:#a15c00}.erp-readsum-note{display:block;margin-top:6px;color:#667085}.erp-readsum-list summary{cursor:pointer;font-size:12px;color:#3157d5;margin-top:4px}.erp-readsum-list p{font-size:12px;color:#667085;margin:4px 0 0}")),
        shiny::uiOutput(ns("erp_sync_readsum")),
        shiny::uiOutput(ns("erp_sync_review")),
        shiny::tags$script(shiny::HTML(gulab_erp_xfer_js))),
      footer=shiny::uiOutput(ns("erp_sync_footer"))))
  }
  error<-function(e){connection(conditionMessage(e));shiny::showNotification(conditionMessage(e),type="error",duration=10)}
  shiny::observeEvent(input$capture_open,{if(requisition_is_admin(store))tryCatch({authorized();show()},error=error)})
  shiny::observeEvent(input$erp_sync_setup,{tryCatch({authorized();shiny::withProgress(message="Enabling ERP browser support",value=.3,gulab_erp_sync_setup(TRUE));connection("Browser support is ready. Open ERP and log in.");show()},error=error)})
  start_erp<-function(force=FALSE){
    if(busy)return();busy<<-TRUE;on.exit(busy<<-FALSE,add=TRUE)
    tryCatch({authorized()
      if(!force&&!is.null(browser)&&identical(browser$connection_version,'1.4.0')&&!isTRUE(attr(browser$owner,'gulab_erp_needs_reconnect'))&&tryCatch(isTRUE(browser$owner$is_active()),error=function(e)FALSE)){gulab_erp_browser_show(browser);return()}
      if(!is.null(browser))try(browser$owner$close(),silent=TRUE)
      browser<<-NULL;browser<<-gulab_erp_sync_open();browser_actor<<-requisition_actor(store)
      attr(browser$owner,'gulab_erp_login_pending')<-TRUE;attr(browser$owner,'gulab_erp_login_started')<-gulab_erp_project_clock();attr(browser$owner,'gulab_erp_auto_read')<-TRUE
      connection('ERP sign-in window opened. Sign in there (and MFA if asked); the window then hides itself and the orders are read automatically.')
    },error=error)
  }
  shiny::observeEvent(input$erp_sync_start,start_erp())
  shiny::observeEvent(input$erp_auto_local,{connection("Connecting \u2192 Reading ERP \u2192 Comparing. Sign in / MFA in the ERP window if asked.");do_read()})
  shiny::observeEvent(input$erp_sync_reconnect,start_erp(TRUE))
  shiny::observe({
    shiny::invalidateLater(1500,session)
    if(is.null(browser)||busy||!isTRUE(attr(browser$owner,'gulab_erp_login_pending')))return()
    elapsed<-gulab_erp_project_clock()-attr(browser$owner,'gulab_erp_login_started')
    if(elapsed>15&&elapsed<=300&&!isTRUE(attr(browser$owner,'gulab_erp_hint15'))){attr(browser$owner,'gulab_erp_hint15')<-TRUE;connection('Still waiting for sign-in / MFA. Finish it in the ERP window, or open Manual / Fallback to switch to manual mode.')}
    if(elapsed>300){attr(browser$owner,'gulab_erp_login_pending')<-FALSE;connection('ERP login is still pending. Finish login, then press Open orders page.');return()}
    tryCatch({authorized();r<-gulab_erp_login_check(browser)
      if(isTRUE(r$ready)){
        if(isTRUE(attr(browser$owner,'gulab_erp_auto_read'))){
          attr(browser$owner,'gulab_erp_auto_read')<-FALSE;attr(browser$owner,'gulab_erp_login_pending')<-FALSE
          tryCatch({w<-browser$owner$Browser$getWindowForTarget(targetId=browser$tab$get_target_id());browser$owner$Browser$setWindowBounds(windowId=w$windowId,bounds=list(windowState='minimized'))},error=function(e)NULL)  # hide the sign-in window
          connection('Signed in. Reading ERP orders...');auto_go(as.numeric(Sys.time()))
        }else connection('ERP orders page ready. Press Read ERP updates.')
      }
    },error=function(e)NULL)
  })
  shiny::observeEvent(input$erp_sync_orders,{
    tryCatch({authorized();if(is.null(browser))stop('Open ERP first.');r<-gulab_erp_login_check(browser,force=TRUE)
      gulab_erp_browser_show(browser)
      if(isTRUE(r$waiting)&&!isTRUE(r$routed))connection('Complete ERP login/MFA first; the order page will open after sign-in.')
    },error=error)
  })
  shiny::observeEvent(input$erp_sync_viewer,{tryCatch({authorized();if(is.null(browser))stop("Open ERP first.");gulab_erp_browser_show(browser)},error=error)})
  shiny::observeEvent(input$erp_sync_po_auto,{if(requisition_is_admin(store))tryCatch(gulab_po_autosave_set(isTRUE(input$erp_sync_po_auto)),error=function(e)NULL)},ignoreInit=TRUE)  # gulab_po_autosave
  do_read<-function(){
    if(!busy&&(is.null(browser)||!tryCatch(isTRUE(browser$owner$is_active()),error=function(e)FALSE))){start_erp(TRUE);return()}  # v1.4.13: no ERP window yet -> open it; the read starts by itself after sign-in
    if(busy)return();busy<<-TRUE;on.exit(busy<<-FALSE,add=TRUE)
    tryCatch({authorized();if(is.null(browser))stop('Open ERP and log in first.')
      assert_module_current(store,'Requisitions');base<-shiny::isolate(df_all())
      scope<-'all'  # gulab_erp_flow6: always every order ERP lists
      result<-shiny::withProgress(message='Reading ERP orders',value=0,{
        gulab_erp_sync_read(browser,df=base,scope=scope,recheck=isTRUE(input$erp_sync_recheck),progress=function(v,d)shiny::setProgress(value=v,detail=d))
      })
      browser<<-result$browser;batch<<-gulab_erp_sync_merge(batch,result$records);funding_get_projects(store,fresh=TRUE)
      draft(list(base=base,records=batch,token=paste0('b',as.integer(Sys.time()),sample.int(999999L,1L))))
      note<-if(nzchar(requisition_text(result$project_result$error)))paste('Project lookup:',result$project_result$error)else gulab_erp_projects_note(result$project_result)
      # gulab_erp_flow2: remaining project numbers and PO numbers are read in the same run
      has_proj<-function(r)grepl('^[0-9]{7}$',requisition_text(r$project))
      missing_proj<-function()sum(!vapply(batch,has_proj,logical(1))&!vapply(batch,function(r)isTRUE(r$project_conflict),logical(1)))
      for(round in 1:6){
        todo<-missing_proj();if(!todo)break
        r2<-tryCatch(shiny::withProgress(message=paste0('Reading remaining project numbers (',todo,' left)'),value=0,
          gulab_erp_sync_projects(browser,gulab_erp_flow_projects(batch,base,FALSE),progress=function(v,d)shiny::setProgress(value=v,detail=d))),error=function(e)NULL)
        if(is.null(r2))break
        browser<<-r2$browser;batch<<-r2$records;if(missing_proj()>=todo)break
      }
      cnt<-new.env();cnt$need<-0L;cnt$found<-0L;cnt$bad<-0L;cnt$auto<-0L
      po_note<-tryCatch({
        # gulab_erp_flow3 gulab_erp_flow4: the tracker decides what needs a PO number (past the PO stage, none recorded), not the ERP order list
        stage<-c('PO(s) Created','PO(s) Dispatched','Partially Dispatched','Partially Received','Received','PO(s) Partially Completed','PO(s) Completed')
        tr<-ensure_requisition_columns(base)
        cl<-function(v){v<-trimws(as.character(v));v[is.na(v)]<-'';v}  # gulab_erp_flow5: empty cells are NA
        tbu<-cl(tr[['ERP Business Unit']]);tid<-cl(tr[['ERP Requisition ID']])
        bk<-paste(tbu,tid,sep='/');tst<-cl(tr[['Status']]);tpo<-cl(tr[['Purchase Order(s)']])
        keyof<-vapply(batch,function(r){x<-requisition_capture_reference(r$erp);paste(x$unit,x$id,sep='/')},character(1))
        erp_late<-keyof[vapply(batch,function(r)requisition_text(r$status)%in%stage,logical(1))]
        late<-nzchar(tbu)&nzchar(tid)&!nzchar(tpo)&tst!='Canceled'&(tst%in%stage|bk%in%erp_late)
        need<-unique(bk[late])
        try({dd<-file.path(getwd(),'logs');dir.create(dd,showWarnings=FALSE,recursive=TRUE);cat(format(Sys.time(),'%Y-%m-%d %H:%M:%S'),'| PO candidates (no PO recorded):',if(length(need))paste(need,collapse=', ')else'none','| ERP list had',length(batch),'orders\n',file=file.path(dd,'po_read_debug.txt'),append=TRUE)},silent=TRUE)
        cnt$need<-length(need)
        if(!length(need))'PO: no requisition is missing a PO number.' else {
          pdf<-data.frame(`ERP Business Unit`=sub('/.*','',need),`ERP Requisition ID`=sub('^[^/]*/','',need),Status='PO(s) Created',`Item Description`=need,check.names=FALSE,stringsAsFactors=FALSE)
          res<-shiny::withProgress(message=paste0('Reading ERP purchase orders (',length(need),')'),value=0,gulab_erp_read_pos(browser,pdf,progress=function(v,d)shiny::setProgress(value=v,detail=d)))
          auto_ids<-character()  # gulab_po_autosave: fill blank PO numbers right away
          if((if(is.null(input$erp_sync_po_auto))gulab_po_autosave_on() else isTRUE(input$erp_sync_po_auto))&&length(res$found)){
            ap<-gulab_erp_apply_pos(base,res$found,requisition_actor(store),only_blank=TRUE)
            if(length(ap$changed)){
              funding_save_requisitions(store,ap$df)
              for(id in ap$changed)safe_append_audit_log(store,'ERP PO auto-fill','Requisitions',id,field='Purchase Order(s)',old_value='',new_value=requisition_value(ap$df[which(as.character(ap$df[['Record ID']])==id),,drop=FALSE],'Purchase Order(s)'),details='Saved automatically (PO was blank)')
              auto_ids<-ap$changed;cnt$auto<-length(auto_ids);base<-shiny::isolate(df_all())
            }
          }
          b2<-batch
          for(k in names(res$found)){
            j<-which(keyof==k)
            if(length(j))for(i in j)b2[[i]]$po<-res$found[[k]]
            else for(i in which(bk==k&!nzchar(tpo)&!as.character(tr[['Record ID']])%in%auto_ids)){id<-as.character(tr[['Record ID']][i]);b2[[paste0('po:',id)]]<-list(erp=k,key=paste0('po:',id),kind='po',status=tst[i],description=as.character(tr[['Item Description']][i]),amount=0,line='',record_id=id,po=res$found[[k]])}
          }
          batch<<-b2;cnt$found<-length(res$found);cnt$bad<-if(nrow(res$rows))sum(res$rows$result=='Could not read the page')else 0L
          paste0('PO: ',length(need),' requisition(s) were missing a PO number; ',length(res$found),' now have one in ERP',if(nrow(res$rows)&&any(res$rows$result=='Could not read the page'))' (some pages could not be read)'else'','.')
        }
      },error=function(e)paste('PO numbers not read:',conditionMessage(e)))
      assert_module_current(store,'Requisitions')
      draft(list(base=base,records=batch,token=paste0('b',as.integer(Sys.time()),sample.int(999999L,1L))))
      orders_b<-Filter(function(r)!identical(r$kind,'po'),batch)
      read_sum(list(orders=length(result$records),proj_ok=sum(vapply(orders_b,has_proj,logical(1))),po_need=cnt$need,po_found=cnt$found,po_bad=cnt$bad,po_auto=cnt$auto%||%0L,keys=vapply(result$records,function(r)as.character(r$erp),'')))
      {msg<-if((cnt$auto%||%0L)>0)paste0(cnt$auto,' PO number(s) saved automatically. Review the rest below, then press Update.') else 'Read finished. Review the list below, then press Update.';connection(msg);shiny::showNotification(msg,type='message',duration=8)}
    },error=error)
  }
  shiny::observeEvent(input$erp_sync_read,do_read())
  # v1.5.0 remote queue (R/erp_queue.R): this session only writes / reads the job file; the host process runs the unchanged ERP reader.
  q_job<-shiny::reactiveVal(NULL);q_loaded<-shiny::reactiveVal("")
  shiny::observeEvent(input$erp_queue_go,{tryCatch({authorized();id<-erp_queue_enqueue(store,requisition_actor(store));q_job(id);q_loaded("");connection("Queued. The host PC will read ERP; you can keep working.")},error=error)})
  shiny::observe({
    id<-q_job();if(is.null(id))return()
    j<-erp_queue_job(id);if(is.null(j)||j$status%in%c("DONE","ERROR")){if(!is.null(j)&&identical(j$status,"DONE")&&!identical(q_loaded(),id)){
      q_loaded(id);res<-erp_queue_load_result(id)
      if(is.null(res))connection("The host finished, but the result file is missing. Run the sync again.") else tryCatch({
        base<-shiny::isolate(df_all());batch<<-res$records;funding_get_projects(store,fresh=TRUE)
        draft(list(base=base,records=batch,token=paste0('b',as.integer(Sys.time()),sample.int(999999L,1L))))
        connection("Host finished reading ERP. Review the list below, then press Update.");show()
      },error=error)};return()}
    shiny::invalidateLater(2000,session)
  })
  output$erp_queue_status<-shiny::renderUI({
    id<-q_job();if(is.null(id))return(NULL);j<-shiny::invalidateLater(2000,session);j<-erp_queue_job(id);if(is.null(j))return(NULL)
    steps<-c(PENDING="Connecting host",RUNNING="Reading ERP",DONE="Comparing",ERROR="Failed");cur<-match(j$status,names(steps));cur<-if(j$status=="ERROR")2L else cur
    shiny::div(class=paste("erp-queue",if(j$status=="ERROR")"is-error"),shiny::div(class="erp-queue-steps",lapply(seq_along(steps[1:3]),function(i)shiny::span(class=paste("erp-queue-step",if(i<cur)"is-done",if(i==cur)"is-now"),steps[[i]]))),
      shiny::div(class="erp-queue-note",erp_queue_label(j),if(j$status=="RUNNING")paste0(" (",round(100*as.numeric(j$progress)),"%)"),
        if(identical(j$status,"RUNNING")&&grepl("log ?in|sign|mfa|auth",j$detail,ignore.case=TRUE)&&isTRUE(tryCatch(as.numeric(difftime(Sys.time(),as.POSIXct(j$started_at,format="%Y-%m-%dT%H:%M:%S%z"),units="secs"))>15,error=function(e)FALSE)))shiny::span(class="erp-stuck-hint"," Waiting for sign-in / MFA on the host. If it takes long, use Manual / Fallback."),
        if(j$status=="ERROR"&&grepl("No ERP credentials",j$error,fixed=TRUE)&&policy_allows(store,"erp.credentials"))shiny::tagList(" ",shiny::actionLink(ns("erp_cred_open_link"),"Set credentials now \u2192"))))
  })
  # v1.5.2 web setup of the host's ERP credentials (R/erp_cred_command.R). Super_Admin only, checked again on the server for every action.
  cred_rev<-shiny::reactiveVal(0L);cred_cmd<-shiny::reactiveVal(NULL);cred_t0<-NULL
  cred_local<-function(){if(identical(Sys.getenv("GULAB_ERP_CRED_FORCE_QUEUE"),"1"))return(FALSE);a<-session$request$REMOTE_ADDR;is.character(a)&&length(a)==1L&&a%in%c("127.0.0.1","::1")&&is.null(session$request$HTTP_X_FORWARDED_FOR)}
  output$erp_cred_btn<-shiny::renderUI({
    if(!policy_allows(store,"erp.credentials"))return(NULL);cred_rev();st<-erp_cred_status()
    shiny::actionButton(ns("erp_cred_open"),shiny::tagList("\U0001F510 Credentials ",shiny::span(class=paste("erp-cred-dot",if(st$set)"is-set"else"is-missing"),title=if(st$set)"Credentials set"else"Set credentials",style=paste0("display:inline-block;width:8px;height:8px;border-radius:50%;margin-left:4px;background:",if(st$set)"#1a9f5b"else"#e6a100"))),class="btn-light",title=if(st$set)"Credentials set"else"Set credentials",style="margin-right:6px")
  })
  cred_dialog<-function(note=NULL,busy_now=FALSE){
    st<-erp_cred_status()
    shiny::showModal(shiny::modalDialog(title="ERP credentials",size="s",easyClose=FALSE,
      shiny::tags$style(shiny::HTML("#shiny-modal .modal-dialog{max-width:380px;margin-left:auto;margin-right:auto}.erp-cred-box .form-group{margin-bottom:12px}.erp-cred-st{font-size:12.5px;color:#667085;margin-bottom:12px}.erp-cred-err{font-size:12.5px;color:#b42318;margin-bottom:10px}")),
      shiny::div(class="erp-cred-box",
        shiny::div(class="erp-cred-compliance",style="font-size:12px;color:#98a2b3;margin-bottom:8px","Only store credentials you are authorized to use on this workstation."),
        shiny::div(class="erp-cred-st",if(st$set)paste0("Credentials set",if(nzchar(st$updated))paste0(" \u00b7 updated ",st$updated)else""," (",st$where,")")else"No credentials are stored on the host yet."),
        if(!is.null(note))shiny::div(class="erp-cred-err",note),
        shiny::textInput(ns("erp_cred_user"),"ERP Username",value="",width="100%"),
        shiny::passwordInput(ns("erp_cred_pass"),"ERP Password",value="",width="100%"),
        shiny::tags$small(style="color:#98a2b3","The password is encrypted on the host. It is never shown again."),
        shiny::div(class="erp-cred-tip",style="margin-top:10px;padding:8px 10px;border-radius:8px;background:#F1F5F9;color:#475569;font-size:12px","\U0001F512 Tip: enter the credentials for the first time on the host PC itself (open http://localhost). Afterwards, remote users only click Sync via host; no password is sent again. For encrypted remote access see tools/HTTPS_LAN.md.")),
      footer=shiny::tagList(shiny::actionButton(ns("erp_cred_cancel"),"Cancel",class="btn-light"),if(busy_now)shiny::actionButton(ns("erp_cred_save"),"Sending to host...",class="btn-primary",disabled="disabled")else shiny::actionButton(ns("erp_cred_save"),"Save to Host Vault",class="btn-primary"))))
  }
  shiny::observeEvent(list(input$erp_cred_open,input$erp_cred_open_link),{if(!(isTRUE(input$erp_cred_open>0)||isTRUE(input$erp_cred_open_link>0)))return();if(policy_allows(store,"erp.credentials"))cred_dialog()else shiny::showNotification("Only Super_Admin can set the ERP credentials.",type="error")},ignoreInit=TRUE)
  shiny::observeEvent(input$erp_cred_cancel,{cred_cmd(NULL);show()})
  shiny::observeEvent(input$erp_cred_save,{
    tryCatch({
      policy_require(store,"erp.credentials","Only Super_Admin can set the ERP credentials.")
      u<-trimws(input$erp_cred_user%||%"");p<-input$erp_cred_pass%||%""
      if(!nzchar(u)||!nzchar(p))stop("Enter both the ERP username and the password.",call.=FALSE)
      if(cred_local()){erp_cred_save(u,p);shiny::updateTextInput(session,"erp_cred_pass",value="");p<-NULL;cred_rev(cred_rev()+1L);show();shiny::showNotification("Saved to host vault",type="message",duration=6)}
      else{id<-erp_cmd_submit(store,requisition_actor(store),u,p);p<-NULL;shiny::updateTextInput(session,"erp_cred_pass",value="");cred_t0<<-Sys.time();cred_cmd(id);cred_dialog(busy_now=TRUE)}
    },error=function(e)cred_dialog(note=conditionMessage(e)))
  })
  shiny::observe({
    id<-cred_cmd();if(is.null(id))return();shiny::invalidateLater(1000,session)
    s<-erp_cmd_status(id)
    if(!is.null(s)){erp_cmd_ack(id);cred_cmd(NULL)
      if(identical(s$status,"DONE")){cred_rev(cred_rev()+1L);show();shiny::showNotification("Saved to host vault",type="message",duration=6)}
      else cred_dialog(note=paste0("The host could not save: ",s$message))
    }else if(as.numeric(difftime(Sys.time(),cred_t0,units="secs"))>30){erp_cmd_cancel(id);cred_cmd(NULL);cred_dialog(note="The host did not answer within 30 s. Is GuLab running on the host PC? Nothing was saved.")}
  })
  auto_go<-shiny::reactiveVal(NULL)
  shiny::observeEvent(auto_go(),do_read(),ignoreNULL=TRUE)
  shiny::observeEvent(input$erp_sync_projects,{
    if(busy)return();busy<<-TRUE;on.exit(busy<<-FALSE,add=TRUE)
    tryCatch({authorized();if(is.null(browser))stop('Open ERP and log in first.');if(!length(batch))stop('Read ERP orders first.')
      base<-shiny::isolate(df_all());records<-gulab_erp_flow_projects(batch,base,isTRUE(input$erp_sync_recheck))
      result<-shiny::withProgress(message='Reading ERP accounting',value=0,{
        gulab_erp_sync_projects(browser,records,progress=function(v,d)shiny::setProgress(value=v,detail=d))
      })
      browser<<-result$browser;batch<<-result$records
      assert_module_current(store,'Requisitions')
      draft(list(base=base,records=batch,token=paste0('b',as.integer(Sys.time()),sample.int(999999L,1L))))
      {msg<-paste(gulab_erp_projects_note(result),'Review below; nothing has been saved.');connection(msg);shiny::showNotification(msg,type='message',duration=12)}
    },error=error)
  })
  po_report<-shiny::reactiveVal(NULL)
  read_sum<-shiny::reactiveVal(NULL)  # gulab_erp_flow7: the result of a read, shown as a small summary instead of one long sentence
  output$erp_sync_readsum<-shiny::renderUI({
    r<-read_sum();if(is.null(r))return(NULL)
    chip<-function(n,label,cls="")shiny::div(class=paste("erp-chip",cls),shiny::strong(n),shiny::span(label))
    shiny::div(class="erp-readsum",
      shiny::div(class="erp-chips",
        chip(r$orders,"orders checked"),
        chip(paste0(r$proj_ok," / ",r$orders),"have a project",if(r$proj_ok<r$orders)"warn"else"ok"),
        if(r$po_need>0)chip(paste0(r$po_found," / ",r$po_need),"missing PO numbers found",if(r$po_found<r$po_need)"warn"else"ok")else chip("0","PO numbers missing","ok"),
        if(isTRUE(r$po_auto>0))chip(r$po_auto,"PO numbers saved automatically","ok"),
        if(r$po_bad>0)chip(r$po_bad,"PO pages could not be read","warn")),
      shiny::tags$small(class="erp-readsum-note",if(isTRUE(r$po_auto>0))"PO numbers were saved automatically. Everything else is saved only when you press Update." else "Nothing is saved until you press Update."),
      if(length(r$keys))shiny::tags$details(class="erp-readsum-list",shiny::tags$summary(paste0("Orders read (",length(r$keys),")")),shiny::p(paste(r$keys,collapse="   "))))
  })
  shiny::observeEvent(input$erp_sync_pos,{
    if(busy)return();busy<<-TRUE;on.exit(busy<<-FALSE,add=TRUE)
    tryCatch({authorized();if(is.null(browser))stop('Open ERP and log in first.')
      assert_module_current(store,'Requisitions')
      po_report(NULL);connection('Reading purchase orders from ERP. Each requisition page is opened and read in turn...')
      base<-shiny::isolate(df_all())
      res<-shiny::withProgress(message='Reading ERP purchase orders',value=0,gulab_erp_read_pos(browser,base,progress=function(v,d)shiny::setProgress(value=v,detail=d)))
      rows<-res$rows;changed<-character()
      if(length(res$found)){
        applied<-gulab_erp_apply_pos(base,res$found,requisition_actor(store));changed<-applied$changed
        if(length(changed)){
          assert_module_current(store,'Requisitions');funding_save_requisitions(store,applied$df)
          for(id in changed)safe_append_audit_log(store,'ERP PO read','Requisitions',id,field='Purchase Order(s)',old_value='',new_value=requisition_value(applied$df[which(as.character(applied$df[['Record ID']])==id),,drop=FALSE],'Purchase Order(s)'))
        }
        bk<-paste(trimws(as.character(base[['ERP Business Unit']])),trimws(as.character(base[['ERP Requisition ID']])),sep='/')
        chg_keys<-unique(bk[as.character(base[['Record ID']])%in%changed])
        rows$saved<-ifelse(rows$result=='PO found',ifelse(rows$key%in%chg_keys,'Saved','Already up to date'),'')
      }
      po_report(list(rows=rows,note=res$note,saved=length(changed)))
      msg<-paste0(res$note,' ',length(changed),' request(s) updated with PO details.')
      connection(msg);shiny::showNotification(msg,type=if(length(res$found))'message' else 'warning',duration=12)
    },error=error)
  })
  output$erp_sync_report<-shiny::renderUI(gulab_erp_report_ui(ns,po_report()))
  shiny::observeEvent(input$erp_report_hide,po_report(NULL))
  shiny::observeEvent(input$erp_sync_clear,{tryCatch({authorized();batch<<-list();draft(NULL);connection("Batch cleared. ERP remains connected.")},error=error)})
  shiny::observeEvent(input$erp_sync_close,{close();connection("ERP disconnected and pending batch cleared.")})
  pick<-function(f){d<-draft();shiny::req(d);e<-plan()$entries;shiny::updateCheckboxGroupInput(session,paste0("erp_sync_selected_",d$token),selected=names(e)[vapply(e,f,logical(1))])}
  shiny::observeEvent(input$erp_sync_pick_all,pick(function(x)x$kind!="Ambiguous"))
  shiny::observeEvent(input$erp_sync_pick_changed,{d<-draft();shiny::req(d);pick(function(x)x$kind=="New"||(x$kind=="Existing"&&length(intersect(x$changes,selected_fields(d)))>0))})
  shiny::observeEvent(input$erp_sync_pick_none,pick(function(x)FALSE))
  selected_keys<-function(d)as.character(input[[paste0("erp_sync_selected_",d$token)]])
  selected_fields<-function(d)as.character(input[[paste0("erp_sync_fields_",d$token)]])
  project_key<-function(d,key)paste0("erp_sync_project_",d$token,"_",gsub("[^A-Za-z0-9]","_",key))
  claim_key<-function(d,key)paste0("erp_sync_claim_",d$token,"_",gsub("[^A-Za-z0-9]","_",key))
  # ERP line key -> Record ID of the Requested / Needs Info request it is paired with ("" = import as a new record)
  claims<-shiny::reactive({d<-draft();if(is.null(d))return(list());out<-stats::setNames(lapply(names(d$records),function(key)requisition_text(input[[claim_key(d,key)]])),names(d$records));out[vapply(out,nzchar,logical(1))]})
  defaults<-shiny::reactive({
    d<-draft();projects<-if(is.null(d))list()else stats::setNames(lapply(names(d$records),function(key)requisition_text(input[[project_key(d,key)]])),names(d$records))
    list(project=requisition_text(input$erp_sync_project),projects=projects,
      requester=requisition_text(input$erp_sync_requester,requisition_actor(store)),
      operator=requisition_text(input$erp_sync_operator,requisition_actor(store)),single=TRUE)
  })
  plan<-shiny::reactive({d<-draft();shiny::req(d);gulab_erp_sync_plan(d$base,d$records,defaults(),store)})
  review<-shiny::reactive({d<-draft();shiny::req(d);gulab_erp_review_plan(plan(),selected_fields(d),isTRUE(input$erp_sync_related))})
  prepared<-shiny::reactive({d<-draft();shiny::req(d);gulab_erp_sync_prepare(d$base,review(),selected_keys(d),selected_fields(d),isTRUE(input$erp_sync_related),claims())})
  output$erp_sync_review<-shiny::renderUI({
    d<-draft();if(is.null(d))return(shiny::p(class="erp-simple-empty","Connect ERP and complete login/MFA. Open My Requisitions, then click Read ERP updates."))
    seed<-gulab_erp_sync_plan(d$base,d$records,list(project="",requester=requisition_actor(store),operator=requisition_actor(store),single=TRUE),store)
    labels<-stats::setNames(names(seed$entries),vapply(seed$entries,function(e)paste(e$source$erp,e$source$description),character(1)))
    selected<-names(seed$entries)[vapply(seed$entries,function(e)e$kind=="New"||(e$kind=="Existing"&&length(intersect(e$changes,gulab_erp_review_default_fields))>0),logical(1))]
    if(!length(selected))return(shiny::p(class="erp-simple-empty","Nothing to update: every ERP order that was read already matches your records."))  # gulab_po_visible
    new<-Filter(function(e)e$kind=="New",seed$entries)
    changes<-unique(unlist(lapply(seed$entries,function(e)e$changes),use.names=FALSE))
    current<-shiny::isolate(defaults())
    shiny::tagList(
      shiny::div(class="erp-simple-tools",shiny::strong("2. Review what will be saved"),
        shiny::div(shiny::actionButton(ns("erp_sync_pick_changed"),"Select new / changes",class="btn-light btn-sm"),shiny::actionButton(ns("erp_sync_pick_none"),"Clear selection",class="btn-light btn-sm"))),
      shiny::uiOutput(ns("erp_sync_summary")),shiny::uiOutput(ns("erp_cancel_reasons")),shiny::uiOutput(ns("erp_sync_model")),
      shiny::checkboxGroupInput(ns(paste0("erp_sync_selected_",d$token)),NULL,choices=labels,selected=selected),
      if(length(new)&&length(requisition_claim_candidates(d$base))) {
        candidates<-requisition_claim_candidates(d$base)
        shiny::div(class="erp-claim-panel",style="margin:10px 0;padding:10px 12px;border:1px solid #cfd9f3;border-radius:10px;background:#f5f8ff",
          shiny::strong("New ERP orders: pair with a request"),
          shiny::p(class="task-note",style="margin:4px 0 8px","Each new ERP line can be the purchase of a request someone made here. Pick the request (type to search); the request is then updated from ERP and keeps its original wording, Ship To and notes. Leave 'Import as a new record' to add the line separately. Lines of the same ERP order paired with different requests are linked in Merged Group, each with its own line amount."),
          shiny::uiOutput(ns("erp_claim_notice")),
          lapply(new,function(e)shiny::selectizeInput(ns(claim_key(d,e$key)),paste0(e$source$erp,if(nzchar(requisition_text(e$source$line)))paste0(" line ",e$source$line)else""," - ",substr(e$source$description,1,60)," (",currency_text(suppressWarnings(as.numeric(e$source$amount))),")"),
            choices=c(stats::setNames("","Import as a new record"),candidates),selected=shiny::isolate(input[[claim_key(d,e$key)]])%||%"",width="100%",options=list(placeholder="Import as a new record"))))
      },
      if(length(new))shiny::tags$details(class="erp-simple-new",open=if(any(vapply(new,function(e)!isTRUE(e$ready),logical(1))))NA else NULL,shiny::tags$summary(paste("New order settings",paste0("(",length(new),")"))),
        shiny::p(class="task-note","Used only when adding new records. ERP project numbers take priority. A missing project remains Unassigned."),
        shiny::div(class="record-form-grid",
          funding_project_input(ns("erp_sync_project"),current$project,store),
          requisition_person_input(ns("erp_sync_requester"),"Lab end user",current$requester,store),
          requisition_person_input(ns("erp_sync_operator"),"Order operator",current$operator,store)),
        if(any(vapply(new,function(e)e$source$kind=="header",logical(1))))shiny::p(class="task-note","Orders read from the list only are added as one item with the ERP order total. If an order has several items, read its item details afterwards."),
        shiny::tags$details(shiny::tags$summary("Choose a project for an individual new order"),shiny::div(class="record-form-grid",lapply(new,function(e){
          choices<-funding_project_choices(store,requisition_text(e$source$project));names(choices)[choices==""]<-"Use ERP project / default"
          shiny::selectInput(ns(project_key(d,e$key)),paste(e$source$erp,substr(e$source$description,1,45)),choices,selected="",width="100%")
        })))),
      if(any(vapply(seed$entries,function(e)length(e$related)>0L,logical(1))))shiny::checkboxInput(ns("erp_sync_related"),"Import the flagged repeat purchases as separate orders.",shiny::isolate(isTRUE(input$erp_sync_related))),
      shiny::tags$details(class="erp-simple-advanced",shiny::tags$summary("Advanced: choose which changed fields to replace"),
        shiny::checkboxGroupInput(ns(paste0("erp_sync_fields_",d$token)),NULL,choices=changes,selected=intersect(changes,gulab_erp_review_default_fields),inline=TRUE),
        shiny::p(class="task-note","Only checked fields shown in each order's comparison will change. ERP header totals remain references. Lab receipt dates and existing item prices stay as recorded unless corresponding item-level changes are selected.")))
  })
  output$erp_sync_model<-shiny::renderUI({d<-draft();shiny::req(d);shiny::div(class="erp-simple-model",`data-model`=jsonlite::toJSON(gulab_erp_review_model(review()),auto_unbox=TRUE,null="null"))})
  output$erp_sync_summary<-shiny::renderUI({
    d<-draft();shiny::req(d);e<-review()$entries
    count<-function(k)sum(vapply(e,function(x)x$review_category==k,logical(1)))
    why<-Filter(function(x)identical(x$review_category,"review")&&nzchar(requisition_text(x$note)),e)
    shiny::tagList(shiny::div(class="erp-simple-summary",shiny::span(shiny::strong(count("new"))," new"),shiny::span(shiny::strong(count("update"))," updates"),shiny::span(shiny::strong(count("same"))," unchanged"),if(count("review"))shiny::span(shiny::strong(count("review"))," need review")),
      if(length(why))shiny::div(class="task-note",style="margin:6px 0 2px;color:#8a5a00",lapply(utils::head(why,4),function(x)shiny::div(paste0(x$source$erp,": ",x$note)))))
  })
  output$erp_claim_notice<-shiny::renderUI({
    c<-unlist(claims(),use.names=FALSE);if(!length(c)||!anyDuplicated(c))return(NULL)
    shiny::div(style="color:#b42318;font-size:13px;margin:0 0 6px",paste("Each request can be paired with only one ERP line:",paste(unique(c[duplicated(c)]),collapse=", ")))
  })
  output$erp_cancel_reasons<-shiny::renderUI({
    d<-draft();shiny::req(d);p<-tryCatch(prepared(),error=function(e)NULL);if(is.null(p))return(NULL)
    items<-gulab_erp_cancel_items(p);if(!length(items))return(NULL)
    shiny::div(class="erp-cancel-reasons",shiny::strong("Reason required - these orders are Canceled / Denied in ERP"),
      lapply(items,function(x){id<-gulab_erp_cancel_id(x$key)
        shiny::textInput(ns(id),paste0(x$label," (",x$status,")"),value=shiny::isolate(input[[id]])%||%"",placeholder="Reason (saved in Note and shown on the Status)",width="100%")}))
  })
  output$erp_sync_footer<-shiny::renderUI({
    d<-draft();p<-if(is.null(d))NULL else tryCatch(prepared(),error=function(e)NULL)
    n<-if(is.null(p))0L else length(p$new);u<-if(is.null(p))0L else length(p$updates)
    label<-if(n+u)paste(c(if(n)paste("Import",n),if(u)paste("Update",u)),collapse=" · ")else"Nothing to update"
    button<-shiny::actionButton(ns("erp_sync_save"),label,class="btn-primary");if(!n&&!u)button$attribs$disabled<-"disabled"
    amount<-function(x){l<-requisition_cost_ledger(x);sum(l$Amount[!l$Cancelled],na.rm=TRUE)}
    subtitle<-if(is.null(p))"Read ERP to compare with your records."else paste0("Funding change: ",currency_text(amount(p$data)-amount(d$base)),if(length(p$skipped))paste0(" · ",length(p$skipped)," selected order",if(length(p$skipped)>1L)"s"else""," not imported: ",paste(utils::head(unlist(p$skipped,use.names=FALSE),2),collapse=" | "))else" · Only the highlighted changes will be saved.")
    shiny::div(class="erp-simple-footer",shiny::div(shiny::strong(paste(n,"new records ·",u,"existing records to update")),shiny::tags$small(title=subtitle,subtitle)),shiny::div(shiny::modalButton("Close"),button))
  })
  shiny::observeEvent(input$erp_sync_save,{
    if(busy)return();busy<<-TRUE;on.exit(busy<<-FALSE,add=TRUE)
    tryCatch({authorized();d<-draft();if(is.null(d))stop("Read ERP orders before saving.")
      p<-prepared();if(!length(p$new)&&!length(p$updates))stop("No ready changes are selected. Review the flagged orders first.")
      for(x in gulab_erp_cancel_items(p)) {
        note<-trimws(requisition_text(input[[gulab_erp_cancel_id(x$key)]]))
        if(!nzchar(note))stop("Enter the reason for the ",x$status," order: ",x$label)
        ix<-which(as.character(p$data[["Record ID"]])==x$rid);if(length(ix)!=1L)stop("Order identity is ambiguous; no changes saved.")
        p$data[["Status Note"]][ix]<-note
        p$data[ix,]<-requisition_add_history(p$data[ix,,drop=FALSE],requisition_actor(store),paste0(x$status," from ERP sync. Reason: ",note))
      }
      current<-review();result<-gulab_erp_sync_commit(store,d$base,p)
      # An order that ERP just moved to Received is added to inventory when it is linked to an item.
      for(u in p$updates)requisition_stock_after_change(store,requisition_value(u$old,"Record ID"),requisition_value(u$old,"Status"))
      saved<-c(names(p$new),names(p$updates));unchanged<-names(Filter(function(e)e$review_category=="same",current$entries))
      batch<<-d$records[setdiff(names(d$records),c(saved,unchanged))]
      message<-paste(result$added,"new records imported;",result$updated,"existing records updated.")
      if(length(batch)) {
        draft(list(base=shiny::isolate(df_all()),records=batch,token=paste0("b",as.integer(Sys.time()),sample.int(999999L,1L))))
        connection(paste(message,length(batch),"orders remain for review."))
      }else{draft(NULL);shiny::removeModal();saved_notice(message)}
      if(length(result$warnings))shiny::showNotification(paste(result$warnings,collapse="\n"),type="warning",duration=10)
    },error=error)
  })
  invisible(NULL)
}


# GuLab visible ERP browser and native Requisition tabs.
gulab_erp_project_tab_program <- r"------((async function(cfg){
  'use strict';
  cfg=cfg||{};
  const deadline=Date.now()+Math.min(45000,Math.max(200,Number(cfg.timeoutMs)||45000));
  const clean=t=>String(t||'').replace(/\u00a0/g,' ').replace(/\s+/g,' ').trim();
  const allowed=doc=>{try{return doc.location.protocol==='https:'&&doc.location.hostname==='@@erp_host@@';}catch(_){return false;}};
  const out={ok:allowed(document),bu:'',req:'',state:'',lines:[],clicks:0,partial:false,inactive:false,timedOut:false,tabs:'',trace:[],reason:'',action:'',blockedFrames:0,headless:/HeadlessChrome/i.test(navigator.userAgent),windowName:String(window.name||'').slice(0,80),visibility:document.visibilityState,hasFocus:document.hasFocus()};
  if(!out.ok){out.reason='outside_erp';return out;}
  const seen={};
  const over=()=>Date.now()>=deadline;
  const pause=async ms=>{const left=deadline-Date.now();if(left<=0)return false;await new Promise(r=>setTimeout(r,Math.min(ms,left)));return !over();};
  const all=(s,doc)=>Array.from((doc||document).querySelectorAll(s));
  const visible=e=>{try{const s=e.ownerDocument.defaultView.getComputedStyle(e);return !!e.getClientRects().length&&s.display!=='none'&&s.visibility!=='hidden';}catch(_){return false;}};
  function docs(){
    const list=[],visited=new Set();let blocked=0;
    function visit(doc,depth){if(!doc||visited.has(doc)||depth>6||!allowed(doc))return;visited.add(doc);list.push(doc);
      all('iframe,frame',doc).forEach(f=>{try{if(f.contentDocument)visit(f.contentDocument,depth+1);else blocked++;}catch(_){blocked++;}});}
    visit(document,0);out.blockedFrames=blocked;return list;
  }
  const key=t=>clean(t).toLowerCase().replace(/[^a-z0-9]/g,'');
  function identity(){
    const values={bu:[],req:[],state:[]};
    for(const doc of docs()){
      [['bu','BUSINESS_UNIT'],['req','REQ_ID'],['state','PSXLATITEM_XLATLONGNAME']].forEach(([k,id])=>{const e=doc.getElementById(id);if(e&&visible(e))values[k].push(clean(e.innerText||e.textContent));});
      if(!values.bu.length||!values.req.length){
        const aliases={businessunit:'bu',requisitionid:'req',requeststate:'state'};
        all('tr',doc).slice(0,500).forEach(tr=>{const cells=Array.from(tr.children).filter(e=>/^(TD|TH)$/.test(e.tagName));cells.forEach((c,i)=>{const k=aliases[key(c.innerText||c.textContent)];if(k&&cells[i+1]&&visible(cells[i+1]))values[k].push(clean(cells[i+1].innerText||cells[i+1].textContent));});});
      }
    }
    const unique=k=>[...new Set(values[k].filter(v=>k==='bu'?/^\d{5}$/.test(v):k==='req'?/^\d{8,12}$/.test(v):!!v))];
    for(const k of ['bu','req','state']){const v=unique(k);out[k]=v.length===1?v[0]:'';if(k!=='state'&&v.length>1)out.reason='conflicting_order_identity';}
    out.inactive=docs().some(doc=>/tab is inactive/i.test(doc.body&&doc.body.innerText||doc.body&&doc.body.textContent||''));
  }
  identity();
  const matches=()=>!!out.bu&&!!out.req&&(!cfg.bu||out.bu===cfg.bu)&&(!cfg.req||out.req===cfg.req);
  const label=e=>clean([e.innerText||e.textContent,e.getAttribute('aria-label'),e.getAttribute('title'),e.tagName==='INPUT'?e.value:'',...all('img',e).map(i=>(i.getAttribute('alt')||'')+' '+(i.getAttribute('title')||''))].filter(Boolean).join(' '));
  const denied=e=>/\b(cancel|submit|save|delete|approve|deny|payment|checkout)\b/i.test(label(e)+' '+(e.id||'')+' '+(e.name||''));
  const viewDetails=e=>[e.innerText||e.textContent,e.getAttribute('aria-label'),e.getAttribute('title'),e.tagName==='INPUT'?e.value:'',...all('img',e).map(i=>i.getAttribute('alt'))].some(t=>/^(details|view details|view requisition|requisition details|open requisition|›|>|❯|chevron_right)$/i.test(clean(t)));
  function controls(){return docs().flatMap(doc=>all('a,button,[role="button"],input[type="button"]',doc)).filter(visible);}
  function nativeLink(names){return controls().find(e=>!denied(e)&&names.some(n=>key(e.innerText||e.textContent)===n||key(e.getAttribute('aria-label'))===n||all('img',e).some(i=>key(i.getAttribute('alt'))===n)));}
  function activate(e,action){
    out.action=action;out.trace.push('open '+label(e));
    out.expectsNewTab=action==='requisition_lifeline'||action==='native_new_window'||!!(e.target&&!['_self','_parent','_top'].includes(e.target));
    if(cfg.nativeInput){
      if(typeof e.scrollIntoView==='function')e.scrollIntoView({block:'center',inline:'nearest'});
      const r=e.getBoundingClientRect();let x=r.left+r.width/2,y=r.top+r.height/2,w=e.ownerDocument.defaultView;
      while(w!==window){const frame=w.frameElement;if(!frame){out.action='';out.reason='view_control_not_visible';return out;}if(typeof frame.scrollIntoView==='function')frame.scrollIntoView({block:'center',inline:'nearest'});const f=frame.getBoundingClientRect();x+=f.left+(frame.clientLeft||0);y+=f.top+(frame.clientTop||0);w=w.parent;}
      if(!(r.width>0&&r.height>0&&x>=0&&y>=0&&x<window.innerWidth&&y<window.innerHeight)){out.action='';out.reason='view_control_not_visible';return out;}
      out.clickTarget={x:x,y:y};return out;
    }
    e.click();out.clicks=1;return out;
  }
  if(cfg.mode==='probe')return out;
  if(out.headless){out.reason='headless_erp_connection';return out;}
  if(cfg.mode==='open'){
    if(out.inactive){out.reason='erp_tab_inactive';return out;}
    if(out.bu&&out.req&&!matches()){
      const dialog=docs().flatMap(doc=>all('[role="dialog"],[aria-modal="true"]',doc)).find(visible);
      const close=dialog&&all('a,button,[role="button"]',dialog).find(e=>visible(e)&&!denied(e)&&/^(close|close details)$/i.test(clean(e.getAttribute('aria-label')||e.getAttribute('title')||e.innerText||e.textContent)));
      if(close)return activate(close,'close_details');
      out.reason='different_order_in_tab';return out;
    }
    if(matches()){
      // These are ERP view controls observed in the user's Requisition Lifeline.
      const a=nativeLink(['requisition'])||nativeLink(['newwindow']);
      if(a)return activate(a,key(a.innerText||a.textContent)==='requisition'||all('img',a).some(i=>key(i.getAttribute('alt'))==='requisition')?'requisition_lifeline':'native_new_window');
    }
    const ref=String(cfg.bu||'')+'/'+String(cfg.req||'');
    if(cfg.bu&&cfg.req&&!out.req){
      for(const doc of docs())for(const tr of all('tr',doc)){
        const cells=Array.from(tr.children).filter(e=>/^(TD|TH)$/.test(e.tagName));
        const texts=cells.map(e=>clean(e.innerText||e.textContent));
        if(!texts.includes(ref)&&!(texts.includes(cfg.bu)&&texts.includes(cfg.req)))continue;
        const last=cells[cells.length-1];
        const a=last&&all('a,button,[role="button"],input[type="button"]',last).find(e=>visible(e)&&!denied(e)&&viewDetails(e));
        if(a)return activate(a,'view_order_details');
      }
    }
    for(const doc of docs())for(const a of all('a[href]',doc)){
      if(!visible(a)||denied(a))continue;
      try{const u=new URL(a.getAttribute('href'),doc.location.href);
        if(u.protocol!=='https:'||u.hostname!=='@@erp_host@@'||!/PV_REQ_PO_DTLS/i.test(u.pathname))continue;
        if(u.searchParams.get('BUSINESS_UNIT')!==cfg.bu||u.searchParams.get('REQ_ID')!==cfg.req)continue;
        // Let ERP's own handler create the window and its application-tab state.
        out.url=u.href;return activate(a,'observed_native_detail_link');
      }catch(_){}
    }
    out.reason='open_requisition_tab_in_erp';return out;
  }
  if(!matches()){out.reason=out.reason||'order_identity_not_ready';return out;}
  if(out.inactive){out.reason='erp_tab_inactive';return out;}
  const busy=()=>docs().some(doc=>all('.PTCPWAITDIV',doc).some(visible));
  async function settle(){if(!await pause(350))return;for(let i=0;i<20&&busy()&&!over();i++)if(!await pause(200))return;await pause(150);}
  async function click(e,phase){
    if(over()||!visible(e)||denied(e))return false;
    const di=docs().indexOf(e.ownerDocument),id=di+'|'+(e.id||e.name||label(e));
    seen[id]=(seen[id]||0)+1;
    if(seen[id]>2){out.partial=true;out.reason='view_control_did_not_change';return false;}
    out.clicks++;out.trace.push(phase+' '+(e.id||label(e)));
    try{e.click();await settle();return !over();}catch(_){out.partial=true;out.reason='view_control_not_available';return false;}
  }
  const find=(selector,test)=>docs().flatMap(doc=>all(selector,doc)).find(e=>visible(e)&&test(e));
  const lineClosed=e=>e.getAttribute('aria-expanded')==='false'||all('img',e).some(i=>/expand/i.test((i.getAttribute('title')||'')+' '+(i.getAttribute('alt')||'')));
  for(let n=0;n<40&&!over();n++){const a=find('a[id^="PV_REQ_DTLS_WRK_COLLAPSE_SECT$"]',lineClosed);if(!a)break;if(!await click(a,'expand line'))break;}
  for(let n=0;n<40&&!over();n++){const a=find('a[id^="PV_REQ_SCH_WRK_GROUP_BOX_1$"]',e=>e.getAttribute('aria-expanded')==='false');if(!a)break;if(!await click(a,'accounting'))break;}
  for(let n=0;n<40&&!over();n++){const a=find('a[id^="ICTAB_"]',e=>key(e.getAttribute('aria-label')||e.innerText||e.textContent)==='moredetails'&&e.getAttribute('aria-selected')==='false');if(!a)break;if(!await click(a,'more details'))break;}
  const hasProject=()=>docs().some(doc=>all('span[id^="PROJECT_ID$"]',doc).some(e=>visible(e)&&/^\d{7}$/.test(clean(e.innerText||e.textContent))));
  if(!hasProject()&&!over()){const a=find('a[id^="ICTAB_HIDE_"]',e=>all('img',e).some(i=>/show all columns/i.test((i.getAttribute('alt')||'')+' '+(i.getAttribute('title')||''))));if(a)await click(a,'show accounting columns');}
  identity();
  if(!matches()){out.lines=[];out.reason='order_changed_while_reading';out.partial=true;return out;}
  const groups='div[id*="divPV_REQ_DTLS_WRK_GROUP_BOX$"]',lines=new Map();
  for(const doc of docs())for(const g of all(groups,doc)){
    const ln=all('span[id^="REQ_LINE_VW_LINE_NBR$"]',g).find(e=>e.closest(groups)===g&&visible(e));
    if(!ln)continue;
    const line=clean(ln.innerText||ln.textContent);if(!/^\d+$/.test(line))continue;
    if(!lines.has(line))lines.set(line,{line:line,rows:[]});
    const rows=lines.get(line).rows;
    for(const p of all('span[id^="PROJECT_ID$"]',g)){
      if(p.closest(groups)!==g||!visible(p))continue;
      const v=clean(p.innerText||p.textContent);if(!/^\d{7}$/.test(v))continue;
      const tr=p.closest('tr');const f=pre=>{const e=tr&&tr.querySelector('span[id^="'+pre+'"]');return e?clean(e.innerText||e.textContent):'';};
      const row={project:v,fund:f('FUND_CODE$'),department:f('DEPTID$'),pc_unit:f('BUSINESS_UNIT_PC$'),activity:f('ACTIVITY_ID$')};
      if(!rows.some(r=>JSON.stringify(r)===JSON.stringify(row)))rows.push(row);
    }
    if(all('select[id^="PV_REQ_DIST_VW$hpage$"]',g).some(s=>s.options.length>1))out.partial=true;
  }
  out.lines=Array.from(lines.values());
  out.tabs=docs().flatMap(doc=>all('a[id^="ICTAB_"]',doc)).map(a=>clean(a.innerText||a.textContent)+(a.getAttribute('aria-selected')==='true'?'*':'')).join('|');
  out.timedOut=over();
  if(out.timedOut){out.partial=true;out.reason='page_read_timeout';}
  if(find('a[id^="PV_REQ_DTLS_WRK_COLLAPSE_SECT$"]',lineClosed)||find('a[id^="PV_REQ_SCH_WRK_GROUP_BOX_1$"]',e=>e.getAttribute('aria-expanded')==='false'))out.partial=true;
  if(out.blockedFrames)out.partial=true;
  if(!out.lines.some(l=>l.rows.length)&&!out.reason)out.reason='no_project_in_rendered_accounting';
  return out;
})
)------"
GULAB_ERP_PROJECT_TABS_VERSION <- '1.2.0'
gulab_erp_portal_entry <- function(url=gulab_erp_sync_url) {
  if(!grepl('^https://@@erp_host_rx@@/ps[cp]/[A-Za-z0-9_]+/',url))stop('The ERP entry address is not recognized.')
  site<-sub('^https://@@erp_host_rx@@/ps[cp]/([^/]+)/.*$','\\1',url)
  site<-sub('_[0-9]+$','',site)
  paste0('https://@@erp_host@@/psp/',site,'/?cmd=login')
}
gulab_erp_visible_args <- function(port,profile) c(
  paste0('--remote-debugging-port=',port),'--remote-debugging-address=127.0.0.1',
  paste0('--remote-allow-origins=http://127.0.0.1:',port),paste0('--user-data-dir=',profile),
  '--no-first-run','--no-default-browser-check','--disable-popup-blocking','--disable-background-timer-throttling','--disable-renderer-backgrounding','--disable-backgrounding-occluded-windows','--window-size=1360,900','--new-window','about:blank')
gulab_erp_sync_open <- function() {
  path<-gulab_erp_sync_setup()
  if(!requireNamespace('processx',quietly=TRUE)||!requireNamespace('httpuv',quietly=TRUE))stop('ERP browser dependencies are missing. Enable ERP browser support first.')
  profile<-tempfile('gulab_erp_visible_');dir.create(profile)
  port<-httpuv::randomPort(host='127.0.0.1')
  process<-processx::process$new(path,args=gulab_erp_visible_args(port,profile),stdout=NULL,stderr=NULL,cleanup=TRUE,cleanup_tree=TRUE,windows_hide_window=FALSE)
  complete<-FALSE;raw_owner<-NULL
  on.exit(if(!complete){try(if(!is.null(raw_owner))raw_owner$close(),silent=TRUE);try(process$kill_tree(),silent=TRUE);unlink(profile,recursive=TRUE)},add=TRUE)
  ready<-FALSE;deadline<-unname(proc.time()[['elapsed']])+15
  while(unname(proc.time()[['elapsed']])<deadline&&process$is_alive()){
    conn<-tryCatch(suppressWarnings(socketConnection('127.0.0.1',port=port,blocking=TRUE,open='a+b',timeout=.25)),error=function(e)NULL)
    if(!is.null(conn)){close(conn);ready<-TRUE;break};Sys.sleep(.15)
  }
  if(!ready)stop('The visible ERP browser could not start. Close the ERP window opened by this app and reconnect.')
  raw_owner<-chromote::Chromote$new(browser=chromote::ChromeRemote$new(host='127.0.0.1',port=port))
  raw_owner$debug_messages(FALSE)
  owner<-new.env(parent=emptyenv());owner$Target<-raw_owner$Target;owner$Browser<-raw_owner$Browser
  owner$new_session<-function(...)raw_owner$new_session(...)
  owner$debug_messages<-function(...)raw_owner$debug_messages(...)
  owner$is_active<-function()process$is_alive()&&raw_owner$is_active()
  closed<-FALSE
  owner$close<-function(){if(closed)return(invisible(NULL));closed<<-TRUE;try(raw_owner$close(),silent=TRUE);try(process$kill_tree(),silent=TRUE);unlink(profile,recursive=TRUE);invisible(NULL)}
  targets<-owner$Target$getTargets()$targetInfos
  tabs<-Filter(function(t)identical(t$type,'page')&&identical(t$url,'about:blank'),targets)
  tab<-if(length(tabs))owner$new_session(targetId=tabs[[1L]]$targetId)else owner$new_session(width=1360,height=900)
  tab$Page$navigate(url=gulab_erp_portal_entry(),timeout_=20)
  browser<-list(owner=owner,tab=tab,attached=stats::setNames(list(tab),tab$get_target_id()),mode='visible',connection_version='1.2.0')
  gulab_erp_browser_show(browser);complete<-TRUE;browser
}
gulab_erp_browser_show <- function(browser) {
  id<-attr(browser$owner,'gulab_erp_last_target',exact=TRUE)
  if(is.null(id))id<-browser$tab$get_target_id()
  tryCatch({browser$owner$Target$activateTarget(targetId=id);gulab_erp_project_tab(browser,id)$Page$bringToFront()},error=function(e){browser$owner$Target$activateTarget(targetId=browser$tab$get_target_id());browser$tab$Page$bringToFront()})
  invisible(NULL)
}
gulab_erp_project_clock <- function() unname(proc.time()[['elapsed']])
gulab_erp_project_targets <- function(browser,timeout=3) {
  targets<-browser$owner$Target$getTargets(timeout_=timeout)$targetInfos
  utils::head(Filter(function(t)identical(t$type,'page')&&grepl('^https://@@erp_host_rx@@(?::443)?(?:/|$)',requisition_text(t$url),perl=TRUE),targets),50L)
}
gulab_erp_project_tab <- function(browser,id) {
  owner<-browser$owner;cache<-attr(owner,'gulab_erp_project_tab_cache',exact=TRUE)
  if(is.null(cache)){cache<-new.env(parent=emptyenv());attr(owner,'gulab_erp_project_tab_cache')<-cache}
  active<-function(tab)!is.null(tab)&&tryCatch(if(is.function(tab$is_active))isTRUE(tab$is_active())else TRUE,error=function(e)FALSE)
  known<-tryCatch(browser$attached[[id]],error=function(e)NULL)
  if(active(known)){cache[[id]]<-known;return(known)}
  if(active(cache[[id]]))return(cache[[id]])
  tab<-browser$owner$new_session(targetId=id);cache[[id]]<-tab;tab
}
gulab_erp_project_tab_eval <- function(tab,mode,order='',seconds=3) {
  parts<-strsplit(order,'/',fixed=TRUE)[[1L]]
  cfg<-list(mode=mode,timeoutMs=max(200L,min(45000L,as.integer(seconds*1000))))
  if(identical(mode,'open'))cfg$nativeInput<-TRUE
  if(length(parts)==2L){cfg$bu<-parts[1L];cfg$req<-parts[2L]}
  expression<-paste0('(',gulab_erp_project_tab_program,')(',jsonlite::toJSON(cfg,auto_unbox=TRUE),')')
  result<-tab$Runtime$evaluate(expression=expression,returnByValue=TRUE,awaitPromise=TRUE,userGesture=identical(mode,'open'),timeout_=max(1,seconds+1))
  if(!is.null(result$exceptionDetails)||is.null(result$result$value))stop('ERP tab could not be read.')
  value<-result$result$value
  if(identical(mode,'open')&&nzchar(requisition_text(value$action))){
    point<-value$clickTarget
    if(is.null(point)||!is.finite(as.numeric(point$x))||!is.finite(as.numeric(point$y)))stop('The ERP view control is not visible.')
    tab$Input$dispatchMouseEvent(type='mouseMoved',x=as.numeric(point$x),y=as.numeric(point$y),timeout_=2)
    tab$Input$dispatchMouseEvent(type='mousePressed',x=as.numeric(point$x),y=as.numeric(point$y),button='left',clickCount=1,timeout_=2)
    tab$Input$dispatchMouseEvent(type='mouseReleased',x=as.numeric(point$x),y=as.numeric(point$y),button='left',clickCount=1,timeout_=2)
  }
  value
}
gulab_erp_project_url_order <- function(url) {
  if(!grepl('^https://@@erp_host_rx@@(?::443)?/',url,perl=TRUE))return('')
  query<-strsplit(url,'?',fixed=TRUE)[[1L]];if(length(query)<2L)return('')
  query<-strsplit(query[2L],'&',fixed=TRUE)[[1L]]
  field<-function(n){v<-query[startsWith(query,paste0(n,'='))];if(length(v)==1L)utils::URLdecode(sub('^[^=]*=','',v))else''}
  bu<-field('BUSINESS_UNIT');id<-field('REQ_ID')
  if(grepl('^[0-9]{5}$',bu)&&grepl('^[0-9]{8,12}$',id))paste(bu,id,sep='/')else''
}
gulab_erp_project_overlay <- function(records,order,snapshots) {
  snapshots<-Filter(function(x)isTRUE(x$ok)&&identical(paste(x$bu,x$req,sep='/'),order)&&!isTRUE(x$inactive),snapshots)
  if(!length(snapshots))return(list(records=records,found=0L,partial=FALSE,conflict=FALSE))
  partial<-any(vapply(snapshots,function(x)isTRUE(x$partial)||isTRUE(x$timedOut),logical(1)))
  rows_for<-function(snapshot,line=''){
    lines<-snapshot$lines
    if(nzchar(line))lines<-Filter(function(x)identical(requisition_text(x$line),line),lines)
    unlist(lapply(lines,function(l)l$rows),recursive=FALSE)
  }
  found<-0L;conflict<-FALSE
  for(i in seq_along(records)) {
    r<-records[[i]];if(!identical(requisition_text(r$erp),order))next
    line<-if(identical(r$kind,'line'))requisition_text(r$line)else''
    sets<-lapply(snapshots,rows_for,line=line)
    projects<-lapply(sets,function(rows)sort(unique(vapply(rows,function(z)requisition_text(z$project),character(1)))))
    projects<-lapply(projects,function(x)x[grepl('^[0-9]{7}$',x)])
    usable<-lengths(projects)>0L
    different<-sum(usable)>1L&&length(unique(vapply(projects[usable],paste,character(1),collapse=',')))>1L
    all_projects<-unique(unlist(projects,use.names=FALSE))
    uncovered<-!nzchar(line)&&any(vapply(snapshots,function(s)any(vapply(s$lines,function(l)!length(l$rows),logical(1))),logical(1)))
    if(partial||uncovered){
      r$project<-'';r$project_partial<-TRUE;r$project_read_verified<-FALSE
      r$project_note<-'Accounting was only partly readable. Review the full order before assigning its funding project.'
    }else if(different||length(all_projects)>1L){
      r$project<-'';r$project_conflict<-TRUE;r$project_read_verified<-FALSE;conflict<-TRUE
      r$project_note<-'Different accounting projects or conflicting ERP tabs were found. Review the allocation.'
    }else if(length(all_projects)==1L){
      r$project<-all_projects[1L];r$project_conflict<-FALSE;r$project_partial<-FALSE;r$project_read_verified<-TRUE;r$project_note<-'';found<-found+1L
      rows<-unlist(sets,recursive=FALSE)
      for(f in c('fund','department','pc_unit','activity')){values<-unique(vapply(rows,function(z)requisition_text(z[[f]]),character(1)));values<-values[nzchar(values)];if(length(values)==1L)r[[f]]<-values[1L]}
    }
    records[[i]]<-r
  }
  list(records=records,found=found,partial=partial,conflict=conflict)
}
gulab_erp_project_direct_urls <- function(browser,order,records) {
  part<-strsplit(order,'/',fixed=TRUE)[[1L]];if(length(part)!=2L)return(character())
  urls<-vapply(gulab_erp_project_targets(browser,2),function(t)requisition_text(t$url),character(1))
  if(!length(urls))return(character())
  site<-sub('^https://@@erp_host_rx@@/ps[cp]/([A-Za-z0-9]+)(_[0-9]+)?/.*$','\\1',urls[1L],perl=TRUE)
  if(!grepl('^[A-Za-z0-9]+$',site))site<-'@@erp_site@@'
  used<-suppressWarnings(as.integer(sub('^.*/ps[cp]/[A-Za-z0-9]+_([0-9]+)/.*$','\\1',urls[grepl('/ps[cp]/[A-Za-z0-9]+_[0-9]+/',urls)])))
  node<-max(c(1L,used),na.rm=TRUE)+1L
  status<-vapply(Filter(function(r)identical(requisition_text(r$erp),order),records),function(r)requisition_text(r$status),character(1))
  code<-unname(c(Approved='A',Pending='P',Open='O',Canceled='C',Denied='D')[status]);code<-unique(c(code[!is.na(code)],'A','P'))
  make<-function(n,c)paste0('https://@@erp_host@@/psc/',site,'_',n,'/EMPLOYEE/ERP/c/PV_MAIN_MENU.PV_REQ_PO_DTLS.GBL?Page=PV_REQ_PO_DTLS&Action=U&BUSINESS_UNIT=',part[1L],'&REQ_ID=',part[2L],'&REQSTATUS=',c,'&FLUID=TRUE')
  unique(c(make(node,code[1L]),make(node+1L,code[2L])))
}
gulab_erp_sync_projects <- function(browser,records,limit=10L,batch_seconds=90,page_seconds=45) {
  start<-gulab_erp_project_clock();end<-start+max(1,min(90,batch_seconds));left<-function(stop=end)max(0,stop-gulab_erp_project_clock())
  needs<-Filter(function(r)!isTRUE(r$project_read_verified)||!grepl('^[0-9]{7}$',requisition_text(r$project)),records)
  orders<-unique(vapply(needs,function(r)requisition_text(r$erp),character(1)))
  orders<-orders[grepl('^[0-9]{5}/[0-9]{8,12}$',orders)]
  limit<-max(1L,min(30L,as.integer(limit)));selected<-utils::head(orders,limit)
  failed<-partial<-unopened<-character();info<-list();found<-read<-0L;timed_out<-FALSE
  initial<-gulab_erp_project_targets(browser)
  if(length(selected)&&!length(initial))stop('ERP is not connected. Open ERP and finish login/MFA first.')
  for(order in selected){
    if(left()<1){timed_out<-TRUE;break}
    stop<-min(end,gulab_erp_project_clock()+max(1,min(45,page_seconds)));snapshots<-list();tried<-character();why<-character();inactive_tabs<-character()
    try(shiny::incProgress(.7/max(1,length(selected)),detail=order),silent=TRUE)
    read_tab<-function(target){
      id<-target$targetId;if(id%in%tried||left(stop)<.3)return(invisible(NULL));tried<<-c(tried,id)
      result<-tryCatch({
        browser$owner$Target$activateTarget(targetId=id,timeout_=min(2,left(stop)))
        tab<-gulab_erp_project_tab(browser,id)
        try(tab$Page$bringToFront(timeout_=min(2,left(stop))),silent=TRUE)
        probe<-gulab_erp_project_tab_eval(tab,'probe',order,min(2,left(stop)))
        if(isTRUE(probe$headless))stop('headless_erp_connection')
        if(!isTRUE(probe$ok)||isTRUE(probe$inactive)){if(isTRUE(probe$inactive))inactive_tabs<<-unique(c(inactive_tabs,id));stop(if(isTRUE(probe$inactive))'erp_tab_inactive'else'outside_erp')}
        if(!identical(paste(probe$bu,probe$req,sep='/'),order))stop('different_order_in_tab')
        attr(browser$owner,'gulab_erp_last_target')<-id
        gulab_erp_project_tab_eval(tab,'read',order,left(stop))
      },error=function(e)list(reason=conditionMessage(e)))
      if(isTRUE(result$ok)&&identical(paste(result$bu,result$req,sep='/'),order)&&!isTRUE(result$inactive))snapshots[[id]]<<-result
      if(nzchar(requisition_text(result$reason)))why<<-c(why,requisition_text(result$reason))
      invisible(NULL)
    }
    targets<-gulab_erp_project_targets(browser,min(3,max(1,left(stop))))
    ordered<-Filter(function(t)identical(gulab_erp_project_url_order(requisition_text(t$url)),order),targets)
    for(t in ordered)read_tab(t)
    # My Requisitions may show Details as a dialog while keeping the list URL.
    if(!length(snapshots))for(t in targets){
      if(t$targetId%in%tried||left(stop)<1)next
      probe<-tryCatch(gulab_erp_project_tab_eval(gulab_erp_project_tab(browser,t$targetId),'probe',order,min(2,left(stop))),error=function(e)NULL)
      if(!is.null(probe)&&identical(paste(probe$bu,probe$req,sep='/'),order))read_tab(t)
    }
    has_rows<-function()any(vapply(snapshots,function(s)any(vapply(s$lines,function(l)length(l$rows)>0L,logical(1))),logical(1)))
        # Open the order's detail page directly (URL built from BU + requisition id), like a manually opened tab.
    direct_id<-''
    if(!has_rows()&&left(stop)>4){
      for(u in utils::head(tryCatch(gulab_erp_project_direct_urls(browser,order,records),error=function(e)character()),2L)){
        if(has_rows()||left(stop)<4)break
        id<-tryCatch(browser$owner$Target$createTarget(url=u,timeout_=5)$targetId,error=function(e)'')
        if(!nzchar(id)){why<-c(why,'direct_open_failed');break}
        direct_id<-id;give_up<-min(stop,gulab_erp_project_clock()+15)
        repeat{
          Sys.sleep(.8);tried<-setdiff(tried,id);read_tab(list(targetId=id))
          if(has_rows()||id%in%inactive_tabs||left(give_up)<.5)break
        }
        if(has_rows())break
        try(browser$owner$Target$closeTarget(targetId=id),silent=TRUE);direct_id<-''
      }
    }
    for(attempt in 1:3){
      if(has_rows()||left(stop)<1)break
      targets<-gulab_erp_project_targets(browser,min(3,max(1,left(stop))));opened<-FALSE
      # First use the ERP's own Requisition Lifeline / New Window action.
      for(t in targets){
        if(left(stop)<1)break
        action<-tryCatch({browser$owner$Target$activateTarget(targetId=t$targetId,timeout_=min(2,left(stop)));gulab_erp_project_tab_eval(gulab_erp_project_tab(browser,t$targetId),'open',order,min(3,left(stop)))},error=function(e)NULL)
        if(is.null(action)||!nzchar(requisition_text(action$action)))next
        opened<-TRUE;tried<-setdiff(tried,t$targetId);inactive_before<-inactive_tabs
        child_expected<-isTRUE(action$expectsNewTab)||action$action%in%c('requisition_lifeline','native_new_window')
        # A slow child is still the same pending ERP action. Do not reopen it after five seconds.
        poll_end<-if(child_expected)stop else min(stop,gulab_erp_project_clock()+if(action$action%in%c('close_details','view_order_details'))1 else 5)
        repeat{
          current<-gulab_erp_project_targets(browser,min(2,max(.3,left(poll_end))))
          # A native child must retain focus while its PeopleSoft window state is initialized.
          # Never activate/re-read its parent during this wait.
          fresh<-Filter(function(x)!x$targetId%in%vapply(targets,function(z)z$targetId,character(1)),current)
          known<-Filter(function(x)identical(gulab_erp_project_url_order(requisition_text(x$url)),order)||(!child_expected&&identical(x$targetId,t$targetId)),current)
          candidates<-c(fresh,Filter(function(x)!x$targetId%in%vapply(fresh,function(z)z$targetId,character(1)),known))
          candidates<-Filter(function(x)!x$targetId%in%inactive_tabs&&(!child_expected||!identical(x$targetId,t$targetId)),candidates)
          for(candidate in candidates){
            probe<-tryCatch(gulab_erp_project_tab_eval(gulab_erp_project_tab(browser,candidate$targetId),'probe',order,min(1,max(.2,left(stop)))),error=function(e)NULL)
            if(!is.null(probe)&&identical(paste(probe$bu,probe$req,sep='/'),order)){tried<-setdiff(tried,candidate$targetId);read_tab(candidate)}
          }
          if(has_rows()||length(setdiff(inactive_tabs,inactive_before))||left(poll_end)<.3)break
          Sys.sleep(min(.2,left(poll_end)))
        }
        if(child_expected&&!has_rows()&&!length(setdiff(inactive_tabs,inactive_before)))why<-c(why,'native_detail_not_ready')
        break
      }
      if(!opened){unopened<-c(unopened,order);break}
      if(child_expected)break
    }
    if(nzchar(direct_id)){try(browser$owner$Target$closeTarget(targetId=direct_id),silent=TRUE);attr(browser$owner,'gulab_erp_last_target')<-NULL}
    overlay<-gulab_erp_project_overlay(records,order,snapshots);records<-overlay$records;found<-found+overlay$found
    if(length(snapshots))read<-read+1L
    if(isTRUE(overlay$partial))partial<-c(partial,order)
    if(!has_rows()||isTRUE(overlay$conflict))failed<-c(failed,order)
    info[[order]]<-list(tabs=names(snapshots),reason=unique(why),inactive_tabs=inactive_tabs,partial=overlay$partial,conflict=overlay$conflict)
    if(!has_rows()&&any(c('erp_tab_inactive','headless_erp_connection')%in%why))attr(browser$owner,'gulab_erp_needs_reconnect')<-TRUE
    if(left()<.3)timed_out<-TRUE
  }
  pending<-unique(vapply(Filter(function(r)!grepl('^[0-9]{7}$',requisition_text(r$project))||isTRUE(r$project_partial)||isTRUE(r$project_conflict),records),function(r)requisition_text(r$erp),character(1)))
  list(browser=browser,records=records,read=read,found=found,available=sum(vapply(records,function(r)grepl('^[0-9]{7}$',requisition_text(r$project)),logical(1))),failed=unique(failed),partial=unique(partial),unopened=unique(unopened),pending=pending,info=info,timed_out=timed_out,remaining=setdiff(orders,names(info)))
}
gulab_erp_sync_read_orders_only <- gulab_erp_sync_read
gulab_erp_sync_read <- function(browser) {
  result<-gulab_erp_sync_read_orders_only(browser)
  projects<-tryCatch(gulab_erp_sync_projects(result$browser,result$records),error=function(e)list(browser=result$browser,records=result$records,found=0L,available=0L,pending=character(),failed=character(),partial=character(),unopened=character(),remaining=character(),timed_out=FALSE,error=conditionMessage(e)))
  result$browser<-projects$browser;result$records<-projects$records;result$project_result<-projects
  result
}
gulab_erp_sync_plan_without_tab_notes <- gulab_erp_sync_plan
gulab_erp_sync_plan <- function(df,records,defaults,store) {
  plan<-gulab_erp_sync_plan_without_tab_notes(df,records,defaults,store)
  for(key in names(plan$entries)){
    entry<-plan$entries[[key]]
    if(isTRUE(entry$source$project_partial)){
      entry$note<-paste(entry$note,requisition_text(entry$source$project_note))
      if(identical(entry$kind,'New')){
        entry$ready<-FALSE
        if(!is.null(entry$row))for(n in intersect(c('Project','Funding Source','FundingSource'),names(entry$row)))entry$row[[n]]<-''
      }
      plan$entries[[key]]<-entry
      if(!is.null(plan$preview)&&nrow(plan$preview)){
        hit<-which(plan$preview[['ERP Requisition']]==entry$source$erp&plan$preview$Line==requisition_text(entry$source$line))
        if(length(hit)){plan$preview$Note[hit]<-entry$note;if(identical(entry$kind,'New'))plan$preview$Project[hit]<-''}
      }
    }
  }
  plan
}
# End GuLab ERP native tab integration





gulab_erp_read_pos <- function(browser, df, progress = function(v, d) NULL) {
  # gulab_po_fast: a page with no PO is given up after a few seconds. po_read_debug: pages that cannot be read are saved to logs\po_read_debug.txt.
  stage <- c("Approved", "PO(s) Created", "PO(s) Dispatched", "Partially Dispatched", "Partially Received", "Received", "PO(s) Partially Completed", "PO(s) Completed")
  bu <- trimws(as.character(df[["ERP Business Unit"]])); id <- trimws(as.character(df[["ERP Requisition ID"]]))
  ok <- !is.na(id) & nzchar(id) & !is.na(bu) & nzchar(bu) & as.character(df[["Status"]]) %in% stage
  keys <- unique(paste(bu[ok], id[ok], sep = "/")); keys <- utils::head(keys, 200L)
  if (!length(keys)) return(list(found = list(), rows = data.frame(), note = "No requisitions with an ERP requisition ID in an ordering status."))
  targets <- gulab_erp_project_targets(browser); if (!length(targets)) stop("No ERP tab is open. Use Reconnect ERP.")
  site <- sub("^https://@@erp_host_rx@@/ps[cp]/([A-Za-z0-9_]+)/.*$", "\\1", as.character(targets[[1L]]$url), perl = TRUE)
  if (!grepl("^[A-Za-z0-9_]+$", site)) site <- "@@erp_site@@"
  js <- gulab_erp_po_extract_js
  item_of <- function(key) { p <- strsplit(key, "/", fixed = TRUE)[[1L]]; i <- which(bu == p[1L] & id == p[2L])[1L]; if (is.na(i)) "" else as.character(df[["Item Description"]][i]) }
  found <- list(); rows <- list(); dbg_n <- 0L
  add <- function(key, result, r = NULL) {
    one <- function(v) if (!is.null(v) && length(v)) paste(v, collapse = ", ") else ""
    rows[[length(rows) + 1L]] <<- data.frame(key = key, item = item_of(key), result = result, po = one(r$po), po_status = one(r$status), supplier = one(r$supplier), saved = "", stringsAsFactors = FALSE)
  }
  for (i in seq_along(keys)) {
    part <- strsplit(keys[i], "/", fixed = TRUE)[[1L]]; progress((i - 1) / length(keys), paste0(i, " of ", length(keys), ": ", keys[i]))
    if (length(part) != 2L || !grepl("^[0-9]+$", part[1L]) || !grepl("^[0-9]+$", part[2L])) { add(keys[i], "Skipped: invalid ID"); next }
    url <- paste0("https://@@erp_host@@/psc/", site, "/EMPLOYEE/ERP/c/PV_MOB_MENU.PV_PO_LINE_INQ_FL.GBL?Page=PV_PO_LINE_INQ_FL&Action=U&BUSINESS_UNIT=", part[1L], "&REQ_ID=", part[2L])
    # gulab_po_visible: the page is opened in the background (the Chrome window does not jump to it); falls back to a normal tab if this Chrome refuses
    tid <- tryCatch(browser$owner$Target$createTarget(url = url, background = TRUE, timeout_ = 10)$targetId, error = function(e) tryCatch(browser$owner$Target$createTarget(url = url, timeout_ = 10)$targetId, error = function(e2) NULL))
    if (is.null(tid)) { add(keys[i], "Page did not open"); next }
    text <- ""; last <- ""; same <- 0L; state <- ""
    tryCatch({
      tab <- gulab_erp_project_tab(browser, tid)
      for (k in 1:30) {
        Sys.sleep(0.6); text <- tryCatch(as.character(tab$Runtime$evaluate(expression = js, returnByValue = TRUE, timeout_ = 5)$result$value), error = function(e) "")
        if (!grepl(part[2L], text, fixed = TRUE)) next
        if (grepl("PO Number|PO information", text)) { Sys.sleep(0.5); text <- as.character(tab$Runtime$evaluate(expression = js, returnByValue = TRUE, timeout_ = 5)$result$value); break }
        if (grepl("Requisition Lines", text, fixed = TRUE) && grepl("Line Number", text, fixed = TRUE)) { if (identical(text, last)) same <- same + 1L else same <- 0L; last <- text; if (same >= 10L) break }
      }
      state <- tryCatch(as.character(tab$Runtime$evaluate(expression = "document.visibilityState + ' / ' + document.readyState + ' / text length ' + (document.body ? document.body.innerText.length : 0)", returnByValue = TRUE, timeout_ = 5)$result$value), error = function(e) "")
    }, error = function(e) NULL)
    try(browser$owner$Target$closeTarget(targetId = tid, timeout_ = 3), silent = TRUE)
    r <- gulab_erp_parse_po(text)
    if (length(r$po)) { found[[keys[i]]] <- r; add(keys[i], "PO found", r); next }
    no_po <- grepl("Requisition Lines", text, fixed = TRUE) && grepl("Line Number", text, fixed = TRUE)
    if (no_po) {
      add(keys[i], "No PO yet")
      if (dbg_n < 3L) { dbg_n <- dbg_n + 1L; try({ dd <- file.path(getwd(), "logs"); dir.create(dd, showWarnings = FALSE, recursive = TRUE); cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), keys[i], "| NO PO sample | tab state:", state, "\n", substr(gsub("\r", "", text), 1, 1500), "\n----------\n", file = file.path(dd, "po_read_debug.txt"), append = TRUE, sep = " ") }, silent = TRUE) }
      next
    }
    add(keys[i], if (grepl("sign in|log in|session|expired", text, ignore.case = TRUE)) "ERP session expired: use Reconnect ERP" else "Could not read the page")
    try({ dd <- file.path(getwd(), "logs"); dir.create(dd, showWarnings = FALSE, recursive = TRUE); cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), keys[i], "| page text chars:", nchar(text), "\n", substr(gsub("\r", "", text), 1, 1500), "\n----------\n", file = file.path(dd, "po_read_debug.txt"), append = TRUE, sep = " ") }, silent = TRUE)  # po_read_debug
  }
  progress(1, "Done")
  rows <- if (length(rows)) do.call(rbind, rows) else data.frame()
  n_none <- if (nrow(rows)) sum(rows$result == "No PO yet") else 0L
  n_bad <- nrow(rows) - length(found) - n_none
  list(found = found, rows = rows, note = paste0("Read ", nrow(rows), " requisition(s): ", length(found), " with a PO, ", n_none, " with no PO yet", if (n_bad > 0) paste0(", ", n_bad, " could not be read") else "", "."))
}

