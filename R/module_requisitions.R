# Gu Lab Requisitions 1.3 - managed funding projects, budgets and inline project selection.
# Based on the supplied COH ERP training material; this module records manual
# updates. One record represents one item/service line. It never submits to ERP.
GULAB_REQUISITIONS_VERSION <- "1.0"

requisition_priorities <- c("Low","Medium","High")
requisition_statuses <- c("Requested","Needs Info","Open","Pending","Approved","PO(s) Created","PO(s) Dispatched","Partially Dispatched","Partially Received","Received","PO(s) Partially Completed","PO(s) Completed","Canceled","Denied","Merged")
# ERP is the source of truth: a status the app does not know yet is added to the list (and remembered), never rejected.
requisition_statuses_base <- requisition_statuses
gulab_erp_extra_file <- function() file.path(if (exists("DATA_ROOT")) DATA_ROOT else "data", "system", "erp_extra_statuses.txt")
gulab_load_erp_statuses <- function() {
  f <- gulab_erp_extra_file()
  extra <- if (file.exists(f)) trimws(readLines(f, warn = FALSE, encoding = "UTF-8")) else character()
  extra <- extra[nzchar(extra)]
  requisition_statuses <<- unique(c(requisition_statuses_base, extra))
  invisible(requisition_statuses)
}
gulab_register_erp_status <- function(status) {
  status <- trimws(as.character(status)[1L])
  if (is.na(status) || !nzchar(status)) return(invisible(FALSE))
  gulab_load_erp_statuses()
  if (status %in% requisition_statuses) return(invisible(FALSE))
  f <- gulab_erp_extra_file()
  try({ dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); cat(status, "\n", file = f, sep = "", append = TRUE) }, silent = TRUE)
  requisition_statuses <<- unique(c(requisition_statuses, status))
  invisible(TRUE)
}
gulab_load_erp_statuses()

# v1.4.20: "Open" is an ERP status. A request made in the Hub and not yet in ERP is now "Requested".
# One-time rename: Open rows with no ERP requisition number were Hub requests.
requisition_status_migrate <- function(data_root, backup_root) {
  path <- file.path(data_root, "workflow", "Requisitions.xlsx")
  if (!file.exists(path)) return(invisible(0L))
  df <- tryCatch(read_first_sheet(path), error = function(e) NULL)
  if (is.null(df) || !is.data.frame(df) || !"Status" %in% names(df)) return(invisible(0L))
  txt <- function(n) if (n %in% names(df)) { v <- trimws(as.character(df[[n]])); v[is.na(v)] <- ""; v } else rep("", nrow(df))
  hit <- which(txt("Status") == "Open" & !nzchar(txt("ERP Requisition ID")) & !nzchar(txt("ERP Requisition")))
  if (!length(hit)) return(invisible(0L))
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  dir.create(file.path(backup_root, "status_requested", stamp), recursive = TRUE, showWarnings = FALSE)
  file.copy(path, file.path(backup_root, "status_requested", stamp, basename(path)), overwrite = TRUE)
  df <- strip_internal_columns(df)
  df[["Status"]][hit] <- "Requested"
  write_module_file(df, path, "Requisitions")
  invisible(length(hit))
}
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
requisition_tracking_columns <- c("Linked Orders","Lead Time Days","Lead Time Basis","ERP Buyer","ERP Ship To","ERP Item Category","ERP Requisition Date","ERP Requisition Name","ERP Requester","ERP Budget Status","ERP Requisition Total","Total Price", "Import Key", "Import Source", "Imported At", "ERP Business Unit", "Created By", "History Revisions", "Request Category", "Supplier", "Physical State", "Approval Date",
  "Status Updated At", "Status Note", "Status History", "Item Type", "Purchase Channel",
  "Item Master ID", "Package / Specification", "Needed By", "Deliver To", "Delivery Location",
  "Ship To", "Quote / Document Link", "Rush Requested", "Rush Reason", "ERP Requisition ID",
  "ERP Line", "Supplier Order Number", "Purchase Order(s)", "Attachments", "PO Date", "PO Status", "PO Supplier ID", "PO Supplier Name",
  "Expected Delivery", "Quantity Received", "GL Business Unit", "Account", "Fund", "Department",
  "Operating Unit", "PC Business Unit", "Project", "Activity", "Contract ID", "Serial Number",
  # v1.4.47 (Phase 2): read-only original-request snapshot, split / merge links and the stock-in link. All are added to old workbooks automatically.
  "Original Item Description", "Original Supplier Item", "Original Quantity", "Original Requester", "Original Request Date",
  "Split From ID", "Merged Group", "Stocked Flag", "Stock Table", "Stock Item ID")

requisition_text <- function(x, default = "") {
  if (is.null(x) || !length(x) || is.na(x[1])) return(default)
  trimws(as.character(x[1]))
}
requisition_value <- function(row, name) {
  if (is.null(row) || !is.data.frame(row) || !nrow(row) || !name %in% names(row)) return("")
  requisition_text(row[[name]])
}
requisition_legacy_reference_columns <- function(columns) {
  key <- tolower(gsub("[^[:alnum:]]", "", columns))
  columns[key %in% c("po", "ponumber", "ponumbers", "pono", "poid", "purchaseorder", "purchaseorderid",
    "purchaseordernumber", "purchaseordernumbers", "poreference", "poline", "polinenumber", "polineid", "erpreference")]
}
requisition_archive_po <- function(df, stamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S")) {
  if (!is.data.frame(df)) stop("Requisitions data must be a data frame.")
  columns <- requisition_legacy_reference_columns(names(df))
  if (!length(columns)) return(df)
  if (!"Status History" %in% names(df)) df[["Status History"]] <- rep("", nrow(df))
  for (i in seq_len(nrow(df))) {
    entries <- vapply(columns, function(nm) {
      raw <- as.character(df[[nm]][i])
      if (is.na(raw) || !nzchar(trimws(raw))) "" else paste0(nm, ": ", raw)
    }, character(1))
    entries <- entries[nzchar(entries)]
    if (!length(entries)) next
    # Archive the complete mixed ERP Reference rather than guessing which ID
    # is a PO or an ERP requisition. Preserve original text and leading zeros.
    entry <- paste(c(paste(stamp, "System", "Archived legacy purchase references", sep = " | "), entries), collapse = "\n")
    old <- as.character(df[["Status History"]][i])
    df[["Status History"]][i] <- if (is.na(old) || !nzchar(old)) entry else paste0(old, "\n", entry)
  }
  df[, !names(df) %in% columns, drop = FALSE]
}
requisition_num <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.-]", "", requisition_text(x))))
requisition_date <- function(x) {
  value <- requisition_text(x)
  if(!nzchar(value)) return("")
  if(exists("funding_parse_dates",mode="function")) {
    parsed <- funding_parse_dates(value)[1L]
    if(!is.na(parsed)) return(as.character(parsed))
  } else for(fmt in c("%Y-%m-%d","%m/%d/%Y","%Y%m%d")) {
    parsed <- suppressWarnings(as.Date(value,format=fmt))
    if(!is.na(parsed)) return(as.character(parsed))
  }
  stop("Choose a valid date, for example 2026-10-29.")
}
ensure_requisition_columns <- function(df) {
  if (!is.data.frame(df)) stop("Requisitions data must be a data frame.")
  df <- requisition_archive_po(df)
  if (!"Funding Source" %in% names(df) && "FundingSource" %in% names(df)) df[["Funding Source"]] <- df[["FundingSource"]]
  base <- c("Record ID", "Requisition Name / Internal P_ID", "Request Date", "Order Date", "Received Date",
    "Status", "Batch", "Requester", "Requisition Originator", "Request Type", "Item Link", "Priority",
    "Header Comments", "Funding Source", "Item Description", "Supplier / Vendor", "Supplier Location",
    "Supplier Item #", "Manufacturer", "Manufacturer Item #", "UNSPSC Category", "Quantity",
    "Unit of Measure (UOM)", "Price Per UOM", "Notes")
  for (nm in unique(c(base, requisition_tracking_columns))) if (!nm %in% names(df)) df[[nm]] <- rep("", nrow(df))
  if (!".row_id" %in% names(df)) df$.row_id <- seq_len(nrow(df))
  df <- requisition_snapshot_backfill(df)
  df
}
requisition_is_admin <- function(store) has_permission(store, "Manage Requisitions")
requisition_can_delete <- function(store) has_permission(store, "Manage Requisitions") && has_permission(store, "Manage Users")  # gulab_req_delete: Super Admin only
requisition_actor <- function(store) normalize_login_name(store$access_profile()$username)
requisition_is_owner <- function(row, store) {
  if (is.null(row)) return(FALSE)
  actor <- requisition_actor(store)
  nzchar(actor) && actor %in% normalize_login_name(c(requisition_value(row, "Requester"), requisition_value(row, "Created By")))
}
requisition_people_directory <- function(store) {
  known <- site_cfg("known_users",data.frame(id=character(),label=character(),stringsAsFactors=FALSE))
  empty <- known
  if (is.null(store)) return(empty)
  users <- tryCatch(get_sheet(store, "User_Access"), error = function(e) NULL)
  if (!is.null(users) && all(c("User ID", "User Name") %in% names(users))) {
    id <- as.character(users[["User ID"]]); name <- as.character(users[["User Name"]])
    id[is.na(id)] <- ""; name[is.na(name)] <- ""
    id <- normalize_login_name(id); name <- trimws(name)
    labels <- ifelse(nzchar(name) & tolower(name) != id, paste0(name, " (", id, ")"), id)
    keep <- nzchar(id) & !duplicated(id)
    empty <- data.frame(id = id[keep], label = labels[keep], stringsAsFactors = FALSE)
  }
  profile <- store$access_profile()
  actor <- normalize_login_name(profile$username)
  if (nzchar(actor) && !actor %in% empty$id) {
    name <- requisition_text(profile$display_name, actor)
    empty <- rbind(empty, data.frame(id = actor,
      label = if (tolower(name) == actor) actor else paste0(name, " (", actor, ")")))
  }
  missing <- !known$id %in% empty$id
  empty <- rbind(empty,known[missing,,drop=FALSE])
  empty
}
requisition_person_labels <- function(values, store = NULL) {
  values <- as.character(values); values[is.na(values)] <- ""
  people <- requisition_people_directory(store)
  index <- match(normalize_login_name(values), people$id)
  known <- !is.na(index) & nzchar(trimws(values))
  values[known] <- people$label[index[known]]
  values
}
requisition_person_input <- function(id, label, value = "", store = NULL, optional = FALSE) {
  people <- requisition_people_directory(store)
  value <- requisition_text(value)
  index <- match(normalize_login_name(value), people$id)
  if (nzchar(value) && !is.na(index)) {
    # Keep existing account spelling in the stored value until explicitly changed.
    people$id[index] <- value
  } else if (nzchar(value)) people <- rbind(people, data.frame(id = value, label = value))
  choices <- stats::setNames(people$id, people$label)
  choices <- c(stats::setNames("", if (optional) "Not yet recorded" else "Select end user"), choices)
  selectizeInput(id, label, choices = choices, selected = value, width = "100%",
    options = list(create = TRUE, persist = FALSE, placeholder = "Select a person or enter a COH login"))
}

requisition_queue_views <- c("My requests","Orders handled by me","Project needs review","Legacy records","Unfulfilled requisitions","My unfulfilled requisitions","Delivery follow-up","Missing expected delivery")
# One status per line, several can be ticked together (empty = all requests).
requisition_queue_choices <- function() list(Status = as.list(requisition_statuses), View = as.list(requisition_queue_views))
requisition_queue_input <- function(id, selected = NULL) selectizeInput(id, NULL, choices = requisition_queue_choices(), selected = selected, multiple = TRUE, width = "100%",
  options = list(placeholder = "All requests", plugins = list("remove_button"), closeAfterSelect = FALSE))
# ---- Request <-> order links -------------------------------------------------------------
requisition_link_split <- function(x) {
  x <- unlist(strsplit(paste(as.character(x), collapse = ";"), "[;,\n]+"))
  x <- trimws(x); unique(x[nzchar(x)])
}
requisition_order_key <- function(df) {
  id <- trimws(as.character(df[["ERP Requisition ID"]])); id[is.na(id)] <- ""
  bu <- trimws(as.character(df[["ERP Business Unit"]])); bu[is.na(bu)] <- ""
  ifelse(nzchar(id), paste0(ifelse(nzchar(bu), paste0(bu, "/"), ""), id), "")
}
# Orders a request can be merged into: one entry per ERP requisition, described by project, items and status.
requisition_order_choices <- function(df, exclude_record = "") {
  if (!nrow(df)) return(character())
  key <- requisition_order_key(df)
  keep <- nzchar(key) & as.character(df[["Record ID"]]) != exclude_record & !as.character(df$Status) %in% c("Requested", "Merged")
  if (!any(keep)) return(character())
  d <- df[keep, , drop = FALSE]; k <- key[keep]
  proj <- requisition_project_info(d)$Project
  out <- vapply(unique(k), function(one) {
    i <- which(k == one)
    items <- unique(trimws(as.character(d[["Item Description"]][i]))); items <- items[nzchar(items)]
    p <- unique(proj[i]); p <- p[nzchar(p)]
    txt <- paste0(one, if (length(p)) paste0(" | Project ", paste(p, collapse = ", ")) else "", " | ", as.character(d$Status[i[1]]),
      " | ", length(i), if (length(i) == 1L) " line" else " lines",
      if (length(items)) paste0(": ", substr(paste(items, collapse = "; "), 1, 70)) else "")
    txt
  }, character(1))
  stats::setNames(names(out), unname(out))[order(names(out), decreasing = TRUE)]
}
requisition_linked_requests <- function(df, row) {
  key <- requisition_order_key(row)[1]
  if (!nzchar(key) || !"Linked Orders" %in% names(df)) return(df[0, , drop = FALSE])
  hit <- vapply(as.character(df[["Linked Orders"]]), function(x) key %in% requisition_link_split(x), logical(1))
  df[hit & !is.na(hit), , drop = FALSE]
}
# Tooltip text for the "!" flag on the Status cell (reason for Canceled / Denied, target orders for Merged).
requisition_status_tips <- function(df) {
  if (!nrow(df)) return(list())
  st <- as.character(df$Status); st[is.na(st)] <- ""
  note <- as.character(df[["Status Note"]]); note[is.na(note)] <- ""
  lk <- if ("Linked Orders" %in% names(df)) as.character(df[["Linked Orders"]]) else rep("", nrow(df)); lk[is.na(lk)] <- ""
  tip <- ifelse(st %in% c("Canceled", "Denied"), paste0(st, ": ", ifelse(nzchar(trimws(note)), trimws(note), "no reason recorded")),
    ifelse(st == "Needs Info", paste0("Needs Info: ", ifelse(nzchar(trimws(note)), trimws(note), "the buyer asked for more information")),
    ifelse(st == "Merged", paste0("Merged into ", ifelse(nzchar(lk), lk, "(no order linked)"), ifelse(nzchar(trimws(note)), paste0(" - ", trimws(note)), "")), "")))
  id <- as.character(df[["Record ID"]])
  keep <- nzchar(tip) & nzchar(id)
  as.list(stats::setNames(tip[keep], id[keep]))
}
requisition_status_flag_callback <- function(df, display) {
  sc <- match("Status", names(display)); ic <- match("Record ID", names(display))
  if (is.na(sc) || is.na(ic)) return("")
  tips <- requisition_status_tips(df)
  json <- if (length(tips)) as.character(jsonlite::toJSON(tips, auto_unbox = TRUE)) else "{}"
  st <- as.character(df$Status); st[is.na(st)] <- ""; id <- as.character(df[["Record ID"]])
  amber <- id[st == "Needs Info" & nzchar(id)]
  amber_json <- if (length(amber)) as.character(jsonlite::toJSON(as.list(stats::setNames(rep(TRUE, length(amber)), amber)), auto_unbox = TRUE)) else "{}"
  paste0("if(window.gulabStatusFlags){window.gulabStatusFlags(table,", json, ",", sc - 1L, ",", ic - 1L, ",", amber_json, ");}")
}
requisition_person_name <- function(values, store = NULL) {
  lab <- requisition_person_labels(values, store)
  trimws(sub("\\s*\\([^()]*\\)\\s*$", "", lab))
}
# Ship to: a drop-down of people (by name) that still accepts typed text; defaults to the person filling in the request.
requisition_shipto_input <- function(id, label, value = "", store = NULL, requester = "") {
  value <- requisition_text(value)
  if (!nzchar(value)) value <- requisition_person_name(requester, store)
  if (!nzchar(value)) value <- "@@ship_to@@"
  people <- tryCatch(requisition_people_directory(store), error = function(e) NULL)
  names_all <- if (is.null(people) || !nrow(people)) character() else unique(requisition_person_name(people$id, store))
  names_all <- sort(names_all[nzchar(names_all)])
  if (nzchar(value) && !value %in% names_all) names_all <- c(value, names_all)
  selectizeInput(id, label, choices = c(stats::setNames("", "Select a person or type a name"), stats::setNames(names_all, names_all)),
    selected = value, width = "100%", options = list(create = TRUE, persist = FALSE, placeholder = "Select a person or type a name"))
}

requisition_can_edit <- function(row, store) {
  requisition_is_owner(row, store) && requisition_value(row, "Status") %in% c("Requested", "Needs Info", "Open", "Pending")
}
requisition_date_input <- function(id, label, value = "") {
  value <- tryCatch(requisition_date(value), error=function(e) "")
  control <- shiny::dateInput(id,label,value=if(nzchar(value)) as.Date(value) else NULL,
    format="yyyy-mm-dd",language="en",autoclose=TRUE,width="100%")
  # Explicit empty initial value keeps unknown receipt/delivery dates blank.
  if(!nzchar(value)) for(i in seq_along(control$children)) {
    child <- control$children[[i]]
    if(inherits(child,"shiny.tag") && identical(child$name,"input")) control$children[[i]]$attribs[["data-initial-date"]] <- ""
  }
  for(i in seq_along(control$children)) {
    child <- control$children[[i]]
    if(inherits(child,"shiny.tag") && identical(child$name,"input")) control$children[[i]]$attribs$placeholder <- "YYYY-MM-DD"
  }
  control
}
requisition_form_panel <- function(content) div(style = "max-height:68vh;overflow-y:auto;padding-right:6px", content)
requisition_choices <- function(choices, current, legacy = FALSE) {
  if (legacy && !nzchar(current)) return(c("Not specified (legacy)" = "", choices))
  if (nzchar(current) && !current %in% choices) return(c(choices, setNames(current, paste0("Legacy: ", current))))
  choices
}
requisition_project_default <- function(row) {
  if (exists("funding_request_project", mode = "function")) return(funding_request_project(row))
  project <- requisition_value(row, "Project")
  if (nzchar(project)) return(project)
  legacy <- requisition_value(row, "Funding Source")
  if (!nzchar(legacy)) legacy <- requisition_value(row, "FundingSource")
  if (grepl("^[0-9]{7}$", legacy)) legacy else ""
}
requisition_option_defaults <- list(
  "Request Category" = c("Special Item Request", "Inventory", "Service Request"),
  "Supplier / Vendor" = c("1 PLUS CARES INC (0000026880)", "1000 BULBS.COM (0000012261)", "10056807 MANITOBA INC OA WEB WIZARDS (0000007921)", "10X GENOMICS INC (0000017369)", "1105 MEDIA INC (0000028856)", "125 EMS HOTEL LLC (0000025001)", "19TH HOLE GOLF PRODUCTIONS (0000026254)", "1CLICK CHEMISTRY INC (0000022630)", "1ST RESPONSE SAFETY & COMPLIANCE LLC (0000028125)", "2010 OFFICE FURNITURE INC (0000027905)", "22 MILES INC (0000020670)", "24 CARROTS LLC (0000000005)", "24 HOUR FITNESS USA LLC (0000023614)", "270 ARTS INC (0000000008)", "2-90 SIGN SYSTEMS (0000000002)", "2BIND GMBH (0000029540)", "340B HEALTH (0000008698)", "3500 KELVIN LC (0000029388)", "3BRAIN US LLC (0000029727)", "3D IMAGING DRUG DESIGN & DEVELOPMENT LLC (0000000012)", "3DR LABS LLC (0000021937)", "3M CORPORATION (0000000015)"),
  "Supplier Location" = character(),
  "UNSPSC Category" = c("Med/surg instrument maintenance/repair - 85161503", "Sequenced delivery service - 73151505", "Glutaraldehyde antiseptic - 51472002", "Human tissue dressing or skin grafts - 42312702", "General surgical instruments - 42296802", "Surgical robotic systems - 42296219", "Surgical Clamp/Forcep/Ligator Access - 42291808", "Needle/sharps disposal containers/carts - 42192802", "APPAREL - APPAREL", "BENEFITS- DISABILITY - BEN- DISABILITY", "BENEFITS- EMPLOYEE - BEN- EMPLOYEE", "BENEFITS- INSURANCE HEALTH - BEN- INS HEALTH", "BENEFITS- INSURANCE LIFE - BEN- INS LIFE", "BENEFITS- PENSION & RETIREMENT - BEN- PENSION & RET", "BENEFITS- RELOCATION - BEN- RELOCATION", "BENEFITS- WORKERS COMPENSATION INS - BEN- WKRS COMP INS", "CAPITAL EQUIPMENT DISCRETE - CAPITAL EQUIPMENT", "CLEANING SUPPLIES - CLEANING SUPPLIES", "COMMEMORATIVE ITEM - COMMEMORATIVE ITEM", "CONSULTING - CONSULTING", "CONTRACT SERVICES - PRINT - CONTRACT SVC-PRINT", "CONTRACT SERVICES - CONTRACT SVCS", "DUES/SUBSCRIPTIONS - DUES-SUBSCRIPTIONS", "EVENT SERVICES - EVENT SERVICES", "IMPLANTS - IMPLANTS", "INSURANCE - INSURANCE", "LAB SUPPLIES - LAB SUPPLIES", "LEASES AND RENTALS - LEASES AND RENTALS", "LEGAL FEES - LEGAL FEES", "LICENSES/TAXES - LICENSES-TAXES", "MARKETING - MARKETING", "MEDICAL GASES - MEDICAL GASES", "MEDICAL SUPPLIES - MEDICAL SUPPLIES", "MINOR EQUIPMENT - MINOR EQUIPMENT", "OFFICE SUPPLIES - OFFICE SUPPLIES", "PHARMACEUTICALS - PHARMACEUTICALS", "POSTAGE/COURIER - POSTAGE-COURIER", "PRINTED MATERIALS - PRINTED MATERIALS", "PROFESSIONAL FEES-REGISTRY - PROF FEES-REGISTRY", "PROFESSIONAL FEES - PROFESSIONAL FEES", "RADIOACTIVE MATERIALS - RADIOACTIVE MATLS", "RECRUITMENT - RECRUITMENT", "REGISTRY/STAFFING - REGISTRY-STAFFING", "REPAIRS AND MAINTENANCE - REPAIRS AND MAINT", "SERVICE FEES - SERVICE FEES", "SOFTWARE/HARDWARE - SOFTWARE-HARDWARE", "ACTIVITY COMMITTEE - ACTIVITY COMMITTEE", "ASSIST PROGRAM - EAP - ASSIST PROG - EAP", "INSURANCE - GROUP LIFE - INS- GROUP LIFE", "LONG TERM DISABILITY - LT DISABILITY", "OUTSOURCED PRINTING - OUTSOURCED PRINTIN", "ART/DESIGN/GRAPHIC - ART-DESIGN-GRAPHIC", "CONTRACT SERVICES - OTHER - CONTRACT SVC-OTHER", "OUTSIDE LAB - OUTSIDE LAB", "PATIENT SERVICES - PATIENT SERVICES", "PHOTO/VIDEO - PHOTO-VIDEO", "PROFESSIONAL SERVICES - OTHER - PROF SVCS - OTHER", "TRANSPORTATION - TRANSPORTATION"),
  "UOM" = c("BX - Box", "CA - Case", "PC - Piece", "EA - Each", "BO - Bottle", "KT - Kit", "PK - Cello Pack", "PR - Pair", "CT - Carton", "5I - Standard Cubic Foot", "AM - Ampule", "BC - Bucket", "BD - Bundle", "BG - Bag", "BK - Book", "BL - Bale", "BR - Barrels", "CC - Cubic Centimeter", "CD - Carat", "CI - Cubic Inches", "CM - Centimeters", "CN - Can", "CO - Container", "CR - Cubic Meter", "CTR - Centiliter", "CYD - Cone Yard", "DA - Days", "DH - Miles", "DK - Kilometers", "DMR - Decimeter", "DP - Dozen Pair", "DR - Drum", "DZ - Dozen", "FO - Fluid Ounce", "FT - Feet", "GA - Gallon", "GJ - Dozen Pair", "GR - Gram", "GS - Gross", "H3 - Head Count", "HA - Hectare", "HF - Hundred Feet", "IN - Inches", "JR - Jar", "K6 - Kiloliter", "KG - Keg", "KI - Crate", "KN - Cone", "LB - Pound", "LF - Linear Foot", "LH - Labor Hours", "LI - Linear Inch", "LO - Lot", "LT - Long Tons", "LY - Layer UOM", "M2 - Square Meter", "MC - Master Carton", "ME - Milligram", "MI - Micrometer", "ML - Milliliters", "MM - Millimeters", "MO - Months", "MR - Meter", "NP - Inner Pack", "O1 - Master Case Purchasing", "OZ - Ounce - Av", "PD - Pad", "PF - Pallet (Lift)", "PP - Plate", "PT - Pint", "QT - Quart", "RE - Reel", "RL - Roll", "SE - Section", "SF - Square Feet", "SH - Sheet", "SL - Sleeve", "SO - Spool", "SP - Self Package", "ST - Short Tons", "SY - Square Yard", "T - Tonne (metric ton)", "TB - Tube", "TH - Thousand", "TO - Troy Ounces", "TT - Tote", "TY - Tray", "UN - Unit", "US - Dose", "V1 - Flat", "VI - Vial", "WK - Week", "WP - Pennyweight", "YD - Yard", "YR - Years"),
  "Physical State" = c("Liquid", "Powder", "Solid", "Tablets"),
  "Supplier" = c("Acros Organics", "Bio-Rad Laboratories, Inc.", "Boston BioProducts", "Cardinal Health, Inc.", "Fisher Scientific", "Invitrogen", "PharmCo Laboratories", "Roche Diagnostics", "Sigma-Aldrich Corporation", "The Clorox Company", "Thermo Fisher Scientific")
)

requisition_option_values <- function(store, field) {
  aliases <- list(
    `Request Category` = c("Request Type", "Requests_Type"),
    `Supplier / Vendor` = c("Enterprise Supplier/Vendor", "Supplier_Vendor"),
    `Supplier Location` = c("Supplier Location"),
    `UNSPSC Category` = c("UNSPSC Category", "UNSPSC_Category_Name"),
    UOM = c("UOM"), `Physical State` = c("Physical State"),
    Supplier = c("Preferred Lab Supplier", "Supplier"))
  control <- if (is.null(store)) NULL else tryCatch(get_sheet(store, "ControlTable"), error = function(e) NULL)
  column <- if (is.null(control)) character() else intersect(aliases[[field]], names(control))
  values <- if (length(column)) control[[column[1L]]] else requisition_option_defaults[[field]]
  values <- trimws(as.character(values)); unique(values[!is.na(values) & nzchar(values)])
}
requisition_option_labels <- function(values, field) {
  values <- as.character(values); values[is.na(values)] <- ""
  if (field == "UOM") return(sub("\\s+-\\s+.*$", "", values, perl = TRUE))
  if (field != "UNSPSC Category") return(values)
  # Separate the description from its code without cutting hyphens within names.
  exceptions <- c(
    "CONTRACT SERVICES - PRINT - CONTRACT SVC-PRINT" = "CONTRACT SERVICES - PRINT",
    "ASSIST PROGRAM - EAP - ASSIST PROG - EAP" = "ASSIST PROGRAM - EAP",
    "INSURANCE - GROUP LIFE - INS- GROUP LIFE" = "INSURANCE - GROUP LIFE",
    "CONTRACT SERVICES - OTHER - CONTRACT SVC-OTHER" = "CONTRACT SERVICES - OTHER",
    "PROFESSIONAL SERVICES - OTHER - PROF SVCS - OTHER" = "PROFESSIONAL SERVICES - OTHER")
  labels <- sub("\\s+-\\s+.*$", "", values, perl = TRUE)
  index <- match(values, names(exceptions)); known <- !is.na(index)
  labels[known] <- unname(exceptions[index[known]])
  labels
}
requisition_dropdown_choices <- function(values, current = "", field = "", blank = TRUE) {
  values <- unique(as.character(values)); values <- values[!is.na(values) & nzchar(values)]
  labels <- requisition_option_labels(values, field)
  current <- requisition_text(current)
  if (nzchar(current) && !current %in% values) {
    match_label <- which(tolower(labels) == tolower(requisition_option_labels(current, field)))
    if (length(match_label) == 1L) values[match_label] <- current else {
      values <- c(values, current); labels <- c(labels, requisition_option_labels(current, field))
    }
  }
  duplicated_label <- duplicated(labels) | duplicated(labels, fromLast = TRUE)
  labels[duplicated_label] <- paste0(labels[duplicated_label], " (", values[duplicated_label], ")")
  choices <- stats::setNames(values, labels)
  if (blank) choices <- c("Not specified" = "", choices)
  choices
}
requisition_option_input <- function(id, label, field, current = "", store = NULL, create = TRUE) {
  selectizeInput(id, label, choices = requisition_dropdown_choices(requisition_option_values(store, field), current, field),
    selected = requisition_text(current), width = "100%", options = list(create = create, persist = FALSE))
}
requisition_request_category <- function(row) {
  current <- requisition_value(row, "Request Category")
  if (nzchar(current)) return(current)
  legacy <- requisition_value(row, "Request Type")
  if (legacy %in% c("Special Item Request", "Inventory", "Service Request")) return(legacy)
  if (requisition_value(row, "Item Type") == "Service") return("Service Request")
  if (requisition_value(row, "Purchase Channel") == "Special Request") return("Special Item Request")
  "Buyer to determine"
}

requisition_category_guide <- function() {
  tags$details(style = "margin:8px 0 12px", tags$summary("Purchase categories: what should I choose?"),
    tags$dl(lapply(names(requisition_channel_help), function(category) tagList(
      tags$dt(category), tags$dd(requisition_channel_help[[category]])))))
}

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

requisition_collect_request <- function(input, prefix = "request", previous = NULL) {
  get <- function(key) input[[paste0(prefix, "_", key)]]
  text <- function(key) requisition_text(get(key))
  # Phase 2: a brand-new request needs only an item description or a product link; everything else may stay blank.
  minimal <- is.null(previous) && identical(prefix, "request")
  item_text <- text("item")
  if (minimal && !nzchar(item_text)) item_text <- requisition_item_from_link(text("link"))
  kind <- text("kind"); type <- text("type"); channel <- text("channel")
  if (minimal) {  # hidden / unopened inputs fall back to the standard defaults
    if (!kind %in% c("Goods", "Service")) kind <- "Goods"
    if (!type %in% requisition_types) type <- "Standard"
    if (!channel %in% requisition_channels) channel <- "Buyer to determine"
  }
  category <- text("category")
  if (!nzchar(category)) category <- if (!is.null(previous)) requisition_request_category(previous) else
    if (kind == "Service") "Service Request" else if (channel == "Special Request") "Special Item Request" else "Buyer to determine"
  if (!category %in% c("Buyer to determine", "Special Item Request", "Inventory", "Service Request") &&
      (is.null(previous) || category != requisition_request_category(previous))) stop("Select a supported request type.")
  special <- category %in% c("Special Item Request", "Service Request")
  if (category == "Service Request") kind <- "Service"
  if (category %in% c("Special Item Request", "Inventory")) kind <- "Goods"
  if (special) channel <- "Special Request"
  if (category == "Inventory") channel <- "COH Item Master"
  existing <- function(nm) if (is.null(previous)) "" else requisition_value(previous, nm)
  retained <- function(key, nm) if (is.null(get(key))) existing(nm) else text(key)
  vendor <- if (special) retained("vendor", "Supplier / Vendor") else
    if (is.null(get("suggested_vendor"))) retained("vendor", "Supplier / Vendor") else text("suggested_vendor")
  requester <- text("requester")
  if (!nzchar(requester) && !minimal) stop("Select the person who will use the item or service.")
  valid_kind <- kind %in% c("Goods", "Service") || (!is.null(previous) && identical(kind, requisition_value(previous, "Item Type")))
  valid_type <- type %in% requisition_types || (!is.null(previous) && identical(type, requisition_value(previous, "Request Type")))
  valid_channel <- channel %in% requisition_channels || (!is.null(previous) && identical(channel, requisition_value(previous, "Purchase Channel")))
  if (minimal && !nzchar(item_text)) stop("Enter an item description or paste a product link.")
  if (!nzchar(item_text) || !valid_kind || !valid_type || !valid_channel) stop("Enter an item description and select a valid item type, purchase channel and requisition type.")
  if (type == "Amount Only" && kind != "Service") stop("Amount Only is for services. Select Service as the item type.")
  if (type == "Bill Only" && kind != "Goods") stop("Bill Only is for goods already supplied and consumed.")
  qty <- if (kind == "Service") 1 else requisition_num(get("quantity"))
  unit <- if (kind == "Service") "EA" else text("unit")
  keep_unknown_quantity <- !is.null(previous) && !nzchar(text("quantity")) && !nzchar(existing("Quantity"))
  keep_unknown_unit <- !is.null(previous) && !nzchar(unit) && !nzchar(existing("Unit of Measure (UOM)"))
  if (minimal && kind == "Goods" && (is.na(qty) || !is.finite(qty) || qty <= 0)) qty <- NA_real_  # optional for a first request; the buyer can complete it
  if (kind == "Goods" && !minimal && ((!keep_unknown_quantity && (is.na(qty) || !is.finite(qty) || qty <= 0)) || (!keep_unknown_unit && !nzchar(unit)))) stop("Enter a positive quantity and the order unit (EA, box, case, pack, etc.).")
  price <- requisition_num(get("price"))
  if (nzchar(text("price")) && (is.na(price) || !is.finite(price) || price < 0)) stop("Total price must be a nonnegative number or blank.")
  priority <- text("priority"); if (minimal && !nzchar(priority)) priority <- "Medium"
  if (!priority %in% requisition_priorities &&
      (is.null(previous) || priority != requisition_value(previous, "Priority"))) stop("Select a valid priority.")
  project <- text("project")
  if (nzchar(project) && !grepl("^[0-9]{7}$", project) &&
      (is.null(previous) || project != requisition_value(previous, "Project")))
    stop("Enter the 7-digit Project number, for example 2014364, or leave it blank if unknown.")
  fields <- list("Request Category" = category,
    "Supplier" = if (special) retained("supplier", "Supplier") else existing("Supplier"),
    "Supplier Location" = if (special) retained("supplier_location", "Supplier Location") else existing("Supplier Location"),
    "UNSPSC Category" = if (special) retained("category_name", "UNSPSC Category") else existing("UNSPSC Category"),
    "Physical State" = if (kind == "Goods") retained("physical_state", "Physical State") else existing("Physical State"),
    "Requester" = requester, "Requisition Originator" = if(is.null(get("operator"))) existing("Requisition Originator") else text("operator"),
    "Request Date" = requisition_date(if(is.null(get("request_date"))) existing("Request Date") else get("request_date")), "Item Description" = item_text, "Item Type" = kind, "Request Type" = type,
    "Purchase Channel" = channel, "Quantity" = if (is.na(qty)) "" else as.character(qty),
    "Unit of Measure (UOM)" = unit, "Total Price" = if (is.na(price)) "" else as.character(round(price, 2)),
    "Price Per UOM" = if (is.na(price)) "" else as.character(round(price, 2) / if (is.finite(qty) && qty > 0) qty else 1),
    "Package / Specification" = text("spec"), "Supplier / Vendor" = vendor,
    "Supplier Item #" = text("catalog"), "Item Link" = text("link"),
    "Priority" = priority, "Deliver To" = text("recipient"), "Ship To" = if (is.null(get("ship"))) { if (nzchar(existing("Ship To"))) existing("Ship To") else "@@ship_to@@" } else text("ship"), "Delivery Location" = text("delivery"),
    "Project" = project, "Quote / Document Link" = text("document"),
    "Header Comments" = text("purpose"), "Notes" = text("notes"),
    "Item Master ID" = text("master"), "Manufacturer" = text("manufacturer"),
    "Manufacturer Item #" = text("manufacturer_item"), "Requisition Name / Internal P_ID" = text("name"))
  fields
}

requisition_progress_fields <- c(originator="Requisition Originator",erp="ERP Requisition ID",erp_line="ERP Line",
  supplier_order="Supplier Order Number",po="Purchase Order(s)",contract="Contract ID",serial="Serial Number",gl="GL Business Unit",
  account="Account",fund="Fund",department="Department",operating="Operating Unit",pc="PC Business Unit",activity="Activity")

requisition_collect_progress <- function(input, row) {
  fields <- lapply(names(requisition_progress_fields), function(key) { value <- input[[paste0("review_", key)]]; if(is.null(value)) requisition_value(row,requisition_progress_fields[[key]]) else requisition_text(value) })
  names(fields) <- unname(requisition_progress_fields)
  status <- requisition_text(input$review_status)
  if (!status %in% requisition_statuses && status != requisition_value(row, "Status")) stop("Select a supported tracking status.")
  note <- requisition_text(input$review_note)
  if (status %in% requisition_reason_statuses &&
      status != requisition_value(row, "Status") && !nzchar(note)) stop(requisition_reason_message(status))
  fields$Status <- status
  fields[["Status Note"]] <- note
  fields[["Expected Delivery"]] <- requisition_date(input$review_expected)
  if(!is.null(input$review_lead)) {
    lead <- requisition_text(input$review_lead)
    if(nzchar(lead)) requisition_estimate_delivery("2026-01-01",lead,requisition_text(input$review_lead_basis))
    fields[["Lead Time Days"]] <- lead
    fields[["Lead Time Basis"]] <- if(nzchar(lead)) requisition_text(input$review_lead_basis) else ""
  }
  fields[["Order Date"]] <- requisition_date(input$review_order_date)
  fields[["Received Date"]] <- requisition_date(input$review_received_date)
  received <- requisition_num(input$review_received)
  if (nzchar(requisition_text(input$review_received)) &&
      (is.na(received) || !is.finite(received) || received < 0)) stop("Quantity received must be a nonnegative number or blank.")
  fields[["Quantity Received"]] <- if (is.na(received)) "" else as.character(received)
  fields
}

requisition_validate_progress <- function(row,previous) {
  val <- function(nm) requisition_value(row,nm)
  status <- val("Status");qty <- requisition_num(val("Quantity"));received <- requisition_num(val("Quantity Received"))
  if(!is.na(received) && (!is.finite(received)||received<0)) stop("Received quantity must be nonnegative or blank.")
  if(!is.na(qty)&&!is.na(received)&&received>qty) stop("Received quantity cannot exceed the requested quantity.")
  if(identical(status,requisition_value(previous,"Status"))) return(invisible(TRUE))
  if(!status %in% requisition_statuses) stop("Select an ERP status.")
  if(!nzchar(val("Record ID"))) stop("This record has no internal Record ID.")
  if(status %in% c("Pending","Approved","PO(s) Created","PO(s) Dispatched","Partially Dispatched","Partially Received","Received","PO(s) Partially Completed","PO(s) Completed") && !nzchar(val("Requisition Originator"))) stop("Record the order operator before advancing its status.")
  if(status=="Partially Received" && !is.na(received) && (received<=0 || (!is.na(qty)&&received>=qty))) stop("A specified partial receipt must be greater than zero and less than the order quantity.")
  if(status=="Received" && !is.na(received) && (received<=0 || (!is.na(qty)&&received!=qty))) stop("A specified full receipt must equal the order quantity.")
  if(val("Request Type")=="Bill Only" && status %in% c("Pending","Approved","PO(s) Created","PO(s) Dispatched","Partially Dispatched","Partially Received","Received","PO(s) Partially Completed","PO(s) Completed") && !nzchar(val("Serial Number"))) stop("For Bill Only, record the serial number or enter N/A.")
  invisible(TRUE)
}
requisition_set_fields <- function(row, fields) {
  for (nm in names(fields)) {
    # The Original * snapshot is written once, at submission, and is never replaced afterwards.
    if (nm %in% requisition_snapshot_columns && nm %in% names(row) && nzchar(requisition_text(row[[nm]]))) next
    row[[nm]] <- fields[[nm]]
  }
  row
}
requisition_add_history <- function(row, actor, message) {
  stamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  old <- requisition_value(row, "Status History")
  entry <- paste(stamp, actor, requisition_value(row, "Status"), gsub("[\r\n]+", " ", message), sep = " | ")
  row[["Status History"]] <- paste(c(old, entry)[nzchar(c(old, entry))], collapse = "\n")
  row[["Status Updated At"]] <- stamp
  row
}
# Two-page "copy" icon shown beside a filled-in value; www/req-extras.js does the copying.
gulab_copy_button <- function(value, label = "") tags$button(type = "button", class = "copy-btn", `data-copy` = value, title = paste("Copy", label), `aria-label` = paste("Copy", label),
  HTML('<svg viewBox="0 0 16 16" width="13" height="13" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linejoin="round"><rect x="5.5" y="5.5" width="8" height="9" rx="1.3"/><path d="M10.5 3.5V3a1.3 1.3 0 0 0-1.3-1.3H3.8A1.3 1.3 0 0 0 2.5 3v8.2a1.3 1.3 0 0 0 1.3 1.3H4"/></svg>'))
requisition_detail_fields <- function(row, fields, store = NULL) {
  fields <- intersect(fields, names(row))
  items <- lapply(fields, function(nm) {
    value <- requisition_value(row, nm)
    label <- switch(nm, "Purchase Channel" = "Purchase category", "Requester" = "Requester / end user",
      "Requisition Originator" = "Entered By (ERP) / order operator", "Created By" = "Created in tracker by",
      "Request Category" = "Request type", "Request Type" = "ERP requisition type", "Total Price" = "Total price (USD)", "Price Per UOM" = "Unit price (derived)",
      "Original Item Description" = "Original item description", "Original Supplier Item" = "Original supplier item #", "Original Quantity" = "Original quantity",
      "Original Requester" = "Original requester", "Original Request Date" = "Original request date", "Split From ID" = "Split from request",
      "Merged Group" = "Merged group (same ERP order)", "Stock Table" = "Inventory table", "Stock Item ID" = "Inventory item", "Stocked Flag" = "Added to inventory", nm)
    if (nm %in% c("Requester", "Requisition Originator", "Created By", "Original Requester")) value <- requisition_person_labels(value, store)
    if (nm == "Total Price") value <- if (nzchar(requisition_value(row, "Total Price")) || nzchar(requisition_value(row, "Price Per UOM"))) currency_text(requisition_amounts(row)[1L]) else ""
    if (nm == "Request Category") value <- requisition_request_category(row)
    if (nm == "Unit of Measure (UOM)") value <- requisition_option_labels(value, "UOM")
    if (nm == "UNSPSC Category") value <- requisition_option_labels(value, "UNSPSC Category")
    if (!nzchar(value)) return(NULL)
    dii_wide <- nm %in% c("Item Description", "Notes", "Header Comments", "Status Note", "Quote / Document Link", "Item Link", "ERP Requisition Name", "Package / Specification", "Delivery Location", "Requisition Name / Internal P_ID") || nchar(value) > 28
    tags$span(class = paste("detail-inline-item", if (dii_wide) "wide"), tags$b(paste0(label, ":")), " ", tags$span(tags$span(style = "white-space:pre-wrap", value), gulab_copy_button(value, label)))
  })
  items <- Filter(Negate(is.null), items)
  if (length(items)) div(class = "detail-inline", items)
}
requisition_display <- function(df, store = NULL) {
  df <- requisition_fill_order_dates(df)
  fields <- c("Record ID", "Request Date", "Item Description", "Project", "Total Price", "Quantity", "Requester", "Requisition Originator", "Status", "Priority",
    "Order Date", "Expected Delivery", "Received Date", "Request Category", "Purchase Channel", "Unit of Measure (UOM)", "Supplier / Vendor", "Ship To", "ERP Requisition ID", "Linked Orders", "Quantity Received", "Purchase Order(s)")
  display <- df[, intersect(fields, names(df)), drop = FALSE]
  display[] <- lapply(display, function(x) { x <- as.character(x); x[is.na(x)] <- ""; x })
  names(display)[names(display) == "Purchase Order(s)"] <- "PO Number"
  display[["Request Category"]] <- vapply(seq_len(nrow(df)), function(i) requisition_request_category(df[i, , drop = FALSE]), character(1))
  if ("Unit of Measure (UOM)" %in% names(display)) display[["Unit of Measure (UOM)"]] <- requisition_option_labels(display[["Unit of Measure (UOM)"]], "UOM")
  project_info <- requisition_project_info(df)
  display[["Project"]] <- project_info$Project
  display[["Total Price"]] <- currency_text(requisition_amounts(df))
  display[["Total Price"]][!nzchar(replace(as.character(df[["Total Price"]]), is.na(df[["Total Price"]]), "")) & !nzchar(replace(as.character(df[["Price Per UOM"]]), is.na(df[["Price Per UOM"]]), ""))] <- ""
  if ("Purchase Channel" %in% names(display)) {
    display[["Purchase Channel"]][!nzchar(display[["Purchase Channel"]])] <- "Unspecified (legacy)"
    names(display)[names(display) == "Purchase Channel"] <- "Purchase category"
  }
  for (nm in intersect(c("Requester", "Requisition Originator"), names(display)))
    display[[nm]] <- requisition_person_labels(display[[nm]], store)
  names(display)[names(display) == "Requisition Originator"] <- "Order operator"
  names(display)[names(display) == "Request Category"] <- "Request type"
  erp_id <- as.character(df[["ERP Requisition ID"]]);erp_id[is.na(erp_id)] <- ""
  erp_unit <- as.character(df[["ERP Business Unit"]]);erp_unit[is.na(erp_unit)] <- ""
  display[["ERP Requisition"]] <- ifelse(nzchar(trimws(erp_id)),paste0(ifelse(nzchar(trimws(erp_unit)),paste0(erp_unit,"/"),""),erp_id),"")
  priority <- c("Record ID","Item Description","Project","Total Price","Status","Priority","ERP Requisition","PO Number","Request Date","Order Date","Quantity","Requester","Order operator")
  display <- display[,c(intersect(priority,names(display)),setdiff(names(display),priority)),drop=FALSE]
  for(nm in intersect(c("Request Date","Order Date","Needed By","Expected Delivery","Received Date"),names(display))) {
    dates <- funding_parse_dates(display[[nm]]);good <- !is.na(dates)
    display[[nm]][good] <- as.character(dates[good])
  }
  names(display) <- make.unique(names(display))
  display
}

requisition_default_columns <- function(columns) intersect(columns,c("Item Description","Project","Total Price","Status","Priority","ERP Requisition","PO Number","Quantity","Requester"))
requisition_column_rules <- function(display,selected=NULL) {
  columns<-names(display);visible<-if(is.null(selected))requisition_default_columns(columns)else unique(c("Item Description",as.character(selected)))
  visible<-intersect(visible,columns);hidden<-which(!columns %in% visible)-1L;shown<-which(columns %in% visible)-1L
  out<-list();po_col<-which(columns=="PO Number")-1L;if(length(po_col))out<-c(out,list(list(targets=po_col,width="104px")));if(length(hidden))out<-c(out,list(list(targets=hidden,visible=FALSE)))
  if(length(shown))out<-c(out,list(list(targets=shown,visible=TRUE)))
  out
}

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
      if (!requisition_is_admin(store) || !has_permission(store, "Manage Inventory")) return(NULL)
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
      if (!requisition_is_admin(store) || !has_permission(store, "View Funding Projects")) return(NULL)
      sm <- tryCatch(funding_budget_summary(funding_get_projects(store), df_all(), Sys.Date()), error = function(e) NULL)
      act <- if (!is.null(sm) && nrow(sm)) sm[sm$Status == "Active", , drop = FALSE] else NULL
      if (is.null(act) || !nrow(act)) return(NULL)
      div(class = "req-budgets", lapply(seq_len(nrow(act)), function(i) { pct <- suppressWarnings(as.numeric(act$Utilization[i])); if (is.na(pct)) pct <- 0
        span(class = paste("req-budget", if (pct >= 1) "is-over" else if (pct >= .8) "is-high"), title = paste(act$Period[i], "- fulfilled + pending, canceled excluded"),
          paste0(act[["Project ID"]][i], ": ", currency_text(act[["Used / committed"]][i]), " / ", currency_text(act[["Cycle Limit"]][i]), " (", as.integer(round(100 * pct)), "%)")) }))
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
      if (!requisition_is_admin(store) || !has_permission(store, "Manage Inventory")) return(NULL)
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
      if (!has_permission(store, "View Requisitions") || is.null(event$record_id)) return()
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
          if (requisition_is_admin(store) && has_permission(store, "Manage Inventory") &&
              requisition_value(row, "Status") %in% c("Partially Received", "Received", "PO(s) Completed", "PO(s) Partially Completed"))
            actionButton(ns("stock_open"), "Add to inventory", class = "btn-primary-soft"),
          if (requisition_can_delete(store)) actionButton(ns("delete_request"), "Delete request", class = "btn-danger-soft")),
        div(class = "drawer-body",
          p("Reporting project: ", requisition_project_info(row)$Project,
            if (nzchar(requisition_project_info(row)[["Project Issue"]])) paste0(" - ", requisition_project_info(row)[["Project Issue"]])),
          h3("Files"), uiOutput(ns("req_files")), req_att_drawer(ns, row, store),
          h3("Request"), requisition_detail_fields(row, c("Item Description", "Request Category", "Item Type", "Purchase Channel", "Request Type", "Quantity", "Unit of Measure (UOM)",
            "Package / Specification", "Total Price", "Price Per UOM", "Requester", "Priority",
            "Supplier / Vendor", "Supplier", "Physical State", "Supplier Item #", "Item Link", "Quote / Document Link", "Header Comments", "Notes"), store),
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
      if(!has_permission(store,"View Requisitions"))return()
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
      if (!has_permission(store, "View Requisitions")) return()
      funding_get_projects(store, fresh = TRUE)
      showModal(modalDialog(title = "New lab request", size = "l", requisition_form_panel(
        requisition_request_form(ns, recipient = requisition_text(store$access_profile()$display_name), requester = requisition_actor(store), store = store)),
        footer = tagList(modalButton("Cancel"), actionButton(ns("submit_request"), "Submit request", class = "btn-primary"))))
    })
    observeEvent(input$submit_request, {
      if (!has_permission(store, "View Requisitions")) return()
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

requisition_review_form <- function(ns, row, store, fid = "review_files") {
  val <- function(name) requisition_value(row, name)
  dates <- function(key, label, column) requisition_date_input(ns(paste0("review_",key)),label,val(column))
  tagList(
    div(class="req-editor-title", strong(val("Record ID")), span(val("Item Description"))),
    div(class="record-form-grid req-main-grid",
      textInput(ns("review_item"),"Item / service",val("Item Description")),
      funding_project_input(ns("review_project"),requisition_project_default(row),store),
      requisition_person_input(ns("review_requester"),"Requester / end user",val("Requester"),store),
      requisition_person_input(ns("review_originator"),"Order operator",val("Requisition Originator"),store,optional=TRUE),
      numericInput(ns("review_quantity"),"Quantity",requisition_num(val("Quantity")),min=.001),
      numericInput(ns("review_total"),"Total price (USD)",
        if(nzchar(val("Total Price")) || nzchar(val("Price Per UOM"))) requisition_amounts(row)[1L] else NA_real_,min=0,step=.01),
      selectInput(ns("review_status"),"Status",requisition_choices(requisition_statuses,val("Status"),TRUE),selected=val("Status")),
      textInput(ns("review_erp"),"ERP requisition ID",val("ERP Requisition ID"))),
    h4(class="req-section-heading","Purchase order and files folder"),
    div(class="record-form-grid",
      conditionalPanel(condition=sprintf("%s || ['PO(s) Created','PO(s) Dispatched','Partially Dispatched','Partially Received','Received','PO(s) Partially Completed','PO(s) Completed'].indexOf(input['%s'])>=0",tolower(as.character(nzchar(val("Purchase Order(s)")))),ns("review_status")),
        textInput(ns("review_po"),"Purchase order number(s) (once the PO is created)",val("Purchase Order(s)"),placeholder="e.g. 3000340223")),
      req_folder_ui(row)),
    h4(class="req-section-heading","Dates and delivery"),
    div(class="record-form-grid req-date-grid",
      dates("request_date","Request date","Request Date"),
      dates("order_date","Order date","Order Date"),
      dates("expected","Expected delivery","Expected Delivery"),
      numericInput(ns("review_lead"),"Lead Time Days",requisition_num(val("Lead Time Days")),min=0,max=3650,step=1),
      selectInput(ns("review_lead_basis"),"Lead time basis",requisition_lead_bases,selected=if(nzchar(val("Lead Time Basis")))val("Lead Time Basis")else "Calendar days"),
      actionButton(ns("review_apply_lead"),"Fill Expected Delivery",class="btn-secondary-soft"),
      dates("received_date","Received date","Received Date"),
      numericInput(ns("review_received"),"Quantity received",requisition_num(val("Quantity Received")),min=0),
      requisition_shipto_input(ns("review_ship"),"Ship to",val("Ship To"),store,val("Requester")),
      requisition_option_input(ns("review_unit"),"Unit / UOM","UOM",val("Unit of Measure (UOM)"),store)),
    textAreaInput(ns("review_note"),"Progress note",val("Status Note"),rows=2,width="100%"),
    if(has_permission(store,"Manage Inventory")) div(class="record-form-grid req-stock-link",
      selectInput(ns("review_stock_table"),"Inventory table that receives this order (stock-in when Received)",
        requisition_stock_table_choices(store,if(exists("asset_definitions"))get("asset_definitions")else list()),selected=val("Stock Table")),
      selectizeInput(ns("review_stock_item"),"Inventory item",requisition_stock_item_choices(store,val("Stock Table")),selected=val("Stock Item ID"),options=list(placeholder="Choose an item"))),
    if(requisition_split_allowed(row)) div(class="req-split-hint",actionButton(ns("review_split"),"Split Request (into several)",class="btn-secondary-soft",
      title="Close this editor and split the request into two or more independent requests"),
      tags$small(class="text-muted"," Use this to buy part of it first or to charge parts to different grants. Unsaved edits in this window are not kept.")),
    tags$details(tags$summary("Sourcing and request details"),
      div(class="record-form-grid",
        requisition_option_input(ns("review_vendor"),"Supplier / Vendor","Supplier / Vendor",val("Supplier / Vendor"),store),
        textInput(ns("review_supplier_location"),"Supplier location",val("Supplier Location")),
        textInput(ns("review_catalog"),"Supplier item number",val("Supplier Item #")),
        textInput(ns("review_link"),"Item link",val("Item Link")),
        selectInput(ns("review_category"),"Request type",requisition_dropdown_choices(c("Buyer to determine","Special Item Request","Inventory","Service Request"),val("Request Category")),selected=val("Request Category")),
        selectInput(ns("review_channel"),"Purchase category",requisition_dropdown_choices(requisition_channels,val("Purchase Channel")),selected=val("Purchase Channel")),
        requisition_option_input(ns("review_category_name"),"UNSPSC category","UNSPSC Category",val("UNSPSC Category"),store),
        textInput(ns("review_spec"),"Package / specifications",val("Package / Specification")),
        textInput(ns("review_document"),"Quote / document",val("Quote / Document Link")),
        selectInput(ns("review_priority"),"Priority",requisition_choices(requisition_priorities,val("Priority"),TRUE),selected=val("Priority")),
        textAreaInput(ns("review_purpose"),"Header comments",val("Header Comments"),rows=2),
        textAreaInput(ns("review_notes"),"Notes",val("Notes"),rows=2))),
    tags$details(tags$summary("Additional ERP and accounting fields"),
      div(class="record-form-grid",
        textInput(ns("review_supplier_order"),"Supplier order number",val("Supplier Order Number")),
        dates("approval_date","Approval date","Approval Date"),
        lapply(setdiff(names(requisition_progress_fields),c("originator","erp","supplier_order","po","erp_status","erp_receipt")),function(key)
          textInput(ns(paste0("review_",key)),requisition_progress_fields[[key]],val(requisition_progress_fields[[key]]))))))
}
requisition_collect_main <- function(input, row) {
  get <- function(key) input[[paste0("review_",key)]]
  value <- function(key, column) if(is.null(get(key))) requisition_value(row,column) else requisition_text(get(key))
  required <- c("item","requester","project","quantity","total","status")
  if(any(vapply(required,function(key) is.null(get(key)),logical(1)))) stop("The editor is still loading. Retry Save update.")
  fields <- list(`Item Description`=value("item","Item Description"),Requester=value("requester","Requester"),Project=value("project","Project"))
  if(!nzchar(fields[["Item Description"]]) || !nzchar(fields$Requester)) stop("Enter an item and select its requester.")
  qty <- requisition_num(get("quantity")); total <- requisition_num(get("total"))
  if(!is.finite(qty) || qty<=0) stop("Enter a positive quantity.")
  if(nzchar(requisition_text(get("total"))) && (!is.finite(total) || total<0)) stop("Total price must be nonnegative or blank.")
  fields$Quantity <- as.character(qty)
  fields[["Total Price"]] <- if(is.na(total)) "" else as.character(round(total,2))
  fields[["Price Per UOM"]] <- if(is.na(total)) "" else as.character(round(total,2)/qty)
  fields[["Request Date"]] <- requisition_date(value("request_date","Request Date"))
  fields[["Approval Date"]] <- requisition_date(value("approval_date","Approval Date"))
  map <- c(ship="Ship To",unit="Unit of Measure (UOM)",vendor="Supplier / Vendor",supplier_location="Supplier Location",
    catalog="Supplier Item #",link="Item Link",category="Request Category",channel="Purchase Channel",category_name="UNSPSC Category",
    spec="Package / Specification",document="Quote / Document Link",priority="Priority",purpose="Header Comments",notes="Notes")
  for(key in names(map)) fields[[map[[key]]]] <- value(key,map[[key]])
  if(!fields$Priority %in% requisition_priorities && !identical(fields$Priority,requisition_value(row,"Priority"))) stop("Select Low, Medium or High priority.")
  if(!identical(fields[["Request Category"]],requisition_value(row,"Request Category"))) {
    category <- fields[["Request Category"]]
    if(category %in% c("Special Item Request","Service Request")) fields[["Purchase Channel"]] <- "Special Request"
    if(category=="Inventory") fields[["Purchase Channel"]] <- "COH Item Master"
    if(category=="Service Request") fields[["Item Type"]] <- "Service"
    if(category %in% c("Special Item Request","Inventory")) fields[["Item Type"]] <- "Goods"
  }
  if(nzchar(fields$Project) && !grepl("^[0-9]{7}$",fields$Project)) stop("Select a registered project.")
  fields
}
requisition_row_token <- function(row) as.character(jsonlite::toJSON(as.list(row[,setdiff(names(row),".row_id"),drop=FALSE]),auto_unbox=TRUE,na="null"))

# Use the same validation, history and budget rules for the quick status picker
# and the full editor. Receipt quantities/dates and reasons are explicit inputs.
requisition_prepare_status <- function(store,old,status,note=NULL,received=NULL,received_date=NULL,operator=NULL,linked=NULL) {
  if(!requisition_is_admin(store)) stop("Purchasing management permission is required to update status.")
  if(!status %in% requisition_statuses) stop("Select a supported tracking status.")
  row <- old;row$Status <- status
  if(status!=requisition_value(old,"Status") && status %in% requisition_reason_statuses && !nzchar(requisition_text(note))) stop(requisition_reason_message(status))
  if(!is.null(note)) row[["Status Note"]] <- requisition_text(note)
  if(identical(status,"Merged")) {
    links <- requisition_link_split(linked)
    if(!length(links)) stop("Choose at least one order this request was merged into.")
    row[["Linked Orders"]] <- paste(links,collapse="; ")
  }
  if(!is.null(received)) {
    quantity <- requisition_num(received)
    if(nzchar(requisition_text(received)) && (!is.finite(quantity) || quantity<0)) stop("Quantity received must be a nonnegative number or blank.")
    row[["Quantity Received"]] <- if(is.finite(quantity)) as.character(quantity) else ""
  }
  if(!is.null(received_date)) row[["Received Date"]] <- requisition_date(received_date)
  if(!is.null(operator)) row[["Requisition Originator"]] <- requisition_text(operator)
  requisition_validate_progress(row,old)
  ordering <- status %in% c("Pending","PO(s) Created","PO(s) Dispatched","Partially Dispatched") && !requisition_value(old,"Status") %in% c("Pending","Approved","PO(s) Created","PO(s) Dispatched","Partially Dispatched","Partially Received","Received","PO(s) Partially Completed","PO(s) Completed")
  warning <- funding_validate_request_change(store,row,old,historical=!ordering,ordering=ordering)
  row <- requisition_fill_order_dates(row)
  if(!identical(requisition_amounts(old),requisition_amounts(row))) stop("Status update would change the line total.")
  list(row=requisition_add_history(row,requisition_actor(store),paste0("Status changed: ",requisition_value(old,"Status")," -> ",status,
    if(identical(status,"Merged")) paste0(". Merged into ",requisition_value(row,"Linked Orders")) else "",
    if(nzchar(requisition_text(note))) paste0(". ",requisition_text(note)) else "")),warning=warning)
}
requisition_fill_order_dates <- function(df) {
  if(!all(c("Request Date","Order Date") %in% names(df))) return(df)
  blank <- is.na(df[["Order Date"]]) | !nzchar(trimws(as.character(df[["Order Date"]])))
  dates <- funding_parse_dates(df[["Request Date"]])
  fill <- blank & !is.na(dates)
  df[["Order Date"]][fill] <- as.character(dates[fill])
  df
}
requisition_dashboard_display <- function(df,store=NULL) {
  display <- requisition_display(ensure_requisition_columns(df),store)
  fields <- c("Item Description","Status","PO Number","Project","Total Price","Request Date","Order Date","Expected Delivery","Received Date")
  display[,intersect(fields,names(display)),drop=FALSE]
}

# One authoritative status. Preserve source values in History, never infer
# actual dates/quantities, and retain explicit status edits made after ERP import.
requisition_normalize_status <- function(value) {
  value <- requisition_text(value)
  aliases <- c("pending"="Pending","open"="Open","approved"="Approved",
    "po(s) created"="PO(s) Created","po(s) dispatched"="PO(s) Dispatched","partially dispatched"="Partially Dispatched","po(s) partially dispatched"="Partially Dispatched","po(s) completed"="PO(s) Completed","canceled"="Canceled",
    "cancelled"="Canceled","merged"="Merged","received"="Received","partially received"="Partially Received",
    "submitted"="Requested","requested"="Requested","needs info"="Requested","submitted to erp"="Pending",
    "ordered"="PO(s) Dispatched","backordered"="PO(s) Dispatched","service in progress"="PO(s) Dispatched",
    "service completed"="PO(s) Completed","completed"="PO(s) Completed","closed"="PO(s) Completed",
    "on hold"="Pending","return requested"="Pending","declined"="Canceled","denied"="Denied","po(s) partially completed"="PO(s) Partially Completed","po partially completed"="PO(s) Partially Completed","pos partially completed"="PO(s) Partially Completed","partially completed"="PO(s) Partially Completed")
  hit <- match(tolower(value),names(aliases))
  if(!is.na(hit)) unname(aliases[hit]) else value
}
requisition_merge_statuses <- function(records) {
  df <- ensure_requisition_columns(records)
  log <- data.frame(Action=character(),`Record ID`=character(),Date=character(),Item=character(),Project=character(),Amount=character(),Details=character(),check.names=FALSE)
  for(i in seq_len(nrow(df))) {
    old <- df[i,,drop=FALSE];row <- old
    current <- requisition_normalize_status(requisition_value(row,"Status"))
    raw <- requisition_value(row,"ERP Status");erp <- requisition_normalize_status(raw)
    legacy_receipt <- requisition_value(row,"ERP Receipt Status")
    lines <- strsplit(requisition_value(row,"Status History"),"\n",fixed=TRUE)[[1L]]
    imported <- which(grepl(" | ERP screenshot update | ",lines,fixed=TRUE))
    manual <- which(grepl("Status changed:",lines,fixed=TRUE))
    later_manual <- length(manual)>0L && (!length(imported) || max(manual)>max(imported))
    selected <- if(nzchar(erp) && erp %in% requisition_statuses && !later_manual) erp else current
    row$Status <- selected
    detail <- paste0("Merged into one Status: previous Status=",requisition_value(old,"Status"),
      "; previous ERP Request State=",raw,"; previous ERP receipt=",legacy_receipt,
      "; selected Status=",selected,if(later_manual) ". Preserved the later manual status edit." else ".",
      " Original dates, quantities, prices and project allocations retained; no receipt date inferred.")
    if(nzchar(raw)||nzchar(legacy_receipt)||selected!=requisition_value(old,"Status")) {
      row <- requisition_add_history(row,"User-requested status merge 1.7",detail)
      df[i,names(row)] <- row
      log <- dplyr::bind_rows(log,data.frame(Action="Merge status",`Record ID`=requisition_value(row,"Record ID"),Date=requisition_value(row,"Request Date"),Item=requisition_value(row,"Item Description"),Project=funding_request_project(row),Amount=as.character(requisition_amounts(row)),Details=detail,check.names=FALSE))
    }
  }
  df <- df[,setdiff(names(df),c("ERP Status","ERP Receipt Status")),drop=FALSE]
  list(records=df,log=log)
}

# The workflow enums shown in Settings are the same values used by the forms.
requisition_managed_vocabularies <- function() list(
  `Requisition Status`=requisition_statuses,`Requisition Priority`=requisition_priorities,
  `Request Type`=c("Buyer to determine","Special Item Request","Inventory","Service Request"),
  `Purchase Category`=requisition_channels,`ERP Requisition Type`=requisition_types,
  `Project Status`=funding_project_statuses,`Project Budget Cycle`=funding_budget_cycles,
  `Project Limit Policy`=funding_limit_policies)
requisition_settings_update <- function(roles,control,fields) {
  plain <- function(df) {df <- df[,setdiff(names(df),".row_id"),drop=FALSE];df[] <- lapply(df,as.character);df}
  roles <- plain(roles);control <- plain(control);fields <- plain(fields)
  if(exists("inventory_field_dictionary",mode="function"))fields<-inventory_field_dictionary(fields)
  # Preserve every existing permission, including an explicit funding No.
  for(pair in list(c("View Funding Projects","View Requisitions"),c("Manage Funding Projects","Manage Requisitions"))) {
    if(!pair[1L] %in% names(roles)) {
      roles[[pair[1L]]] <- if(pair[2L] %in% names(roles)) as.character(roles[[pair[2L]]]) else rep("No",nrow(roles))
      if(pair[1L]=="View Funding Projects" && "View Reports" %in% names(roles)) {
        former_reports <- tolower(trimws(as.character(roles[["View Reports"]]))) %in% c("yes","y","true","1")
        roles[[pair[1L]]][former_reports] <- "Yes"
      }
    }
  }
  order <- c("Role","View Dashboard","View Inventory","Manage Inventory","Perform Physical Count","View Requisitions","Manage Requisitions","View Funding Projects","Manage Funding Projects")
  roles <- roles[,c(intersect(order,names(roles)),setdiff(names(roles),order)),drop=FALSE]
  vocab <- requisition_managed_vocabularies()
  needed <- max(c(nrow(control),vapply(vocab,length,integer(1))))
  if(nrow(control)<needed) for(i in seq.int(nrow(control)+1L,needed)) control[i,] <- ""
  for(name in names(vocab)) {
    control[[name]] <- rep("",nrow(control));control[[name]][seq_along(vocab[[name]])] <- vocab[[name]]
  }
  # Field names can occur in more than one module, so scoped inventory
  # definitions such as equipment Funding Source are not repurposed.
  definitions <- list(
    c("Record ID","Stable internal line identifier. Different from the ERP requisition ID.","GULAB-REQ-00000104","Requisitions","Text / System ID","ID_Counters.xlsx"),
    c("Item Description","Item or service requested; the primary name shown in Requisitions and Dashboard.","Cryo-tags","Requisitions","Text",""),
    c("Status","One status. Requested = asked for in the Hub, not in ERP yet; every other value is the ERP status. Received and PO(s) Completed are fulfilled; Canceled and Denied are excluded from funding totals; all other states (including Partially Dispatched and PO(s) Partially Completed) are pending.","PO(s) Dispatched","Requisitions","Controlled list","Controlled Vocabularies: Requisition Status"),
    c("Priority","ERP priority: Low, Medium or High. Editable in the main table and forms; does not change amounts or funding periods.","Medium","Requisitions","Controlled list","Controlled Vocabularies: Requisition Priority"),
    c("Project","Seven-digit funding project. Legacy FundingSource/Project aliases share one allocation and are never counted twice.","2014233","Requisitions","Project reference","Funding Projects: Project ID"),
    c("Total Price","Entire item/service line total in USD; authoritative for reports and project usage. Do not multiply this total by Quantity again.","358.00","Requisitions","Currency",""),
    c("Price Per UOM","Derived unit price: Total Price divided by Quantity. Historical unit-price rows retain their legacy line totals.","179.00","Requisitions","Currency / derived","Total Price / Quantity"),
    c("Quantity","Requested quantity in the order unit. Independent of the explicitly entered line total.","2","Requisitions","Positive number",""),
    c("Requester","The person who needs or uses the item or service.","Jane Doe (jdoe)","Requisitions","User reference","Settings: Users"),
    c("Requisition Originator","The person operating/submitting the ERP or supplier order, shown as Order operator.","Jane Doe (jdoe)","Requisitions","User reference","Settings: Users"),
    c("Request Date","Internal request date. Determines the funding project's reporting period.","2026-10-28","Requisitions","Date / calendar",""),
    c("Order Date","Order date; an empty historical value is filled from Request Date and recorded in History.","2026-10-28","Requisitions","Date / calendar",""),
    c("Expected Delivery","Existing expected item delivery or service date; may be estimated from Order Date plus Lead Time Days. Estimates stay separate from actual Received Date.","2026-11-05","Requisitions","Optional date / calendar",""),
    c("Lead Time Days","ERP supplier lead time. Fill Expected Delivery explicitly from Order Date; does not change actual receipt or funding periods.","3","Requisitions","Optional whole days","ERP / reviewed input"),
    c("Lead Time Basis","Calendar days or working days (Monday-Friday; no holidays). Choose the basis when ERP does not specify it.","Calendar days","Requisitions","Controlled list","Import / delivery editor"),
    c("ERP Buyer","ERP buyer code extracted from item details, kept separately from the actual order operator.","BUYER_LAB_RESEARCH","Requisitions","Optional text","ERP"),
    c("ERP Ship To","ERP shipping destination code; kept separately from the Ship To contact @@ship_to@@.","CTRLRCVGEN","Requisitions","Optional text","ERP"),
    c("ERP Item Category","Item category description extracted from a catalog item; does not determine its purchase channel.","Laboratory equipment","Requisitions","Optional text","ERP"),
    c("Received Date","Actual lab receipt or service completion date, if known. An ERP status change does not insert an assumed date.","2026-11-06","Requisitions","Optional date / calendar",""),
    c("Quantity Received","Actual received quantity, when known. Unknown quantities stay blank.","1","Requisitions","Optional nonnegative number",""),
    c("Ship To","Delivery contact. Default is @@ship_to@@.","@@ship_to@@","Requisitions","Text",""),
    c("ERP Business Unit","ERP business unit, displayed together with the requisition ID.","30000","Requisitions","Text","ERP"),
    c("ERP Requisition ID","ERP reference ID; not a PO number or internal Record ID. Shared project allocation lines may share this ID.","9300315424","Requisitions","Text","ERP"),
    c("ERP Requester","Person shown as Requester/Requested For in ERP. Browser sync preserves the separate lab end user and order operator.","JDOE","Requisitions","Optional text","ERP browser / reviewed import"),
    c("ERP Requisition Name","ERP order title. Native item descriptions are used for new item-line imports; existing item names change only when explicitly selected.","GeneTex:FBXL3 antibody_25ul","Requisitions","Optional text","ERP browser / reviewed import"),
    c("ERP Line","ERP item line identifier, matched together with business unit and requisition ID to avoid duplicate purchases.","1","Requisitions","Optional text","ERP browser / reviewed import"),
    c("ERP Requisition Total","ERP header total for reconciliation only; excluded from line-cost calculations. Browser list sync never replaces Total Price with a header total. New one-item header imports require explicit confirmation.","2946.58","Requisitions","Currency / reference","ERP"),
    c("ERP Requisition Date","ERP requisition creation date. Retained separately from the internal Request Date used for project periods.","2026-10-27","Requisitions","Optional date","ERP"),
    c("Request Category","General request type, including inventory, special item and service requests.","Special Item Request","Requisitions","Controlled list","Controlled Vocabularies: Request Type"),
    c("Purchase Channel","Where to source the purchase; separate from item/service type.","Special Request","Requisitions","Controlled list","Controlled Vocabularies: Purchase Category"),
    c("Request Type","ERP requisition type: Standard, Amount Only or Bill Only.","Standard","Requisitions","Controlled list","Controlled Vocabularies: ERP Requisition Type"),
    c("Unit of Measure (UOM)","Order unit shared by request categories. The interface shows its code before the separator.","EA","Requisitions","Controlled list","Controlled Vocabularies: UOM"),
    c("Supplier / Vendor","Enterprise supplier for Special Requests; other purchase channels may use a suggested supplier.","Fisher Scientific","Requisitions","Controlled list / text","Controlled Vocabularies: Enterprise Supplier/Vendor"),
    c("UNSPSC Category","Special Request category description. The dropdown keeps the complete stored code/description.","LAB SUPPLIES","Requisitions","Controlled list","Controlled Vocabularies: UNSPSC Category"),
    c("Status History","Previous status values, ERP source states, amount/project changes and manual updates. Prior versions are retained when edited.","Pending -> Received","Requisitions","History / text",""),
    c("Project ID","Seven-digit funding project identifier; the only project key used for request allocation.","2014364","Funding Projects","Text / unique",""),
    c("Status","Project availability: Active, Paused, Frozen, Closed or Archived. Expired/Not started are derived from validity dates; historical amounts remain visible.","Active","Funding Projects","Controlled list","Controlled Vocabularies: Project Status"),
    c("Budget Cycle","Reporting/limit cycle. Each project's displayed month is independent and does not change its saved limits.","Monthly","Funding Projects","Controlled list","Controlled Vocabularies: Project Budget Cycle"),
    c("Cycle Limit","Maximum requested/committed amount for the selected project cycle; no unused-budget rollover.","4000.00","Funding Projects","Currency",""),
    c("Limit Policy","Warn or Block new commitments. Existing historical costs remain included.","Warn","Funding Projects","Controlled list","Controlled Vocabularies: Project Limit Policy"),
    c("Valid From","First valid project date, if specified.","2026-01-01","Funding Projects","Optional date / calendar",""),
    c("Valid Through","Last valid project date, if specified. Expiration does not erase prior usage.","2026-12-31","Funding Projects","Optional date / calendar",""))
  specs <- c("Field Name","Definition / Use","Example","Used In","Data Type","Controlled Vocabulary / Source")
  for(name in c("Order",specs)) if(!name %in% names(fields)) fields[[name]] <- rep("",nrow(fields))
  obsolete <- fields[["Field Name"]] %in% c("Needed By","ERP Status","ERP Receipt Status","ERP Request State","Assigned To") & grepl("Requisitions",as.character(fields[["Used In"]]),fixed=TRUE)
  obsolete[is.na(obsolete)] <- FALSE;fields <- fields[!obsolete,,drop=FALSE]
  for(def in definitions) {
    hit <- which(as.character(fields[["Field Name"]])==def[1L] & as.character(fields[["Used In"]])==def[4L])
    if(length(hit)>1L) stop("Duplicate scoped field definitions: ",def[1L]," / ",def[4L])
    if(!length(hit)) {
      row <- fields[0,,drop=FALSE];row[1L,] <- ""
      high <- suppressWarnings(as.numeric(fields$Order));row$Order <- as.character(max(c(0,high),na.rm=TRUE)+1L)
      fields <- dplyr::bind_rows(fields,row);hit <- nrow(fields)
    }
    for(j in seq_along(specs)) fields[[specs[j]]][hit] <- def[j]
  }
  out <- list(Role_Permissions=roles,ControlTable=control,Inventory_Field_Definitions=fields)
  lapply(out,function(df){df$.row_id <- seq_len(nrow(df));df})
}
requisition_prepare_data_bundle <- function(data) {
  if(exists("inventory_archive_legacy_ids",mode="function"))for(name in names(data)[grepl("^INV_",names(data))])data[[name]]<-inventory_archive_legacy_ids(data[[name]])
  if("Requisitions" %in% names(data)) data$Requisitions <- requisition_merge_statuses(data$Requisitions)$records
  needed <- c("Role_Permissions","ControlTable","Inventory_Field_Definitions")
  if(all(needed %in% names(data))) {
    aligned <- requisition_settings_update(data$Role_Permissions,data$ControlTable,data$Inventory_Field_Definitions)
    data[names(aligned)] <- aligned
  }
  data
}

requisition_export_data <- function(df) {
  out <- strip_internal_columns(df)
  out[["Total Price"]] <- requisition_amounts(df)
  out[,setdiff(names(out),c("Needed By","Assigned To","ERP Status","ERP Receipt Status","Rush Requested","Rush Reason")),drop=FALSE]
}

# Local ERP capture: parsing never writes; only the explicit reviewed Save adds a line.
requisition_lead_bases <- c("Calendar days", "Working days (Mon-Fri)")
requisition_estimate_delivery <- function(date, days, basis = "Calendar days") {
  date <- requisition_date(date); raw <- requisition_text(days)
  if (!nzchar(date) || !nzchar(raw)) return("")
  n <- suppressWarnings(as.numeric(raw))
  if (!is.finite(n) || n < 0 || n != floor(n) || n > 3650) stop("Lead time must be a whole number from 0 to 3650 days.")
  if (!basis %in% requisition_lead_bases) stop("Choose calendar days or working days.")
  day <- as.Date(date)
  if (basis == "Calendar days") return(as.character(day + n))
  remaining <- n
  while (remaining > 0) {day <- day + 1; if (!as.integer(format(day,"%u")) %in% c(6L,7L)) remaining <- remaining - 1}
  as.character(day)
}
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
requisition_capture_clean <- function(x) {
  x <- gsub("\u00a0"," ",as.character(x),fixed=TRUE)
  x <- gsub("\r\n?","\n",x,perl=TRUE)
  trimws(x)
}
requisition_capture_number <- function(x) {
  x <- requisition_capture_clean(requisition_text(x))
  hit <- regexpr("-?[0-9]+(?:,[0-9]{3})*(?:\\.[0-9]+)?",x,perl=TRUE)
  if (hit[1L]<0) return(NA_real_)
  suppressWarnings(as.numeric(gsub(",","",regmatches(x,hit),fixed=TRUE)))
}
requisition_capture_parse <- function(text) {
  text <- requisition_capture_normalize(text)
  source_text<-text
  source_kind<-if(startsWith(text,"ERP import source:"))trimws(sub("^ERP import source:","",strsplit(text,"\n",fixed=TRUE)[[1L]][1L]))else if(startsWith(text,"# GULAB POSITIONED OCR"))"Screenshot OCR"else"Pasted text"
  if(startsWith(text,"# GULAB POSITIONED OCR"))text<-strsplit(text,"# ORIGINAL OCR TEXT (review only)",fixed=TRUE)[[1L]][1L]
  if(startsWith(text,"ERP import source:"))text<-strsplit(text,"Original page text (for review):",fixed=TRUE)[[1L]][1L]
  if (!nzchar(text)) stop("Paste ERP text or extract a screenshot first.")
  if (nchar(text,type="bytes")>100000) stop("Paste one item at a time (maximum 100 KB of text).")
  if (length(gregexpr("(?i)Item Summary",text,perl=TRUE)[[1L]])>1L) stop("Paste one item summary at a time.")
  refs <- regmatches(text,gregexpr("[0-9]{5}\\s*/\\s*[0-9]{8,12}",text,perl=TRUE))[[1L]]
  if (length(unique(refs))>1L) stop("This contains several ERP requisitions. Paste one item or one table row at a time.")
  labels <- unlist(requisition_capture_labels,use.names=FALSE)
  owners <- rep(names(requisition_capture_labels),lengths(requisition_capture_labels))
  key <- function(x) tolower(gsub("[^[:alnum:]]","",x))
  lookup <- function(x) {i <- match(key(x),key(labels));if(is.na(i)) "" else owners[i]}
  values <- list(); warnings <- character(); description <- ""
  lines <- strsplit(text,"\n",fixed=TRUE)[[1L]]
  # A copied single ERP table row keeps header/value positions, including empty cells.
  tabbed <- which(grepl("\t",lines,fixed=TRUE))
  if (length(tabbed)>=2L) {
    cells <- lapply(lines[tabbed],function(x) strsplit(paste0(x,"\tEND"),"\t",fixed=TRUE)[[1L]])
    keys <- vapply(cells[[1L]],lookup,character(1))
    if(sum(nzchar(keys))>=2L) {
      if(length(cells)>2L) stop("Paste only one ERP table row plus its header.")
      for(i in which(nzchar(keys))) if(i<=length(cells[[2L]])){name<-keys[i];value<-trimws(cells[[2L]][i]);if(name=="Project"&&!is.null(values[[name]])&&nzchar(values[[name]]))values[[name]]<-paste(values[[name]],value,sep="\n")else values[[name]]<-value}
    }
  }
  if(!length(values)) {
    escape <- function(x)gsub("([][{}()+*^$.|?\\\\])","\\\\\\1",x,perl=TRUE)
    escaped<-vapply(labels,escape,character(1));ordered<-order(nchar(escaped),decreasing=TRUE)
    prefix<-paste0("(?i)^(",paste(escaped[ordered],collapse="|"),")\\s*:?\\s*")
    heads<-rep("",length(lines));inline<-rep("",length(lines))
    for(i in seq_along(lines)) {
      candidate<-trimws(lines[i]);full<-lookup(candidate)
      if(nzchar(full)){heads[i]<-full;next}
      hit<-regexpr(prefix,candidate,perl=TRUE)
      if(hit[1L]>0L) {
        label<-trimws(sub(":?\\s*$","",regmatches(candidate,hit),perl=TRUE));name<-lookup(label)
        value<-trimws(substring(candidate,attr(hit,"match.length")+1L))
        if(name%in%c("Total Price","Header Total","Unit Price","Quantity","Lead Time Days")&&nzchar(value)&&!grepl("^[($ -]*[0-9]",value))next
        heads[i]<-name;inline[i]<-value
      }
    }
    at<-which(nzchar(heads))
    if(length(at)>=2L) {
      for(j in seq_along(at)) {
        i<-at[j];end<-if(j<length(at))at[j+1L]-1L else length(lines)
        tail<-if(end>i)lines[seq.int(i+1L,end)]else character()
        value<-trimws(paste(c(inline[i],tail),collapse="\n"))
        value<-sub("(?is)\\n?\\s*(?:Attributes|Schedule [0-9]+|Line Details|Add to Cart|Done)\\b.*$","",value,perl=TRUE)
        name<-heads[i]
        if(name%in%c("ERP Requisition ID","ERP Business Unit")&&!is.null(values[[name]])&&nzchar(values[[name]])&&nzchar(value)&&values[[name]]!=value)stop("Several ERP requisitions were found. Paste one requisition at a time.")
        if(name=="Project"&&!is.null(values[[name]])&&nzchar(values[[name]]))values[[name]]<-paste(values[[name]],value,sep="\n")else if(is.null(values[[name]])||!nzchar(values[[name]]))values[[name]]<-value
      }
      before<-if(at[1L]>1L)paste(lines[seq_len(at[1L]-1L)],collapse="\n")else""
      summary<-regexpr("(?i)Item Summary\\s*",before,perl=TRUE)
      if(summary[1L]>0L)description<-trimws(substring(before,summary[1L]+attr(summary,"match.length")))
    }else{
      # Compact OCR / single-line labels keep the original fallback parser.
      pattern<-paste0("(?i)(?<![A-Za-z0-9_])(?:",paste(escaped[ordered],collapse="|"),")\\s*:?\\s*")
      matches<-gregexpr(pattern,text,perl=TRUE)[[1L]]
      if(matches[1L]>0L) {
        size<-attr(matches,"match.length")
        for(i in seq_along(matches)) {
          label<-trimws(sub(":?\\s*$","",substr(text,matches[i],matches[i]+size[i]-1L),perl=TRUE));name<-lookup(label);if(!nzchar(name))next
          end<-if(i<length(matches))matches[i+1L]-1L else nchar(text)
          value<-trimws(substr(text,matches[i]+size[i],end))
          value<-sub("(?is)\\n?\\s*(?:Attributes|Schedule [0-9]+|Line Details|Add to Cart|Done)\\b.*$","",value,perl=TRUE)
          if(name=="Project"&&!is.null(values[[name]])&&nzchar(values[[name]]))values[[name]]<-paste(values[[name]],value,sep="\n")else if(is.null(values[[name]])||!nzchar(values[[name]]))values[[name]]<-value
        }
        first<-min(matches);summary<-regexpr("(?i)Item Summary\\s*",text,perl=TRUE)
        if(summary[1L]>0L&&summary[1L]<first)description<-trimws(substr(text,summary[1L]+attr(summary,"match.length"),first-1L))
      }
    }
  }
  # OCR artifacts from input borders/search icons stay out of identifier values.
  for(name in c("ERP Ship To","Deliver To")) if(!is.null(values[[name]])) values[[name]] <- trimws(gsub("^[|\\[\\] ]+|[|\\[\\] ]+$","",values[[name]],perl=TRUE))
  for(name in c("Supplier Item #","Manufacturer Item #","ERP Buyer","Item Master ID")) if(!is.null(values[[name]])) values[[name]] <- trimws(strsplit(values[[name]],"\n",fixed=TRUE)[[1L]][1L])
  source_values<-values
  if(nzchar(description))source_values[["Item Description"]]<-gsub("\\s+"," ",description,perl=TRUE)
  get <- function(name) requisition_text(values[[name]])
  if(!nzchar(get("Item Description")) && nzchar(description)) values[["Item Description"]] <- gsub("\\s+"," ",description,perl=TRUE)
  if(!nzchar(get("Item Description")) && nzchar(get("ERP Requisition Name"))) values[["Item Description"]] <- get("ERP Requisition Name")
  if(grepl("(?:[.]{3}|…)[ ]*$",get("Item Description"),perl=TRUE)&&nzchar(get("ERP Requisition Name"))) {
    values$Notes<-paste("ERP item text was truncated:",get("Item Description"));values[["Item Description"]]<-get("ERP Requisition Name")
    warnings<-c(warnings,"The displayed item text was truncated. The requisition name is used as the description; verify the product.")
  }
  combined <- get("Business Unit/Requisition ID")
  if(nzchar(combined)) {
    ref <- regmatches(combined,regexpr("[0-9]{5}\\s*/\\s*[0-9]{8,12}",combined,perl=TRUE))
    if(length(ref)&&nzchar(ref)) {parts <- trimws(strsplit(ref,"/",fixed=TRUE)[[1L]]);values[["ERP Business Unit"]]<-parts[1L];values[["ERP Requisition ID"]]<-parts[2L]}
  }
  for(name in c("Request Date","Order Date","Received Date","Expected Delivery","ERP Requisition Date")) if(nzchar(get(name))) {
    parsed <- tryCatch(requisition_date(get(name)),error=function(e) "")
    if(!nzchar(parsed)) warnings <- c(warnings,paste(name,"could not be read; choose the date."))
    values[[name]] <- parsed
  }
  for(name in c("ERP Requisition ID","ERP Business Unit","ERP Line")) if(nzchar(get(name))) {
    if(!grepl("^[0-9]+$",get(name))) {warnings <- c(warnings,paste(name,"needs confirmation."));values[[name]] <- ""}
  }
  quantity <- requisition_capture_number(get("Quantity"))
  if(!is.finite(quantity)||quantity<=0) {quantity<-1;warnings<-c(warnings,"Quantity was missing or unreadable; defaulted to 1. Confirm it.")}
  unit <- get("Unit of Measure (UOM)")
  if(!nzchar(unit)) unit <- trimws(sub("^-?[0-9]+(?:,[0-9]{3})*(?:\\.[0-9]+)?\\s*","",get("Quantity"),perl=TRUE))
  uoms <- c(each="EA",ea="EA",box="BX",bx="BX",case="CA",ca="CA",bottle="BO",bo="BO",pack="PK",pk="PK",kit="KT",kt="KT",piece="PC",pc="PC",tube="TB",tb="TB",vial="VI",vi="VI")
  candidate <- tolower(sub("\\s.*$","",unit));if(candidate %in% names(uoms)) unit<-unname(uoms[candidate])
  if(!nzchar(unit)) {unit<-"EA";warnings<-c(warnings,"Unit was not shown; defaulted to EA. Confirm it.")}
  total <- requisition_capture_number(get("Total Price"));header<-requisition_capture_number(get("Header Total"));price<-requisition_capture_number(get("Unit Price"))
  basis <- if(is.finite(total)) "Line total" else if(is.finite(header)) "ERP requisition total" else if(is.finite(price) && grepl("(?i)Item Summary|Schedule Details|Price Per UOM|Unit Price",text,perl=TRUE)) "Unit price" else "Line total"
  if(is.finite(price)&&!is.finite(total)&&!is.finite(header)&&basis=="Line total") warnings<-c(warnings,"Price alone does not identify a unit or line amount. Confirm This amount is before saving; the default counts it once as a line total.")
  amount <- if(is.finite(total)) total else if(is.finite(header)) header else price
  if(basis=="ERP requisition total") warnings<-c(warnings,"Total Amount is an ERP header total. Confirm it covers only this item; do not repeat the entire header amount on multiple lines.")
  if(!is.finite(amount)) warnings<-c(warnings,"Price was not found. Enter the amount before saving.")
  currency <- unique(toupper(regmatches(text,gregexpr("(?i)\\b(?:USD|EUR|GBP|CAD|AUD|CNY|JPY|CHF)\\b",text,perl=TRUE))[[1L]]))
  if(length(setdiff(currency,"USD"))) stop("This text includes a non-USD currency. Convert and review a USD line amount before importing; no exchange rate is assumed.")
  if(!length(currency)) warnings<-c(warnings,"Currency was not shown. Confirm the amount is USD.")
  lead <- requisition_capture_number(get("Lead Time Days"))
  if(!is.finite(lead)||lead<0||lead!=floor(lead)||lead>3650) lead <- NA_real_
  if(nzchar(get("Project"))) {
    projects<-unique(regmatches(get("Project"),gregexpr("(?<![0-9])[0-9]{7}(?![0-9])",get("Project"),perl=TRUE))[[1L]])
    if(length(projects)==1L)values$Project<-projects else {
      values$Project<-""
      warnings<-c(warnings,if(length(projects)>1L)"Several project numbers were found. Select the correct project; none is guessed."else"The Project field was found but its seven-digit number could not be read. Confirm the project.")
    }
  }else warnings<-c(warnings,"Project is not shown. Select a funding project; no project is guessed.")
  if(source_kind=="Screenshot OCR")warnings<-c(warnings,"Screenshot OCR: compare the description, numbers and accounting fields with the original before saving.",if(!nzchar(get("Requisition Originator")))"Order operator was not shown in this screenshot; confirm the default operator."else character())
  if(!nzchar(get("Item Description"))) warnings<-c(warnings,"Item description was not found. Enter it before saving.")
  if(!nzchar(get("Request Date"))) {values[["Request Date"]]<-if(nzchar(get("ERP Requisition Date"))) get("ERP Requisition Date") else as.character(Sys.Date());warnings<-c(warnings,"Request date defaulted from the ERP requisition date or today. Confirm it; project periods use this date.")}
  if(!nzchar(get("Order Date"))) {values[["Order Date"]]<-get("Request Date");warnings<-c(warnings,"Order date defaulted to Request date; confirm before estimating delivery.")}
  if(nzchar(get("Status"))) {state<-requisition_normalize_status(get("Status"));if(!state %in% requisition_statuses) {gulab_register_erp_status(state);warnings<-c(warnings,paste0("New ERP status added to the list: ",state))};values$Status<-state} else values$Status<-"Open"
  channel <- if(grepl("(?i)Special (?:Item )?Request|Service Request",text,perl=TRUE)) "Special Request" else "Buyer to determine"
  category <- if(channel=="Special Request") if(grepl("(?i)Service Request",text,perl=TRUE)) "Service Request" else "Special Item Request" else "Buyer to determine"
  if(grepl("(?i)Catalog Item",text,perl=TRUE)) warnings<-c(warnings,"Catalog item recognized. Choose the exact purchase category (item master, hosted catalog or punchout); catalog alone does not identify the channel.")
  if(nzchar(get("ERP Header State"))&&get("ERP Header State")!=get("Status"))warnings<-c(warnings,paste("ERP header state:",get("ERP Header State"),"; item state:",get("Status"),". Confirm the line status; canceled requests contribute zero."))
  if(is.finite(total)&&is.finite(header)&&abs(total-header)>.005)warnings<-c(warnings,paste0("ERP header total is ",currency_text(header),"; this item line is ",currency_text(total),". They are retained separately. Canceled requests contribute zero to funding usage."))
  date_invalid<-function(n){raw<-requisition_text(source_values[[n]]);nzchar(raw)&&!nzchar(tryCatch(requisition_date(raw),error=function(e)""))}
  request_given<-nzchar(requisition_text(source_values[["Request Date"]]))&&!date_invalid("Request Date")
  if(date_invalid("Request Date")||(date_invalid("ERP Requisition Date")&&!request_given)) {
    values[["Request Date"]]<-""
    if(!nzchar(requisition_text(source_values[["Order Date"]]))||date_invalid("Order Date"))values[["Order Date"]]<-""
    warnings<-c(warnings,"The source date is invalid. Choose the correct request and order dates; today's date is not substituted.")
  }
  if(date_invalid("Order Date"))values[["Order Date"]]<-""
  list(values=values,quantity=quantity,unit=unit,amount=amount,price_basis=basis,lead=lead,channel=channel,category=category,warnings=unique(warnings),text=source_text,source_values=source_values,source_kind=source_kind)
}
requisition_capture_ocr_mode <- function() gulab_ocr_status()$mode
requisition_capture_ocr_plain <- function(path,name,size) {
  mode<-requisition_capture_ocr_mode()
  if(!nzchar(mode))stop("Screenshot uploaded, but OCR is not ready. Click Enable screenshot OCR, then Retry screenshot. Pasted ERP text remains available.")
  gulab_ocr_run_text(mode,path,3L)
}
requisition_capture_form <- function(ns,parsed,store) {
  val<-function(nm,default="") {x<-requisition_text(parsed$values[[nm]]);if(nzchar(x)) x else default}
  id<-function(x) ns(paste0("capture_",x))
  person<-function(x,default)requisition_capture_person(x,store,default)
  status<-if(requisition_is_admin(store)) val("Status","Open") else "Requested"
  tagList(
    conditionalPanel(sprintf("input['%s'] === '__NEW__'",ns("capture_target")),uiOutput(id("duplicate_notice"))),
    if(length(parsed$warnings)) tags$details(open=TRUE,tags$summary("Check these fields"),tags$ul(lapply(parsed$warnings,tags$li))),
    div(class="record-form-grid",
      textInput(id("item"),"Item description *",val("Item Description")),funding_project_input(id("project"),val("Project"),store),
      requisition_person_input(id("requester"),"Requester / end user *",person(val("Requester"),requisition_actor(store)),store),
      requisition_person_input(id("operator"),"Order operator",person(val("Requisition Originator"),site_cfg("default_operator","")),store,optional=TRUE),
      selectInput(id("status"),"Status",if(requisition_is_admin(store)) requisition_statuses else "Requested",selected=status),
      selectInput(id("priority"),"Priority",requisition_priorities,selected={p<-val("Priority","Medium");i<-match(tolower(p),tolower(requisition_priorities));if(is.na(i)) "Medium" else requisition_priorities[i]}),
      textInput(id("erp"),"ERP requisition (Business Unit/ID)",requisition_capture_reference(val("ERP Requisition ID"),val("ERP Business Unit"))$display,placeholder="30000/9300315605"),
      numericInput(id("quantity"),"Quantity *",parsed$quantity,min=.001),
      requisition_option_input(id("unit"),"Unit / UOM","UOM",parsed$unit,store),
      numericInput(id("amount"),"Amount shown in ERP (USD) *",parsed$amount,min=0,step=.01),
      selectInput(id("price_basis"),"This amount is",c("Line total","Unit price","ERP requisition total"),selected=parsed$price_basis)),
    uiOutput(id("total")),
    conditionalPanel(sprintf("input['%s'] === 'ERP requisition total'",id("price_basis")),checkboxInput(id("header_confirm"),"I confirm this ERP requisition total applies to this one item (not a header total to repeat on several items).",FALSE)),
    h4("Dates and delivery"),
    div(class="record-form-grid",
      requisition_date_input(id("request_date"),"Request date *",val("Request Date")),
      requisition_date_input(id("order_date"),"Order date",val("Order Date")),
      numericInput(id("lead"),"Lead Time Days",parsed$lead,min=0,max=3650,step=1),
      selectInput(id("lead_basis"),"Lead time basis",requisition_lead_bases),
      requisition_date_input(id("expected"),"Expected delivery (explicit or manual)",val("Expected Delivery")),
      requisition_date_input(id("received_date"),"Actual received date (only if known)",val("Received Date"))),
    checkboxInput(id("estimate"),"Estimate expected delivery from order date and lead time",is.finite(parsed$lead)&&!nzchar(val("Expected Delivery"))),
    uiOutput(id("estimate_note")),
    p(class="text-muted","Estimates are editable, are not actual receipt dates, and do not affect project periods. Working days exclude weekends only; no holidays are assumed."),
    tags$details(open=TRUE,tags$summary("Supplier and purchase category"),div(class="record-form-grid",
      textInput(id("vendor"),"Supplier / Vendor",val("Supplier / Vendor")),textInput(id("catalog"),"Supplier item number",val("Supplier Item #")),
      selectInput(id("category"),"Request type",c("Buyer to determine","Special Item Request","Inventory","Service Request"),selected=parsed$category),
      selectInput(id("channel"),"Purchase category",requisition_channel_choices,selected=parsed$channel),
      textInput(id("manufacturer"),"Manufacturer",val("Manufacturer")),textInput(id("manufacturer_item"),"Manufacturer item number",val("Manufacturer Item #")),
      requisition_shipto_input(id("ship"),"Ship to / contact",val("Ship To"),store,tryCatch(store$access_profile()$username,error=function(e)"")),textInput(id("attention"),"Attention to",val("Deliver To","@@ship_to@@")),
      textInput(id("link"),"Product link",val("Item Link")))),
    tags$details(tags$summary("Additional extracted ERP details"),div(class="record-form-grid",
      div(style="display:none",textInput(id("business_unit"),"ERP business unit",val("ERP Business Unit"))),
      selectInput(id("erp_type"),"ERP requisition type",requisition_types,selected=val("ERP Requisition Type","Standard")),
      textInput(id("budget_status"),"ERP budget check status",val("ERP Budget Status")),textInput(id("line"),"ERP line (if known)",val("ERP Line")),
      requisition_date_input(id("erp_date"),"ERP requisition date",val("ERP Requisition Date")),
      textInput(id("erp_name"),"ERP requisition name",val("ERP Requisition Name")),
      textInput(id("supplier_location"),"Supplier location",val("Supplier Location")),
      textInput(id("master"),"COH item master ID",val("Item Master ID")),
      textInput(id("category_name"),"UNSPSC category",val("UNSPSC Category")),textInput(id("item_category"),"ERP item category",val("ERP Item Category")),
      textInput(id("buyer"),"ERP buyer",val("ERP Buyer")),textInput(id("erp_ship"),"ERP Ship To code",val("ERP Ship To")),
      textInput(id("fund"),"Fund",val("Fund")),textInput(id("department"),"Department",val("Department")),
      textInput(id("operating_unit"),"Operating Unit",val("Operating Unit")),textInput(id("pc_business_unit"),"PC Business Unit",val("PC Business Unit")),
      textInput(id("activity"),"Activity",val("Activity")),textInput(id("delivery_location"),"Delivery location",val("Delivery Location"))),
      textAreaInput(id("notes"),"Notes",value=val("Notes"),rows=2,width="100%")),
    tags$details(tags$summary("Original pasted / OCR text"),tags$pre(style="white-space:pre-wrap;max-height:180px;overflow:auto",parsed$text)))
}
requisition_capture_collect <- function(input,parsed,store) {
  get<-function(nm) input[[paste0("capture_",nm)]]
  txt<-function(nm) requisition_text(get(nm))
  item<-txt("item");qty<-requisition_num(get("quantity"));amount<-requisition_num(get("amount"));basis<-txt("price_basis")
  if(!nzchar(item)||!nzchar(txt("requester"))) stop("Enter an item description and requester.")
  if(!is.finite(qty)||qty<=0||!nzchar(txt("unit"))) stop("Enter a positive quantity and unit.")
  if(!is.finite(amount)||amount<0) stop("Enter a nonnegative amount in USD.")
  if(!basis %in% c("Line total","Unit price","ERP requisition total")) stop("Choose what the source amount represents.")
  if(basis=="ERP requisition total"&&!isTRUE(get("header_confirm"))) stop("Confirm this ERP header amount applies to this one item only, or enter the item's line total.")
  total<-round(if(basis=="Unit price") amount*qty else amount,2)
  if(!is.finite(total)) stop("The line total is too large.")
  category<-txt("category");channel<-txt("channel");status<-txt("status")
  if(!category %in% c("Buyer to determine","Special Item Request","Inventory","Service Request")||!channel %in% requisition_channels) stop("Choose a valid purchase category and request type.")
  if(category %in% c("Special Item Request","Service Request")) channel<-"Special Request"
  if(category=="Inventory") channel<-"COH Item Master"
  if(!status %in% requisition_statuses||(!requisition_is_admin(store)&&status!="Requested")) stop("Purchasing management permission is required to import an ERP status other than Requested.")
  priority<-txt("priority");if(!priority %in% requisition_priorities)stop("Select Low, Medium or High priority.")
  project<-txt("project");if(!grepl("^[0-9]{7}$",project)) stop("Select a seven-digit funding project before saving this imported cost.")
  request<-requisition_date(get("request_date"));if(!nzchar(request))stop("Choose the Request date; it controls the funding period.")
  order<-requisition_date(get("order_date"));fallback<-!nzchar(order)
  raw_order<-requisition_text(parsed$source_values[["Order Date"]])
  if(fallback&&nzchar(raw_order)&&!nzchar(tryCatch(requisition_date(raw_order),error=function(e)"")))stop("The source order date is invalid. Choose the correct order date before continuing.")
  if(fallback)order<-request
  lead<-txt("lead");lead_basis<-txt("lead_basis");if(nzchar(lead)) requisition_estimate_delivery(order,lead,lead_basis)
  expected<-requisition_date(get("expected"));expected_source<-if(nzchar(expected)) "ERP / reviewed date" else ""
  if(isTRUE(get("estimate"))) {if(!nzchar(lead))stop("Enter Lead Time Days or turn off the delivery estimate.");expected<-requisition_estimate_delivery(order,lead,lead_basis);expected_source<-paste0("Estimated: ",lead," ",lead_basis," from ",order,if(fallback) " (Request date fallback)" else "")}
  received<-requisition_date(get("received_date"))
  reference<-requisition_capture_reference(txt("erp"),txt("business_unit"))
  erp_type<-if(is.null(get("erp_type")))requisition_text(parsed$values[["ERP Requisition Type"]],"Standard")else txt("erp_type")
  if(!erp_type%in%requisition_types)stop("Select a valid ERP requisition type.")
  if(erp_type=="Amount Only"&&category!="Service Request")stop("Amount Only is for services. Select Service Request.")
  fields<-list(`Item Description`=item,Project=project,`Funding Source`=project,Requester=txt("requester"),`Requisition Originator`=txt("operator"),Status=status,
    `Request Date`=request,`Order Date`=order,`Expected Delivery`=expected,`Received Date`=received,`Lead Time Days`=lead,`Lead Time Basis`=if(nzchar(lead))lead_basis else "",Quantity=as.character(qty),`Unit of Measure (UOM)`=txt("unit"),
    `Total Price`=as.character(total),`Price Per UOM`=as.character(total/qty),`Request Category`=category,`Purchase Channel`=channel,`Request Type`=erp_type,`Item Type`=if(category=="Service Request") "Service" else "Goods",
    `Priority`=priority,`Ship To`=txt("ship"),`Deliver To`=txt("attention"),`Supplier / Vendor`=txt("vendor"),`Supplier Item #`=txt("catalog"),
    `Manufacturer`=txt("manufacturer"),`Manufacturer Item #`=txt("manufacturer_item"),`Item Link`=txt("link"),`ERP Business Unit`=reference$unit,`ERP Requisition ID`=reference$id,`ERP Line`=txt("line"),
    `ERP Requester`=requisition_text(parsed$values[["Requester"]]),
    `ERP Budget Status`=if(is.null(get("budget_status")))requisition_text(parsed$values[["ERP Budget Status"]])else txt("budget_status"),
    `ERP Requisition Total`=if(is.finite(requisition_capture_number(parsed$values[["Header Total"]])))as.character(requisition_capture_number(parsed$values[["Header Total"]]))else"",
    `ERP Requisition Date`=requisition_date(get("erp_date")),`ERP Requisition Name`=txt("erp_name"),`ERP Buyer`=txt("buyer"),`ERP Ship To`=txt("erp_ship"),`ERP Item Category`=txt("item_category"),
    `Supplier Location`=txt("supplier_location"),`Item Master ID`=txt("master"),`UNSPSC Category`=txt("category_name"),Fund=txt("fund"),Department=txt("department"),`Operating Unit`=txt("operating_unit"),`PC Business Unit`=txt("pc_business_unit"),Activity=txt("activity"),`Delivery Location`=txt("delivery_location"),Notes=txt("notes"))
  for(nm in c("ERP Business Unit","ERP Requisition ID","ERP Line")) if(nzchar(fields[[nm]])&&!grepl("^[0-9]+$",fields[[nm]]))stop(paste(nm,"must contain digits only."))
  list(fields=fields,total=total,source_amount=amount,price_basis=basis,order_fallback=fallback,estimate_note=expected_source)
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
    if(!has_permission(store,"View Requisitions"))return()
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
    if(!has_permission(store,"View Requisitions"))return()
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
  shiny::observeEvent(input$capture_back,{if(has_permission(store,"View Requisitions")&&!is.null(draft()))start(draft()$text)})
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
    if(!has_permission(store,"View Requisitions"))return()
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
      row<-requisition_add_history(row,requisition_actor(store),details);df[index,names(row)]<-row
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
    if(!has_permission(store,"View Requisitions"))return()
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
    if(!has_permission(store,"View Requisitions")||is.null(draft())||busy)return()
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
      funding_save_requisitions(store,dplyr::bind_rows(df,row));safe_append_audit_log(store,"Import Reviewed ERP Item","Requisitions",requisition_value(row,"Record ID"),details=details)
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
requisition_priority_callback <- function(requests,display,store,ns) {
  column<-which(names(display)=="Priority")-1L
  if(length(column)!=1L)return("")
  allowed<-vapply(seq_len(nrow(requests)),function(i)requisition_is_admin(store)||requisition_can_edit(requests[i,,drop=FALSE],store),logical(1))
  eligible<-as.character(requests[["Record ID"]])[allowed]
  tokens<-stats::setNames(lapply(seq_len(nrow(requests)),function(i)requisition_row_token(requests[i,,drop=FALSE])),as.character(requests[["Record ID"]]))
  paste0("var priorityColumn=",column,",priorityOptions=",jsonlite::toJSON(requisition_priorities),",priorityAllowed=",jsonlite::toJSON(eligible),",priorityTokens=",jsonlite::toJSON(tokens,auto_unbox=TRUE),";",
    "table.off('.reqPriority');function drawPriority(){table.cells(null,priorityColumn).every(function(){var c=this,r=table.row(c.index().row).data(),value=String(c.data());if(priorityAllowed.indexOf(r[0])<0)return;var s=$('<select class=\"req-inline-priority\" aria-label=\"Update priority\"></select>').attr('data-record-id',r[0]).attr('data-value',value);if(priorityOptions.indexOf(value)<0)s.append($('<option>').val(value).text(value||'Choose priority'));priorityOptions.forEach(function(v){s.append($('<option>').val(v).text(v));});s.val(value);$(c.node()).empty().append(s);});}",
    "table.on('mousedown.reqPriority click.reqPriority dblclick.reqPriority','select.req-inline-priority',function(e){e.stopPropagation();});table.on('change.reqPriority','select.req-inline-priority',function(){var s=$(this),id=s.attr('data-record-id'),old=table.cell(s.closest('td')[0]).data(),v=s.val();s.val(old);if(v!==old)Shiny.setInputValue(",jsonlite::toJSON(ns("priority_inline_change"),auto_unbox=TRUE),",{record_id:id,priority:v,token:priorityTokens[id],nonce:Date.now()},{priority:'event'});});drawPriority();table.on('draw.reqPriority',drawPriority);")
}
# GuLab UI toolkit 1.8.1 installed

task_node_has_id <- function(node, ids) {
  if (inherits(node,"shiny.tag")) {
    if (!is.null(node$attribs$id) && node$attribs$id %in% ids) return(TRUE)
    return(any(vapply(node$children,task_node_has_id,logical(1),ids=ids)))
  }
  if (is.list(node)) return(any(vapply(node,task_node_has_id,logical(1),ids=ids)))
  FALSE
}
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

# ERP copy/paste recognizes labels without treating product text as field names.
requisition_capture_markdown <- function(text) {
  labels <- unique(unlist(requisition_capture_labels,use.names=FALSE))
  escape <- function(x) gsub("([][{}()+*^$.|?\\\\])","\\\\\\1",x,perl=TRUE)
  labels <- labels[order(nchar(labels),decreasing=TRUE)]
  for(label in labels) {
    pattern <- paste0("(?i)(?:\\*\\*|__)(",escape(label),"\\s*\\*?)(?:\\*\\*|__)")
    text <- gsub(pattern,"\\1",text,perl=TRUE)
  }
  text
}
requisition_capture_person <- function(value,store=NULL,default="") {
  value <- requisition_text(value)
  if(!nzchar(value))return(default)
  people <- requisition_people_directory(store)
  key <- function(x)tolower(gsub("[^[:alnum:]]","",x))
  direct <- match(normalize_login_name(value),people$id)
  if(!is.na(direct))return(people$id[direct])
  names <- sub("\\s*\\([^)]*\\)\\s*$","",people$label)
  # ERP displays Last,First; the user directory displays First Last.
  variants <- c(value,if(grepl(",",value,fixed=TRUE))paste(rev(trimws(strsplit(value,",",fixed=TRUE)[[1L]])),collapse=" ")else character())
  hit <- which(key(names)%in%key(variants) | key(people$label)%in%key(variants))
  if(length(hit)==1L)people$id[hit]else value
}
requisition_capture_reference <- function(reference,unit="") {
  reference<-gsub("\\s+","",requisition_text(reference));unit<-requisition_text(unit)
  if(grepl("/",reference,fixed=TRUE)) {
    if(!grepl("^[0-9]{5}/[0-9]{8,12}$",reference))stop("ERP requisition must be Business Unit/Requisition ID, for example 30000/9300315605.")
    parts<-strsplit(reference,"/",fixed=TRUE)[[1L]];unit<-parts[1L];reference<-parts[2L]
  }
  if(nzchar(reference)&&!grepl("^[0-9]{8,12}$",reference))stop("ERP requisition ID must contain 8 to 12 digits.")
  if(nzchar(unit)&&!grepl("^[0-9]{5}$",unit))stop("ERP business unit must contain five digits.")
  list(unit=unit,id=reference,display=if(nzchar(reference))paste0(if(nzchar(unit))paste0(unit,"/")else"",reference)else"")
}
requisition_duplicate_key <- function(x) {
  x<-as.character(x);x[is.na(x)]<-""
  tolower(gsub("[^[:alnum:]]","",x))
}
requisition_duplicate_dates <- function(df) {
  values<-function(name)if(name%in%names(df))as.character(df[[name]])else rep("",nrow(df))
  date<-funding_parse_dates(values("Order Date"));fallback<-is.na(date)
  date[fallback]<-funding_parse_dates(values("Request Date"))[fallback]
  date
}
requisition_capture_duplicate <- function(df,row,days=30L) {
  empty<-data.frame(`Record ID`=character(),`Item Description`=character(),`Purchase date`=character(),`Days apart`=integer(),Status=character(),Project=character(),`Total Price`=character(),`ERP requisition`=character(),Reason=character(),check.names=FALSE)
  result<-list(exact=character(),related=character(),matches=empty)
  if(!nrow(df)||!nrow(row))return(result)
  df<-ensure_requisition_columns(df);row<-ensure_requisition_columns(row)
  days<-suppressWarnings(as.integer(days));if(length(days)!=1L||is.na(days)||days<1L||days>365L)days<-30L
  value<-function(name)requisition_value(row,name)
  text<-function(name){x<-as.character(df[[name]]);x[is.na(x)]<-"";x}
  key<-requisition_duplicate_key
  ids<-text("Record ID");own_id<-value("Record ID")
  same_ref<-nzchar(value("ERP Requisition ID")) & text("ERP Requisition ID")==value("ERP Requisition ID")
  if(nzchar(value("ERP Business Unit")))same_ref<-same_ref & (text("ERP Business Unit")=="" | text("ERP Business Unit")==value("ERP Business Unit"))
  both_line<-nzchar(value("ERP Line")) & nzchar(text("ERP Line"));same_line<-both_line & text("ERP Line")==value("ERP Line")
  item<-key(value("Item Description"));items<-key(text("Item Description"))
  exact_item<-nzchar(item)&items==item
  vendor<-key(value("Supplier / Vendor"));vendors<-key(text("Supplier / Vendor"))
  vendor_compatible<-!nzchar(vendor)|!nzchar(vendors)|vendors==vendor
  part<-key(value("Supplier Item #"));same_part<-nzchar(part)&key(text("Supplier Item #"))==part & vendor_compatible
  # A truncated requisition title is a possible item match, never an automatic
  # proof that two different ERP lines represent the same item.
  core<-function(x)key(sub("^[^:]{2,40}:","",x))
  target<-core(value("Item Description"));candidates<-core(text("Item Description"))
  similar<-rep(FALSE,nrow(df))
  if(nchar(target)>=8L) {
    lengths<-nchar(candidates);eligible<-which(lengths>=8L)
    if(length(eligible)) {
      distance<-as.numeric(utils::adist(target,candidates[eligible],ignore.case=TRUE))
      near<-distance/pmax(nchar(target),lengths[eligible])<=.18
      prefix<-vapply(candidates[eligible],function(x){short<-if(nchar(x)<nchar(target))x else target;long<-if(nchar(x)<nchar(target))target else x;nchar(short)>=12L && startsWith(long,short) && nchar(short)/nchar(long)>=.6},logical(1))
      similar[eligible]<-near|prefix
    }
  }
  antigen<-function(x){raw<-core(x);out<-sub("^(anti)","",raw);out<-sub("(polyclonal|monoclonal)?antibod(y|ies).*$","",out);out[!grepl("antibod(y|ies)",raw)|nchar(out)<3L]<-"";out}
  antibody<-antigen(value("Item Description"));antibodies<-antigen(text("Item Description"))
  similar<-similar|(nzchar(antibody)&antibodies==antibody)
  date<-requisition_duplicate_dates(df);new_date<-requisition_duplicate_dates(row)[1L]
  distance<-abs(as.integer(date-new_date));date_unknown<-is.na(distance);recent<-!date_unknown & distance<=days
  item_match<-exact_item|same_part|similar
  cancelled<-requisition_cost_ledger(df)$Cancelled
  exact<-same_ref & ifelse(both_line,same_line,same_part|exact_item)
  possible<-(same_ref & !exact) | (!cancelled & item_match & (recent|date_unknown) & !exact)
  self<-nzchar(own_id)&ids==own_id;exact[self]<-FALSE;possible[self]<-FALSE
  exact[is.na(exact)]<-FALSE;possible[is.na(possible)]<-FALSE
  keep<-which(exact|possible)
  if(!length(keep))return(result)
  reason<-vapply(keep,function(i){
    if(exact[i])return("Same ERP requisition and item/line — already recorded")
    flags<-c(if(same_ref[i])"Same ERP requisition; check separate line/header"else NULL,
      if(same_part[i])"Same supplier item number"else if(exact_item[i])"Same item description"else if(similar[i])"Similar / truncated description"else NULL,
      if(is.na(distance[i]))"Purchase date unavailable"else paste0(distance[i]," days apart"))
    paste(flags,collapse=" · ")
  },character(1))
  reference<-ifelse(nzchar(text("ERP Requisition ID")),paste0(ifelse(nzchar(text("ERP Business Unit")),paste0(text("ERP Business Unit"),"/"),""),text("ERP Requisition ID")),"")
  matches<-data.frame(`Record ID`=ids[keep],`Item Description`=text("Item Description")[keep],`Purchase date`=ifelse(is.na(date[keep]),"",as.character(date[keep])),`Days apart`=distance[keep],Status=text("Status")[keep],Project=requisition_project_info(df)$Project[keep],`Total Price`=currency_text(requisition_amounts(df)[keep]),`ERP requisition`=reference[keep],Reason=reason,check.names=FALSE)
  order<-order(!exact[keep],is.na(distance[keep]),distance[keep],ids[keep]);matches<-matches[order,,drop=FALSE]
  list(exact=ids[exact],related=ids[possible],matches=matches)
}
requisition_duplicate_signature <- function(row,df,matches,days) {
  fields<-intersect(c("Item Description","Supplier Item #","Supplier / Vendor","Order Date","Request Date","ERP Business Unit","ERP Requisition ID","ERP Line"),names(row))
  row<-row
  if("Order Date"%in%fields && !nzchar(requisition_value(row,"Order Date")))row[["Order Date"]]<-requisition_value(row,"Request Date")
  keys<-intersect(matches$matches[["Record ID"]],as.character(df[["Record ID"]]))
  existing<-df[as.character(df[["Record ID"]])%in%keys,,drop=FALSE]
  as.character(jsonlite::toJSON(list(row=as.list(row[1L,fields,drop=FALSE]),existing=strip_internal_columns(existing),days=days),auto_unbox=TRUE,na="null"))
}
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

requisition_order_newest <- function(df) {
  if(!is.data.frame(df)||!nrow(df))return(df)
  dates<-requisition_duplicate_dates(df)
  ids<-if("Record ID"%in%names(df))as.character(df[["Record ID"]])else rep("",nrow(df))
  df[order(dates,ids,seq_len(nrow(df)),decreasing=TRUE,na.last=TRUE),,drop=FALSE]
}

# ERP capture and repeat-purchase review 1.9.1

# Clipboard text may contain visible escape notation instead of line breaks.
# Decode known separators only; never evaluate pasted strings as R or HTML.
requisition_capture_normalize <- function(text) {
  text<-requisition_text(text)
  for(token in c("\\r\\n","\\n","\\r","\\u000D\\u000A","\\u000d\\u000a","\\u000A","\\u000a","\\u000D","\\u000d","\\x0A","\\x0a","\\x0D","\\x0d","_x000D_","_x000A_"))text<-gsub(token,"\n",text,fixed=TRUE)
  text<-gsub("\\t","\t",text,fixed=TRUE)
  text<-gsub("\r\n?","\n",text,perl=TRUE)
  text<-gsub("[\u2028\u2029\u0085]","\n",text,perl=TRUE)
  text<-gsub("[\u00a0\u202f\u2007]"," ",text,perl=TRUE)
  text<-gsub("[\u200b\u200c\u200d\u200e\u200f\u2060\ufeff]","",text,perl=TRUE)
  text<-gsub("(?i)&nbsp;|&#160;|&#xA0;"," ",text,perl=TRUE)
  text<-gsub("(?i)<br\\s*/?>|</(?:p|div|tr|li|h[1-6])\\s*>","\n",text,perl=TRUE)
  text<-gsub("(?i)</(?:td|th)\\s*>","\t",text,perl=TRUE)
  text<-gsub("</?[A-Za-z][^>]*>","",text,perl=TRUE)
  text<-gsub("\uff1a",":",text,fixed=TRUE)
  text<-requisition_capture_markdown(text)
  labels<-unique(unlist(requisition_capture_labels,use.names=FALSE))
  escape<-function(x)gsub("([][{}()+*^$.|?\\\\])","\\\\\\1",x,perl=TRUE)
  for(label in labels[order(nchar(labels),decreasing=TRUE)]) {
    # Markdown's bare backslash, or a copied table pipe, may separate a label
    # from its value without an actual line-feed character.
    pattern<-paste0("(?im)(",escape(label),")[ \\t]*:?[ \\t]*(?:\\\\|\\|)[ \\t]*")
    text<-gsub(pattern,"\\1\n",text,perl=TRUE)
  }
  text<-gsub(paste0("\\\\[ \\t]*(?=(?:",paste(vapply(labels,escape,character(1)),collapse="|"),"))"),"\n",text,perl=TRUE)
  text<-gsub("[ \\t]*\\\\[ \\t]*(?=\n|$)","",text,perl=TRUE)
  text<-gsub("(?m)^[ \\t]*[|>][ \\t]*|[ \\t]*\\|[ \\t]*$","",text,perl=TRUE)
  text<-gsub("[ \\t]+\\|[ \\t]+","\n",text,perl=TRUE)
  trimws(text)
}
requisition_capture_primary_values <- function(parsed,store,ns) {
  val<-function(name,default=""){value<-requisition_text(parsed$values[[name]]);if(nzchar(value))value else default}
  reference<-requisition_capture_reference(val("ERP Requisition ID"),val("ERP Business Unit"))
  status<-if(requisition_is_admin(store))val("Status","Open")else"Requested"
  priority<-val("Priority","Medium");priority_index<-match(tolower(priority),tolower(requisition_priorities));priority<-if(is.na(priority_index))"Medium"else requisition_priorities[priority_index]
  values<-list(item=val("Item Description"),erp=reference$display,business_unit=reference$unit,
    requester=requisition_capture_person(val("Requester"),store,requisition_actor(store)),
    operator=requisition_capture_person(val("Requisition Originator"),store,site_cfg("default_operator","")),
    status=status,project=val("Project"),quantity=as.character(parsed$quantity),unit=parsed$unit,
    amount=if(is.finite(parsed$amount))as.character(parsed$amount)else"",price_basis=parsed$price_basis,
    priority=priority,header_confirm=FALSE,
    vendor=val("Supplier / Vendor"),catalog=val("Supplier Item #"),manufacturer=val("Manufacturer"),manufacturer_item=val("Manufacturer Item #"),
    attention=val("Deliver To","@@ship_to@@"),link=val("Item Link"),erp_type=val("ERP Requisition Type","Standard"),budget_status=val("ERP Budget Status"),line=val("ERP Line"),
    erp_name=val("ERP Requisition Name"),supplier_location=val("Supplier Location"),master=val("Item Master ID"),category_name=val("UNSPSC Category"),
    item_category=val("ERP Item Category"),buyer=val("ERP Buyer"),erp_ship=val("ERP Ship To"),fund=val("Fund"),department=val("Department"),
    operating_unit=val("Operating Unit"),pc_business_unit=val("PC Business Unit"),activity=val("Activity"),delivery_location=val("Delivery Location"))
  names(values)<-vapply(names(values),function(key)ns(paste0("capture_",key)),character(1))
  values
}
requisition_prepare_inline_total <- function(old,value) {
  text<-requisition_text(value)
  if(!grepl("^\\$?[ ]*(?:[0-9]+|[0-9]{1,3}(?:,[0-9]{3})+)(?:\\.[0-9]{1,2})?$",text,perl=TRUE))stop("Enter a nonnegative total in USD with at most two decimals, for example 149.00. Blank is not a total.")
  total<-suppressWarnings(as.numeric(gsub("[$, ]","",text)))
  if(!is.finite(total)||total<0)stop("Total Price must be a finite, nonnegative amount.")
  quantity<-requisition_num(requisition_value(old,"Quantity"));if(!is.finite(quantity)||quantity<=0)quantity<-1
  row<-old;row[["Total Price"]]<-as.character(round(total,2));row[["Price Per UOM"]]<-as.character(total/quantity)
  if(!isTRUE(all.equal(unname(requisition_amounts(row)),round(total,2),tolerance=1e-10)))stop("Total verification failed. No change saved.")
  row
}
requisition_inline_admin_callback <- function(requests,display,store,ns) {
  if(!requisition_is_admin(store)) {
    own<-setNames(lapply(seq_len(nrow(requests)),function(i)isTRUE(requisition_can_edit(requests[i,,drop=FALSE],store))),as.character(requests[["Record ID"]]))
    cols<-match(c("Item Description","Total Price","Request Date","Quantity","Requester"),names(display))-1L
    return(paste0("var ownEdit=",jsonlite::toJSON(own,auto_unbox=TRUE),",ownCols=",jsonlite::toJSON(cols[!is.na(cols)]),",ownBtn=",jsonlite::toJSON(ns("edit_request"),auto_unbox=TRUE),";",
      "function ownMark(){table.rows().every(function(){var d=this.data(),i=this.index();if(d&&ownEdit[String(d[0])])ownCols.forEach(function(c){var n=table.cell(i,c).node();if(n)$(n).attr('title','Double-click this row to edit your request (until it is Approved)').addClass('req-own-editable').css('border-bottom','1px dashed #9db0e8');});});}",
      "table.off('.ownEdit');table.on('dblclick.ownEdit','tbody tr',function(){var d=table.row(this).data();if(d&&ownEdit[String(d[0])])setTimeout(function(){var b=document.getElementById(ownBtn);if(b)b.click();},500);});table.on('draw.ownEdit',ownMark);ownMark();"))
  }
  columns<-setNames(match(c("Total Price","ERP Requisition"),names(display))-1L,c("total","erp"))
  tokens<-setNames(lapply(seq_len(nrow(requests)),function(i)requisition_row_token(requests[i,,drop=FALSE])),as.character(requests[["Record ID"]]))
  values<-setNames(lapply(seq_len(nrow(requests)),function(i){row<-requests[i,,drop=FALSE];known<-nzchar(requisition_value(row,"Total Price"))||nzchar(requisition_value(row,"Price Per UOM"));list(total=if(known)as.character(requisition_amounts(row)[1L])else"",erp=requisition_capture_reference(requisition_value(row,"ERP Requisition ID"),requisition_value(row,"ERP Business Unit"))$display)}),as.character(requests[["Record ID"]]))
  paste0("var adminColumns=",jsonlite::toJSON(as.list(columns),auto_unbox=TRUE),",adminTokens=",jsonlite::toJSON(tokens,auto_unbox=TRUE),",adminValues=",jsonlite::toJSON(values,auto_unbox=TRUE),";",
    "var adminNode=table.table().node();if(adminNode._adminEditGuard)['mousedown','click'].forEach(function(t){adminNode.removeEventListener(t,adminNode._adminEditGuard,true);});adminNode._adminEditGuard=function(e){var td=$(e.target).closest('td');if(!td.length)return;var ix=table.cell(td[0]).index();if(ix&&(ix.column===adminColumns.total||ix.column===adminColumns.erp)){e.stopImmediatePropagation();e.stopPropagation();}};['mousedown','click'].forEach(function(t){adminNode.addEventListener(t,adminNode._adminEditGuard,true);});",
    "table.off('.adminInline');table.on('dblclick.adminInline','tbody td',function(e){var cell=table.cell(this),ix=cell.index();if(!ix)return;var key=ix.column===adminColumns.total?'total':ix.column===adminColumns.erp?'erp':null;if(!key)return;e.stopImmediatePropagation();e.stopPropagation();var td=$(this);if(td.find('input').length)return;var r=table.row(ix.row).data(),id=String(r[0]),old=adminValues[id][key]||'',html=td.html(),input=$('<input type=\"text\" class=\"req-admin-inline-editor\" autocomplete=\"off\">').attr('aria-label',key==='total'?'Edit Total Price':'Edit ERP Requisition').attr('placeholder',key==='total'?'Total USD':'30000/9300315602').css({width:'100%',minWidth:'150px',padding:'5px',border:'1px solid #3157d5',borderRadius:'5px'}).val(old),done=false;td.empty().append(input);function finish(save){if(done)return;done=true;var value=input.val();td.html(html);if(save&&value!==old)Shiny.setInputValue(",jsonlite::toJSON(ns("admin_inline_change"),auto_unbox=TRUE),",{record_id:id,field:key,value:value,token:adminTokens[id],nonce:Date.now()},{priority:'event'});}input.on('mousedown click dblclick',function(x){x.stopPropagation();});input.on('keydown',function(x){if(x.key==='Enter'){x.preventDefault();finish(true);}if(x.key==='Escape'){x.preventDefault();finish(false);}});input.on('blur',function(){finish(true);});input.trigger('focus').trigger('select');});",
    "[adminColumns.total,adminColumns.erp].forEach(function(c){if(c>=0)table.cells(null,c).nodes().to$().attr('title','Double-click to edit. Enter saves; Escape cancels.').addClass('req-admin-editable');});",
    if(isTRUE(tryCatch(identical(as.character(store$access_profile()$role),"Super_Admin"),error=function(e)FALSE)))paste0("table.off('.superRow');table.on('dblclick.superRow','tbody tr',function(e){var td=$(e.target).closest('td');if(!td.length||$(e.target).closest('input,select,a,button,textarea').length)return;var ix=table.cell(td[0]).index();if(!ix||ix.column===adminColumns.total||ix.column===adminColumns.erp)return;var tries=16;(function go(){var b=document.getElementById(",jsonlite::toJSON(ns("review"),auto_unbox=TRUE),");if(b)b.click();else if(--tries>0)setTimeout(go,250);})();});") else "")
}
requisition_project_usage_card <- function(store,requests,ns) {
  if(!has_permission(store,"View Funding Projects"))return(tagList(tags$style(HTML(paste0("/* req-metrics-3col */ #main_page.gulab-list-page #", ns("metrics"), "{grid-template-columns:repeat(3,minmax(0,1fr))}"))),metric_card("Received / completed",sum(as.character(requests$Status) %in% requisition_completed),"Delivered or closed","teal")))
  summary<-funding_budget_summary(funding_get_projects(store),requests,Sys.Date())
  active<-if(nrow(summary))summary[summary$Status=="Active",,drop=FALSE]else summary
  div(class="metric-card tone-teal req-project-usage", `data-project-overview`="1.9.3",
    div(class="req-project-heading",strong("Available projects"),actionButton(ns("open_funding"),"Funding Projects →",class="btn-light")),
    if(!nrow(active))p(class="task-note","No active projects in the current period.")else tagList(lapply(seq_len(nrow(active)),function(i){row<-active[i,,drop=FALSE]
      div(class="req-project-line",`data-project-id`=row[["Project ID"]],
        div(class="req-project-label",strong(row[["Project ID"]]),span(class="req-project-state",row$Status)),
        div(class="req-project-budget",HTML(funding_progress_html(row[["Used / committed"]],row[["Cycle Limit"]],row$Utilization)),
          tags$small(class="req-project-period",paste(row$Period,"·",row[["Counted Lines"]],"requests",if(is.finite(row$Remaining))paste("·",currency_text(row$Remaining),"remaining")else""))))})),
    p(class="task-note",style="margin:6px 0 0","Fulfilled + pending; canceled excluded"))
}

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

requisition_import_targets <- function(df,parsed) {
  df<-ensure_requisition_columns(df);values<-parsed$source_values %||% parsed$values
  get<-function(n)requisition_text(values[[n]])
  result<-data.frame(`Record ID`=character(),Reason=character(),Strong=logical(),check.names=FALSE)
  if(!nrow(df))return(result)
  hit<-rep(FALSE,nrow(df));strong<-hit;reason<-rep("",nrow(df))
  add<-function(mask,label,is_strong=FALSE){mask[is.na(mask)]<-FALSE;hit<<-hit|mask;strong<<-strong|(mask&is_strong);reason[mask]<<-ifelse(nzchar(reason[mask]),paste(reason[mask],label,sep="; "),label)}
  ids<-as.character(df[["Record ID"]])
  if(nzchar(get("Record ID")))add(ids==get("Record ID"),"Internal Record ID",TRUE)
  ref<-tryCatch(requisition_capture_reference(get("ERP Requisition ID"),get("ERP Business Unit")),error=function(e)list(id="",unit=""))
  if(!nzchar(ref$id)&&nzchar(get("Business Unit/Requisition ID")))ref<-tryCatch(requisition_capture_reference(get("Business Unit/Requisition ID")),error=function(e)list(id="",unit=""))
  if(nzchar(ref$id)) {
    refs<-lapply(seq_len(nrow(df)),function(i)tryCatch(requisition_capture_reference(requisition_value(df[i,,drop=FALSE],"ERP Requisition ID"),requisition_value(df[i,,drop=FALSE],"ERP Business Unit")),error=function(e)list(id="",unit="")))
    same<-vapply(refs,function(x)x$id==ref$id&&(!nzchar(ref$unit)||!nzchar(x$unit)||x$unit==ref$unit),logical(1))
    line<-get("ERP Line");existing_line<-as.character(df[["ERP Line"]]);existing_line[is.na(existing_line)]<-""
    if(nzchar(line)) {
      add(same&existing_line==line,"ERP business unit, requisition and line",TRUE)
      add(same&!nzchar(existing_line),"Same ERP requisition; existing line number is missing")
    }else add(same,"Same ERP requisition; verify the item/line",TRUE)
  }
  legacy<-get("Requisition Name / Internal P_ID")
  if(nzchar(legacy)&&"Requisition Name / Internal P_ID"%in%names(df))add(as.character(df[["Requisition Name / Internal P_ID"]])==legacy,"Legacy requisition number; verify the item/line")
  source_date<-requisition_text(parsed$values[["Order Date"]],requisition_text(parsed$values[["Request Date"]]))
  distance<-abs(as.integer(requisition_duplicate_dates(df)-funding_parse_dates(source_date)[1L]))
  for(part in c("Supplier Item #","Manufacturer Item #"))if(nzchar(get(part))) {
    same<-requisition_duplicate_key(df[[part]])==requisition_duplicate_key(get(part))&!is.na(distance)&distance<=3L
    add(same,paste(part,"and purchase date (candidate only)"))
  }
  index<-which(hit)
  if(!length(index))return(result)
  result<-data.frame(`Record ID`=ids[index],Reason=reason[index],Strong=strong[index],`Item Description`=as.character(df[["Item Description"]][index]),`ERP Requisition`=requisition_display(df[index,,drop=FALSE])[["ERP Requisition"]],`ERP Line`=as.character(df[["ERP Line"]][index]),`Order Date`=as.character(requisition_duplicate_dates(df[index,,drop=FALSE])),Project=requisition_project_info(df[index,,drop=FALSE])$Project,`Total Price`=currency_text(requisition_amounts(df[index,,drop=FALSE])),Status=as.character(df$Status[index]),check.names=FALSE)
  result[order(!result$Strong,result[["Record ID"]]),,drop=FALSE]
}
requisition_import_default_target <- function(targets)if(nrow(targets)==1L&&isTRUE(targets$Strong[1L]))targets[["Record ID"]][1L]else"__NEW__"
requisition_import_seed <- function(parsed,old) {
  raw<-parsed$source_values %||% list();p<-parsed
  read<-requisition_import_source_fields(parsed)
  # ERP Requested For is displayed for comparison, but does not automatically
  # replace the lab end user. An explicit selection remains possible.
  if(nzchar(requisition_text(raw$Requester)))read<-c(read,"Requester")
  if(nzchar(requisition_text(raw$Notes)))read<-c(read,"Notes")
  for(n in names(old))if(!n%in%read)p$values[[n]]<-requisition_value(old,n)
  if(!"Quantity"%in%read)p$quantity<-requisition_num(requisition_value(old,"Quantity"))
  if(!is.finite(p$quantity)||p$quantity<=0)p$quantity<-1
  if(!"Unit of Measure (UOM)"%in%read)p$unit<-requisition_value(old,"Unit of Measure (UOM)")
  if(!nzchar(p$unit))p$unit<-"EA"
  if(!"Total Price"%in%read){p$amount<-requisition_amounts(old)[1L];p$price_basis<-"Line total"}
  if(!"Project"%in%read)p$values$Project<-funding_request_project(old)
  if(!"Quantity"%in%read)p$warnings<-sub("Quantity was missing or unreadable; defaulted to 1. Confirm it.","Quantity was not read from the source; the existing quantity is retained for this update.",p$warnings,fixed=TRUE)

  p
}
requisition_import_source_fields <- function(parsed) {
  raw<-parsed$source_values %||% list();present<-names(raw)[vapply(raw,function(x)nzchar(requisition_text(x)),logical(1))]
  map<-list(`Item Description`=c("Item Description","ERP Requisition Name"),`ERP Requester`="Requester",`Requisition Originator`="Requisition Originator",Status="Status",Priority="Priority",Project="Project",`ERP Requisition ID`=c("ERP Requisition ID","Business Unit/Requisition ID"),`ERP Business Unit`=c("ERP Business Unit","Business Unit/Requisition ID"),`ERP Line`="ERP Line",Quantity="Quantity",`Unit of Measure (UOM)`="Unit of Measure (UOM)",`Total Price`=c("Total Price","Header Total","Unit Price"),`Request Date`="Request Date",`Order Date`="Order Date",`ERP Requisition Date`="ERP Requisition Date",`Expected Delivery`="Expected Delivery",`Received Date`="Received Date",`Lead Time Days`="Lead Time Days",`Lead Time Basis`="Lead Time Days",`Supplier / Vendor`="Supplier / Vendor",`Supplier Item #`="Supplier Item #",Manufacturer="Manufacturer",`Manufacturer Item #`="Manufacturer Item #",`Deliver To`="Deliver To",`Delivery Location`="Delivery Location",`Item Link`="Item Link",`ERP Budget Status`="ERP Budget Status",`ERP Requisition Name`="ERP Requisition Name",`ERP Requisition Type`="ERP Requisition Type",`ERP Requisition Total`="Header Total",`ERP Ship To`="ERP Ship To",`ERP Buyer`="ERP Buyer",`ERP Item Category`="ERP Item Category",`Item Master ID`="Item Master ID",`Supplier Location`="Supplier Location",`UNSPSC Category`="UNSPSC Category",Fund="Fund",Department="Department",`Operating Unit`="Operating Unit",`PC Business Unit`="PC Business Unit",Activity="Activity")
  fields<-names(map)[vapply(map,function(aliases)any(aliases%in%present),logical(1))]
  if(grepl("[A-Za-z]",requisition_text(raw$Quantity)))fields<-c(fields,"Unit of Measure (UOM)")
  if("Status"%in%fields){st<-requisition_normalize_status(requisition_text(raw$Status));if(nzchar(st)&&!st%in%requisition_statuses)gulab_register_erp_status(st);if(!nzchar(st))fields<-setdiff(fields,"Status")}
  dates<-intersect(fields,c("Request Date","Order Date","ERP Requisition Date","Expected Delivery","Received Date"))
  for(n in dates)if(!nzchar(tryCatch(requisition_date(raw[[n]]),error=function(e)"")))fields<-setdiff(fields,n)
  if("Quantity"%in%fields&&(!is.finite(requisition_capture_number(raw$Quantity))||requisition_capture_number(raw$Quantity)<=0))fields<-setdiff(fields,"Quantity")
  if("Project"%in%fields&&!grepl("^[0-9]{7}$",requisition_text(parsed$values$Project)))fields<-setdiff(fields,"Project")
  if("Total Price"%in%fields&&!any(vapply(c("Total Price","Header Total","Unit Price"),function(n)is.finite(requisition_capture_number(raw[[n]])),logical(1))))fields<-setdiff(fields,"Total Price")
  if("ERP Requisition Total"%in%fields&&!is.finite(requisition_capture_number(raw[["Header Total"]])))fields<-setdiff(fields,"ERP Requisition Total")
  for(n in intersect(fields,c("ERP Business Unit","ERP Requisition ID","ERP Line")))if(!grepl("^[0-9]+$",requisition_text(parsed$values[[n]])))fields<-setdiff(fields,n)
  unique(fields)
}
requisition_import_same <- function(field,a,b) {
  a<-requisition_text(a);b<-requisition_text(b)
  if(field%in%c("Total Price","Price Per UOM","Quantity","ERP Requisition Total","Lead Time Days")&&nzchar(a)&&nzchar(b)) {
    x<-requisition_num(a);y<-requisition_num(b);if(is.finite(x)&&is.finite(y))return(abs(x-y)<1e-8)
  }
  identical(a,b)
}
requisition_import_diff <- function(old,fields,parsed) {
  source<-requisition_import_source_fields(parsed)
  excluded<-c("Funding Source","FundingSource","Price Per UOM","Item Type","Request Type")
  names<-setdiff(names(fields),excluded)
  names<-names[!vapply(names,function(n)requisition_import_same(n,requisition_value(old,n),fields[[n]]),logical(1))]
  data.frame(Field=names,Existing=vapply(names,function(n)requisition_value(old,n),character(1)),Imported=vapply(names,function(n)requisition_text(fields[[n]]),character(1)),`Suggested`=names%in%source,Source=ifelse(names=="Requester","ERP person; confirm the lab end user",ifelse(names%in%source,"Read from import","Default / manually reviewed; not selected automatically")),check.names=FALSE)
}
requisition_import_apply <- function(old,fields,selected) {
  allowed<-setdiff(names(fields),c("Record ID","Created By",".row_id","History","Status History","History Revisions","Imported At","Import Source","Funding Source","FundingSource","Price Per UOM",requisition_sync_protected))
  if(!length(selected)||any(!selected%in%allowed))stop("Select one or more fields from the comparison.")
  row<-old
  for(n in selected)row[[n]]<-requisition_text(fields[[n]])
  if("Project"%in%selected)for(n in intersect(c("Funding Source","FundingSource"),names(row)))row[[n]]<-row$Project
  if(any(c("Quantity","Total Price")%in%selected)) {
    total<-if("Total Price"%in%selected)requisition_num(fields[["Total Price"]])else requisition_amounts(old)[1L]
    quantity<-requisition_num(row$Quantity)
    if(!is.finite(total)||total<0||!is.finite(quantity)||quantity<=0)stop("The selected amount and quantity must be valid.")
    row[["Total Price"]]<-as.character(round(total,2));row[["Price Per UOM"]]<-as.character(total/quantity)
  }
  for(n in c("Record ID","Created By",".row_id"))if(n%in%names(old)&&!identical(old[[n]],row[[n]]))stop("Import would change the record identity.")
  row
}
requisition_import_review_fields <- function(parsed,fields) {
  p<-parsed;p$values<-modifyList(p$values,fields);p$quantity<-requisition_num(fields$Quantity);p$unit<-requisition_text(fields[["Unit of Measure (UOM)"]]);p$amount<-requisition_num(fields[["Total Price"]]);p$price_basis<-"Line total";p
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
gulab_erp_projects_note <- function(pr) {
  paste0(pr$read," order page(s) read; ",pr$found," project(s) found.",
    if(length(pr$failed))paste0(" Could not read: ",paste(pr$failed,collapse="; "),".") else "",
    if(length(pr$nofound))paste0(" Page opened but no Project found: ",paste(vapply(pr$nofound,function(o)paste0(o," (",pr$info[[o]],")"),character(1)),collapse="; "),".") else "",
    if(length(pr$partial))paste0(" More accounting rows exist than were shown: ",paste(pr$partial,collapse=", "),".") else "")
}
gulab_erp_sync_merge <- function(old,new) {
  result<-old
  for(row in new) {
    # A second view of an order must not create a second header/line purchase.
    if(row$kind=="line")result<-Filter(function(x)!(x$erp==row$erp&&x$kind=="header"),result)
    if(row$kind=="header"&&any(vapply(result,function(x)x$erp==row$erp&&x$kind=="line",logical(1))))next
    result[[row$key]]<-row
  }
  if(length(result)>1000L)stop("Read at most 1,000 lines in one batch. Save or clear this batch before continuing.")
  result
}
gulab_erp_sync_match <- function(df,source) {
  if(identical(source$kind,'po'))return(which(as.character(df[['Record ID']])==as.character(source$record_id)))  # gulab_erp_flow4
  refs<-lapply(seq_len(nrow(df)),function(i)tryCatch(requisition_capture_reference(requisition_value(df[i,,drop=FALSE],"ERP Requisition ID"),requisition_value(df[i,,drop=FALSE],"ERP Business Unit")),error=function(e)list(unit="",id="")))
  ref<-requisition_capture_reference(source$erp)
  hit<-vapply(refs,function(x)identical(x$id,ref$id)&&(!nzchar(x$unit)||x$unit==ref$unit),logical(1))
  lines<-as.character(df[["ERP Line"]]);lines[is.na(lines)]<-""
  if(source$kind=="line") {
    exact<-hit&lines==requisition_text(source$line)
    hit<-if(any(exact))exact else hit&!nzchar(lines)
  }
  which(hit)
}
gulab_erp_sync_fields <- function(source) {
  if(identical(source$kind,'po')){po<-source$po;one<-function(v)if(length(v))paste(v,collapse=", ")else"";dt<-one(po$date);dd<-suppressWarnings(as.Date(dt,format="%m/%d/%Y"));if(!is.na(dd))dt<-as.character(dd)
    out<-list(`Purchase Order(s)`=one(po$po),`PO Date`=dt,`PO Status`=one(po$status),`PO Supplier ID`=one(po$supplier_id),`PO Supplier Name`=one(po$supplier),`ERP Buyer`=one(po$buyer));return(out[vapply(out,function(v)nzchar(requisition_text(v)),logical(1))])}
  ref<-requisition_capture_reference(source$erp)
  out<-list(Status=source$status,`ERP Business Unit`=ref$unit,`ERP Requisition ID`=ref$id,
    `ERP Requisition Name`=requisition_text(source$name,source$description),
    `ERP Requisition Date`=requisition_date(source$date),`ERP Requester`=requisition_text(source$requester),
    `ERP Budget Status`=requisition_text(source$budget),`Item Description`=source$description)
  header<-if(!is.null(source$header_amount))source$header_amount else if(source$kind=="header")source$amount else NULL
  if(!is.null(header)&&is.finite(as.numeric(header)))out[["ERP Requisition Total"]]<-as.character(as.numeric(header))
  if(source$kind=="line") {
    out[["ERP Line"]]<-requisition_text(source$line);out[["Total Price"]]<-as.character(source$amount)
    if(is.finite(requisition_num(source$quantity))&&requisition_num(source$quantity)>0)out$Quantity<-requisition_text(source$quantity)
    if(nzchar(requisition_text(source$unit)))out[["Unit of Measure (UOM)"]]<-gulab_erp_sync_unit(source$unit)
  }
  if(grepl("^[0-9]{7}$",requisition_text(source$project)))out$Project<-source$project
  if(!is.null(source$po)){po<-source$po;one<-function(v)if(length(v))paste(v,collapse=", ")else"";dt<-one(po$date);dd<-suppressWarnings(as.Date(dt,format="%m/%d/%Y"));if(!is.na(dd))dt<-as.character(dd)  # gulab_erp_flow2
    out[["Purchase Order(s)"]]<-one(po$po);out[["PO Date"]]<-dt;out[["PO Status"]]<-one(po$status);out[["PO Supplier ID"]]<-one(po$supplier_id);out[["PO Supplier Name"]]<-one(po$supplier);out[["ERP Buyer"]]<-one(po$buyer)}
  map<-c(entered_by="Requisition Originator",vendor="Supplier / Vendor",part="Supplier Item #",manufacturer="Manufacturer",manufacturer_part="Manufacturer Item #",expected="Expected Delivery",lead="Lead Time Days",ship="ERP Ship To",fund="Fund",department="Department",pc_unit="PC Business Unit",activity="Activity")
  for(key in names(map))if(nzchar(requisition_text(source[[key]])))out[[map[[key]]]]<-requisition_text(source[[key]])
  out[vapply(out,function(x)nzchar(requisition_text(x)),logical(1))]
}
gulab_erp_sync_unit <- function(unit) {
  aliases<-c(each="EA",ea="EA",box="BX",bx="BX",case="CA",ca="CA",bottle="BO",bo="BO",pack="PK",pk="PK",kit="KT",kt="KT",vial="VI",vi="VI",tube="TB",tb="TB")
  raw<-requisition_text(unit);key<-tolower(raw)
  if(key%in%names(aliases))unname(aliases[key])else raw
}
gulab_erp_sync_new <- function(df,source,defaults,store) {
  if(isTRUE(source$project_conflict))stop("Several accounting projects were found on this order. Review its allocation with the detailed import; no project is guessed.")
  fields<-gulab_erp_sync_fields(source)
  override<-if(!is.null(defaults$projects))requisition_text(defaults$projects[[source$key]])else""
  project<-if(nzchar(override))override else requisition_text(fields$Project,defaults$project)
  if(nzchar(project)&&!grepl("^[0-9]{7}$",project))stop("Project must be a registered 7-digit funding project number.")
  if(source$kind=="header"&&!isTRUE(defaults$single))stop("Confirm that selected list-only requisitions each contain one item; otherwise read their item details first.")
  qty<-if(source$kind=="line")requisition_num(source$quantity)else NA_real_
  if(!is.finite(qty)||qty<=0)qty<-1
  unit<-gulab_erp_sync_unit(requisition_text(source$unit,"EA"))
  requester<-requisition_text(defaults$requester)
  operator<-if(nzchar(requisition_text(source$entered_by)))requisition_capture_person(source$entered_by,store,defaults$operator)else requisition_text(defaults$operator)
  if(!nzchar(requester)||!nzchar(operator))stop("Choose the lab requester/end user and order operator.")
  priority_index<-match(tolower(requisition_text(source$priority,"Medium")),tolower(requisition_priorities))
  if(is.na(priority_index))stop("Unknown ERP priority. Review the detailed import.")
  row<-df[0,,drop=FALSE];row[1L,]<-NA;row[]<-lapply(row,function(x)"")
  fields<-modifyList(fields,list(`Record ID`=paste0("pending-",gsub("[^0-9]","",source$erp),"-",requisition_text(source$line,"header")),
    Project=project,`Funding Source`=project,Requester=requester,`Requisition Originator`=operator,
    `Item Description`=source$description,`Request Date`=requisition_date(source$date),`Order Date`=requisition_date(source$date),
    Quantity=as.character(qty),`Unit of Measure (UOM)`=unit,`Total Price`=as.character(source$amount),`Price Per UOM`=as.character(as.numeric(source$amount)/qty),
    Priority=requisition_priorities[priority_index],`Request Type`=requisition_text(source$type,"Standard"),`Request Category`="Buyer to determine",`Purchase Channel`="Buyer to determine",`Item Type`="Goods",`Ship To`="@@ship_to@@",`Created By`=requisition_actor(store),
    `Import Source`=paste("ERP browser",source$kind),`Imported At`=source$read_at))
  for(n in names(fields))row[[n]]<-fields[[n]]
  if(!row[["Request Type"]]%in%requisition_types)stop("Unknown ERP requisition type. Review the detailed import.")
  if(!row$Priority%in%requisition_priorities)stop("Unknown ERP priority. Review the detailed import.")
  if(row[["Request Type"]]=="Amount Only") {row[["Request Category"]]<-"Service Request";row[["Item Type"]]<-"Service"}
  for(n in intersect(c("Funding Source","FundingSource"),names(row)))row[[n]]<-project
  row$.row_id<-if(nrow(df))max(df$.row_id,na.rm=TRUE)+1L else 1L
  if(nzchar(requisition_text(source$lead))&&!nzchar(requisition_value(row,"Expected Delivery"))) {
    row[["Lead Time Basis"]]<-"Calendar days"
    row[["Expected Delivery"]]<-requisition_estimate_delivery(row[["Order Date"]],source$lead,"Calendar days")
  }
  row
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
gulab_erp_sync_prepare <- function(df,plan,selected,fields,allow_related=FALSE,claims=list()) {
  if(any(!selected%in%names(plan$entries)))stop("The selected batch is stale. Read and compare again.")
  prospective<-df;updates<-list();new<-list();diff<-list();skipped<-list()
  claims<-claims[vapply(claims,function(x)nzchar(requisition_text(x)),logical(1))]
  claimed<-list()  # ERP line key -> Record ID of the Hub request it pairs with
  for(key in selected) {
    entry<-plan$entries[[key]]
    claiming<-entry$kind=="New"&&!is.null(claims[[key]])&&!is.null(entry$row)  # pairing with a request makes a repeat-purchase warning moot
    if(!entry$ready&&!claiming){skipped[[key]]<-paste0(entry$source$erp,": ",entry$note);next}
    if(claiming) {
      # Claim pairing: this ERP line is the purchase of an existing Requested / Needs Info request, not a new record.
      rid<-requisition_text(claims[[key]])
      if(rid%in%unlist(claimed,use.names=FALSE))stop("Request ",rid," is paired with more than one ERP line. Pair each request once.")
      ix<-which(as.character(prospective[["Record ID"]])==rid)
      if(length(ix)!=1L)stop("The request ",rid," is no longer available. Read and compare again.")
      old<-prospective[ix,,drop=FALSE]
      if(!requisition_value(old,"Status")%in%c("Requested","Needs Info")||nzchar(requisition_value(old,"ERP Requisition ID")))stop("The request ",rid," is already handled or bound to an ERP order.")
      src<-entry$source
      if(identical(src$kind,"header")&&sum(vapply(plan$entries[selected],function(e)identical(e$source$erp,src$erp)&&!is.null(claims[[e$key]]),logical(1)))>1L)
        stop("ERP order ",src$erp," was read from the list only (no item lines), so it cannot be shared by several requests. Read the item details first.")
      efields<-entry$fields[intersect(names(entry$fields),requisition_sync_whitelist)]
      chosen<-names(efields)[nzchar(vapply(efields,requisition_text,""))]
      row<-requisition_import_apply(old,efields,chosen)
      if(!nzchar(requisition_value(row,"Requisition Originator"))&&!is.null(entry$row))row[["Requisition Originator"]]<-requisition_value(entry$row,"Requisition Originator")
      requisition_validate_progress(row,old)
      updates[[key]]<-list(old=old,row=row,fields=chosen,source=src,claimed=TRUE)
      for(n in chosen)diff[[length(diff)+1L]]<-data.frame(`ERP Requisition`=src$erp,`Record ID`=rid,Field=n,Existing=requisition_value(old,n),Imported=requisition_value(row,n),check.names=FALSE)
      prospective[ix,names(row)]<-row;claimed[[key]]<-rid
      next
    }
    if(entry$kind=="Existing") {
      ix<-which(as.character(prospective[["Record ID"]])==entry$id)
      if(length(ix)!=1L||!identical(requisition_row_token(prospective[ix,,drop=FALSE]),entry$token))stop("A matched record changed. Refresh and read again.")
      chosen<-intersect(fields,entry$changes)
      if(!length(chosen))next
      row<-requisition_import_apply(entry$old,entry$fields,chosen)
      requisition_validate_progress(row,entry$old)
      updates[[key]]<-list(old=entry$old,row=row,fields=chosen,source=entry$source)
      for(n in chosen)diff[[length(diff)+1L]]<-data.frame(`ERP Requisition`=entry$source$erp,`Record ID`=entry$id,Field=n,Existing=requisition_value(entry$old,n),Imported=requisition_value(row,n),check.names=FALSE)
      prospective[ix,names(row)]<-row
    }else if(entry$kind=="New") {
      if(length(entry$related)&&!allow_related)stop("Review possible repeat purchases and acknowledge separate purchases before importing: ",entry$source$erp)
      row<-entry$row;row$.row_id<-if(nrow(prospective))max(prospective$.row_id,na.rm=TRUE)+1L else 1L
      previous<-row;previous$Status<-"Requested";requisition_validate_progress(row,previous)
      new[[key]]<-list(row=row,source=entry$source,related=entry$related);prospective<-rbind(prospective,row)
    }
  }
  grouped<-gulab_erp_merge_groups(prospective,claimed,plan)
  prospective<-grouped$data
  list(data=prospective,updates=updates,new=new,skipped=skipped,claims=claimed,grouped=grouped$ids,diff=if(length(diff))do.call(rbind,diff)else data.frame())
}
# Several requests paired with lines of the same ERP requisition are tied together in "Merged Group" (each keeps its own line amount).
gulab_erp_merge_groups <- function(data,claimed,plan) {
  if(!length(claimed))return(list(data=data,ids=list()))
  ref<-lapply(names(claimed),function(k)requisition_capture_reference(plan$entries[[k]]$source$erp))
  okey<-vapply(ref,function(x)paste(x$unit,x$id,sep="/"),"")
  ids<-list()
  for(o in unique(okey)) {
    r<-ref[[match(o,okey)]]
    now<-unname(unlist(claimed[names(claimed)[okey==o]]))
    bu<-trimws(as.character(data[["ERP Business Unit"]]));bu[is.na(bu)]<-"";rid<-trimws(as.character(data[["ERP Requisition ID"]]));rid[is.na(rid)]<-""
    same<-which(rid==r$id&(bu==r$unit|!nzchar(r$unit)|!nzchar(bu)))
    orig<-!requisition_blank(data[["Original Item Description"]])
    members<-unique(c(which(as.character(data[["Record ID"]])%in%now),same[orig[same]]))
    if(length(members)<2L)next
    have<-trimws(as.character(data[["Merged Group"]][members]));have[is.na(have)]<-""
    group<-if(any(nzchar(have)))have[nzchar(have)][1L]else requisition_merged_group_id(r$unit,r$id)
    for(m in members)if(!nzchar(have[match(m,members)])){data[["Merged Group"]][m]<-group;ids[[length(ids)+1L]]<-list(id=as.character(data[["Record ID"]][m]),group=group)}
  }
  list(data=data,ids=ids)
}
# ERP orders that this sync turns into Canceled / Denied: each needs a reason, saved to the Status Note and shown on the Status cell.
gulab_erp_cancel_items <- function(p) {
  out<-list()
  one<-function(k,row,old,fields,source){
    st<-requisition_value(row,"Status")
    if(!st%in%c("Canceled","Denied"))return(NULL)
    if(!is.null(old)&&(!"Status"%in%fields||identical(st,requisition_value(old,"Status"))))return(NULL)
    list(key=k,rid=requisition_value(row,"Record ID"),status=st,label=paste0(source$erp," - ",substr(requisition_value(row,"Item Description"),1,50)))
  }
  for(k in names(p$updates)){e<-p$updates[[k]];x<-one(k,e$row,e$old,e$fields,e$source);if(!is.null(x))out[[k]]<-x}
  for(k in names(p$new)){e<-p$new[[k]];x<-one(k,e$row,NULL,character(),e$source);if(!is.null(x))out[[k]]<-x}
  out
}
gulab_erp_cancel_id <- function(key) paste0("erp_cancel_note_",gsub("[^A-Za-z0-9]","_",key))
gulab_erp_sync_allocate <- function(counters,df,n) {
  cols<-lapply(c("^Data Module$","^Prefix$","^Last Number$","^Next ID Preview$"),function(p)find_col(counters,p))
  if(any(vapply(cols[1:3],is.null,logical(1))))stop("ID counter configuration is incomplete.")
  ix<-which(as.character(counters[[cols[[1]]]])=="Requisitions");if(length(ix)!=1L)stop("A unique requisition ID counter is required.")
  prefix<-toupper(trimws(as.character(counters[[cols[[2]]]][ix])));if(!grepl("^[A-Z0-9]+$",prefix))stop("Invalid requisition ID prefix.")
  last<-requisition_num(counters[[cols[[3]]]][ix]);if(!is.finite(last))last<-0
  mask<-grepl(paste0("^GULAB-",prefix,"-[0-9]{8}$"),as.character(df[["Record ID"]]))
  used<-suppressWarnings(as.numeric(sub("^.*-","",as.character(df[["Record ID"]])[mask])))
  last<-max(c(last,used,0),na.rm=TRUE);if(last+n>99999999L)stop("Requisition ID capacity reached.")
  ids<-sprintf("GULAB-%s-%08d",prefix,last+seq_len(n))
  counters[[cols[[3]]]][ix]<-as.character(last+n)
  if(!is.null(cols[[4]]))counters[[cols[[4]]]][ix]<-if(last+n<99999999L)sprintf("GULAB-%s-%08d",prefix,last+n+1L)else"Capacity reached"
  list(ids=ids,counters=counters)
}
gulab_erp_diff<-new.env()
gulab_erp_sync_table_equal <- function(a,b) {
  clean<-function(x){x<-strip_internal_columns(x);x[]<-lapply(x,function(v){v<-as.character(v);v[is.na(v)]<-"";v});rownames(x)<-NULL;x}
  a<-clean(a);b<-clean(b);gulab_erp_diff$msg<-""
  if(!identical(names(a),names(b))){gulab_erp_diff$msg<-paste(" Columns differ:",paste(utils::head(setdiff(union(names(a),names(b)),intersect(names(a),names(b))),3),collapse=", "));return(FALSE)}
  if(nrow(a)!=nrow(b)){gulab_erp_diff$msg<-paste(" Row count",nrow(a),"vs",nrow(b));return(FALSE)}
  norm<-function(v){v<-trimws(gsub("[[:space:]]+"," ",v))
    d<-grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}",v);s<-suppressWarnings(as.numeric(as.Date(substr(v[d],1,10),format="%Y-%m-%d"))+25569);v[d]<-ifelse(is.na(s),v[d],as.character(s))
    n<-grepl("^-?[0-9]*[.]?[0-9]+([eE][-+]?[0-9]+)?$",v);v[n]<-as.character(signif(as.numeric(v[n]),12));v}
  for(j in names(a)){x<-norm(a[[j]]);y<-norm(b[[j]]);k<-which(x!=y);if(length(k)){gulab_erp_diff$msg<-paste0(" First mismatch: column '",j,"' row ",k[1]," [",substr(x[k[1]],1,40),"] vs [",substr(y[k[1]],1,40),"].");return(FALSE)}}
  TRUE
}
gulab_erp_sync_commit <- function(store,base,prepared,copy_file=file.copy) {
  if(!requisition_is_admin(store))stop("Manage Requisitions permission is required.")
  if(!length(prepared$new)&&!length(prepared$updates))return(list(added=0L,updated=0L,warnings=character()))
  funding_get_projects(store,fresh=TRUE)
  modules<-c("Requisitions",if(length(prepared$new))"ID_Counters")
  paths<-vapply(modules,function(n)module_disk_path(store,n),character(1))
  locks<-c(module_disk_path(store,"Funding_Projects"),paths)
  locked<-character();on.exit(for(p in rev(locked))unlink(p,recursive=TRUE),add=TRUE)
  for(p in locks){lock<-paste0(p,".saving");if(!dir.create(lock,showWarnings=FALSE))stop("Another save is running. Retry after refreshing.");locked<-c(locked,lock)}
  for(n in c("Funding_Projects",modules))assert_module_current(store,n)
  current<-ensure_requisition_columns(get_sheet(store,"Requisitions"))
  if(!identical(requisition_row_token(current),requisition_row_token(base)))stop("Requisitions changed after this preview. Read and compare again.")
  prospective<-prepared$data;warnings<-character();actor<-requisition_actor(store)
  # Check the complete prospective batch, so two imports cannot each pass a limit separately.
  validate<-funding_validate_request_change
  environment(validate)<-list2env(list(get_sheet=function(s,n)if(n=="Requisitions")prospective else get_sheet(s,n)),parent=environment(funding_validate_request_change))
  for(entry in prepared$updates)warnings<-c(warnings,validate(store,entry$row,entry$old,historical=TRUE))
  for(entry in prepared$new)warnings<-c(warnings,validate(store,entry$row,old=NULL,ordering=nzchar(funding_request_project(entry$row))&&!entry$row$Status %in% c("Requested","Open")))
  tables<-list()
  if(length(prepared$new)) {
    counters<-get_sheet(store,"ID_Counters");allocation<-gulab_erp_sync_allocate(counters,current,length(prepared$new))
    tables$ID_Counters<-allocation$counters
    for(i in seq_along(prepared$new)) {
      entry<-prepared$new[[i]];where<-which(as.character(prospective[["Record ID"]])==requisition_value(entry$row,"Record ID"))
      if(length(where)!=1L)stop("New-line identity is ambiguous; no changes saved.")
      prospective[["Record ID"]][where]<-allocation$ids[i]
      detail<-paste0("One-click ERP browser import. ERP ",entry$source$erp,"; ",if(entry$source$kind=="header")"user confirmed one-item header total, counted once"else"item line total counted once", "; Order Date used ERP requisition date; unknown lab receipt dates remain blank.",if(length(entry$related))paste0(" Repeat purchase reviewed: ",paste(entry$related,collapse=", "))else"")
      prospective[where,]<-requisition_add_history(prospective[where,,drop=FALSE],actor,detail)
    }
  }
  for(entry in prepared$updates) {
    where<-which(as.character(prospective[["Record ID"]])==requisition_value(entry$old,"Record ID"))
    details<-paste0(if(isTRUE(entry$claimed))"Paired this request with ERP order line "else"Confirmed ERP browser sync ",entry$source$erp,if(isTRUE(entry$claimed))paste0(" (line ",requisition_text(entry$source$line,"-"),"). ")else". ",paste(vapply(entry$fields,function(n)paste0(n,": ",requisition_value(entry$old,n)," -> ",requisition_value(entry$row,n)),character(1)),collapse="; "))
    prospective[where,]<-requisition_add_history(prospective[where,,drop=FALSE],actor,details)
  }
  for(g in prepared$grouped%||%list()) {
    where<-which(as.character(prospective[["Record ID"]])==g$id)
    if(length(where)==1L)prospective[where,]<-requisition_add_history(prospective[where,,drop=FALSE],actor,paste0("Linked with the other requests of the same ERP order in Merged Group ",g$group))
  }
  if(anyDuplicated(as.character(prospective[["Record ID"]])))stop("Duplicate internal Record ID; no changes saved.")
  prospective<-requisition_fill_order_dates(prospective)
  prospective<-prospective[,setdiff(names(prospective),c("ERP Status","ERP Receipt Status")),drop=FALSE]
  tables$Requisitions<-prospective;tables<-tables[modules]
  folder<-file.path(store$backup_root,"erp_sync",paste0(format(Sys.time(),"%Y%m%d_%H%M%S"),"_",sample.int(999999L,1L)))
  dir.create(folder,recursive=TRUE,showWarnings=FALSE)
  before<-unname(vapply(paths,function(p)unname(tools::md5sum(p)),character(1)));staged<-character(length(paths));backup<-character(length(paths))
  on.exit(unlink(staged),add=TRUE)
  for(i in seq_along(paths)) {
    backup[i]<-file.path(folder,paste0(modules[i],".before.xlsx"))
    if(!copy_file(paths[i],backup[i],overwrite=FALSE)||!identical(unname(tools::md5sum(backup[i])),before[i]))stop("Backup verification failed; no data changed.")
    staged[i]<-tempfile("erp_sync_",tmpdir=dirname(paths[i]),fileext=".xlsx")
    write_module_file(tables[[modules[i]]],staged[i],modules[i])
    if(!gulab_erp_sync_table_equal(tables[[modules[i]]],read_first_sheet(staged[i])))stop("Staged workbook read-back failed: ",modules[i],".",gulab_erp_diff$msg," No data changed.")
  }
  installed<-unname(tools::md5sum(staged));changed<-integer()
  journal<-list(status="prepared",modules=modules,paths=paths,before=before,installed=installed)
  saveRDS(journal,file.path(folder,"transaction.rds"))
  tryCatch({
    if(!identical(unname(tools::md5sum(paths)),before))stop("Data changed during staging; no replacement was made.")
    for(i in seq_along(paths)) {
      changed<-c(changed,i)
      if(!copy_file(staged[i],paths[i],overwrite=TRUE)||!identical(unname(tools::md5sum(paths[i])),installed[i]))stop("Workbook replacement failed.")
    }
    journal$status<-"committed";saveRDS(journal,file.path(folder,"transaction.rds"))
  },error=function(e){
    failed<-character()
    for(i in rev(changed))if(unname(tools::md5sum(paths[i]))%in%c(installed[i],before[i])) {
      if(!file.copy(backup[i],paths[i],overwrite=TRUE)||!identical(unname(tools::md5sum(paths[i])),before[i]))failed<-c(failed,modules[i])
    }else failed<-c(failed,modules[i])
    journal$status<-if(length(failed))"recovery_required"else"rolled_back";saveRDS(journal,file.path(folder,"transaction.rds"))
    stop(conditionMessage(e),if(length(failed))paste0(" Recovery required: ",paste(failed,collapse=", "),". Backup: ",folder)else" Original workbooks restored; no batch changes kept.")
  })
  for(n in modules){if(identical(n,"Requisitions"))old_r<-tryCatch(shiny::isolate(store$sheets[["Requisitions"]]),error=function(e)NULL);store$sheets[[n]]<-tables[[n]];update_module_signature(store,n);if(identical(n,"Requisitions"))tryCatch(gulab_auto_req_folders(store,old_r,tables[[n]]),error=function(e)NULL)}
  store$dirty<-FALSE;store$last_saved<-Sys.time()
  dirty<-shiny::isolate(store$overview_dirty);if(is.function(dirty))dirty(TRUE)
  for(entry in prepared$updates)safe_append_audit_log(store,if(isTRUE(entry$claimed))"Claim ERP Requisition"else"Sync ERP Requisition","Requisitions",requisition_value(entry$old,"Record ID"),details=paste(entry$source$erp,paste(entry$fields,collapse=", ")))
  if(length(prepared$new))for(i in seq_along(prepared$new))safe_append_audit_log(store,"Import ERP Browser Requisition","Requisitions",allocation$ids[i],details=prepared$new[[i]]$source$erp)
  list(added=length(prepared$new),updated=length(prepared$updates),warnings=unique(warnings),backup=folder)
}

gulab_erp_review_default_fields <- c("Item Description","Status","ERP Business Unit","ERP Requisition ID","ERP Line","ERP Requisition Name","ERP Requisition Date","ERP Requester","ERP Budget Status","ERP Requisition Total","Total Price","Quantity","Unit of Measure (UOM)","Project","Expected Delivery","Lead Time Days","ERP Ship To","Supplier / Vendor","Supplier Item #","Manufacturer","Manufacturer Item #","Fund","Department","PC Business Unit","Activity","Purchase Order(s)","PO Date","PO Status","PO Supplier ID","PO Supplier Name","ERP Buyer")
gulab_erp_review_plan <- function(plan,fields,allow_related=FALSE) {
  for(key in names(plan$entries)) {
    e<-plan$entries[[key]];e$apply_fields<-intersect(fields,e$changes)
    if(e$kind=="Existing"&&length(e$apply_fields)) {
      issue<-tryCatch({row<-requisition_import_apply(e$old,e$fields,e$apply_fields);requisition_validate_progress(row,e$old);NULL},error=function(x)conditionMessage(x))
      if(!is.null(issue)){e$ready<-FALSE;e$note<-issue}
    }
    if(e$kind=="New"&&length(e$related)&&!allow_related){e$ready<-FALSE;e$note<-"Review the repeat-purchase warning before importing this order."}
    e$review_category<-if(!e$ready)"review"else if(e$kind=="New")"new"else if(e$kind=="Existing"&&length(e$apply_fields))"update"else"same"
    plan$entries[[key]]<-e
  }
  plan
}
gulab_erp_review_model <- function(plan) {
  label<-function(n){map<-c(`ERP Requisition Total`="ERP Total Amount (reference)",`Total Price`="Item total price",`ERP Requisition Name`="ERP Requisition Name",`ERP Budget Status`="ERP Budget Check Status",`ERP Requisition ID`="ERP Requisition ID",`Requisition Originator`="Entered By (ERP)");if(n%in%names(map))unname(map[n])else n}
  value<-function(n,x){v<-requisition_text(x);if(!nzchar(v))return(if(n=="Project")"Unassigned"else"Not recorded");if(n%in%c("Total Price","Price Per UOM","ERP Requisition Total")&&is.finite(requisition_num(v)))currency_text(requisition_num(v))else v}
  priority<-c("Status","Project","Total Price","Quantity","Expected Delivery","ERP Budget Status","ERP Requisition Total","ERP Requisition Name")
  lapply(plan$entries,function(e){
    changes<-unique(c(intersect(priority,e$apply_fields),setdiff(e$apply_fields,priority)))
    diffs<-lapply(changes,function(n)list(field=label(n),before=value(n,requisition_value(e$old,n)),after=value(n,e$fields[[n]])))
    details<-if(e$kind=="New") {
      row<-e$row
      if(is.null(row))list(list(field="ERP total",before="",after=value("Total Price",e$source$amount)),list(field="ERP status",before="",after=requisition_text(e$source$status)))else
        lapply(c("Project","Total Price","Status","Quantity","Unit of Measure (UOM)","Requester","Requisition Originator","Request Date","Order Date"),function(n)list(field=label(n),before="",after=value(n,requisition_value(row,n))))
    }else diffs
    message<-if(e$review_category=="same")"Nothing will be replaced."else if(e$review_category=="update")paste(length(diffs),"field changes will replace the existing values.")else if(e$review_category=="new")"A new GuLab record will be added."else e$note
    if(grepl("Confirm that selected list-only",message,fixed=TRUE))message<-"Confirm item totals in New order settings."
    new_summary<-if(e$kind=="New")paste(value("Total Price",if(is.null(e$row))e$source$amount else requisition_value(e$row,"Total Price")),paste("Project",if(is.null(e$row))value("Project",e$source$project)else value("Project",requisition_value(e$row,"Project"))),requisition_text(e$source$status),sep=" · ")else""
    list(key=e$key,kind=e$kind,category=e$review_category,ready=isTRUE(e$ready),erp=e$source$erp,new_summary=new_summary,
      item=e$source$description,line=requisition_text(e$source$line),record=requisition_text(e$id),
      changes=diffs,details=details,note=message,
      price_note=if(e$kind=="Existing"&&e$source$kind=="header"&&!"Total Price"%in%names(e$fields)&&is.finite(requisition_num(e$source$amount))&&abs(requisition_num(e$source$amount)-requisition_amounts(e$old)[1L])>.005)"ERP order total differs. Existing item price is kept."else"")
  })
}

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
  draft<-shiny::reactiveVal(NULL);connection<-shiny::reactiveVal("Sign in to ERP, open My Requisitions, then read the page.")
  close<-function(){if(!is.null(browser))try(browser$owner$close(),silent=TRUE);browser<<-NULL;browser_actor<<-"";batch<<-list();draft(NULL)}
  session$onSessionEnded(close)
  authorized<-function(){if(!has_permission(store,"View Requisitions")||!requisition_is_admin(store))stop("Manage Requisitions permission is required.");if(nzchar(browser_actor)&&browser_actor!=requisition_actor(store)){close();stop("The tracker account changed. Reopen ERP for this account.")};TRUE}
  shiny::observe({store$access_profile();if(!requisition_is_admin(store))close()})
  output$erp_sync_button<-shiny::renderUI({if(requisition_is_admin(store))shiny::actionButton(ns("erp_sync_open"),"Sync from ERP",class="btn-primary-soft")})
  output$erp_sync_connection<-shiny::renderUI(shiny::div(class="erp-simple-connection",connection()))
  show<-function() {
    shiny::showModal(shiny::modalDialog(title="Sync with ERP",size="l",easyClose=FALSE,
      shiny::tags$style(shiny::HTML(gulab_erp_review_css)),shiny::tags$style(shiny::HTML(gulab_erp_options_css)),
      shiny::div(class="erp-sync-panel erp-sync-simple",
        shiny::div(class="erp-simple-read",
          shiny::tags$style(shiny::HTML(".erp-toolbar{display:flex;flex-wrap:wrap;align-items:center;gap:6px 8px}.erp-toolbar .btn{white-space:nowrap}.erp-toolbar .erp-sec{display:flex;flex-wrap:wrap;align-items:center;gap:6px;margin-left:auto;padding-left:10px;border-left:1px solid #dfe5f0}.erp-toolbar .erp-sec .btn{font-size:12px;padding:4px 9px}.erp-toolbar .erp-inline-scope{display:flex;align-items:center;gap:10px;margin:0}.erp-toolbar .erp-inline-scope .form-group,.erp-toolbar .erp-inline-scope .checkbox{margin:0}.erp-toolbar .erp-inline-scope label{margin:0;white-space:nowrap}.erp-sec .form-group.shiny-input-container{margin:0;width:auto}.erp-sec .checkbox{margin:0}.erp-sec .checkbox label{font-size:12px;white-space:nowrap;color:#42506b}")),
          shiny::div(class="erp-toolbar",
            shiny::actionButton(ns("erp_sync_start"),"Open ERP",class="btn-primary-soft",title="Open the ERP browser (sign in / MFA), or bring it to the front if it is already open"),
            shiny::actionButton(ns("erp_sync_read"),"Read ERP updates",class="btn-primary",title="Reads orders, project numbers and PO numbers, then lists what can be updated. Blank PO numbers are saved automatically when Auto-save PO numbers is on; everything else is saved only when you press Update."),
            shiny::div(class="erp-sec",
              shiny::span(title="When on, PO numbers that are still blank are saved straight after Read ERP updates. Existing PO numbers are never changed.",shiny::checkboxInput(ns("erp_sync_po_auto"),"Auto-save PO numbers",value=gulab_po_autosave_on(),width="auto")),
              shiny::actionButton(ns("erp_sync_viewer"),"ERP window",class="btn-light",title="Bring the ERP browser window to the front"),
              shiny::actionButton(ns("erp_sync_orders"),"Orders page",class="btn-light",title="Go to the ERP orders page after signing in"),
              shiny::actionButton(ns("erp_sync_reconnect"),"Reconnect",class="btn-light",title="Start a fresh ERP session and keep the pending preview"),
              shiny::actionButton(ns("erp_sync_manual"),"Paste / PDF",class="btn-light",title="Use this when the ERP browser cannot be used"),
              if(!requireNamespace("chromote",quietly=TRUE))shiny::actionButton(ns("erp_sync_setup"),"Enable browser",class="btn-light"),
              shiny::actionButton(ns("erp_sync_clear"),"Clear",class="btn-light erp-danger",title="Removes the unsaved preview. Records already saved are not affected."),
              shiny::actionButton(ns("erp_sync_close"),"Disconnect",class="btn-light erp-danger",title="Disconnects the ERP browser. Records already saved are not affected.")))),
        shiny::uiOutput(ns("erp_sync_connection")),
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
  shiny::observeEvent(input$erp_sync_reconnect,start_erp(TRUE))
  shiny::observe({
    shiny::invalidateLater(1500,session)
    if(is.null(browser)||busy||!isTRUE(attr(browser$owner,'gulab_erp_login_pending')))return()
    elapsed<-gulab_erp_project_clock()-attr(browser$owner,'gulab_erp_login_started')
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
gulab_erp_projects_note <- function(pr) {
  text<-paste0('Funding projects: ',pr$found,' filled; ',pr$available,' record(s) ready.')
  if(length(pr$pending))text<-paste(text,length(pr$pending),'order(s) still need Project.')
  if(length(pr$partial))text<-paste(text,'Some accounting pages were only partly readable; review those orders.')
  if(length(pr$unopened))text<-paste(text,'ERP could not open the requisition page automatically. Open the requisition in ERP yourself, then use Read remaining project numbers.')
  inactive<-any(vapply(pr$info,function(x)'erp_tab_inactive'%in%x$reason,logical(1)))
  if(inactive)text<-paste(text,'ERP reported an inactive tab. Use Reconnect ERP, sign in, and open My Requisitions from the ERP menu. Your pending preview is retained.')
  headless<-any(vapply(pr$info,function(x)'headless_erp_connection'%in%x$reason,logical(1)))
  if(headless)text<-paste(text,'The old ERP viewer is still connected. Reconnect ERP to open a normal browser window.')
  unreadable<-any(vapply(pr$info,function(x)any(c('outside_erp','direct_open_failed','different_order_in_tab')%in%x$reason),logical(1)))
  if(unreadable)text<-paste(text,'The ERP page opened automatically could not be read. Open the requisition in ERP yourself, keep that tab open, then use Read remaining project numbers.')
  pending_child<-any(vapply(pr$info,function(x)'native_detail_not_ready'%in%x$reason,logical(1)))
  if(pending_child)text<-paste(text,'The ERP detail tab did not become readable before the time limit. Keep it open, finish any login prompt, then read missing project numbers again.')
  if(isTRUE(pr$timed_out)||length(pr$remaining))text<-paste(text,'Read again to continue the remaining orders.')
  text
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


# GuLab purchase order number and attachments (req_att_apply)
req_att_files <- function(row) {
  v <- requisition_value(row, "Attachments"); if (!nzchar(v)) return(character())
  v <- trimws(strsplit(v, " | ", fixed = TRUE)[[1L]]); v[nzchar(v)]
}
req_att_dir <- function(store, row) file.path(store$data_root, "attachments", gsub("[^A-Za-z0-9._-]", "_", requisition_value(row, "Record ID")))
req_att_path <- function(store, row, name) file.path(req_att_dir(store, row), basename(name))
req_att_safe <- function(name) {
  nm <- gsub('[\\\\/:*?"<>|]', "_", basename(name)); nm <- trimws(nm); if (!nzchar(nm)) nm <- "file"
  if (grepl("\\.(exe|bat|cmd|com|scr|msi|ps1|vbs|js|dll|jar)$", nm, ignore.case = TRUE)) stop("This file type cannot be attached: ", nm)
  nm
}
req_att_apply <- function(store, row, files, remove) {
  cur <- req_att_files(row); rm <- intersect(as.character(remove), cur); keep <- setdiff(cur, rm); added <- character()
  dir <- req_att_dir(store, row)
  if (is.data.frame(files) && nrow(files)) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    for (i in seq_len(nrow(files))) {
      if (isTRUE(files$size[i] > 25 * 1024^2)) stop(files$name[i], " is larger than 25 MB.")
      nm <- req_att_safe(files$name[i])
      if (file.exists(file.path(dir, nm)) || nm %in% c(keep, added)) {
        ext <- tools::file_ext(nm); stem <- if (nzchar(ext)) substr(nm, 1, nchar(nm) - nchar(ext) - 1L) else nm
        nm <- paste0(stem, "_", format(Sys.time(), "%H%M%S"), i, if (nzchar(ext)) paste0(".", ext) else "")
      }
      if (!isTRUE(file.copy(files$datapath[i], file.path(dir, nm)))) stop("Could not save ", nm, ".")
      added <- c(added, nm)
    }
  }
  if (length(rm)) {
    old <- file.path(dir, "_removed"); dir.create(old, recursive = TRUE, showWarnings = FALSE)
    for (nm in rm) if (file.exists(file.path(dir, nm))) file.rename(file.path(dir, nm), file.path(old, paste0(format(Sys.time(), "%Y%m%d%H%M%S_"), nm)))
  }
  if (!length(added) && !length(rm)) return(row)
  row[["Attachments"]] <- paste(c(keep, added), collapse = " | ")
  msg <- c(if (length(added)) paste("Attachments added:", paste(added, collapse = ", ")), if (length(rm)) paste("Attachments removed:", paste(rm, collapse = ", ")))
  requisition_add_history(row, requisition_actor(store), paste(msg, collapse = ". "))
}
req_att_remove_ui <- function(ns, row) {
  f <- req_att_files(row); if (!length(f)) return(NULL)
  checkboxGroupInput(ns("review_att_remove"), "Existing attachments: tick to remove", choices = f)
}
req_folder_root <- function() {
  r <- Sys.getenv("GULAB_REQ_FOLDER_ROOT", "")
  if (!nzchar(r)) r <- "@@nas_unc@@\\Requisitions_Inventory\\00_Requisitions"
  sub("[\\\\/]+$", "", r)
}
req_folder_name <- function(row) {
  bu <- gsub("[^A-Za-z0-9]", "", requisition_value(row, "ERP Business Unit")); id <- gsub("[^A-Za-z0-9]", "", requisition_value(row, "ERP Requisition ID"))
  if (!nzchar(bu) || !nzchar(id)) "" else paste0(bu, id)
}
req_folder_path <- function(row) { n <- req_folder_name(row); if (nzchar(n)) paste0(req_folder_root(), "\\", n) else "" }
req_folder_ui <- function(row) {
  p <- req_folder_path(row)
  if (!nzchar(p)) return(div(class = "task-note", "The files folder is named from the ERP business unit and requisition ID; enter the ERP requisition first."))
  div(class = "task-note", style = "overflow-wrap:anywhere", "Files folder: ", tags$code(p))
}
req_folder_helper_link <- function() tags$a(href = "Enable_Folder_Links.bat", download = "Enable_Folder_Links.bat", "Set up once on this PC")
req_folder_button <- function(row, ns = NULL, store = NULL) {
  if (!is.null(store) && !isTRUE(requisition_is_admin(store))) return(NULL)
  p <- req_folder_path(row)
  if (!nzchar(p)) return(tags$span(class = "btn btn-secondary-soft disabled", style = "opacity:.55;cursor:not-allowed;text-align:center",
    title = "Available once the request has an ERP business unit and requisition ID.", "Open folder"))
  tagList(
    tags$a(href = paste0("file:", utils::URLencode(gsub("\\\\", "/", p))), `data-path` = p, `data-label` = "Open folder", `data-open` = paste0("gulabfolder://open?p=", utils::URLencode(p, reserved = TRUE)),
      class = "btn btn-secondary-soft po-folder-link", style = "text-decoration:none;text-align:center", onclick = "return window.gulabCopyPath(this);",
      title = "Open this requisition's files folder (quotes, PO, changes, delivery papers). The path is also copied.", "Open folder"),
    if (!is.null(ns) && !is.null(store) && isTRUE(requisition_is_admin(store)))
      actionButton(ns("create_req_folder"), "Create folder", class = "btn-secondary-soft", title = "Create this requisition's folder on the lab drive"))
}
req_att_drawer <- function(ns, row, store = NULL) {
  adm <- !is.null(store) && isTRUE(requisition_is_admin(store))
  p <- req_folder_path(row); po <- requisition_value(row, "Purchase Order(s)")
  js <- r"-(window.gulabCopy=function(p,cb){function fb(){var t=document.createElement('textarea');t.value=p;t.style.position='fixed';t.style.opacity='0';document.body.appendChild(t);t.select();try{document.execCommand('copy')}catch(e){}document.body.removeChild(t);cb()}if(navigator.clipboard&&window.isSecureContext){navigator.clipboard.writeText(p).then(cb,fb)}else{fb()}};
window.gulabCopyPath=function(a){var p=a.getAttribute('data-path'),o=a.getAttribute('data-label'),left=false;function onb(){left=true}window.gulabCopy(p,function(){a.textContent='Opening folder...';window.addEventListener('blur',onb,{once:true});try{window.location.href=a.getAttribute('data-open')}catch(e){}setTimeout(function(){window.removeEventListener('blur',onb);a.textContent=o;var h=document.getElementById('folder-hint');if(h&&!left)h.style.display='block'},1800)});return false};
window.gulabCopyOnly=function(a){var p=a.getAttribute('data-path'),o=a.textContent;window.gulabCopy(p,function(){a.textContent='Path copied';setTimeout(function(){a.textContent=o},1800)});return false};)-"
  tagList(
    tags$script(HTML(js)),
    div(style = "margin-top:8px", requisition_detail_fields(row, c("Purchase Order(s)", "PO Date", "PO Status", "PO Supplier ID", "PO Supplier Name"))),
    if (adm && nzchar(p)) div(class = "task-note", style = "margin-top:8px;word-break:break-all;font-size:12px", tags$b("Folder: "), p, " \u00b7 ",
      tags$a(href = "#", `data-path` = p, onclick = "return window.gulabCopyOnly(this);", "Copy path"), " \u00b7 ", req_folder_helper_link()),
    if (adm && nzchar(p)) div(id = "folder-hint", class = "task-note", style = "display:none;margin-top:8px",
      "Did the folder open? If not, the path was copied: paste it into the File Explorer address bar. To make the button open it directly, run the one-time setup: ", req_folder_helper_link(), ", then open the downloaded file."))
}


# Report table shown after Read PO numbers (what was read for each requisition and what was saved).
gulab_erp_report_ui <- function(ns, r) {
  rows <- r$rows; if (is.null(rows) || !nrow(rows)) return(NULL)
  cls <- function(x) if (identical(x, "PO found")) "ok" else if (identical(x, "No PO yet")) "wait" else "bad"
  shiny::div(class = "erp-report",
    shiny::div(class = "erp-report-head", shiny::strong("Purchase order read"), shiny::tags$small(paste0(r$note, " ", r$saved, " request(s) updated.")), shiny::actionLink(ns("erp_report_hide"), "Hide")),
    shiny::tags$table(
      shiny::tags$thead(shiny::tags$tr(lapply(c("Requisition", "Item", "Result", "PO Number", "PO status", "Supplier", "Saved"), shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(rows)), function(i) shiny::tags$tr(
        shiny::tags$td(rows$key[i]), shiny::tags$td(rows$item[i]),
        shiny::tags$td(shiny::span(class = paste("erp-pill", cls(rows$result[i])), rows$result[i])),
        shiny::tags$td(rows$po[i]), shiny::tags$td(rows$po_status[i]), shiny::tags$td(rows$supplier[i]), shiny::tags$td(rows$saved[i]))))))
}

# GuLab ERP purchase order reader (gulab_erp_read_pos) [gulab_po_fast: a page with no PO is given up after about 5 seconds]
gulab_erp_parse_po <- function(text) {
  text <- gsub("\r", "", as.character(text)); labels <- c("PO Number", "PO Date", "PO Status", "Terms", "Buyer", "Supplier ID", "Supplier Name", "Change Order", "Requisition ID", "Line Number", "Lines", "PO information", "Requisition Lines")
  tok <- trimws(unlist(strsplit(text, "[\n\t]"))); tok <- tok[nzchar(tok)]; tok <- sub(":$", "", tok)
  grab <- function(label, rx) {
    i <- which(tok == label); out <- character()
    for (k in i) if (k < length(tok) && !tok[k + 1L] %in% labels) out <- c(out, tok[k + 1L])
    if (!length(out)) { flat <- gsub("\\s+", " ", text); m <- regmatches(flat, gregexpr(rx, flat, perl = TRUE))[[1L]]; out <- trimws(sub(paste0("^", label, "[: ]*"), "", m)) }
    unique(out[nzchar(out)])
  }
  list(po = grab("PO Number", "PO Number[: ]+[0-9]{6,}"), date = grab("PO Date", "PO Date[: ]+[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}"),
    status = grab("PO Status", "PO Status[: ]+[A-Za-z][A-Za-z ]*?(?= Terms| Buyer| Supplier|$)"), buyer = grab("Buyer", "Buyer[: ]+[A-Za-z0-9._-]+"),
    supplier_id = grab("Supplier ID", "Supplier ID[: ]+[0-9]+"), supplier = grab("Supplier Name", "Supplier Name[: ]+.+?(?= Terms| Change Order| Lines| Line | Buyer| PO |$)"))
}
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
  js <- "(()=>{const m=[['PO Number','PV_PO_REQV_VW2_PO_ID'],['PO Date','PV_PO_REQV_VW2_PO_DT'],['PO Status','PV_PO_REQV_VW2_PO_STATUS'],['Terms','PV_PO_REQV_VW2_PYMNT_TERMS_CD'],['Buyer','PV_PO_REQV_VW2_BUYER_ID'],['Supplier ID','PV_PO_REQV_VW2_VENDOR_ID'],['Supplier Name','VENDOR_NAME1']];const ds=[document];for(const f of document.querySelectorAll('iframe')){try{ds.push(f.contentDocument)}catch(e){}}const t=[];for(const d of ds){if(!d)continue;if(d.body)t.push(d.body.innerText);const all=Array.from(d.querySelectorAll('[id]'));for(const p of m){for(const e of all){if(e.id.indexOf(p[1]+'$')===0){const v=(e.textContent||'').trim();if(v)t.push(p[0]+'\\t'+v)}}}}return t.join('\\n')})()"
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
# gulab_po_autosave: blank PO numbers found in ERP are saved without review (on by default; the choice is remembered in data/system/po_autosave.txt)
gulab_po_autosave_file <- function() file.path(DATA_ROOT, "system", "po_autosave.txt")
gulab_po_autosave_on <- function() {
  f <- gulab_po_autosave_file(); if (!file.exists(f)) return(TRUE)
  v <- tryCatch(readLines(f, n = 1L, warn = FALSE), error = function(e) character()); if (!length(v)) return(TRUE)
  !identical(tolower(trimws(v[1])), "off")
}
gulab_po_autosave_set <- function(on) {
  f <- gulab_po_autosave_file(); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines(if (isTRUE(on)) "on" else "off", f); invisible(TRUE)
}
gulab_erp_apply_pos <- function(df, found, actor, only_blank = FALSE) {  # gulab_po_autosave
  df <- ensure_requisition_columns(df); changed <- character()
  key <- paste(trimws(as.character(df[["ERP Business Unit"]])), trimws(as.character(df[["ERP Requisition ID"]])), sep = "/")
  for (k in names(found)) for (i in which(key == k)) {
    r <- found[[k]]; row <- df[i, , drop = FALSE]; one <- function(v) if (length(v)) paste(v, collapse = ", ") else ""
    if (isTRUE(only_blank) && nzchar(requisition_value(row, "Purchase Order(s)"))) next
    d <- one(r$date); dd <- suppressWarnings(as.Date(d, format = "%m/%d/%Y")); if (!is.na(dd)) d <- as.character(dd)
    new <- list("Purchase Order(s)" = one(r$po), "PO Date" = d, "PO Status" = one(r$status), "PO Supplier ID" = one(r$supplier_id), "PO Supplier Name" = one(r$supplier), "ERP Buyer" = one(r$buyer))
    diff <- names(new)[vapply(names(new), function(n) nzchar(new[[n]]) && !identical(requisition_value(row, n), new[[n]]), logical(1))]
    if (!length(diff)) next
    for (n in diff) row[[n]] <- new[[n]]
    row <- requisition_add_history(row, actor, paste("ERP purchase order read:", new[["Purchase Order(s)"]], if (nzchar(new[["PO Status"]])) paste0("(", new[["PO Status"]], ")") else ""))
    df[i, names(row)] <- row; changed <- c(changed, requisition_value(row, "Record ID"))
  }
  list(df = df, changed = unique(changed))
}

# Files of a requisition folder, shown inside the request details (list / download / upload).
req_fmt_size <- function(x) {
  x <- suppressWarnings(as.numeric(x)); if (is.na(x)) return("")
  if (x < 1024) paste0(x, " B") else if (x < 1024^2) sprintf("%.0f KB", x / 1024) else if (x < 1024^3) sprintf("%.1f MB", x / 1024^2) else sprintf("%.1f GB", x / 1024^3)
}
req_file_list <- function(row) {
  p <- req_folder_path(row); if (!nzchar(p)) return(NULL)
  empty <- data.frame(name = character(), size = numeric(), mtime = as.POSIXct(character()), stringsAsFactors = FALSE)
  if (!dir.exists(p)) return(empty)
  f <- list.files(p, recursive = TRUE, full.names = FALSE)
  f <- f[!grepl("(^|/)~\\$", f)]
  if (!length(f)) return(empty)
  f <- head(f, 300L)
  info <- file.info(file.path(p, f))
  out <- data.frame(name = f, size = info$size, mtime = info$mtime, stringsAsFactors = FALSE)
  out[order(out$mtime, decreasing = TRUE), , drop = FALSE]
}
