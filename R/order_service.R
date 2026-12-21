# Order service (v1.5.0): the purchasing closed loop without any screen code.
# Immutable 'Original *' snapshot, split / merge, Needs Info + Canceled reason checks, ERP sync matching / claim pairing / commit,
# Received -> automatic stock-in helpers, duplicate detection, attachment folders. The ERP browser reader (module_erp_flow.R and the
# gulab_erp_sync_read / _open / _projects functions) is deliberately NOT here and was not changed.
# Data stays in Requisitions.xlsx; every write is immediate.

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

# v1.6.8: purchase Category (what the item is) - distinct from "Request Category" (ERP request type).
requisition_categories <- c("Reagents", "Consumables", "Antibodies", "Primers & Oligos", "Cell Lines & PDXs", "Equipment", "Non-inventory / Service")
requisition_guess_category <- function(text) {
  t <- tolower(paste(text, collapse = " "))
  if (grepl("freezer|centrifuge", t)) "Equipment"
  else if (grepl("antibod|hrp", t)) "Antibodies"
  else if (grepl("primer|oligo", t)) "Primers & Oligos"
  else if (grepl("proteomics|sequencing", t)) "Non-inventory / Service"
  else "Reagents"
}
# Fills only EMPTY Category cells (idempotent); never touches a value that is already set.
requisition_category_backfill <- function(df) {
  if (!"Category" %in% names(df)) df[["Category"]] <- rep("", nrow(df))
  cur <- as.character(df[["Category"]]); cur[is.na(cur)] <- ""
  empty <- which(!nzchar(trimws(cur)))
  if (length(empty)) {
    desc <- if ("Item Description" %in% names(df)) as.character(df[["Item Description"]]) else rep("", nrow(df))
    cur[empty] <- vapply(desc[empty], function(x) requisition_guess_category(if (is.na(x)) "" else x), character(1))
    df[["Category"]] <- cur
  }
  df
}
# One-time startup migration: backs up Requisitions.xlsx to backups/ before filling empty Category cells.
requisition_category_initialize <- function(data_root, backup_root) {
  path <- file.path(data_root, "workflow", "Requisitions.xlsx"); if (!file.exists(path)) return(invisible(FALSE))
  df <- strip_internal_columns(read_first_sheet(path))
  has_col <- "Category" %in% names(df)
  cur <- if (has_col) as.character(df[["Category"]]) else character(nrow(df)); cur[is.na(cur)] <- ""
  if (has_col && !any(!nzchar(trimws(cur)))) return(invisible(FALSE))
  if (!nrow(df) && has_col) return(invisible(FALSE))
  stamp <- paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", sample.int(999999, 1))
  dir.create(file.path(backup_root, "requisition_category", stamp), recursive = TRUE, showWarnings = FALSE)
  file.copy(path, file.path(backup_root, "requisition_category", stamp, basename(path)), overwrite = TRUE)
  write_module_file(requisition_category_backfill(df), path, "Requisitions")
  invisible(TRUE)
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
  df <- requisition_lifecycle_backfill(df)
  df <- requisition_category_backfill(df)
  df
}

requisition_is_admin <- function(store) policy_allows(store, "purchase.manage")

requisition_can_delete <- function(store) policy_allows(store, "purchase.delete")  # gulab_req_delete: Super Admin only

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
    txt <- paste0(if (length(items)) paste(items, collapse = "; ") else "(no description)", " | ", one,
      if (length(p)) paste0(" \u00b7 Project ", paste(p, collapse = ", ")) else "", " \u00b7 ", as.character(d$Status[i[1]]),
      if (length(i) > 1L) paste0(" \u00b7 ", length(i), " lines") else "")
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

requisition_person_name <- function(values, store = NULL) {
  lab <- requisition_person_labels(values, store)
  trimws(sub("\\s*\\([^()]*\\)\\s*$", "", lab))
}

requisition_can_edit <- function(row, store) {
  requisition_is_owner(row, store) && requisition_value(row, "Status") %in% c("Requested", "Needs Info", "Open", "Pending")
}

requisition_project_default <- function(row) {
  if (exists("funding_request_project", mode = "function")) return(funding_request_project(row))
  project <- requisition_value(row, "Project")
  if (nzchar(project)) return(project)
  legacy <- requisition_value(row, "Funding Source")
  if (!nzchar(legacy)) legacy <- requisition_value(row, "FundingSource")
  if (grepl("^[0-9]{7}$", legacy)) legacy else ""
}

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

requisition_request_category <- function(row) {
  current <- requisition_value(row, "Request Category")
  if (nzchar(current)) return(current)
  legacy <- requisition_value(row, "Request Type")
  if (legacy %in% c("Special Item Request", "Inventory", "Service Request")) return(legacy)
  if (requisition_value(row, "Item Type") == "Service") return("Service Request")
  if (requisition_value(row, "Purchase Channel") == "Special Request") return("Special Item Request")
  "Buyer to determine"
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
  # The form collects a UNIT price; the ERP-facing Total Price / Price Per UOM columns keep their names and are derived here.
  unit_price <- requisition_num(get("unit_price"))
  if (nzchar(text("unit_price")) && (is.na(unit_price) || !is.finite(unit_price) || unit_price < 0)) stop("Unit price must be a nonnegative number or blank.")
  price <- if (is.na(unit_price)) NA_real_ else unit_price * (if (is.finite(qty) && qty > 0) qty else 1)
  priority <- text("priority"); if (minimal && !nzchar(priority)) priority <- "Medium"
  if (!priority %in% requisition_priorities &&
      (is.null(previous) || priority != requisition_value(previous, "Priority"))) stop("Select a valid priority.")
  project <- text("project")
  if (nzchar(project) && !grepl("^[0-9]{7}$", project) &&
      (is.null(previous) || project != requisition_value(previous, "Project")))
    stop("Enter the 7-digit Project number, for example 2014364, or leave it blank if unknown.")
  item_cat <- text("item_category"); if (!nzchar(item_cat) && !is.null(previous)) item_cat <- requisition_value(previous, "Category")
  if (nzchar(item_cat) && !item_cat %in% requisition_categories && (is.null(previous) || item_cat != requisition_value(previous, "Category"))) stop("Select a supported Category.")
  if (!nzchar(item_cat)) item_cat <- requisition_guess_category(item_text)
  fields <- list("Category" = item_cat, "Request Category" = category,
    "Supplier" = if (special) retained("supplier", "Supplier") else existing("Supplier"),
    "Supplier Location" = if (special) retained("supplier_location", "Supplier Location") else existing("Supplier Location"),
    "UNSPSC Category" = if (special) retained("category_name", "UNSPSC Category") else existing("UNSPSC Category"),
    "Physical State" = if (kind == "Goods") retained("physical_state", "Physical State") else existing("Physical State"),
    "Requester" = requester, "Requisition Originator" = if(is.null(get("operator"))) existing("Requisition Originator") else text("operator"),
    "Request Date" = requisition_date(if(is.null(get("request_date"))) existing("Request Date") else get("request_date")), "Item Description" = item_text, "Item Type" = kind, "Request Type" = type,
    "Purchase Channel" = channel, "Quantity" = if (is.na(qty)) "" else as.character(qty),
    "Unit of Measure (UOM)" = unit, "Total Price" = if (is.na(price)) "" else as.character(round(price, 2)),
    "Price Per UOM" = if (is.na(unit_price)) "" else as.character(round(unit_price, 4)),
    "Package / Specification" = text("spec"), "Supplier / Vendor" = vendor,
    "Supplier Item #" = text("catalog"), "Item Link" = text("link"),
    "Priority" = priority, "Deliver To" = text("recipient"), "Ship To" = if (is.null(get("ship"))) { if (nzchar(existing("Ship To"))) existing("Ship To") else "@@ship_to@@" } else text("ship"), "Delivery Location" = text("delivery"),
    "Project" = project, "Quote / Document Link" = if (is.null(get("document"))) existing("Quote / Document Link") else text("document"),
    "Header Comments" = text("purpose"), "Notes" = text("notes"),
    "Item Master ID" = text("master"), "Manufacturer" = text("manufacturer"),
    "Manufacturer Item #" = text("manufacturer_item"), "Requisition Name / Internal P_ID" = text("name"))
  fields
}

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

task_node_has_id <- function(node, ids) {
  if (inherits(node,"shiny.tag")) {
    if (!is.null(node$attribs$id) && node$attribs$id %in% ids) return(TRUE)
    return(any(vapply(node$children,task_node_has_id,logical(1),ids=ids)))
  }
  if (is.list(node)) return(any(vapply(node,task_node_has_id,logical(1),ids=ids)))
  FALSE
}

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

requisition_order_newest <- function(df) {
  if(!is.data.frame(df)||!nrow(df))return(df)
  dates<-requisition_duplicate_dates(df)
  ids<-if("Record ID"%in%names(df))as.character(df[["Record ID"]])else rep("",nrow(df))
  df[order(dates,ids,seq_len(nrow(df)),decreasing=TRUE,na.last=TRUE),,drop=FALSE]
}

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
    out<-list(`Purchase Order(s)`=one(po$po),`PO Date`=dt,`PO Status`=one(po$status),`PO Supplier ID`=one(po$supplier_id),`PO Supplier Name`=one(po$supplier),`Supplier ID`=one(po$supplier_id),`Supplier Name`=one(po$supplier),`Supplier / Vendor`=one(po$supplier),`ERP Buyer`=one(po$buyer));return(out[vapply(out,function(v)nzchar(requisition_text(v)),logical(1))])}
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
    out[["Purchase Order(s)"]]<-one(po$po);out[["PO Date"]]<-dt;out[["PO Status"]]<-one(po$status);out[["PO Supplier ID"]]<-one(po$supplier_id);out[["PO Supplier Name"]]<-one(po$supplier);out[["Supplier ID"]]<-one(po$supplier_id);out[["Supplier Name"]]<-one(po$supplier);out[["Supplier / Vendor"]]<-one(po$supplier);out[["ERP Buyer"]]<-one(po$buyer)}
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
  tables<-list();new_ids<-character()
  if(length(prepared$new)) {
    counters<-get_sheet(store,"ID_Counters");allocation<-gulab_erp_sync_allocate(counters,current,length(prepared$new))
    tables$ID_Counters<-allocation$counters
    for(i in seq_along(prepared$new)) {
      entry<-prepared$new[[i]];where<-which(as.character(prospective[["Record ID"]])==requisition_value(entry$row,"Record ID"))
      if(length(where)!=1L)stop("New-line identity is ambiguous; no changes saved.")
      prospective[["Record ID"]][where]<-allocation$ids[i]
      new_ids<-c(new_ids,allocation$ids[i])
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
  # v1.6.6: Sync with ERP stamps Request Operator; matched requests keep (or inherit) their Requester and Request Operator.
  if(!"Request Operator"%in%names(prospective))prospective[["Request Operator"]]<-""
  rid<-as.character(prospective[["Record ID"]]);op<-as.character(prospective[["Request Operator"]]);op[is.na(op)]<-""
  op[rid%in%new_ids]<-requisition_operator_erp
  for(entry in prepared$updates){
    w<-which(rid==requisition_value(entry$old,"Record ID"));if(length(w)!=1L)next
    if(!nzchar(trimws(op[w])))op[w]<-if(nzchar(requisition_value(entry$old,"Request Operator")))requisition_value(entry$old,"Request Operator")else requisition_operator_erp
    if(!nzchar(trimws(requisition_text(prospective[["Requester"]][w]))))prospective[["Requester"]][w]<-requisition_value(entry$old,"Requester")
  }
  prospective[["Request Operator"]]<-op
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
    new <- list("Purchase Order(s)" = one(r$po), "PO Date" = d, "PO Status" = one(r$status), "PO Supplier ID" = one(r$supplier_id), "PO Supplier Name" = one(r$supplier), "Supplier ID" = one(r$supplier_id), "Supplier Name" = one(r$supplier), "ERP Buyer" = one(r$buyer))
    # v1.6.2: Supplier / Vendor is only ever filled when blank (an existing value is changed through the reviewed sync, never here)
    if (nzchar(one(r$supplier)) && !nzchar(requisition_value(row, "Supplier / Vendor"))) new[["Supplier / Vendor"]] <- one(r$supplier)
    diff <- names(new)[vapply(names(new), function(n) nzchar(new[[n]]) && !identical(requisition_value(row, n), new[[n]]), logical(1))]
    if (!length(diff)) next
    for (n in diff) row[[n]] <- new[[n]]
    row <- requisition_add_history(row, actor, paste("ERP purchase order read:", new[["Purchase Order(s)"]], if (nzchar(new[["PO Status"]])) paste0("(", new[["PO Status"]], ")") else ""))
    df[i, names(row)] <- row; changed <- c(changed, requisition_value(row, "Record ID"))
  }
  list(df = df, changed = unique(changed))
}



# ---- New lab request form helpers (v1.7.2) ----
requisition_default_delivery <- function() site_cfg("default_delivery_location", "1218 S 5th Ave, Monrovia, CA 91016, City of Hope/BRC, Room1160 Bench 15-18")

# Unit price shown in the form: Price Per UOM, else Total Price / Quantity.
requisition_form_unit_price <- function(row) {
  if (is.null(row) || !nrow(row)) return(NA_real_)
  per <- requisition_num(requisition_value(row, "Price Per UOM")); if (is.finite(per)) return(per)
  tot <- requisition_num(requisition_value(row, "Total Price")); qty <- requisition_num(requisition_value(row, "Quantity"))
  if (!is.finite(tot)) return(NA_real_)
  if (is.finite(qty) && qty > 0) tot / qty else tot
}

# Live "Unit price x Quantity" hint (client side only; the server recomputes on save).
requisition_subtotal_script <- function() tags$script(HTML("(function(){if(window.gulabSubtotal)return;window.gulabSubtotal=1;
function num(el){if(!el)return NaN;var v=parseFloat(String(el.value).replace(/,/g,''));return v}
function vis(el){return !!(el&&el.offsetParent!==null)}
function upd(){document.querySelectorAll('.req-subtotal').forEach(function(h){var p=document.getElementById(h.dataset.price),q=document.getElementById(h.dataset.qty),u=num(p);
if(!isFinite(u)){h.textContent='Estimated subtotal: enter a unit price';return}
var n=vis(q)?num(q):1;if(!isFinite(n)||n<=0)n=1;h.textContent='Estimated subtotal: $'+(u*n).toLocaleString(undefined,{minimumFractionDigits:2,maximumFractionDigits:2})+'  ('+u+' \u00d7 '+n+')'})}
document.addEventListener('input',upd);document.addEventListener('change',upd);document.addEventListener('shiny:value',function(){setTimeout(upd,50)});setInterval(upd,700);})();"))

# ---- Quote PDF storage: DATA_ROOT/quotes/<Record ID>_<YYYYMMDD>_<item>.pdf ; the record keeps the path relative to DATA_ROOT ----
req_quote_root <- function(store) file.path(store$data_root, "quotes")

requisition_quote_current_note <- function(link) {
  if (!nzchar(requisition_text(link))) return(NULL)
  p("Current quote: ", tags$code(requisition_text(link)), ". Choosing a new PDF replaces it (the old file is kept in quotes/_replaced).", class = "text-muted", style = "font-size:12px;margin-top:-8px")
}

req_quote_is_pending <- function(link) grepl("^quotes/_pending/[^/\\\\]+\\.pdf$", requisition_text(link), ignore.case = TRUE)
req_quote_is_filed <- function(link) grepl("^00_Requisitions/[^/\\\\]+/[^/\\\\]+\\.pdf$", requisition_text(link), ignore.case = TRUE)
req_quote_is_local <- function(link) { l <- requisition_text(link); nzchar(l) && (grepl("^quotes/[^/\\\\]+\\.pdf$", l, ignore.case = TRUE) || req_quote_is_pending(l) || req_quote_is_filed(l)) }

# Resolved absolute path of a stored quote, or "" when it is a link / missing / outside the known folders.
# quotes/... is under DATA_ROOT; 00_Requisitions/<order folder>/... is under the lab drive requisitions root (req_folder_root()).
req_quote_file <- function(store, link) {
  if (!req_quote_is_local(link)) return("")
  l <- requisition_text(link)
  f <- if (req_quote_is_filed(l)) file.path(req_folder_root(), sub("^00_Requisitions/", "", l, ignore.case = TRUE)) else file.path(store$data_root, l)
  if (isTRUE(tryCatch(file.exists(f), error = function(e) FALSE))) f else ""
}

# Files one pending quote into the request's ERP folder (<BU><ERP ID> under req_folder_root()). Idempotent; never deletes the pending
# copy until the copy in the order folder has the same size. Returns list(row, status = filed|waiting|error|none, msg).
req_quote_file_one <- function(store, row, actor = "system") {
  link <- requisition_value(row, "Quote / Document Link")
  if (!req_quote_is_pending(link)) return(list(row = row, status = "none", msg = ""))
  folder <- req_folder_name(row)
  if (!nzchar(folder)) return(list(row = row, status = "waiting", msg = "Waiting for the ERP requisition ID."))
  src <- file.path(store$data_root, link)
  if (!file.exists(src)) return(list(row = row, status = "error", msg = "The pending quote file is missing."))
  res <- tryCatch({
    dir <- file.path(req_folder_root(), folder)
    if (!dir.exists(dir) && !isTRUE(dir.create(dir, recursive = TRUE, showWarnings = FALSE))) stop("Could not create the order folder. Check that the lab drive is reachable from the PC that runs the app.")
    name <- basename(src); dest <- file.path(dir, name); k <- 1L
    while (file.exists(dest) && file.size(dest) != file.size(src)) { k <- k + 1L; dest <- file.path(dir, sub("\\.pdf$", sprintf("_%d.pdf", k), name, ignore.case = TRUE)) }
    if (!file.exists(dest) && !isTRUE(file.copy(src, dest))) stop("Could not copy the quote into the order folder.")
    if (!identical(as.numeric(file.size(dest)), as.numeric(file.size(src)))) stop("The copy in the order folder has a different size; the pending file was kept.")
    unlink(src)
    row[["Quote / Document Link"]] <- paste0("00_Requisitions/", folder, "/", basename(dest))
    row <- requisition_add_history(row, actor, paste0("Quote PDF filed into the order folder: ", folder, "/", basename(dest)))
    list(row = row, status = "filed", msg = paste0("Quote filed into ", folder, "."))
  }, error = function(e) list(row = row, status = "error", msg = conditionMessage(e)))
  res
}

# Tries every pending quote in a requisitions data frame; returns list(df, filed, failed, waiting).
req_quote_file_all <- function(store, df, actor = "system") {
  out <- list(df = df, filed = 0L, failed = 0L, waiting = 0L)
  if (is.null(df) || !nrow(df) || !"Quote / Document Link" %in% names(df)) return(out)
  for (i in which(vapply(df[["Quote / Document Link"]], req_quote_is_pending, logical(1)))) {
    r <- req_quote_file_one(store, df[i, , drop = FALSE], actor)
    if (r$status == "filed") { df[i, ] <- r$row; out$filed <- out$filed + 1L } else if (r$status == "error") out$failed <- out$failed + 1L else out$waiting <- out$waiting + 1L
  }
  out$df <- df; out
}

# Validates and stores an uploaded PDF (a fileInput data frame); returns the relative path. `old_link` is moved to quotes/_replaced.
req_quote_save <- function(store, up, record_id, item, old_link = "") {
  if (!is.data.frame(up) || !nrow(up)) return("")
  if (!grepl("\\.pdf$", up$name[1L], ignore.case = TRUE)) stop("The quote must be a .pdf file.")
  if (isTRUE(up$size[1L] > 25 * 1024^2)) stop("The quote PDF is larger than 25 MB.")
  if (!identical(rawToChar(readBin(up$datapath[1L], "raw", 5L)), "%PDF-")) stop("That file does not look like a PDF.")
  dir <- file.path(req_quote_root(store), "_pending"); dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  slug <- gsub("^_+|_+$", "", gsub("[^A-Za-z0-9]+", "_", substr(requisition_text(item), 1, 40))); if (!nzchar(slug)) slug <- "quote"
  rid <- gsub("[^A-Za-z0-9._-]", "_", requisition_text(record_id))
  base <- sprintf("%s_%s_%s", rid, format(Sys.Date(), "%Y%m%d"), slug); name <- paste0(base, ".pdf"); k <- 1L
  while (file.exists(file.path(dir, name))) { k <- k + 1L; name <- sprintf("%s_%d.pdf", base, k) }
  if (!isTRUE(file.copy(up$datapath[1L], file.path(dir, name)))) stop("Could not save the quote PDF.")
  old <- if (req_quote_is_filed(old_link)) "" else req_quote_file(store, old_link)
  if (nzchar(old)) { rd <- file.path(req_quote_root(store), "_replaced"); dir.create(rd, showWarnings = FALSE); file.rename(old, file.path(rd, paste0(format(Sys.time(), "%Y%m%d%H%M%S_"), basename(old)))) }
  paste0("quotes/_pending/", name)
}
