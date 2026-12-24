# Funding project registry and period calculations. The original amount and
# all-time Funding Summary functions in data_store.R are intentionally reused.
GULAB_FUNDING_PROJECTS_VERSION <- "1.8.0"
funding_project_columns <- c("Project ID", "Project Name", "Status", "Valid From", "Valid Through",
  "Budget Cycle", "Cycle Limit", "Limit Policy", "Custom Start", "Custom End", "Notes", "Updated At", "Updated By")
funding_project_statuses <- c("Active", "Paused", "Frozen", "Closed", "Archived")
funding_budget_cycles <- c("Monthly", "Quarterly", "Annual", "All time", "Custom")
funding_limit_policies <- c("Warn", "Block new commitments")
funding_value <- function(row, name, default = "") {
  if (is.null(row) || !is.data.frame(row) || !nrow(row) || !name %in% names(row)) return(default)
  value <- as.character(row[[name]][1L]); if (is.na(value)) default else trimws(value)
}
funding_values <- function(df, columns) {
  out <- rep("", nrow(df))
  for (column in intersect(columns, names(df))) {
    value <- trimws(as.character(df[[column]])); value[is.na(value)] <- ""
    use <- !nzchar(out) & nzchar(value); out[use] <- value[use]
  }
  out
}
funding_parse_dates <- function(values) {
  if (inherits(values, "Date")) return(values)
  if (inherits(values, "POSIXt")) return(as.Date(values))
  values <- trimws(as.character(values)); values[is.na(values)] <- ""
  out <- as.Date(rep(NA_character_, length(values)))
  for (i in seq_along(values)) {
    value <- values[i]
    if (!nzchar(value)) next
    formats <- if (grepl("^[0-9]{8}$", value)) "%Y%m%d" else
      if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}($|[ T])", value)) "%Y-%m-%d" else
      if (grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$", value)) "%m/%d/%Y" else character()
    if (length(formats)) out[i] <- suppressWarnings(as.Date(substr(value, 1L, if (formats == "%Y-%m-%d") 10L else nchar(value)), format = formats))
    else if (grepl("^[0-9]{4,5}(\\.[0-9]+)?$", value)) {
      serial <- suppressWarnings(as.numeric(value))
      if (is.finite(serial) && serial >= 20000 && serial <= 100000) out[i] <- as.Date(floor(serial), origin = "1899-12-30")
    }
  }
  out
}
funding_date_text <- function(value, label = "Date", optional = TRUE) {
  value <- if (is.null(value) || !length(value) || is.na(value[1L])) "" else trimws(as.character(value[1L]))
  if (!nzchar(value) && optional) return("")
  date <- funding_parse_dates(value)
  if (!length(date) || is.na(date[1L])) stop(label, ": use a valid date such as 2026-10-28.")
  as.character(date[1L])
}
funding_normalize_projects <- function(df) {
  if (is.null(df) || !is.data.frame(df)) df <- data.frame()
  for (column in funding_project_columns) if (!column %in% names(df)) df[[column]] <- rep("", nrow(df))
  for (column in funding_project_columns) {
    df[[column]] <- as.character(df[[column]]); df[[column]][is.na(df[[column]])] <- ""
  }
  if (!".row_id" %in% names(df)) df$.row_id <- seq_len(nrow(df))
  df
}
funding_seed_projects <- function(requests) {
  ids <- c("2012593", "2014233", "2014364", funding_values(requests, c("Project", "Project Number")),
    funding_values(requests, c("Funding Source", "FundingSource")))
  ids <- sort(unique(ids[!is.na(ids) & grepl("^[0-9]{7}$", ids)]))
  projects <- funding_normalize_projects(data.frame(`Project ID` = ids, check.names = FALSE))
  projects$Status <- ifelse(ids == "2012593", "Closed", "Active"); projects[["Budget Cycle"]] <- "Monthly"; projects[["Limit Policy"]] <- "Warn"
  projects[["Cycle Limit"]] <- ifelse(ids %in% c("2014233", "2014364"), "4000", "")
  projects$Notes <- "Imported for local project tracking; validity dates have not been set."
  projects
}
funding_write_project_workbook <- function(projects, path) {
  data <- projects[, setdiff(names(projects), ".row_id"), drop = FALSE]
  workbook <- openxlsx::createWorkbook(); openxlsx::addWorksheet(workbook, "Funding_Projects")
  openxlsx::writeDataTable(workbook, "Funding_Projects", data, tableStyle = "TableStyleMedium2", withFilter = TRUE)
  openxlsx::setColWidths(workbook, 1L, cols = seq_len(ncol(data)), widths = "auto")
  openxlsx::freezePane(workbook, 1L, firstRow = TRUE)
  # This plain data workbook has no drawings or printer objects. Some openxlsx
  # versions otherwise emit dangling placeholder relationships and an A1-only
  # used range, which makes streaming readers report an empty spreadsheet.
  workbook$worksheets[[1L]]$drawing <- character()
  workbook$worksheets[[1L]]$pageSetup <- gsub(' r:id="[^"]+"', "", workbook$worksheets[[1L]]$pageSetup)
  workbook$worksheets[[1L]]$dimension <- paste0('<dimension ref="A1:', openxlsx::int2col(ncol(data)), nrow(data) + 1L, '"/>')
  workbook$worksheets_rels[[1L]] <- workbook$worksheets_rels[[1L]][!grepl("relationships/(drawing|vmlDrawing|printerSettings)", workbook$worksheets_rels[[1L]])]
  openxlsx::saveWorkbook(workbook, path, overwrite = TRUE)
}
funding_initialize_registry <- function(data_root) {
  target <- file.path(data_root, "system", "Funding_Projects.xlsx")
  if (file.exists(target)) return(invisible(target))
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  lock <- paste0(target, ".initializing")
  acquired <- FALSE
  for (attempt in seq_len(50L)) {
    if (file.exists(target)) return(invisible(target))
    if (dir.create(lock, showWarnings = FALSE)) { acquired <- TRUE; break }
    Sys.sleep(.1)
  }
  if (!acquired) stop("Project registry initialization is busy. Retry startup, or inspect ", lock)
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  if (file.exists(target)) return(invisible(target))
  requests <- read_first_sheet(file.path(data_root, "workflow", "Requisitions.xlsx"))
  projects <- funding_seed_projects(requests)
  staged <- tempfile("Funding_Projects_", tmpdir = dirname(target), fileext = ".xlsx")
  on.exit(unlink(staged), add = TRUE)
  funding_write_project_workbook(projects, staged)
  if (!file.exists(target) && !file.rename(staged, target)) stop("Could not create the project registry: ", target)
  invisible(target)
}
funding_get_projects <- function(store, fresh = FALSE) {
  if (fresh) {
    path <- module_disk_path(store, "Funding_Projects")
    expected <- (store$signatures %||% list())[["Funding_Projects"]] %||% NA_character_
    if (!identical(expected, module_file_signature(path))) reload_sheet_from_disk(store, "Funding_Projects")
  }
  funding_normalize_projects(get_sheet(store, "Funding_Projects"))
}
funding_with_file_lock <- function(path, action) {
  lock <- paste0(path, ".saving")
  if (!dir.create(lock, showWarnings = FALSE)) stop("Another save is in progress, or the save lock is unavailable. Refresh and retry: ", basename(path))
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  action()
}
funding_save_projects <- function(store, projects) {
  funding_with_file_lock(module_disk_path(store, "Funding_Projects"), function() {
    assert_module_current(store, "Funding_Projects")
    backup_module_file(store, "Funding_Projects")
    target <- module_disk_path(store, "Funding_Projects")
    staged <- tempfile("Funding_Projects_", tmpdir = dirname(target), fileext = ".xlsx")
    on.exit(unlink(staged), add = TRUE)
    funding_write_project_workbook(projects, staged)
    reread <- funding_normalize_projects(read_first_sheet(staged))
    columns <- setdiff(names(projects), ".row_id")
    expected <- funding_normalize_projects(projects)
    if (!identical(expected[, columns, drop = FALSE], reread[, columns, drop = FALSE])) stop("Project save verification failed; the original registry is unchanged.")
    assert_module_current(store, "Funding_Projects")
    if (!file.copy(staged, target, overwrite = TRUE)) stop("Could not save the project registry.")
    update_module_signature(store, "Funding_Projects")
    store$sheets[["Funding_Projects"]] <- projects; store$dirty <- FALSE; store$last_saved <- Sys.time()
    invisible(projects)
  })
}
funding_save_requisitions <- function(store, requests, check_projects = TRUE) {
  requests <- requisition_fill_order_dates(requests)
  requests <- requisition_stamp_lifecycle(requests, tryCatch(get_sheet(store, "Requisitions"), error = function(e) NULL))
  requests <- requests[,setdiff(names(requests),c("ERP Status","ERP Receipt Status")),drop=FALSE]
  # v1.7.4: a quote PDF uploaded before the request had an ERP ID is filed into the order folder as soon as the ID exists (failures keep the pending file).
  requests <- tryCatch(req_quote_file_all(store, requests, tryCatch(requisition_actor(store), error = function(e) "system"))$df, error = function(e) requests)
  save <- function() funding_with_file_lock(module_disk_path(store, "Requisitions"), function() {
    assert_module_current(store, "Requisitions")
    if (check_projects) assert_module_current(store, "Funding_Projects")
    set_sheet(store, "Requisitions", requests)
  })
  if (check_projects) funding_with_file_lock(module_disk_path(store, "Funding_Projects"), save) else save()
}
funding_effective_status <- function(row, date = Sys.Date()) {
  manual <- funding_value(row, "Status", "Active"); if (!nzchar(manual)) manual <- "Active"
  if (!manual %in% funding_project_statuses) return("Needs configuration")
  if (manual != "Active") return(manual)
  from <- funding_parse_dates(funding_value(row, "Valid From")); through <- funding_parse_dates(funding_value(row, "Valid Through"))
  if (nzchar(funding_value(row, "Valid From")) && is.na(from)) return("Needs configuration")
  if (nzchar(funding_value(row, "Valid Through")) && is.na(through)) return("Needs configuration")
  if (!is.na(from) && date < from) return("Not started")
  if (!is.na(through) && date > through) return("Expired")
  "Active"
}
funding_project_period <- function(row, as_of = Sys.Date()) {
  cycle <- funding_value(row, "Budget Cycle", "Monthly"); if (!nzchar(cycle)) cycle <- "Monthly"
  year <- as.integer(format(as_of, "%Y")); month <- as.integer(format(as_of, "%m"))
  if (cycle == "All time") return(list(start = as.Date(NA), end = as.Date(NA), label = "All time", all = TRUE))
  if (cycle == "Monthly") {
    start <- as.Date(sprintf("%04d-%02d-01", year, month)); end <- seq(start, by = "month", length.out = 2L)[2L] - 1
  } else if (cycle == "Quarterly") {
    start <- as.Date(sprintf("%04d-%02d-01", year, ((month - 1L) %/% 3L) * 3L + 1L)); end <- seq(start, by = "3 months", length.out = 2L)[2L] - 1
  } else if (cycle == "Annual") {
    start <- as.Date(sprintf("%04d-01-01", year)); end <- as.Date(sprintf("%04d-01-01", year + 1L)) - 1
  } else if (cycle == "Custom") {
    start <- funding_parse_dates(funding_value(row, "Custom Start")); end <- funding_parse_dates(funding_value(row, "Custom End"))
  } else { start <- end <- as.Date(NA) }
  label <- if (is.na(start) || is.na(end) || start > end) "Set budget period" else paste(as.character(start), as.character(end), sep = " to ")
  list(start = start, end = end, label = label, all = FALSE)
}
funding_request_ledger <- function(requests) {
  ledger <- requisition_cost_ledger(requests)
  ledger$Date <- funding_parse_dates(funding_values(requests, c("Request Date", "RequestDate")))
  ledger$Row <- seq_len(nrow(ledger))
  ledger
}
funding_budget_summary <- function(projects, requests, as_of = Sys.Date()) {
  projects <- funding_normalize_projects(projects)
  as_of <- funding_parse_dates(as_of)[1L]; if (is.na(as_of)) stop("Choose a valid budget-period date.")
  ledger <- funding_request_ledger(requests)
  ids <- trimws(projects[["Project ID"]]); valid <- nzchar(ids) & !duplicated(ids)
  projects <- projects[valid, , drop = FALSE]; projects[["Project ID"]] <- ids[valid]
  missing <- setdiff(unique(ledger$Project), projects[["Project ID"]])
  for (id in missing) {
    row <- funding_normalize_projects(data.frame(`Project ID` = id, Status = "Unregistered", `Budget Cycle` = "Monthly", check.names = FALSE))
    projects <- dplyr::bind_rows(projects, row)
  }
  if (!nrow(projects)) return(data.frame())
  out <- lapply(seq_len(nrow(projects)), function(i) {
    row <- projects[i, , drop = FALSE]; id <- funding_value(row, "Project ID")
    lines <- ledger[ledger$Project == id, , drop = FALSE]
    period <- funding_project_period(row, as_of)
    keep <- if (period$all) rep(TRUE, nrow(lines)) else
      !is.na(lines$Date) & !is.na(period$start) & !is.na(period$end) & lines$Date >= period$start & lines$Date <= period$end
    keep[is.na(keep)] <- FALSE
    part <- lines[keep, , drop = FALSE]
    fulfilled <- sum(part$Amount[part$Fulfilled], na.rm = TRUE)
    pending <- sum(part$Amount[part$Pending], na.rm = TRUE)
    used <- fulfilled + pending
    limit <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", funding_value(row, "Cycle Limit"))))
    if (!length(limit) || !is.finite(limit) || limit < 0) limit <- NA_real_
    ratio <- if (is.na(limit)) NA_real_ else if (limit == 0) { if (used > 0) Inf else 0 } else used / limit
    from <- funding_parse_dates(funding_value(row, "Valid From")); through <- funding_parse_dates(funding_value(row, "Valid Through"))
    outside <- !part$Cancelled & !is.na(part$Date) & ((!is.na(from) & part$Date < from) | (!is.na(through) & part$Date > through))
    state <- if (funding_value(row, "Status") == "Unregistered") "Unregistered" else funding_effective_status(row, as_of)
    data.frame(`Project ID` = id, `Project Name` = funding_value(row, "Project Name"), Status = state,
      Period = period$label, `Used / committed` = used, `Cycle Limit` = limit, Utilization = ratio,
      Remaining = if (is.na(limit)) NA_real_ else limit - used,
      `Counted Lines` = sum(!part$Cancelled), `All Lines` = nrow(part), Fulfilled = fulfilled, Pending = pending,
      `Undated Amount` = sum(lines$Amount[is.na(lines$Date) & !lines$Cancelled], na.rm = TRUE),
      `Undated Lines` = sum(is.na(lines$Date) & !lines$Cancelled), `Outside Validity Lines` = sum(outside, na.rm = TRUE),
      `All-time Requested` = sum(lines$Amount[!lines$Cancelled], na.rm = TRUE),
      `Valid From` = funding_value(row, "Valid From"), `Valid Through` = funding_value(row, "Valid Through"),
      `Budget Cycle` = funding_value(row, "Budget Cycle"), `Limit Policy` = funding_value(row, "Limit Policy"),
      check.names = FALSE, stringsAsFactors = FALSE)
  })
  dplyr::bind_rows(out)
}
funding_project_choices <- function(store, current = "", all = FALSE, date = Sys.Date()) {
  projects <- funding_get_projects(store)
  states <- vapply(seq_len(nrow(projects)), function(i) funding_effective_status(projects[i, , drop = FALSE], date), character(1))
  keep <- grepl("^[0-9]{7}$", projects[["Project ID"]]) & (all | states == "Active" | projects[["Project ID"]] == current)
  projects <- projects[keep, , drop = FALSE]; states <- states[keep]
  labels <- paste0(projects[["Project ID"]], ifelse(nzchar(trimws(projects[["Project Name"]])), paste0(" - ", projects[["Project Name"]]), ""),
    ifelse(states == "Active", "", paste0(" [", states, "]")))
  choices <- stats::setNames(projects[["Project ID"]], labels)
  if (nzchar(current) && !current %in% choices && current != "Unassigned") choices <- c(choices, stats::setNames(current, paste0(current, " [Existing value]")))
  c("Unassigned" = "", choices)
}
funding_project_input <- function(id, current, store, label = "Funding project") {
  selectizeInput(id, label, choices = funding_project_choices(store, current),
    selected = current, width = "100%", options = list(create = FALSE, placeholder = "Choose an active project"))
}
funding_request_project <- function(row) {
  if (is.null(row) || !nrow(row)) return("")
  project <- requisition_project_info(row)$Project[1L]
  if (is.na(project) || project == "Unassigned") "" else project
}
funding_align_request_fields <- function(old, fields) {
  if (!"Project" %in% names(fields) || is.null(old)) return(fields)
  current <- funding_request_project(old); selected <- trimws(as.character(fields[["Project"]]))
  if (identical(selected, current)) {
    fields[["Project"]] <- funding_value(old, "Project")
    return(fields)
  }
  for (column in intersect(c("Funding Source", "FundingSource"), names(old))) fields[[column]] <- selected
  fields
}
funding_note_reassignment <- function(row, old, actor, reason = "Project allocation changed") {
  before <- funding_request_project(old); after <- funding_request_project(row)
  if (identical(before, after)) return(row)
  details <- paste(vapply(intersect(c("Project", "Funding Source", "FundingSource"), names(old)),
    function(nm) paste0(nm, "=", funding_value(old, nm)), character(1)), collapse = "; ")
  requisition_add_history(row, actor, paste0(reason, ": ", if (nzchar(before)) before else "Unassigned", " -> ",
    if (nzchar(after)) after else "Unassigned", ". Previous fields: ", details))
}
funding_validate_request_change <- function(store, row, old = NULL, historical = FALSE, ordering = FALSE) {
  selected <- funding_request_project(row)
  if (!nzchar(selected)) {
    if (ordering) stop("Select a project before submitting or placing a new order.")
    return(invisible(character()))
  }
  projects <- funding_get_projects(store, fresh = TRUE); idx <- which(projects[["Project ID"]] == selected)
  changed <- is.null(old) || !identical(selected, funding_request_project(old))
  if (length(idx) != 1L) {
    if (changed || ordering) stop("This project is not in Funding Projects. Add or activate it there first.")
    return(invisible(character()))
  }
  config <- projects[idx, , drop = FALSE]
  request_date <- funding_parse_dates(funding_values(row, c("Request Date", "RequestDate")))[1L]
  historical <- isTRUE(historical) && policy_allows(store, "purchase.manage") && !is.na(request_date) && request_date < Sys.Date()
  state <- funding_effective_status(config)
  if ((changed || ordering) && state != "Active" && !historical)
    stop("Project ", selected, " is ", state, ". Select an active project.")
  from <- funding_parse_dates(funding_value(config, "Valid From")); through <- funding_parse_dates(funding_value(config, "Valid Through"))
  outside <- !is.na(request_date) && ((!is.na(from) && request_date < from) || (!is.na(through) && request_date > through))
  if ((changed || ordering) && outside && !historical) stop("The request date is outside this project's validity dates.")
  all_requests <- ensure_requisition_columns(get_sheet(store, "Requisitions"))
  if (!is.null(old)) {
    id <- funding_value(old, "Record ID")
    all_requests <- all_requests[as.character(all_requests[["Record ID"]]) != id, , drop = FALSE]
  }
  current_amount <- if (is.null(old)) 0 else {
    part <- funding_request_ledger(old); if (nrow(part) && !part$Cancelled[1L] && funding_request_project(old) == selected) part$Amount[1L] else 0
  }
  next_ledger <- funding_request_ledger(row)
  next_amount <- if (nrow(next_ledger) && !next_ledger$Cancelled[1L]) next_ledger$Amount[1L] else 0
  date_changed <- !is.null(old) && !identical(funding_value(row,"Request Date"),funding_value(old,"Request Date"))
  added <- is.null(old) || changed || (date_changed && next_amount>0) || next_amount > current_amount + 0.005
  if (!added && !ordering) return(invisible(character()))
  if (is.na(request_date)) {
    if (funding_value(config, "Limit Policy") == "Block new commitments" && !historical)
      stop("A valid Request Date is needed to check this project's budget period.")
    return(invisible("Request date is missing; this amount appears under Undated Amount."))
  }
  prospective <- dplyr::bind_rows(all_requests, row)
  summary <- funding_budget_summary(config, prospective, request_date)
  limit <- summary[["Cycle Limit"]][1L]; used <- summary[["Used / committed"]][1L]
  if (!is.na(limit) && used > limit + 0.005) {
    message <- paste0("Project ", selected, ": ", currency_text(used), " requested/committed against ", currency_text(limit), " for ", summary$Period[1L], ".")
    if (funding_value(config, "Limit Policy") == "Block new commitments" && !historical && (added || ordering)) stop(message)
    return(invisible(message))
  }
  if (historical && state != "Active") return(invisible(paste("Historical allocation recorded for", state, "project", selected)))
  invisible(character())
}


funding_inline_token <- function(row) {
  columns <- c("Record ID", "Project", "Funding Source", "FundingSource", "Status Updated At", "Request Date", "Status", "Quantity", "Total Price", "Price Per UOM")
  values <- stats::setNames(vapply(columns, function(column) funding_value(row, column), character(1)), columns)
  as.character(jsonlite::toJSON(as.list(values), auto_unbox = TRUE))
}
funding_inline_callback <- function(requests, display, store, ns) {
  column <- which(names(display) == "Project") - 1L
  if (length(column) != 1L) return(DT::JS(""))
  choices <- funding_project_choices(store, all = policy_allows(store, "purchase.manage"))
  options <- lapply(seq_along(choices), function(i) list(value = unname(choices[i]), label = names(choices)[i]))
  tokens <- stats::setNames(lapply(seq_len(nrow(requests)), function(i) funding_inline_token(requests[i, , drop = FALSE])), as.character(requests[["Record ID"]]))
  script <- paste0("var fundingColumn=", column, ",fundingOptions=", jsonlite::toJSON(options, auto_unbox = TRUE),
    ",fundingTokens=", jsonlite::toJSON(tokens, auto_unbox = TRUE), ";",
    "table.off('.fundingProject');",
    "var fundingNode=table.table().node();if(fundingNode._fundingClickGuard)['mousedown','click'].forEach(function(type){fundingNode.removeEventListener(type,fundingNode._fundingClickGuard,true);});",
    "fundingNode._fundingClickGuard=function(e){if($(e.target).closest('select.funding-inline-project').length)return;var td=$(e.target).closest('td');if(!td.length)return;var x=table.cell(td[0]).index();if(x&&x.column===fundingColumn){e.stopImmediatePropagation();e.stopPropagation();}};['mousedown','click'].forEach(function(type){fundingNode.addEventListener(type,fundingNode._fundingClickGuard,true);});",
    "table.on('dblclick.fundingProject','tbody td',function(e){var cell=table.cell(this),ix=cell.index();if(!ix||ix.column!==fundingColumn)return;e.stopImmediatePropagation();",
    "var td=$(this),r=table.row(ix.row).data(),oldHtml=td.html(),old=td.text().trim(),current=old==='Unassigned'?'':old;if(td.find('select').length)return;",
    "var select=$('<select class=\"funding-inline-project\" aria-label=\"Choose project\"></select>');var found=false;",
    "fundingOptions.forEach(function(o){select.append($('<option>').val(o.value).text(o.label));if(o.value===current)found=true;});",
    "if(!found)select.append($('<option>').val(current).text(current+' [Existing value]'));td.empty().append(select);select.val(current);",
    "var done=false;function cancel(){if(!done){done=true;td.html(oldHtml);}}",
    "select.on('mousedown click dblclick',function(e){e.stopPropagation();});select.on('keydown',function(e){if(e.key==='Escape')cancel();});select.on('blur',cancel);",
    "select.on('change',function(){var value=select.val();done=true;td.html(oldHtml);if(value!==current)Shiny.setInputValue(",
    jsonlite::toJSON(ns("project_inline_change"), auto_unbox = TRUE), ",{record_id:r[0],project:value,token:fundingTokens[r[0]],nonce:Date.now()},{priority:'event'});});",
    "select.trigger('focus');try{if(select[0].showPicker)select[0].showPicker();}catch(ignore){}",
    "});table.cells(null,fundingColumn).nodes().to$().addClass('funding-project-cell').attr('title','Double-click to select a funding project');")
  # A native dropdown stays visible in each status cell. DataTables retains the
  # underlying text for sorting/searching and exports.
  if(policy_allows(store, "purchase.manage")) {
    status_column <- which(names(display)=="Status")-1L
    status_tokens <- stats::setNames(lapply(seq_len(nrow(requests)),function(i) requisition_row_token(requests[i,,drop=FALSE])),as.character(requests[["Record ID"]]))
    if(length(status_column)==1L) script <- paste0(script,
      "var statusColumn=",status_column,",statusChoices=",jsonlite::toJSON(requisition_statuses),
      ",statusTokens=",jsonlite::toJSON(status_tokens,auto_unbox=TRUE),";",
      "table.off('.requisitionStatus');function drawStatusChoices(){table.cells(null,statusColumn).every(function(){var cell=this,td=$(cell.node()),r=table.row(cell.index().row).data(),current=cell.data();",
      "var s=$('<select class=\"req-inline-status\" aria-label=\"Update requisition status\"></select>');s.attr('data-record-id',r[0]).attr('title','Update tracking status');if(statusChoices.indexOf(current)<0)s.append($('<option>').val(current).text(current||'Not specified (legacy)'));statusChoices.forEach(function(v){s.append($('<option>').val(v).text(v));});s.val(current);td.empty().append(s);});}",
      "table.on('mousedown.requisitionStatus click.requisitionStatus dblclick.requisitionStatus','select.req-inline-status',function(e){e.stopPropagation();});",
      "table.on('change.requisitionStatus','select.req-inline-status',function(){var s=$(this),id=s.attr('data-record-id'),current=table.cell(s.closest('td')[0]).data(),value=s.val();s.val(current);if(value!==current)Shiny.setInputValue(",
      jsonlite::toJSON(ns("status_inline_change"),auto_unbox=TRUE),",{record_id:id,status:value,token:statusTokens[id],nonce:Date.now()},{priority:'event'});});",
      "drawStatusChoices();table.on('draw.requisitionStatus',drawStatusChoices);")
  }
  DT::JS(script)
}


funding_project_styles <- function() NULL
funding_progress_html <- function(used, limit, ratio) {
  if (is.na(limit)) return('<span class="funding-small">No limit set</span>')
  percent <- if (is.infinite(ratio)) ">100%" else paste0(format(round(ratio * 100, 1), trim = TRUE), "%")
  width <- if (is.infinite(ratio)) 100 else max(0, min(100, ratio * 100))
  state <- if (used > limit + 0.005) "over" else if (ratio >= .8) "near" else ""
  label <- paste(currency_text(used), "/", currency_text(limit), paste0("(", percent, ")"))
  paste0('<div class="funding-meter ', state, '" title="', htmltools::htmlEscape(label, attribute = TRUE),
    '"><div class="funding-meter-track"><div class="funding-meter-fill" style="width:', width,
    '%"></div></div><small>', htmltools::htmlEscape(label), '</small></div>')
}
# Per-project period choices affect this view only; registry limits are unchanged.
funding_period_summary <- function(projects,requests,default_date=Sys.Date(),periods=list()) {
  result <- funding_budget_summary(projects,requests,default_date)
  if(!nrow(result)) return(result)
  result[["View Date"]] <- rep(as.character(default_date),nrow(result))
  for(id in intersect(names(periods),result[["Project ID"]])) {
    date <- funding_parse_dates(periods[[id]])[1L]
    if(is.na(date)) next
    config <- projects[projects[["Project ID"]]==id,,drop=FALSE]
    if(!nrow(config)) config <- funding_normalize_projects(data.frame(`Project ID`=id,Status="Unregistered",`Budget Cycle`="Monthly",check.names=FALSE))
    subset <- requests[requisition_project_info(requests)$Project==id,,drop=FALSE]
    part <- funding_budget_summary(config,subset,date)
    part[["View Date"]] <- as.character(date)
    index <- which(result[["Project ID"]]==id)
    result[index,names(part)] <- part[part[["Project ID"]]==id,,drop=FALSE]
  }
  result
}
funding_month_activity <- function(requests) {
  ledger<-funding_request_ledger(requests)
  keep<-!ledger$Cancelled & !is.na(ledger$Date) & is.finite(ledger$Amount) & ledger$Amount!=0 & grepl("^[0-9]{7}$",ledger$Project)
  ledger<-ledger[keep,,drop=FALSE];result<-list()
  for(project in unique(ledger$Project)) {
    part<-ledger[ledger$Project==project,,drop=FALSE];months<-format(part$Date,"%Y-%m");out<-list()
    for(month in unique(months)){value<-part[months==month,,drop=FALSE];out[[month]]<-list(amount=round(sum(value$Amount),2),lines=nrow(value))}
    result[[project]]<-out
  }
  result
}
funding_period_input_html <- function(id,date,label,cycle) {
  if(cycle=="All time")return("All time")
  month<-substr(as.character(date),1L,7L);safe<-function(x)htmltools::htmlEscape(x,attribute=TRUE)
  readable<-format(as.Date(paste0(month,"-01")),"%B %Y")
  paste0('<button type="button" class="funding-period-input funding-period-button" aria-label="Period for project ',safe(id),'" aria-haspopup="dialog" data-project="',safe(id),'" data-month="',safe(month),'">',htmltools::htmlEscape(readable),' <span aria-hidden="true">&#9638;</span></button>',
    if(cycle %in% c("Quarterly","Annual","Custom"))paste0('<div class="funding-period-label">',htmltools::htmlEscape(label),'</div>')else'')
}
funding_period_callback <- function(ns,requests=NULL) {
  activity<-if(is.null(requests))list()else funding_month_activity(requests)
  paste0("var monthActivity=",jsonlite::toJSON(activity,auto_unbox=TRUE),",periodEvent=",jsonlite::toJSON(ns("project_period_change"),auto_unbox=TRUE),";",
  "var periodNode=table.table().node(),periodNamespace='fundingMonths'+periodEvent.replace(/[^a-zA-Z0-9]/g,''),popup=null,opener=null;table.off('.fundingPeriod');",
  "function closeMonth(){if(popup){popup.remove();popup=null;}}if(periodNode._monthClose)periodNode._monthClose();periodNode._monthClose=closeMonth;function openMonth(button){closeMonth();opener=button;var project=button.getAttribute('data-project'),selected=button.getAttribute('data-month'),year=Number(selected.slice(0,4)),records=monthActivity[project]||{},months=['Jan','Feb','Mar','Apr','May','Jun','Jul','Aug','Sep','Oct','Nov','Dec'];popup=$('<div class=\"funding-month-popover\" role=\"dialog\"></div>').attr('aria-label','Choose month for project '+project);$('body').append(popup);",
  "function draw(){popup.empty();var head=$('<div class=\"funding-month-head\"></div>'),previous=$('<button type=\"button\" aria-label=\"Previous year\">&#8249;</button>'),next=$('<button type=\"button\" aria-label=\"Next year\">&#8250;</button>'),yearInput=$('<input type=\"number\" min=\"1900\" max=\"2200\" aria-label=\"Calendar year\">').val(year);head.append(previous,yearInput,next);popup.append(head);previous.on('click',function(){year--;draw();});next.on('click',function(){year++;draw();});yearInput.on('change',function(){var v=Number(this.value);if(v>=1900&&v<=2200){year=v;draw();}});var grid=$('<div class=\"funding-month-grid\"></div>');months.forEach(function(label,i){var key=year+'-'+String(i+1).padStart(2,'0'),record=records[key],amount=record?Number(record.amount):0,lines=record?record.lines:0,b=$('<button type=\"button\" class=\"funding-month-choice\"></button>').text(label).attr('data-month',key).attr('aria-pressed',key===selected?'true':'false');if(amount!==0)b.addClass('has-usage');if(key===selected)b.addClass('is-selected');b.attr('title',key+' · '+amount.toLocaleString('en-US',{style:'currency',currency:'USD'})+' · '+lines+' lines');b.on('click',function(){closeMonth();Shiny.setInputValue(periodEvent,{id:project,month:key,nonce:Date.now()},{priority:'event'});});grid.append(b);});popup.append(grid,$('<div class=\"funding-month-legend\"></div>').text('Red months have non-zero usage'));}",
  "draw();var rect=button.getBoundingClientRect(),width=292,left=Math.max(8,Math.min(rect.left,window.innerWidth-width-8)),height=popup.outerHeight(),top=rect.bottom+6;if(top+height>window.innerHeight-8)top=Math.max(8,rect.top-height-6);popup.css({left:left+'px',top:top+'px'});popup.find('.is-selected').trigger('focus');}",
  "if(periodNode._periodGuard)['mousedown','click','dblclick'].forEach(function(t){periodNode.removeEventListener(t,periodNode._periodGuard,true);});periodNode._periodGuard=function(e){var b=e.target.closest('button.funding-period-button');if(!b)return;e.stopImmediatePropagation();e.stopPropagation();if(e.type==='click'){e.preventDefault();openMonth(b);}};['mousedown','click','dblclick'].forEach(function(t){periodNode.addEventListener(t,periodNode._periodGuard,true);});",
  "$(document).off('.'+periodNamespace).on('click.'+periodNamespace,function(e){if(popup&&!$(e.target).closest('.funding-month-popover,button.funding-period-button').length)closeMonth();}).on('keydown.'+periodNamespace,function(e){if(e.key==='Escape'&&popup){closeMonth();if(opener)opener.focus();}});$(window).off('.'+periodNamespace).on('resize.'+periodNamespace,closeMonth);",
  "Object.keys(monthActivity).forEach(function(id){var input=$(periodNode).find('button.funding-period-button').filter(function(){return this.getAttribute('data-project')===id;});input.each(function(){var r=(monthActivity[id]||{})[this.getAttribute('data-month')];$(this).toggleClass('has-usage',!!r&&Number(r.amount)!==0);});});"
  )
}

funding_budget_display <- function(summary) {
  if(!nrow(summary)) return(data.frame(Project=character(),Status=character(),Period=character(),Usage=character()))
  out <- summary[,c("Project ID","Status","Period","Used / committed","Cycle Limit","Utilization","Remaining","Counted Lines"),drop=FALSE]
  out$Period <- vapply(seq_len(nrow(summary)),function(i) funding_period_input_html(summary[["Project ID"]][i],summary[["View Date"]][i],summary$Period[i],summary[["Budget Cycle"]][i]),character(1))
  out$Utilization <- vapply(seq_len(nrow(summary)),function(i) funding_progress_html(summary[["Used / committed"]][i],summary[["Cycle Limit"]][i],summary$Utilization[i]),character(1))
  out[["Used / committed"]] <- currency_text(summary[["Used / committed"]])
  out[["Cycle Limit"]] <- ifelse(is.na(summary[["Cycle Limit"]]),"No limit",currency_text(summary[["Cycle Limit"]]))
  out$Remaining <- ifelse(is.na(summary$Remaining),"",currency_text(summary$Remaining))
  names(out) <- c("Project","Status","Period","Total requested","Limit","Usage","Remaining","Lines")
  out
}
funding_projects_module_ui <- function(id,can_manage=FALSE,embedded=FALSE) {
  ns <- NS(id)
  overview <- tagList(
    div(class="funding-controls",
      selectInput(ns("view"),"Projects",c("All projects","Active","Inactive","Over limit","Near / over limit","Needs review")),
      actionButton(ns("refresh"),"Refresh",class="btn-light"),
      downloadButton(ns("export"),"Export usage",class="btn-secondary-soft"),
      uiOutput(ns("unassigned_badge"),inline=TRUE,class="funding-unassigned-slot")),
    div(class="full-table-panel funding-table",DTOutput(ns("table"))),
    p(class="funding-small","Choose a period for each project. Double-click a project row to view its requests."),
    uiOutput(ns("quality")))
  tagList(funding_project_styles(),
    if(!embedded) page_header("Funding Projects","Project budgets and purchasing usage"),
    if(embedded) overview else navset_card_tab(
      nav_panel("Usage",overview),
      nav_panel("Project settings",tagList(
        div(class="funding-settings-actions",
          if(can_manage) actionButton(ns("add"),"Add project",class="btn-primary-soft"),
          if(can_manage) actionButton(ns("edit"),"Edit selected project",class="btn-secondary-soft")),
        div(class="full-table-panel funding-table",DTOutput(ns("registry")))))))
}

funding_projects_module_server <- function(id, store, embedded = FALSE) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    selected <- reactiveVal(NULL); edit_id <- reactiveVal(NULL)
    periods <- reactiveVal(list())
    ready <- function() policy_allows(store, "funding.view") && store$page_ready(if (embedded) "reports" else "funding_projects")
    can_manage <- function() policy_allows(store, "funding.view") && policy_allows(store, "funding.manage")
    anchor <- reactive({ value <- funding_parse_dates(input$as_of %||% store$today %||% Sys.Date()); validate(need(length(value) == 1L && !is.na(value), "Choose a valid period date.")); value })
    projects <- reactive({ req(ready()); funding_get_projects(store) })
    requests <- reactive({ req(ready()); get_sheet(store, "Requisitions") })
    summary <- reactive(funding_period_summary(projects(), requests(), anchor(), periods()))
    task_target_seen<-reactiveVal(NULL)
    observe({target<-store$task_funding_target;req(!embedded,ready(),!is.null(input$view),target)
      if(!identical(isolate(task_target_seen()),target$nonce)){task_target_seen(target$nonce);periods(list());updateSelectInput(session,"view",selected=target$view)}})
    # v1.5.4: the synthetic "Unassigned" bucket is not a registered grant; it is shown as a small clickable badge instead of a table row.
    unassigned_n <- reactive({
      data <- summary(); if (!nrow(data)) return(0L)
      i <- which(data[["Project ID"]] == "Unassigned"); if (!length(i)) 0L else as.integer(sum(data[["Counted Lines"]][i], na.rm = TRUE))
    })
    output$unassigned_badge <- renderUI({
      n <- unassigned_n(); if (n < 1L) return(NULL)
      actionLink(ns("open_unassigned"), paste0("\u23F3 ", n, " unassigned request", if (n == 1L) "" else "s", " \u2192 Assign"), class = "funding-unassigned-badge", title = "Requests without a project number. Open them to assign a project.")
    })
    observeEvent(input$open_unassigned, open_transactions("Unassigned"), ignoreInit = TRUE)
    shown <- reactive({
      data <- summary(); if (!nrow(data)) return(data)
      data <- data[data[["Project ID"]] != "Unassigned", , drop = FALSE]; if (!nrow(data)) return(data)
      keep <- switch(input$view %||% "All projects", Active = data$Status == "Active", Inactive = data$Status != "Active",
        `Near / over limit` = data$Status=="Active" & !is.na(data$Utilization) & data$Utilization>=.8,
        `Over limit` = !is.na(data[["Cycle Limit"]]) & data[["Used / committed"]] > data[["Cycle Limit"]] + .005,
        `Needs review` = data[["Undated Lines"]] > 0 | data[["Outside Validity Lines"]] > 0 | data$Status %in% c("Unregistered", "Needs configuration"), rep(TRUE, nrow(data)))
      data[keep, , drop = FALSE]
    })
    output$quality <- renderUI({
      data <- summary(); if (!nrow(data)) return(NULL)
      count <- sum(data[["Undated Lines"]]); outside <- sum(data[["Outside Validity Lines"]])
      if (!count && !outside) return(NULL)
      div(class = "funding-notice", if (count) paste(count, "uncancelled lines have no valid Request Date; check Undated Amount."),
        if (outside) paste(outside, "lines fall outside project validity; their amounts remain counted."))
    })
    output$registry <- DT::renderDT({
      data <- projects()
      cols <- c("Project ID", "Project Name", "Status", "Budget Cycle", "Cycle Limit", "Valid From", "Valid Through", "Limit Policy")
      data <- data[, cols, drop = FALSE]
      data[["Cycle Limit"]] <- ifelse(nzchar(data[["Cycle Limit"]]), currency_text(data[["Cycle Limit"]]), "No limit")
      DT::datatable(data, rownames = FALSE, selection = "single", escape = TRUE, class = "stripe hover",
        options = compact_dt_options(10, scrollX = TRUE),
        callback = DT::JS(paste0("table.off('dblclick.funding').on('dblclick.funding','tbody tr',function(){var r=table.row(this).data();if(r)Shiny.setInputValue(",
          jsonlite::toJSON(ns("registry_dblclick"), auto_unbox = TRUE), ",{id:r[0],nonce:Date.now()},{priority:'event'});});",funding_copy_callback())))
    }, server = FALSE)
    observeEvent(input$registry_rows_selected, {
      index <- input$registry_rows_selected; data <- projects()
      if (length(index) == 1L && index >= 1L && index <= nrow(data)) selected(data[["Project ID"]][index])
    })
    output$table <- DT::renderDT({
      data <- funding_budget_display(shown()); escaped <- setdiff(seq_along(data), which(names(data) %in% c("Usage","Period")))
      DT::datatable(data, rownames = FALSE, selection = "single", escape = escaped, class = "stripe hover",
        options = modifyList(compact_dt_options(10, scrollX = TRUE), list(autoWidth = FALSE)),
        callback = DT::JS(paste0("table.off('dblclick.funding').on('dblclick.funding','tbody tr',function(){var r=table.row(this).data();if(r)Shiny.setInputValue(",
          jsonlite::toJSON(ns("row_dblclick"), auto_unbox = TRUE), ",{id:r[0],nonce:Date.now()},{priority:'event'});});",funding_period_callback(ns,requests()),funding_copy_callback())))
    }, server = FALSE)
    observeEvent(input$table_rows_selected, {
      index <- input$table_rows_selected; data <- shown()
      if (length(index) == 1L && index >= 1L && index <= nrow(data)) selected(data[["Project ID"]][index])
    })
    show_editor <- function(project_id = NULL) {
      if (!can_manage()) return(showNotification("Manage Funding Projects permission is required to edit projects.", type = "error"))
      data <- funding_get_projects(store); row <- if (is.null(project_id)) NULL else data[data[["Project ID"]] == project_id, , drop = FALSE]
      if (!is.null(row) && nrow(row) != 1L) return(showNotification("Select a registered project, or use Add project.", type = "error"))
      edit_id(project_id %||% "")
      val <- function(name, default = "") if (is.null(row)) default else funding_value(row, name, default)
      limit <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", val("Cycle Limit"))))
      showModal(modalDialog(title = if (is.null(row)) "Add funding project" else paste("Edit project", project_id), size = "l",
        requisition_form_panel(tagList(
          div(class = "record-form-grid",
            if (is.null(row)) textInput(ns("project_id"), "Project number *", placeholder = "7 digits") else div(class = "locked-form-field", strong("Project number"), p(project_id)),
            textInput(ns("project_name"), "Project name", val("Project Name")),
            selectInput(ns("project_status"), "Status", funding_project_statuses, selected = val("Status", "Active")),
            selectInput(ns("project_cycle"), "Budget cycle", funding_budget_cycles, selected = val("Budget Cycle", "Monthly")),
            numericInput(ns("project_limit"), "Limit per cycle (USD; blank = no limit)", value = limit, min = 0, step = .01),
            selectInput(ns("project_policy"), "Limit policy", c("Warn only" = "Warn", "Block new commitments" = "Block new commitments"), selected = val("Limit Policy", "Warn")),
            requisition_date_input(ns("project_from"), "Valid from (optional)", val("Valid From")),
            requisition_date_input(ns("project_through"), "Valid through (optional)", val("Valid Through"))),
          conditionalPanel(sprintf("input['%s'] === 'Custom'", ns("project_cycle")), div(class = "record-form-grid",
            requisition_date_input(ns("project_custom_start"), "Custom period start", val("Custom Start")),
            requisition_date_input(ns("project_custom_end"), "Custom period end", val("Custom End")))),
          textAreaInput(ns("project_notes"), "Notes", val("Notes"), rows = 2),
          p(class = "funding-small", "Expired and Not started are calculated from the validity dates. Paused, Frozen, Closed and Archived projects are unavailable for new orders. Historical usage stays visible."))),
        footer = tagList(modalButton("Cancel"), actionButton(ns("save_project"), "Save project", class = "btn-primary"))))
    }
    observeEvent(input$add, show_editor())
    observeEvent(input$edit, { req(selected()); show_editor(selected()) })
    observeEvent(input$save_project, {
      if (!can_manage() || is.null(edit_id())) return()
      tryCatch({
        assert_module_current(store, "Funding_Projects")
        data <- funding_get_projects(store); old_id <- edit_id(); id <- if (nzchar(old_id)) old_id else trimws(input$project_id %||% "")
        if (!grepl("^[0-9]{7}$", id)) stop("Enter a 7-digit project number.")
        index <- which(data[["Project ID"]] == id)
        if ((!nzchar(old_id) && length(index)) || (nzchar(old_id) && length(index) != 1L)) stop("The project number already exists or changed. Refresh the table.")
        status <- input$project_status; cycle <- input$project_cycle; policy <- input$project_policy
        if (!status %in% funding_project_statuses || !cycle %in% funding_budget_cycles || !policy %in% funding_limit_policies) stop("Select supported status, cycle and limit policy values.")
        raw_limit <- input$project_limit
        limit <- if (is.null(raw_limit) || !length(raw_limit) || is.na(raw_limit)) "" else as.character(raw_limit)
        if (nzchar(limit) && (!is.finite(as.numeric(limit)) || as.numeric(limit) < 0)) stop("The cycle limit must be nonnegative or blank.")
        from <- funding_date_text(input$project_from, "Valid from"); through <- funding_date_text(input$project_through, "Valid through")
        if (nzchar(from) && nzchar(through) && as.Date(from) > as.Date(through)) stop("Valid through must be on or after Valid from.")
        start <- funding_date_text(input$project_custom_start, "Custom start"); end <- funding_date_text(input$project_custom_end, "Custom end")
        if (cycle == "Custom" && (!nzchar(start) || !nzchar(end) || as.Date(start) > as.Date(end))) stop("Set a valid custom start and end date.")
        row <- if (length(index)) data[index, , drop = FALSE] else funding_normalize_projects(data.frame(`Project ID` = id, check.names = FALSE))
        row[["Project Name"]] <- trimws(input$project_name %||% ""); row$Status <- status
        row[["Budget Cycle"]] <- cycle; row[["Cycle Limit"]] <- limit; row[["Limit Policy"]] <- policy
        row[["Valid From"]] <- from; row[["Valid Through"]] <- through; row[["Custom Start"]] <- start; row[["Custom End"]] <- end
        row$Notes <- trimws(input$project_notes %||% ""); row[["Updated At"]] <- format(Sys.time(), "%Y-%m-%d %H:%M:%S"); row[["Updated By"]] <- requisition_actor(store)
        if (length(index)) data[index, names(row)] <- row else { row$.row_id <- if (nrow(data)) max(data$.row_id) + 1L else 1L; data <- dplyr::bind_rows(data, row) }
        funding_save_projects(store, data)
        safe_append_audit_log(store, "Update Funding Project", "Funding_Projects", id, details = paste("Status:", status, "Cycle:", cycle, "Limit:", limit, "Policy:", policy))
        edit_id(NULL); selected(id); removeModal(); saved_notice("Project settings saved.")
      }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
    })
    observeEvent(input$project_period_change, {
      event <- input$project_period_change
      id <- as.character(event$id %||% ""); month <- as.character(event$month %||% "")
      if(!id %in% summary()[["Project ID"]] || !grepl("^[0-9]{4}-[0-9]{2}$",month)) return()
      date <- funding_parse_dates(paste0(month,"-01"))
      if(is.na(date)) return()
      next_periods <- periods();next_periods[[id]] <- as.character(date);periods(next_periods)
    })
    open_transactions <- function(id) {
      row <- summary()[summary()[["Project ID"]]==id,,drop=FALSE]
      if(nrow(row)!=1L) return()
      selected(id)
      showModal(modalDialog(title=paste("Project",id,"- requisitions"),size="l",
        div(class="funding-transactions-controls",
          requisition_date_input(ns("transaction_date"),"Period date",row[["View Date"]][1L]),
          selectInput(ns("detail_scope"),"Show",c("Selected period","Custom range","All time")),
          downloadButton(ns("export_lines"),"Export requests",class="btn-secondary-soft")),
        conditionalPanel(sprintf("input['%s'] === 'Custom range'",ns("detail_scope")),
          div(class="record-form-grid",
            requisition_date_input(ns("detail_start"),"From",substr(row$Period[1L],1L,10L)),
            requisition_date_input(ns("detail_end"),"Through",substr(row$Period[1L],15L,24L)))),
        uiOutput(ns("transaction_summary")),DTOutput(ns("detail_table")),
        easyClose=TRUE,footer=modalButton("Close")))
    }
    observeEvent(input$row_dblclick, {
      id <- as.character(input$row_dblclick$id %||% "")
      if(nzchar(id)) open_transactions(id)
    })
    observeEvent(input$registry_dblclick, {
      id <- as.character(input$registry_dblclick$id %||% "")
      if(nzchar(id)) {selected(id);if(!embedded) show_editor(id)}
    })
    observeEvent(input$transaction_date, {
      id <- selected();if(is.null(id)) return()
      date <- funding_parse_dates(input$transaction_date)
      if(length(date)!=1L || is.na(date)) return()
      next_periods <- periods();next_periods[[id]] <- as.character(date);periods(next_periods)
    },ignoreNULL=TRUE)
    transaction_data <- reactive({
      req(selected());data <- ensure_requisition_columns(requests());ledger <- funding_request_ledger(data)
      keep <- ledger$Project==selected()
      scope <- input$detail_scope %||% "Selected period"
      if(scope=="Custom range") {
        start <- funding_parse_dates(input$detail_start)[1L];end <- funding_parse_dates(input$detail_end)[1L]
        validate(need(!is.na(start) && !is.na(end) && start<=end,"Choose a valid From and Through date."))
        keep <- keep & !is.na(ledger$Date) & ledger$Date>=start & ledger$Date<=end
      } else if(scope!="All time") {
        config <- projects()[projects()[["Project ID"]]==selected(),,drop=FALSE]
        if(!nrow(config)) config <- funding_normalize_projects(data.frame(`Project ID`=selected(),`Budget Cycle`="Monthly",check.names=FALSE))
        date <- funding_parse_dates(input$transaction_date %||% (periods()[[selected()]] %||% anchor()))[1L]
        validate(need(!is.na(date),"Choose a valid period date."))
        period <- funding_project_period(config,date)
        if(!period$all) keep <- keep & !is.na(ledger$Date) & !is.na(period$start) & !is.na(period$end) & ledger$Date>=period$start & ledger$Date<=period$end
      }
      keep[is.na(keep)] <- FALSE
      data[keep,,drop=FALSE]
    })
    output$transaction_summary <- renderUI({
      data <- transaction_data();ledger <- requisition_cost_ledger(data)
      p(class="funding-small",paste(nrow(data),"requests. Total requested:",currency_text(sum(ledger$Amount[!ledger$Cancelled])),". Cancelled and declined amounts are excluded."))
    })
    output$detail_table <- DT::renderDT({
      data <- transaction_data()
      display <- requisition_display(data,store)
      display <- display[,intersect(c("Record ID","Request Date","Item Description","Total Price","Quantity","Requester","Order operator","Status","Order Date","Expected Delivery","Received Date","Supplier / Vendor","ERP Requisition ID"),names(display)),drop=FALSE]
      DT::datatable(display,rownames=FALSE,escape=TRUE,selection="none",class="stripe hover",
        options=list(pageLength=15,scrollX=TRUE,autoWidth=FALSE,dom="ftip"))
    },server=FALSE)
    output$export_lines <- downloadHandler(filename=function() paste0("Project_",selected(),"_Requests.csv"),
      content=function(file) {
        data <- requisition_export_data(transaction_data())
        utils::write.csv(data,file,row.names=FALSE,na="")
      })

    observeEvent(input$refresh, {
      tryCatch({ reload_sheet_from_disk(store, "Funding_Projects"); reload_sheet_from_disk(store, "Requisitions"); showNotification("Project usage refreshed.") },
        error = function(e) showNotification(conditionMessage(e), type = "error"))
    })
    output$export <- downloadHandler(filename = function() paste0("Project_Usage_", anchor(), ".csv"),
      content = function(file) write.csv(shown(), file, row.names = FALSE, na = ""))
  })
}

# Decorate only table DOM cells; raw project IDs, sorting and row callbacks stay intact.
funding_copy_callback <- function() paste0(
  "table.off('.fundingCopy');function fundingCopyDraw(){table.cells(null,0).every(function(){var td=$(this.node()),id=String(this.data());if(!/^[0-9]{7}$/.test(id))return;var wrap=$('<span class=\"funding-copy-wrap\" tabindex=\"0\"></span>'),text=$('<span>').text(id),button=$('<button type=\"button\" class=\"funding-copy-btn\">Copy</button>').attr('data-project',id).attr('aria-label','Copy project '+id).attr('title','Copy project number');td.empty().append(wrap.append(text,button));});}",
  "var copyNode=table.table().node();if(copyNode._fundingCopyGuard)['mousedown','click','dblclick'].forEach(function(t){copyNode.removeEventListener(t,copyNode._fundingCopyGuard,true);});",
  "copyNode._fundingCopyGuard=function(e){var b=e.target.closest('button.funding-copy-btn');if(!b)return;e.stopImmediatePropagation();e.stopPropagation();if(e.type!=='click')return;e.preventDefault();var id=b.getAttribute('data-project');function done(){b.textContent='Copied';setTimeout(function(){b.textContent='Copy';},1400);}function fallback(){var t=document.createElement('textarea');t.value=id;t.style.position='fixed';t.style.opacity='0';document.body.appendChild(t);t.select();var ok=false;try{ok=document.execCommand('copy');}catch(x){}t.remove();if(ok)done();else{var r=document.createRange();r.selectNodeContents(b.previousElementSibling);var sel=window.getSelection();sel.removeAllRanges();sel.addRange(r);b.textContent='Ctrl+C';}}if(navigator.clipboard&&window.isSecureContext)navigator.clipboard.writeText(id).then(done,fallback);else fallback();};",
  "['mousedown','click','dblclick'].forEach(function(t){copyNode.addEventListener(t,copyNode._fundingCopyGuard,true);});fundingCopyDraw();table.on('draw.fundingCopy',fundingCopyDraw);"
)
# GuLab UI toolkit 1.8.1 installed
# GuLab task views 1.9.0 installed
