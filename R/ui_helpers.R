# Phase 4: the top bar already names the page, so no second big title / subtitle is drawn. Only the page actions remain (one slim row).
page_header <- function(title, subtitle = NULL, actions = NULL) {
  if (is.null(actions)) return(NULL)
  div(class = "page-header p4-page-actions", div(class = "page-actions", actions))
}

metric_card <- function(label, value, helper = NULL, tone = "blue") {
  div(class = paste("metric-card", paste0("tone-", tone)),
      div(class = "metric-label", label),
      div(class = "metric-value", format(value, big.mark = ",")),
      if (!is.null(helper)) div(class = "metric-helper", helper)
  )
}

section_card <- function(title, subtitle = NULL, ...) {
  body <- list(...)
  div(
    class = "section-card",
    div(
      class = "section-card-header",
      h3(title),
      if (!is.null(subtitle)) p(subtitle)
    ),
    div(class = "section-card-body", body)
  )
}

compact_dt_options <- function(pageLength = 12, scrollX = TRUE, columns = character()) {
  defs <- list(list(className = "dt-nowrap", targets = "_all"))
  if (length(columns)) {
    sequence_targets <- which(grepl("sequence", columns, ignore.case = TRUE)) - 1
    long_targets <- which(grepl("item link|description|notes?|comments?|history|purpose|report", columns, ignore.case = TRUE)) - 1
    if (length(sequence_targets)) defs <- c(defs, list(list(className = "dt-bounded-sequence", targets = sequence_targets)))
    if (length(long_targets)) defs <- c(defs, list(list(className = "dt-bounded-text", targets = long_targets)))
  }
  list(
    paging = FALSE,
    lengthChange = FALSE,
    info = TRUE,
    scrollX = scrollX,
    scrollY = "calc(100vh - 330px)",
    scrollCollapse = TRUE,
    autoWidth = TRUE,
    dom = "ti",
    columnDefs = defs
  )
}

safe_display_df <- function(df, max_cols = 14) {
  df <- strip_internal_columns(df)
  if (is.finite(max_cols) && ncol(df) > max_cols) df <- df[, seq_len(max_cols), drop = FALSE]
  format_display_dates(df)
}


# -----------------------------------------------------------------------------
# Inventory search helpers (v3.5 Quick Find)
# -----------------------------------------------------------------------------
inventory_search_tokens <- function(query) {
  q <- tolower(trimws(as.character(query %||% "")))
  q <- gsub("[[:space:]]+", " ", q)
  if (!nzchar(q)) return(character())
  tokens <- unlist(strsplit(q, "\\s+", perl = TRUE), use.names = FALSE)
  unique(tokens[nzchar(tokens)])
}

inventory_row_search_text <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(character())
  visible <- strip_internal_columns(df)
  if (!ncol(visible)) return(rep("", nrow(df)))
  apply(visible, 1, function(row) {
    values <- as.character(row)
    values[is.na(values)] <- ""
    paste(values, collapse = " | ")
  })
}

inventory_search_mask <- function(df, query) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(logical())
  tokens <- inventory_search_tokens(query)
  if (!length(tokens)) return(rep(TRUE, nrow(df)))
  text <- tolower(inventory_row_search_text(df))
  Reduce(`&`, lapply(tokens, function(token) grepl(token, text, fixed = TRUE)))
}

inventory_stock_column <- function(df) {
  find_col(df, c(
    "^Stock Quantity$", "^Packages in Stock$", "^Remaining$",
    "^Available Vials$"
  ))
}

inventory_unit_column <- function(df) {
  find_col(df, c("^Unit$", "^UOM$", "^Unit of Measure$"))
}

inventory_primary_location_column <- function(df) {
  find_col(df, c("^Location Code$", "^Storage Location$", "^Location$", "^Freezer$", "^Box$"))
}

inventory_location_code_matches <- function(values, main_code) {
  main_code <- tolower(trimws(as.character(main_code %||% "")))
  if (is.na(main_code) || !nzchar(main_code)) return(rep(FALSE, length(values)))
  values <- tolower(trimws(as.character(values)))
  valid <- !is.na(values) & nzchar(values)
  result <- rep(FALSE, length(values))
  result[valid] <- values[valid] == main_code |
    (startsWith(values[valid], main_code) &
       substring(values[valid], nchar(main_code) + 1L, nchar(main_code) + 1L) %in% c("-", "_", " ", "/"))
  result
}

inventory_location_tooltips <- function(codes, locations) {
  if (!length(codes)) return(character())
  loc_key <- if (is.data.frame(locations)) find_col(locations, c("^Location Code$")) else NULL
  if (is.null(loc_key)) locations <- data.frame()
  keys <- if (nrow(locations)) trimws(as.character(locations[[loc_key]])) else character()
  valid <- !is.na(keys) & nzchar(keys)
  keys <- keys[valid]
  locations <- locations[valid, , drop = FALSE]
  field <- function(row, name) {
    if (!name %in% names(row)) return("")
    value <- trimws(as.character(row[[name]][1]))
    if (is.na(value) || !nzchar(value) || identical(toupper(value), "NA")) "" else value
  }
  vapply(codes, function(code) {
    code <- trimws(as.character(code))
    if (is.na(code) || !nzchar(code)) return("Location Code is blank")
    exact <- which(tolower(keys) == tolower(code))
    hits <- exact
    if (!length(hits)) {
      hits <- which(vapply(keys, function(key) inventory_location_code_matches(code, key), logical(1)))
    }
    if (!length(hits)) return(paste0(
      "Location Code: ", code, "\nNo matching main location in Settings > Lab setup > Locations."
    ))
    chosen <- hits[which.max(nchar(keys[hits]))]
    row <- locations[chosen, , drop = FALSE]
    location_name <- field(row, "Location Name")
    description <- field(row, "Description")
    history <- field(row, "History")
    paste0(
      if (length(exact)) "Exact location: " else "Main location: ",
      if (nzchar(location_name)) location_name else keys[chosen],
      if (!length(exact) && nzchar(location_name)) paste0(" (", keys[chosen], ")") else "",
      if (nzchar(description)) paste0("\nDescription: ", description) else "",
      if (nzchar(history)) paste0("\nHistory: ", history) else ""
    )
  }, character(1), USE.NAMES = FALSE)
}

inventory_location_columns <- function(df) {
  if (is.null(df) || !is.data.frame(df) || !ncol(df)) return(character())
  preferred <- c(
    "Location Code", "Storage Location", "Location", "Freezer",
    "Box Number", "Rack Location", "Box", "Shelf"
  )
  exact <- preferred[preferred %in% names(df)]
  fuzzy <- names(df)[grepl("location|freezer|box|rack|shelf", names(df), ignore.case = TRUE)]
  unique(c(exact, fuzzy))
}

inventory_location_text <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(character())
  cols <- inventory_location_columns(df)
  if (!length(cols)) return(rep("", nrow(df)))
  apply(df[, cols, drop = FALSE], 1, function(row) {
    values <- trimws(as.character(row))
    values <- values[!is.na(values) & nzchar(values) & !toupper(values) %in% c("NA", "N/A", "N.A.", "NONE", "UNKNOWN", "-")]
    values <- unique(values)
    if (!length(values)) "" else paste(values, collapse = " · ")
  })
}

inventory_location_filter_values <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(character())
  col <- inventory_primary_location_column(df)
  if (is.null(col)) return(character())
  values <- unique(trimws(as.character(df[[col]])))
  sort(values[!is.na(values) & nzchar(values)])
}

inventory_availability_text <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(character())
  stock_col <- inventory_stock_column(df)
  unit_col <- inventory_unit_column(df)
  if (is.null(stock_col)) return(rep("Not recorded", nrow(df)))

  stock <- trimws(as.character(df[[stock_col]]))
  stock[is.na(stock)] <- ""
  unit <- if (!is.null(unit_col)) trimws(as.character(df[[unit_col]])) else rep("", nrow(df))
  unit[is.na(unit)] <- ""
  numeric_stock <- parse_number(stock)

  out <- trimws(paste(stock, unit))
  out[!nzchar(out)] <- "Not recorded"
  zero <- !is.na(numeric_stock) & numeric_stock <= 0
  out[zero] <- ifelse(
    nzchar(trimws(paste(stock[zero], unit[zero]))),
    paste0(trimws(paste(stock[zero], unit[zero])), " · Out of stock"),
    "Out of stock"
  )
  out
}

inventory_stock_mask <- function(df, mode = "any", title = "") {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(logical())
  mode <- tolower(trimws(as.character(mode %||% "any")))
  if (!nzchar(mode) || identical(mode, "any")) return(rep(TRUE, nrow(df)))
  if (mode %in% c("attention", "needs_attention")) return(attention_mask(df, title))

  stock_col <- inventory_stock_column(df)
  if (is.null(stock_col)) return(rep(FALSE, nrow(df)))
  raw <- trimws(as.character(df[[stock_col]]))
  numeric_stock <- parse_number(raw)
  if (mode == "in_stock") return(!is.na(numeric_stock) & numeric_stock > 0)
  if (mode == "out_of_stock") {
    explicit <- grepl("out of stock|^out$|none|zero", raw, ignore.case = TRUE)
    explicit[is.na(explicit)] <- FALSE
    return((!is.na(numeric_stock) & numeric_stock <= 0) | explicit)
  }
  rep(TRUE, nrow(df))
}

inventory_identifier_text <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(character())
  cols <- intersect(
    c("Catalog Number", "Item ID", "Legacy ID", "Serial Number", "BIS #", "Asset Tag"),
    names(df)
  )
  if (!length(cols)) return(rep("", nrow(df)))
  apply(df[, cols, drop = FALSE], 1, function(row) {
    values <- trimws(as.character(row))
    values <- values[!is.na(values) & nzchar(values) & !toupper(values) %in% c("NA", "N/A", "N.A.", "NONE", "UNKNOWN", "-")]
    values <- unique(values)
    if (!length(values)) "" else paste(values, collapse = " · ")
  })
}

inventory_match_details <- function(df, query, max_fields = 3L) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(character())
  tokens <- inventory_search_tokens(query)
  visible <- strip_internal_columns(df)
  if (!length(tokens) || !ncol(visible)) return(rep("", nrow(df)))

  apply(visible, 1, function(row) {
    values <- as.character(row)
    values[is.na(values)] <- ""
    lower <- tolower(values)
    hit <- vapply(lower, function(value) {
      any(vapply(tokens, function(token) grepl(token, value, fixed = TRUE), logical(1)))
    }, logical(1))
    idx <- which(hit & nzchar(trimws(values)))
    if (!length(idx)) return("")
    idx <- head(idx, max_fields)
    pieces <- paste0(names(visible)[idx], ": ", trimws(values[idx]))
    text <- paste(pieces, collapse = " | ")
    if (nchar(text) > 220) paste0(substr(text, 1, 217), "...") else text
  })
}

inventory_field_priority <- function(columns) {
  priority <- rep(900L, length(columns))
  names(priority) <- columns
  exact <- c(
    "Item ID" = 1L,
    "Item Name" = 2L,
    "Stock Quantity" = 3L,
    "Unit" = 4L,
    "Latest Inventory Date" = 4L,
    "Location Code" = 5L,
    "Location Detail" = 6L,
    "Storage Location" = 5L,
    "Expiration Date" = 7L,
    "Received Date" = 8L,
    "Vendor / Supplier" = 9L,
    "Catalog Number" = 10L,
    "Legacy ID" = 11L,
    "Storage Condition" = 12L,
    "Minimum Stock Level" = 13L,
    "Notes" = 14L,
    "Specification / Model" = 21L,
    "CAS" = 22L,
    "Physical State" = 23L,
    "Date of Purchase" = 24L,
    "Unit Price" = 25L,
    "Total Amount" = 26L,
    "Order Date" = 31L,
    "Ordered By" = 32L,
    "Sequence (5' - 3')" = 41L,
    "Length" = 42L,
    "Concentration (ug/uL)" = 51L,
    "Total Volume (uL)" = 52L,
    "Maker" = 53L,
    "Preparation Date" = 54L,
    "Box Number" = 55L,
    "Rack Location" = 56L,
    "Species" = 61L,
    "Marker Identity" = 62L,
    "Color" = 63L,
    "Clone" = 64L,
    "Application" = 65L,
    "Source" = 66L,
    "Equipment Category" = 71L,
    "Manufacturer" = 72L,
    "Model" = 73L,
    "Serial Number" = 74L,
    "BIS #" = 74L,
    "Purchase Date" = 75L,
    "Condition" = 76L,
    "Authorized User" = 77L
  )
  matched <- intersect(names(exact), columns)
  priority[matched] <- exact[matched]
  priority[grepl("sequence", columns, ignore.case = TRUE)] <- pmin(priority[grepl("sequence", columns, ignore.case = TRUE)], 80L)
  priority[grepl("report|description|comments?|history", columns, ignore.case = TRUE)] <- pmin(priority[grepl("report|description|comments?|history", columns, ignore.case = TRUE)], 120L)
  priority[grepl("note", columns, ignore.case = TRUE)] <- pmin(priority[grepl("note", columns, ignore.case = TRUE)], 90L)
  priority
}

# Cell Lines and PDXs tables are recognised by their passage columns.
inventory_is_cell_pdx_table <- function(df) is.data.frame(df) && any(c("Freeze Passage", "PDX Passage") %in% names(df)) && "Item Name" %in% names(df)

prioritize_inventory_columns <- function(df) {
  if (is.null(df) || !is.data.frame(df) || !ncol(df)) return(df)
  df <- inventory_archive_legacy_ids(df)
  internal <- intersect(".row_id", names(df))
  if("PC Type" %in% names(df)) {
    first<-intersect(c("Item ID","PC Type","Application Date","Configuration Summary","Asset Tag","Asset Number","Assigned User","Storage Location","PC Status","Item Name"),names(df))
    rest<-setdiff(names(df),c(first,internal,"History"))
    return(df[,c(first,rest,intersect("History",names(df)),internal),drop=FALSE])
  }
  if("Equipment Category" %in% names(df)) {
    first<-intersect(c("Item ID","Asset Tag","Item Name","Equipment Category","Manufacturer","Model","Serial Number","Location Code","Location Detail","Condition","Ownership","Custodian","Authorized User","Funding Source","Purchase Date","Purchase Cost (USD)","Maintenance Schedule","Next Maintenance","Next Calibration","Storage Condition","Notes"),names(df))
    rest<-setdiff(names(df),c(first,internal,"History"))
    return(df[,c(first,rest,intersect("History",names(df)),internal),drop=FALSE])
  }
  if (inventory_is_cell_pdx_table(df)) {
    # Cell Lines / PDXs: name, passage, tubes, location first; the system-made Item ID goes last (before History)
    first <- if ("PDX Passage" %in% names(df))
      c("Item Name", "PDX Passage", "Freeze Passage", "Stock Quantity", "Unit", "Location Code", "Freeze Date", "Patient Code", "Clinical Stage", "Reported Subtype or Cell Type", "Reported Fusion", "Mouse Strain", "In Vitro Culture / OP9 Requirement", "Engraftment / Harvest Info", "Tissue Source", "Mycoplasma Result (P/N)", "Source", "Catalog Number")
    else c("Item Name", "Freeze Passage", "Stock Quantity", "Unit", "Location Code", "Freeze Date", "Reported Subtype or Cell Type", "Reported Fusion", "Mycoplasma Result (P/N)", "Source", "Catalog Number")
    first <- intersect(first, names(df))
    rest <- setdiff(names(df), c(first, internal, "Item ID", "History"))
    return(df[, c(first, rest, intersect(c("Item ID", "History"), names(df)), internal), drop = FALSE])
  }
  visible <- setdiff(names(df), internal)
  ordered <- visible[order(inventory_field_priority(visible), seq_along(visible))]
  ordered <- c(setdiff(ordered,"History"),intersect("History",ordered))
  df[, c(ordered, internal), drop = FALSE]
}

inventory_archive_legacy_ids <- function(df) {
  if(!is.data.frame(df))return(df)
  if(!"History" %in% names(df))df$History<-rep("",nrow(df))
  if("Legacy ID" %in% names(df)) {
    for(i in seq_len(nrow(df))) {
      value<-as.character(df[["Legacy ID"]][i]);if(is.na(value)||!nzchar(trimws(value)))next
      before<-as.character(df$History[i]);if(is.na(before))before<-""
      entry<-paste0("Legacy ID: ",value)
      if(!grepl(entry,before,fixed=TRUE))df$History[i]<-paste(c(before,entry)[nzchar(c(before,entry))],collapse="\n")
    }
    df<-df[,setdiff(names(df),"Legacy ID"),drop=FALSE]
  }
  df[,c(setdiff(names(df),c("History",".row_id")),"History",intersect(".row_id",names(df))),drop=FALSE]
}
inventory_field_dictionary <- function(df) {
  required<-c("Field Name","Used In","Definition / Use","Data Type","Controlled Vocabulary / Source")
  if(!all(required %in% names(df)))stop("Inventory Field Dictionary has unsupported headers.")
  scope<-grepl("Inventory|Primers|Plasmids|Antibodies|Cell Lines|Reagents|Kits|Consumables|Equipment",as.character(df[["Used In"]]),ignore.case=TRUE)
  scope[is.na(scope)]<-FALSE
  old<-which(scope & df[["Field Name"]]=="Legacy ID");drop<-integer()
  for(i in old) {
    hit<-which(df[["Field Name"]]=="History" & df[["Used In"]]==df[["Used In"]][i])
    if(length(hit))drop<-c(drop,i) else df[["Field Name"]][i]<-"History"
  }
  if(length(drop))df<-df[-drop,,drop=FALSE]
  scope<-grepl("Inventory|Primers|Plasmids|Antibodies|Cell Lines|Reagents|Kits|Consumables|Equipment",as.character(df[["Used In"]]),ignore.case=TRUE);scope[is.na(scope)]<-FALSE
  hit<-which(scope & df[["Field Name"]]=="History")
  df[["Definition / Use"]][hit]<-"Record history, including original Legacy ID values retained for traceability. Displayed as the final inventory column."
  df[["Data Type"]][hit]<-"Long text / history"
  df[["Controlled Vocabulary / Source"]][hit]<-"Source record history; Settings Audit Log records later changes"
  hit<-which(scope & df[["Field Name"]]=="Unit")
  df[["Definition / Use"]][hit]<-"Inventory counting unit selected from the shared UOM dropdown. Existing values remain until explicitly changed."
  df[["Data Type"]][hit]<-"Controlled list"
  df[["Controlled Vocabulary / Source"]][hit]<-"Settings > Controlled Vocabularies > UOM"
  df
}

inventory_inline_locked_columns <- function(columns) {
  intersect(columns, c("Item ID", "Legacy ID", "Updated Time", "Latest Inventory Date", "History"))
}

inventory_record_id <- function(df, row_index) {
  id_col <- find_col(df, c("^Item ID$"))
  if (!is.null(id_col) && row_index >= 1 && row_index <= nrow(df)) {
    value <- trimws(as.character(df[[id_col]][row_index] %||% ""))
    if (!is.na(value) && nzchar(value)) return(value)
  }
  if (".row_id" %in% names(df) && row_index >= 1 && row_index <= nrow(df)) {
    return(paste0("row-", df$.row_id[row_index]))
  }
  ""
}

normalize_inline_inventory_value <- function(store, column, value, old_value = "") {
    value <- trimws(as.character(value %||% ""))
    old_value <- as.character(old_value %||% "")
    if (column %in% inventory_inline_locked_columns(column)) {
        stop(column, " is locked for inline editing. Use the Edit form if a correction is required.")
    }
    if (inventory_is_unit_column(column)) 
        return(inventory_unit_normalize(store, value, old_value))
    if (identical(column, "Ordered By")) 
        return(inventory_user_names(value, get_sheet(store, "User_Access")))
    if (identical(column, "Location Code")) {
        if (identical(value, trimws(old_value))) 
            return(value)
        if (!nzchar(value)) 
            return("")
        if (!is_valid_location_code(value)) {
            stop("Location Code may contain only letters, numbers, period (.), backslash (\\) and hyphen (-).")
        }
        allowed <- location_choice_values(store)
        if (length(allowed) && !value %in% allowed && !identical(value, trimws(old_value))) {
            stop("Location Code is not listed in Settings > Lab setup > Locations. Add the location there first, or use the existing value.")
        }
        return(value)
    }
    if (is_date_column(column)) {
        if (!nzchar(value)) 
            return("")
        parsed <- parse_flexible_date(value)
        if (is.na(parsed[1])) 
            stop("Enter a valid date, for example 2026-09-24.")
        return(format(parsed[1], "%Y-%m-%d"))
    }
    if (is_numeric_column(column)) {
        if (!nzchar(value)) 
            return("")
        numeric_value <- suppressWarnings(as.numeric(gsub(",", "", value, fixed = TRUE)))
        if (is.na(numeric_value)) 
            stop(column, " must be numeric.")
        return(value)
    }
    value
}

format_display_dates <- function(df) {
  if (is.null(df) || !is.data.frame(df) || !ncol(df)) return(df)
  date_cols <- names(df)[grepl("date|expiration|expiry", names(df), ignore.case = TRUE)]
  for (nm in date_cols) {
    original <- as.character(df[[nm]])
    parsed <- parse_flexible_date(original)
    formatted <- original
    valid <- !is.na(parsed)
    formatted[valid] <- format(parsed[valid], "%Y-%m-%d")
    formatted[is.na(original) | !nzchar(trimws(original))] <- ""
    df[[nm]] <- formatted
  }
  df
}

empty_state <- function(title = "No records", message = "No matching records are available.", icon = "\u25CC", action = NULL) {
  div(class = "empty-state", span(class = "empty-state-icon", `aria-hidden` = "true", icon), h4(title), p(message), action)
}

# v1.9.0 gentle guidance: one slim line (soft blue left rule), never a banner. tone = "tip" | "warm" | "note".
ui_gentle_hint <- function(text, icon = "\u2726", tone = "tip", ...) {
  div(class = paste("gentle-hint", paste0("is-", tone)), role = "note", span(class = "gentle-hint-i", `aria-hidden` = "true", icon), span(class = "gentle-hint-t", text), ...)
}

# Friendly empty state with one primary action (used where a list, box or fridge has nothing yet).
ui_empty_card <- function(message, action_id = NULL, action_label = NULL, icon = "\u25CC") {
  div(class = "empty-card", span(class = "empty-state-icon", `aria-hidden` = "true", icon), p(message),
      if (!is.null(action_id)) tags$button(type = "button", id = action_id, class = "btn action-button btn-primary", action_label))
}

# Bottom-right toast that fades by itself after ~2.5 s (never blocks the screen). Handled by www/gulab-polish.js.
gulab_toast <- function(session, text, tone = "ok") {
  tryCatch(session$sendCustomMessage("gulab.toast", list(text = as.character(text), tone = tone)), error = function(e) NULL)
  invisible(NULL)
}

# Lab Pulse (last 7 days): new requests, LN2 vials used, received orders still to stock. Pure; returns list(new, ln2, stock).
dash_lab_pulse_counts <- function(requests, ledger, today = Sys.Date(), days = 7L) {
  within <- function(x) { d <- suppressWarnings(as.Date(substr(as.character(x), 1, 10))); !is.na(d) & d >= today - days & d <= today }
  new_n <- if (is.data.frame(requests) && nrow(requests) && "Request Date" %in% names(requests)) sum(within(requests[["Request Date"]])) else 0L
  ln2_n <- if (is.data.frame(ledger) && nrow(ledger) && all(c("Usage Date", "Position") %in% names(ledger)))
    sum(within(ledger[["Usage Date"]]) & nzchar(trimws(as.character(ledger[["Position"]])))) else 0L
  stock_n <- if (is.data.frame(requests) && nrow(requests)) nrow(requisition_stock_pending(requests)) else 0L
  list(new = as.integer(new_n), ln2 = as.integer(ln2_n), stock = as.integer(stock_n))
}

# Segmented budget bar: Spent (blue) + Committed (amber) on a light track. Inputs are plain numbers.
dash_budget_segments <- function(limit, spent, committed) {
  lim <- suppressWarnings(as.numeric(limit)); sp <- suppressWarnings(as.numeric(spent)); co <- suppressWarnings(as.numeric(committed))
  sp[is.na(sp)] <- 0; co[is.na(co)] <- 0
  if (!is.finite(lim) || lim <= 0) return(list(spent = 0, committed = 0, remaining_pct = NA_real_))
  s <- min(100, 100 * sp / lim); c2 <- min(100 - s, 100 * co / lim)
  list(spent = s, committed = c2, remaining_pct = max(0, 100 - s - c2))
}

record_detail_ui <- function(df, title = "Record details", link_columns = character(), link_renderer = NULL) {
  if (is.null(df) || nrow(df) == 0) return(empty_state("Select a record", "Choose one row from the list to view its details."))
  values <- format_display_dates(strip_internal_columns(df[1, , drop = FALSE]))
  fields <- lapply(names(values), function(nm) {
    val <- values[[nm]][1]
    if (is.na(val) || identical(val, "")) val <- "—"
    content <- if (nm %in% link_columns && is.function(link_renderer))
      HTML(link_renderer(as.character(val))) else as.character(val)
    div(class = "detail-field", div(class = "detail-label", nm), div(class = "detail-value", content))
  })
  div(class = "detail-card", h3(title), div(class = "detail-grid", fields))
}

control_list_values <- function(store, column_name) {
  control <- get_sheet(store, "ControlTable")
  if (!ncol(control)) return(character())
  matches <- names(control)[tolower(names(control)) == tolower(column_name)]
  if (!length(matches)) return(character())
  col <- matches[[1]]
  values <- unique(trimws(as.character(control[[col]])))
  values[nzchar(values) & !is.na(values)]
}

location_choice_values <- function(store) {
  locations <- get_sheet(store, "Locations")
  code_col <- find_col(locations, c("^Location Code$", "^Storage Location Code$", "^COH Location Code$"))
  if (is.null(code_col)) return(character())
  values <- unique(trimws(as.character(locations[[code_col]])))
  values[nzchar(values) & !is.na(values)]
}

# Location Code is a user-defined identifier, not a controlled vocabulary.
# Keep validation deliberately simple so existing lab conventions such as
# R1160-BENCH01-SH02, FREEZER.01\\BOX-A and ROOM-1.2 remain usable.
location_code_pattern <- "^[A-Za-z0-9._\\\\-]+$"

is_valid_location_code <- function(value) {
  value <- trimws(as.character(value %||% ""))
  if (length(value) != 1L || is.na(value) || !nzchar(value)) return(FALSE)
  grepl(location_code_pattern, value, perl = TRUE)
}

user_choice_values <- function(store) {
  unique(inventory_user_directory(get_sheet(store,"User_Access"))$name)
}
# Inventory Unit uses Settings > Controlled Vocabularies > UOM, like purchasing.
inventory_restock_mask <- function(df) {
  if(!nrow(df))return(logical())
  mask<-rep(FALSE,nrow(df));stock<-find_col(df,c("^Stock Quantity$","^Packages in Stock$","^Remaining$","^Available Vials$"));minimum<-find_col(df,c("Minimum Stock","Min Stock"))
  has_policy<-"Replenishment Mode"%in%names(df)
  # v1.10.0: with a Replenishment Mode column only Critical items (or old rows with a blank mode and Minimum Stock > 0) can warn;
  # Scheduled items go to the periodic restock list and On-Demand items never warn. Tables without the column keep the old rule.
  mode<-if(has_policy)inv_policy_mode(df) else rep("Critical",nrow(df));critical<-mode=="Critical"
  if(!is.null(stock)) {
    qty<-parse_number(df[[stock]]);mask<-mask|(!is.na(qty)&qty<=0&critical)
    if(!is.null(minimum)){limit<-parse_number(df[[minimum]]);mask<-mask|(!is.na(qty)&!is.na(limit)&qty<=limit&critical&(!has_policy|limit>0))}
  }
  status<-find_col(df,c("^Status$","^Item Status$"))
  if(!is.null(status)){text<-tolower(trimws(as.character(df[[status]])));mask<-mask|(grepl("out[ -]of[ -]stock|low[ -]stock|needs? purchase|to order",text)&mode!="On-Demand")}
  mask[is.na(mask)]<-FALSE;mask
}
dashboard_inventory_records <- function(sheets,definitions) {
  rows<-lapply(names(definitions),function(key){def<-definitions[[key]];df<-sheets[[def$sheet]];if(is.null(df))return(NULL);if(!is.null(def$row_filter)&&nrow(df))df<-def$row_filter(df);if(!nrow(df))return(NULL)
    value<-function(pattern){column<-find_col(df,pattern);if(is.null(column))rep("",nrow(df))else as.character(df[[column]])}
    data.frame(Category=def$title,`Item ID`=value(c("^Item ID$")),Item=record_label(df),Quantity=value(c("^Stock Quantity$","^Packages in Stock$","^Available Vials$")),Unit=inventory_unit_code(value(c("^Unit$","^UOM$"))),Location=value(c("^Location Code$","^Storage Location$")),`Expiration Date`=value(c("^Expiration Date$")),check.names=FALSE,stringsAsFactors=FALSE)
  });dplyr::bind_rows(rows)
}
dashboard_overdue_requests <- function(requests,date=Sys.Date()) {
  requests<-ensure_requisition_columns(requests);ledger<-requisition_cost_ledger(requests);expected<-funding_parse_dates(requests[["Expected Delivery"]])
  keep<-ledger$Pending & !is.na(expected) & expected<date;requests[keep,,drop=FALSE]
}
dashboard_preview_card <- function(label,value,helper,tone,id) {
  div(class=paste("metric-card",paste0("tone-",tone)),
    div(class="dashboard-metric-heading",div(class="metric-label",label),actionButton(id,"Preview",class="dashboard-metric-preview")),
    div(class="metric-value",if(is.character(value))value else format(value,big.mark=",")),div(class="metric-helper",helper))
}

inventory_is_unit_column <- function(column) column %in% c("Unit","UOM","Unit of Measure","Unit of Measure (UOM)")
inventory_unit_code <- function(value) sub("\\s+-\\s+.*$","",trimws(as.character(value)),perl=TRUE)
inventory_unit_form_choices <- function(choices,current="") {
  values<-unique(inventory_unit_code(unname(choices)));values<-values[!is.na(values)&nzchar(values)]
  if(!length(values))values<-c("EA","BX","CA","PC","BO","KT","PK","TB","VI")
  labels<-values;current<-trimws(as.character(current));if(!length(current)||is.na(current))current<-""
  if(nzchar(current)) {
    index<-match(inventory_unit_code(current),values)
    if(!is.na(index))values[index]<-current else {values<-c(values,current);labels<-c(labels,paste0(current," (existing)"))}
  }
  stats::setNames(c("",values),c("Not specified",labels))
}
inventory_unit_normalize <- function(store,value,old_value="") {
  value<-trimws(as.character(value));old_value<-trimws(as.character(old_value))
  if(!length(value)||is.na(value)||!nzchar(value))return("")
  if(identical(value,old_value))return(value)
  choices<-inventory_unit_form_choices(control_list_values(store,"UOM"))
  code<-inventory_unit_code(value)
  if(!code %in% unname(choices))stop("Choose a Unit from Settings > Controlled Vocabularies > UOM. Add a missing unit there first.")
  code
}
inventory_unit_callback <- function(source,display,store,ns) {
  if(!policy_allows(store, "inventory.edit"))return(htmlwidgets::JS(""))
  unit<-inventory_unit_column(display);id_col<-find_col(display,c("^Item ID$"))
  if(is.null(unit)||is.null(id_col))return(htmlwidgets::JS(""))
  index<-match(unit,names(display))-1L;id_index<-match(id_col,names(display))-1L
  values<-inventory_unit_form_choices(control_list_values(store,"UOM"))
  choices<-lapply(seq_along(values),function(i)list(value=unname(values[i]),label=names(values)[i]))
  originals<-stats::setNames(as.list(as.character(source[[unit]])),as.character(source[[id_col]]))
  htmlwidgets::JS(paste0("var unitColumn=",index,",unitIdColumn=",id_index,",unitOptions=",jsonlite::toJSON(choices,auto_unbox=TRUE),",unitOriginals=",jsonlite::toJSON(originals,auto_unbox=TRUE,na="null"),";",
    "table.off('.inventoryUnit');table.on('dblclick.inventoryUnit','tbody td',function(e){var cell=table.cell(this),ix=cell.index();if(!ix||ix.column!==unitColumn)return;e.stopImmediatePropagation();e.stopPropagation();var td=$(this);if(td.find('select').length)return;var r=table.row(ix.row).data(),id=String(r[unitIdColumn]),old=unitOriginals[id]||'',oldHtml=td.html(),s=$('<select class=\"inventory-unit-picker\" aria-label=\"Choose Unit\"></select>'),found=false;unitOptions.forEach(function(o){var v=o.value;if(old&&old.replace(/\\s+-\\s+.*$/,'')===v)v=old;s.append($('<option>').val(v).text(o.label));if(v===old)found=true;});if(!found)s.append($('<option>').val(old).text(old+' (existing)'));td.empty().append(s);s.val(old);var done=false;function cancel(){if(!done){done=true;td.html(oldHtml);}}s.on('mousedown click dblclick',function(x){x.stopPropagation();});s.on('keydown',function(x){if(x.key==='Escape')cancel();});s.on('blur',cancel);s.on('change',function(){var v=s.val();done=true;td.html(oldHtml);if(v!==old)Shiny.setInputValue(",jsonlite::toJSON(ns("unit_change"),auto_unbox=TRUE),",{record_id:id,column:",jsonlite::toJSON(unit,auto_unbox=TRUE),",old:old,value:v,nonce:Date.now()},{priority:'event'});});s.trigger('focus');try{if(s[0].showPicker)s[0].showPicker();}catch(ignore){} });"))
}

saved_notice <- function(message="Saved.") {
  shiny::showNotification(message,type="message",duration=2,closeButton=FALSE,id="gulab-save-success")
}

role_choice_values <- function(store) {
  roles <- get_sheet(store, "Role_Permissions")
  role_col <- find_col(roles, c("^Role$"))
  if (is.null(role_col)) return(character())
  values <- unique(trimws(as.character(roles[[role_col]])))
  values[nzchar(values) & !is.na(values)]
}

with_blank_choice <- function(values) {
  values <- unique(trimws(as.character(values)))
  values <- values[nzchar(values) & !is.na(values)]
  setNames(c("", values), c("Blank", values))
}

field_choices_for_columns <- function(store, columns, include_location_codes = FALSE) {
  out <- list()
  for (col in columns) {
    choices <- character()
    if (identical(col, "Location Code") && isTRUE(include_location_codes)) choices <- location_choice_values(store)
    else if (identical(col, "Role")) choices <- role_choice_values(store)
    else if (identical(col, "Status")) choices <- control_list_values(store, "Item Status")
    else if (grepl("Vendor|Supplier", col, ignore.case = TRUE)) choices <- c(control_list_values(store, "Preferred Lab Supplier"), control_list_values(store, "Enterprise Supplier/Vendor"))
    else if (inventory_is_unit_column(col)) choices <- inventory_unit_form_choices(control_list_values(store, "UOM"))
    else if (identical(col, "Replenishment Mode")) choices <- inv_policy_modes
    else if (identical(col, "Storage Temp")) choices <- inv_policy_temps
    else if (identical(col, "Physical State")) choices <- control_list_values(store, "Physical State")
    else if (identical(col, "Storage Condition")) choices <- control_list_values(store, "Storage Condition")
    else if (identical(col, "Oligo Type")) choices <- control_list_values(store, "Oligo Type")
    else if (identical(col, "Orientation")) choices <- control_list_values(store, "Orientation")
    else if (identical(col, "Purification")) choices <- control_list_values(store, "Purification")
    else if (identical(col, "Application")) choices <- control_list_values(store, "Antibody Application")
    else if (grepl("Species$", col, ignore.case = TRUE)) choices <- control_list_values(store, "Species")
    else if (identical(col, "Model Type")) choices <- control_list_values(store, "Cell Model Type")
    else if (!is.null(cell_line_field_choices(col))) choices <- cell_line_field_choices(col)
    else if (identical(col, "Frozen By")) choices <- user_choice_values(store)
    else if (identical(col, "Mycoplasma Result")) choices <- control_list_values(store, "Mycoplasma Result")
    else if (identical(col,"PC Type")) choices <- c("Laptop","Desktop")
    else if (identical(col,"PC Status")) choices <- control_list_values(store,"PC Status")
    else if (identical(col,"Operating System")) choices <- control_list_values(store,"Operating System")
    else if (identical(col,"Ownership")) choices <- control_list_values(store,"Equipment Ownership")
    else if (identical(col, "Equipment Category")) choices <- control_list_values(store, "Equipment Category")
    else if (identical(col, "Condition")) choices <- control_list_values(store, "Equipment Condition")
    else if (identical(col, "Sterile (Y/N)")) choices <- control_list_values(store, "Sterile")
    else if (grepl("Needs Attention|SDS Available|Backup Available|Xenograft|Expanded", col, ignore.case = TRUE)) choices <- control_list_values(store, "Yes/No")
    else if (grepl("Ordered By|Maker|Owner|Authorized User|Assigned User|Custodian", col, ignore.case = TRUE)) choices <- user_choice_values(store)
    if (length(choices)) out[[col]] <- with_blank_choice(choices)
  }
  out
}

is_date_column <- function(col) grepl("date|expiration|expiry|updated time|calibration due", col, ignore.case = TRUE)
is_numeric_column <- function(col) {
  if (grepl("^Required Level$", col, ignore.case = TRUE)) return(FALSE)
  grepl("quantity|level|price|amount|length|volume|concentration|tm \\(|gc %|vials", col, ignore.case = TRUE)
}
is_long_text_column <- function(col) grepl("sequence|notes?|reason|description|configuration summary|report|history|link|clinical|modification|sop|protocol", col, ignore.case = TRUE)

row_form_ui <- function(ns, df_template, values = NULL, locked_columns = character(), select_choices = list(), required_columns = character(), locked_last = FALSE, core_count = NULL) {
  all_columns <- setdiff(names(df_template), ".row_id")
  locked <- intersect(all_columns, locked_columns)
  columns <- setdiff(all_columns, locked)
  if (!length(columns)) return(p("No editable fields found."))
  key_cols <- c("Freeze Passage", "PDX Passage")
  locked_ui <- lapply(locked, function(col) {
      value <- if (!is.null(values) && col %in% names(values)) as.character(values[[col]][1] %||% "") else ""
      if(is.na(value))value<-""
      if (grepl("date|expiration|expiry", col, ignore.case = TRUE) && nzchar(value)) {
        parsed <- parse_flexible_date(value)
        if (!is.na(parsed[1])) value <- format(parsed[1], "%Y-%m-%d")
      }
      div(
        class = if (locked_last) "locked-form-field locked-form-last" else "locked-form-field",
        div(class = "locked-form-label", col),
        div(class = "locked-form-value", if (nzchar(value)) value else "Generated automatically when saved")
      )
    })
  controls <- lapply(seq_along(columns), function(i) {
      col <- columns[i]
      label <- if (col %in% required_columns) tagList(tags$span(class = "required-mark", "*"), " ", col) else col
      value <- if (!is.null(values) && col %in% names(values)) as.character(values[[col]][1] %||% "") else ""
      if(is.na(value))value<-""
      if (grepl("date|expiration|expiry", col, ignore.case = TRUE) && nzchar(value)) {
        parsed <- parse_flexible_date(value)
        if (!is.na(parsed[1])) value <- format(parsed[1], "%Y-%m-%d")
      }
      choices <- select_choices[[col]]
      if(inventory_is_unit_column(col)) choices <- inventory_unit_form_choices(choices,value)
      if (identical(tolower(col), "location code") && (is.null(choices) || !length(choices))) {
        tagList(
          textInput(
            ns(paste0("field_", i)), label, value = value,
            placeholder = "e.g., R1160-BENCH01-SH02"
          ),
          tags$small(class = "form-help", "Use letters, numbers, period (.), backslash (\\) and hyphen (-) only.")
        )
      } else if (!is.null(choices) && length(choices)) {
        choice_values <- unname(choices)
        if (nzchar(value) && !value %in% choice_values) choices <- c(setNames(value, value), choices)
        selected <- if (nzchar(value)) value else ""
        selectizeInput(
          ns(paste0("field_", i)), label,
          choices = choices, selected = selected,
          options = list(
            create = !identical(tolower(col), "location code") && !inventory_is_unit_column(col) && !col %in% c("PC Type","PC Status","Operating System"),
            placeholder = if (identical(tolower(col), "location code")) "Select a storage location code" else "Select or type"
          )
        )
      } else if (is_date_column(col)) {
        parsed <- if (nzchar(value)) parse_flexible_date(value) else as.Date(NA)
        inventory_date_input(
          ns(paste0("field_", i)), label,
          value = if (!is.na(parsed[1])) parsed[1] else NULL,
          format = "yyyy-mm-dd"
        )
      } else if (is_numeric_column(col)) {
        numeric_value <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", value)))
        numericInput(
          ns(paste0("field_", i)), label,
          value = if (is.na(numeric_value)) NA else numeric_value,
          step = 0.01
        )
      } else if (is_long_text_column(col)) {
        textAreaInput(ns(paste0("field_", i)), label, value = value, rows = if (grepl("sequence", col, ignore.case = TRUE)) 4 else 3)
      } else {
        textInput(ns(paste0("field_", i)), label, value = value)
      }
    })
  controls <- lapply(seq_along(controls), function(i) {
    col <- columns[i]
    if (col %in% key_cols) div(class = "form-key-field", controls[[i]])
    else if (identical(col, "Item Name") && "PDX Passage" %in% columns) div(class = "form-span-2", controls[[i]])
    else controls[[i]]
  })
  if (!is.null(core_count) && length(controls) > core_count + 2L) {   # 80/20: the first few fields stay on screen, the rest fold into "More details (Optional)"
    core <- union(seq_len(core_count), which(columns %in% required_columns))
    more <- setdiff(seq_along(controls), core)
    return(div(class = "record-form-grid", if (!locked_last) locked_ui, controls[core],
      tags$details(class = "more-details form-span-all", tags$summary("More details (Optional)"), div(class = "record-form-grid", controls[more])), if (locked_last) locked_ui))
  }
  div(class = "record-form-grid", if (!locked_last) locked_ui, controls, if (locked_last) locked_ui)
}

collect_row_form <- function(input, df_template, locked_columns = character()) {
  columns <- setdiff(setdiff(names(df_template), ".row_id"), locked_columns)
  vals <- lapply(seq_along(columns), function(i) {
    value <- input[[paste0("field_", i)]] %||% ""
    if (inherits(value, "Date")) return(if (!is.na(value)) format(value, "%Y-%m-%d") else "")
    as.character(value %||% "")
  })
  names(vals) <- columns
  as.data.frame(vals, stringsAsFactors = FALSE, check.names = FALSE)
}

inventory_date_input <- function(inputId,label,value=NULL,...) {
  blank<-is.null(value)||!length(value)||is.na(value[1])||!nzchar(as.character(value[1]))
  widget<-shiny::dateInput(inputId,label,value=if(blank)NULL else value,...)
  # Shiny treats an absent initial date as today. An explicit empty date preserves unknown dates.
  if(blank)for(i in seq_along(widget$children))if(inherits(widget$children[[i]],'shiny.tag')&&identical(widget$children[[i]]$name,'input'))widget$children[[i]]$attribs[['data-initial-date']]<-''
  widget
}
# GuLab UI toolkit 1.8.1 installed

# Task and coverage helpers. These calculate views; they never fill source data.
task_blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x))) | toupper(trimws(as.character(x))) %in% c("NA", "N/A", "UNKNOWN")
task_values <- function(df, patterns) {
  column <- find_col(df, patterns)
  if (is.null(column)) rep("", nrow(df)) else as.character(df[[column]])
}
inventory_expiry_applies <- function(title) grepl("Antibod|Reagent|Kit|Consumable|Cell Line", title, ignore.case = TRUE)
inventory_minimum_applies <- function(title) grepl("Antibod|Reagent|Kit|Consumable|Cell Line", title, ignore.case = TRUE)
inventory_expiry_dates <- function(df) funding_parse_dates(task_values(df, c("^Expiration Date$", "^Expiration$", "^Exp date$")))
inventory_due_mask <- function(df, days = 90L, today = Sys.Date()) {
  columns <- names(df)[grepl("^Expiration Date$|^Expiration$|^Exp date$|^Warranty Expiration|^Next Calibration|^Next Maintenance", names(df), ignore.case = TRUE)]
  result <- rep(FALSE, nrow(df))
  for (column in columns) {
    dates <- funding_parse_dates(df[[column]])
    result <- result | (!is.na(dates) & dates <= today + days)
  }
  result
}
inventory_issue_mask <- function(df, mode = "all", title = "", days = 90L) {
  if (!nrow(df)) return(logical())
  switch(mode,
    attention = attention_mask(df, title),
    restock = inventory_restock_mask(df),
    missing_location = task_blank(task_values(df, c("^Location Code$", "^Storage Location$", "^Location$", "^Freezer$", "^Box$"))),
    expiry = inventory_due_mask(df, days),
    missing_expiry = rep(inventory_expiry_applies(title), nrow(df)) & is.na(inventory_expiry_dates(df)),
    missing_minimum = rep(inventory_minimum_applies(title), nrow(df)) & is.na(parse_number(task_values(df, c("^Minimum Stock Level$", "^Minimum Stock$", "^Min Stock$")))),
    missing_unit = { column <- inventory_unit_column(df); if (is.null(column)) rep(FALSE, nrow(df)) else task_blank(df[[column]]) },
    quantity = { column <- inventory_stock_column(df); if (is.null(column)) rep(FALSE,nrow(df)) else {x <- parse_number(df[[column]]); !is.finite(x) | x < 0} },
    rep(TRUE, nrow(df)))
}
inventory_issue_choices <- c("All records"="all", "Needs action"="attention", "Purchase / stock alerts"="restock",
  "Due / expires within selected days"="expiry", "Missing location"="missing_location", "Missing expiry date (applicable categories)"="missing_expiry",
  "Missing minimum stock (applicable categories)"="missing_minimum", "Missing unit"="missing_unit", "Missing / invalid quantity"="quantity")
inventory_coverage_summary <- function(sheets, definitions) {
  rows <- lapply(definitions, function(definition) {
    df <- sheets[[definition$sheet]]
    if (is.null(df)) df <- data.frame()
    if (!is.null(definition$row_filter) && nrow(df)) df <- definition$row_filter(df)
    n <- nrow(df); applicable_expiry <- inventory_expiry_applies(definition$title); applicable_min <- inventory_minimum_applies(definition$title)
    stock <- inventory_stock_column(df); number <- if (is.null(stock)) numeric() else parse_number(df[[stock]])
    data.frame(Category=definition$title, Records=n, `Needs action`=sum(attention_mask(df, definition$title)),
      `Missing location`=sum(inventory_issue_mask(df,"missing_location",definition$title)),
      `Quantity issues`=sum(inventory_issue_mask(df,"quantity",definition$title)),
      `Missing unit`=sum(inventory_issue_mask(df,"missing_unit",definition$title)),
      `Expiry dates recorded`=if(applicable_expiry)paste0(sum(!is.na(inventory_expiry_dates(df)))," / ",n)else"Not assessed",
      `Minimum levels recorded`=if(applicable_min)paste0(sum(!inventory_issue_mask(df,"missing_minimum",definition$title))," / ",n)else"Not assessed",
      `Quantity all 1`=if(length(number) && all(is.finite(number)) && all(number==1))"Yes - verify tracking unit"else"",
      check.names=FALSE, stringsAsFactors=FALSE)
  })
  dplyr::bind_rows(rows)
}
inventory_task_records <- function(sheets, definitions, mode, days=90L) {
  rows <- lapply(names(definitions), function(key) {
    def <- definitions[[key]]; df <- sheets[[def$sheet]]
    if (is.null(df) || !nrow(df)) return(NULL)
    if (!is.null(def$row_filter)) df <- def$row_filter(df)
    keep <- inventory_issue_mask(df,mode,def$title,days)
    data.frame(Category=rep(def$title,sum(keep)),Item=record_label(df)[keep],
      `Item ID`=task_values(df,c("^Item ID$"))[keep],.key=rep(key,sum(keep)),check.names=FALSE)
  })
  result <- dplyr::bind_rows(rows)
  if (!ncol(result)) result <- data.frame(Category=character(),Item=character(),`Item ID`=character(),.key=character(),check.names=FALSE)
  result
}
inventory_core_columns <- function(df, title) {
  shared <- c("Item ID","Item Name","Equipment Name","Name","Cell line","Target Name","Stock Quantity","Packages in Stock","Remaining","Available Vials","Unit","Latest Inventory Date","UOM","Location Code","Location Detail","Storage Location","Status","Condition")
  if(identical(title,"PC")||"PC Type"%in%names(df))return(intersect(c("Item ID","PC Type","Application Date","Configuration Summary","Asset Tag","Asset Number","Assigned User","Storage Location","PC Status","Item Name"),names(df)))
  if(grepl("quipment",title)||"Equipment Category"%in%names(df))return(intersect(c("Item ID","Asset Tag","Alarm","Item Name","Equipment Category","Manufacturer","Model","Serial Number","Location Code","Location Detail","Condition","Ownership","Custodian","Next Maintenance"),names(df)))
  specific <- if(grepl("Primer",title))c("Sequence","Vendor / Supplier","Catalog Number") else if(grepl("Antibod",title))c("Target","Target Name","Clone","Conjugate","Catalog Number","Vendor / Supplier") else if(grepl("Plasmid",title))c("Gene","Vector","Catalog Number") else if(grepl("Cell|PDX",title))c("Freeze Passage","PDX Passage","Freeze Date","Species","Patient Code","Clinical Stage","Reported Subtype or Cell Type","Reported Fusion","Mouse Strain","In Vitro Culture / OP9 Requirement","Mycoplasma Result (P/N)","Source","Passage","Mycoplasma") else if(grepl("Equipment",title))c("Manufacturer","Model","Serial Number","BIS #","Asset Number","Custodian","Next Calibration","Next Maintenance","Import Review") else c("Expiration Date","Minimum Stock Level","Catalog Number","Vendor / Supplier")
  intersect(c(shared,specific),names(df))
}
inventory_visibility_rules <- function(columns, selected) {
  mandatory <- intersect(c("Item ID","Item Name","Equipment Name","Name","Cell line","Target Name"),columns)
  visible <- union(mandatory,selected)
  lapply(seq_along(columns),function(i)list(targets=i-1L,visible=columns[i]%in%visible))
}
task_followup_mask <- function(df, days=14L, today=Sys.Date()) {
  ledger <- requisition_cost_ledger(df)
  expected <- funding_parse_dates(task_values(df,c("^Expected Delivery$")))
  ordered <- funding_parse_dates(task_values(df,c("^Order Date$")))
  status <- task_values(df,c("^Status$"))
  outstanding <- !ledger$Cancelled & !ledger$Fulfilled & !status %in% c("Requested","Needs Info","Open")
  outstanding & ((!is.na(expected) & expected < today) | (!is.na(ordered) & ordered <= today-days))
}
task_request_queue <- function(df, queue, actor="", days=14L) {
  ledger <- requisition_cost_ledger(df); status <- task_values(df,c("^Status$"))
  mine <- normalize_login_name(task_values(df,c("^Requester$")))==actor | normalize_login_name(task_values(df,c("^Created By$")))==actor
  switch(queue,
    `Unfulfilled requisitions`=!ledger$Cancelled & !ledger$Fulfilled,
    `My unfulfilled requisitions`=mine & !ledger$Cancelled & !ledger$Fulfilled,
    `Delivery follow-up`=task_followup_mask(df,days),
    `Missing expected delivery`=!ledger$Cancelled & !ledger$Fulfilled & is.na(funding_parse_dates(task_values(df,c("^Expected Delivery$")))),
    NULL)
}
task_status_group <- function(value) {
  x <- tolower(trimws(as.character(value))); x[is.na(x)] <- ""
  result <- rep("pending",length(x))
  result[x %in% c("approved","po(s) created","po(s) dispatched","partially dispatched","partially received","in progress","in use")] <- "progress"
  result[x %in% c("received","po(s) completed","completed","available","in stock","active","good")] <- "complete"
  result[grepl("cancel|expired|broken|fail|positive|out of stock|frozen|closed|paused",x)] <- "exception"
  result[x=="merged"] <- "unknown"
  result[!nzchar(x)] <- "unknown"
  result
}
task_status_callback <- function(display) {
  column <- match("Status",names(display));if(is.na(column))column<-match("Condition",names(display))
  if(is.na(column))return("")
  paste0("function taskBadges(){table.rows({page:'current'}).every(function(){var d=this.data(),cell=table.cell(this.index(),",column-1L,").node(),v=String(d[",column-1L,"]||''),x=v.toLowerCase(),g='pending';if(['approved','po(s) dispatched','partially dispatched','partially received','in progress','in use'].indexOf(x)>=0)g='progress';if(['received','po(s) completed','completed','available','in stock','active','good'].indexOf(x)>=0)g='complete';if(x==='merged')g='unknown';if(x==='requested')g='request';if(/cancel|expired|broken|fail|positive|out of stock|frozen|closed|paused/.test(x))g='exception';if(!v)g='unknown';var el=$(cell).find('select');if(el.length){el.attr('data-tone',g).attr('data-value',v);}else{$(cell).empty().append($('<span class=\"task-status\"></span>').attr('data-tone',g).attr('data-value',v).text($('<div>').html(v).text()||'Not recorded'));}});}table.off('draw.taskBadge').on('draw.taskBadge',taskBadges);taskBadges();")
}
task_action_card <- function(id,title,count,detail,tone="blue") {
  actionButton(id,label=tagList(span(class="task-action-title",title),strong(format(count,big.mark=",")),span(class="task-action-detail",detail),span(class="task-action-link","Open list →")),class=paste("task-action-card",tone))
}
task_delivery_summary <- function(df) {
  ledger <- requisition_cost_ledger(df); ordered<-funding_parse_dates(task_values(df,c("^Order Date$")));received<-funding_parse_dates(task_values(df,c("^Received Date$")))
  days<-as.integer(received-ordered);keep<-ledger$Fulfilled & !is.na(days) & days>=0
  vendor<-task_values(df,c("^Supplier / Vendor$"));vendor[task_blank(vendor)]<-"Not recorded"
  empty<-data.frame(Supplier=character(),`Measured deliveries`=integer(),`Median days`=numeric(),`Average days`=numeric(),check.names=FALSE)
  if(!any(keep))return(empty)
  dplyr::bind_rows(lapply(split(days[keep],vendor[keep]),function(x)data.frame(`Measured deliveries`=length(x),`Median days`=median(x),`Average days`=round(mean(x),1),check.names=FALSE)),.id="Supplier")
}
# Aggregate unique stored values once, and match exact/ancestor codes with the
# same delimiter rules as location drill-downs. Count rows, not physical slots.
task_location_counts <- function(sheets,definitions,codes) {
  values <- unlist(lapply(definitions,function(def){df<-sheets[[def$sheet]];if(is.null(df)||!nrow(df))return(character());if(!is.null(def$row_filter))df<-def$row_filter(df);task_values(df,c("^Location Code$","^Storage Location$","^Location$","^Freezer$","^Box$"))}),use.names=FALSE)
  values<-tolower(trimws(values));values<-values[!task_blank(values)];counts<-table(values)
  keys<-tolower(trimws(as.character(codes)));out<-integer(length(keys));names(out)<-seq_along(keys)
  for(value in names(counts)) {
    cuts<-gregexpr("[-_ /]",value,perl=TRUE)[[1]];prefixes<-unique(c(value,if(cuts[1]>0)substring(value,1L,cuts-1L)else character()))
    hit<-which(keys%in%prefixes & !task_blank(keys));out[hit]<-out[hit]+as.integer(counts[[value]])
  }
  unname(out)
}
requisition_copy_seed <- function(row,store) {
  keep<-c("Item Description","Request Category","Item Type","Request Type","Purchase Channel","Quantity","Unit of Measure (UOM)","Physical State","Package / Specification","Supplier / Vendor","Supplier","Supplier Location","UNSPSC Category","Supplier Item #","Item Link","Total Price","Price Per UOM","Project","Manufacturer","Manufacturer Item #","Item Master ID")
  seed<-as.data.frame(as.list(setNames(rep("",ncol(row)),names(row))),check.names=FALSE,stringsAsFactors=FALSE)
  common<-intersect(keep,names(row));seed[common]<-row[common]
  seed$Requester<-requisition_actor(store);seed[["Requisition Originator"]]<-requisition_actor(store)
  seed[["Request Date"]]<-as.character(Sys.Date());seed$Priority<-"Medium";seed[["Ship To"]]<-"@@ship_to@@"
  for(pair in list(c("Request Type","Standard"),c("Item Type","Goods"),c("Purchase Channel","Buyer to determine"),c("Quantity","1"),c("Unit of Measure (UOM)","EA")))if(!nzchar(requisition_value(seed,pair[1])))seed[[pair[1]]]<-pair[2]
  # Copying a historical closed project must not silently create a new charge.
  projects<-funding_get_projects(store)
  index<-which(projects[["Project ID"]]==requisition_value(seed,"Project"))
  if(length(index)!=1L || funding_effective_status(projects[index,,drop=FALSE],Sys.Date())!="Active")seed$Project<-""
  seed
}
# GuLab task views 1.9.0 installed

# ---- v1.3.0: global (all-category) search helpers --------------------------
inventory_detail_text <- function(df) {
  out <- rep("", nrow(df))
  for (cn in c("Location Detail", "Box Number", "Rack Location")) {
    if (!cn %in% names(df)) next
    v <- trimws(as.character(df[[cn]])); v[is.na(v)] <- ""
    v[tolower(v) %in% c("don't use", "na", "n/a")] <- ""
    fill <- !nzchar(out) & nzchar(v); out[fill] <- v[fill]
  }
  out
}

inventory_all_records <- function(sheets, definitions, query = "", mode = "all", days = 90L) {
  empty <- data.frame(Category = character(), `Item ID` = character(), Item = character(), Available = character(),
    `Location Code` = character(), `Location Detail` = character(), Identifier = character(),
    Location = character(), `Key Specs` = character(), `Last Updated` = character(), .can_take = logical(),
    .asset_key = character(), .item_id = character(), .on_order_html = character(), check.names = FALSE, stringsAsFactors = FALSE)
  req <- sheets[["Requisitions"]]
  rows <- lapply(names(definitions), function(key) {
    def <- definitions[[key]]; df <- sheets[[def$sheet]]
    if (is.null(df) || !is.data.frame(df) || !nrow(df)) return(NULL)
    if (!is.null(def$row_filter)) df <- def$row_filter(df)
    if (!nrow(df)) return(NULL)
    keep <- if (nzchar(trimws(query %||% ""))) inventory_search_mask(df, query) else rep(TRUE, nrow(df))
    if (!identical(mode, "all")) keep <- keep & inventory_issue_mask(df, mode, def$title, days)
    keep[is.na(keep)] <- FALSE
    if (!any(keep)) return(NULL)
    df <- df[keep, , drop = FALSE]
    loc_col <- inventory_primary_location_column(df)
    id_col <- find_col(df, c("^Item ID$", "^Equipment ID$"))
    ids <- if (!is.null(id_col)) trimws(as.character(df[[id_col]])) else rep("", nrow(df))
    data.frame(Category = def$title, `Item ID` = ids,
      Item = tryCatch(record_label(df), error = function(e) paste("Record", seq_len(nrow(df)))),
      Available = inventory_availability_text(df),
      `Location Code` = if (is.null(loc_col)) "" else as.character(df[[loc_col]]),
      `Location Detail` = inventory_detail_text(df), Identifier = inventory_identifier_text(df),
      Location = p4_location_text(if (is.null(loc_col)) rep("", nrow(df)) else df[[loc_col]], inventory_detail_text(df)),
      `Key Specs` = p4_key_specs(df, key), `Last Updated` = p4_last_updated(df), .can_take = p4_can_take(df, def$sheet),
      .asset_key = key, .item_id = ids, .on_order_html = { oo <- tryCatch(inv_on_order_info(req, df, def$sheet), error = function(e) NULL); if (is.null(oo)) rep("", nrow(df)) else inv_on_order_pill(oo$qty, oo$eta, oo$detail) },
      check.names = FALSE, stringsAsFactors = FALSE)
  })
  out <- dplyr::bind_rows(rows)
  if (!nrow(out)) return(empty)
  out[["Location Code"]][is.na(out[["Location Code"]])] <- ""
  out[order(out$Category, out$Item), , drop = FALSE]
}

# Locations that hold at least one item matching the query (global By Location search).
# Returns a named integer vector: location code -> number of matching items.
locations_item_matches <- function(sheets, definitions, query, codes) {
  counts <- setNames(integer(length(codes)), codes)
  if (!nzchar(trimws(query %||% "")) || !length(codes)) return(counts)
  for (key in names(definitions)) {
    def <- definitions[[key]]; df <- sheets[[def$sheet]]
    if (is.null(df) || !is.data.frame(df) || !nrow(df)) next
    if (!is.null(def$row_filter)) df <- def$row_filter(df)
    loc_col <- inventory_primary_location_column(df)
    if (is.null(loc_col) || !nrow(df)) next
    hit <- inventory_search_mask(df, query); hit[is.na(hit)] <- FALSE
    if (!any(hit)) next
    vals <- as.character(df[[loc_col]][hit])
    for (cd in codes) { n <- sum(inventory_location_code_matches(vals, cd)); if (n) counts[[cd]] <- counts[[cd]] + n }
  }
  counts
}

inventory_category_labels <- function(df, sheet, definitions) {
  label <- rep("", nrow(df)); df$.k <- seq_len(nrow(df))
  for (d in definitions[vapply(definitions, function(d) identical(d$sheet, sheet), logical(1))]) {
    idx <- if (is.null(d$row_filter)) rep(TRUE, nrow(df)) else df$.k %in% d$row_filter(df)$.k
    label[idx & !nzchar(label)] <- d$title
  }
  label
}
inventory_fill_category <- function(df, sheet, definitions) {
  if (!is.data.frame(df) || !nrow(df) || !"Category" %in% names(df)) return(df)
  cur <- trimws(as.character(df[["Category"]])); cur[is.na(cur)] <- ""
  if (all(nzchar(cur))) return(df)
  lab <- inventory_category_labels(df, sheet, definitions); fill <- !nzchar(cur) & nzchar(lab)
  df[["Category"]][fill] <- lab[fill]; df
}

# One-time migration: every inventory sheet gets a Category column (after Item ID).
inventory_category_initialize_data <- function(data_root, backup_root, definitions) {
  lock <- file.path(data_root, "system", "Category_Column.lock")
  dir.create(dirname(lock), recursive = TRUE, showWarnings = FALSE)
  if (!dir.create(lock, showWarnings = FALSE)) return(invisible(FALSE))
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  stamp <- paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", sample.int(999999, 1))
  files <- unique(vapply(definitions, function(d) d$sheet, character(1)))
  for (sheet in files) {
    path <- if (exists("DATA_FILES") && !is.null(DATA_FILES[[sheet]])) file.path(data_root, DATA_FILES[[sheet]]) else file.path(data_root, "inventory", paste0(sheet, ".xlsx"))
    if (!file.exists(path)) next
    df <- tryCatch(read_first_sheet(path), error = function(e) NULL)
    if (is.null(df) || !is.data.frame(df)) next
    df <- strip_internal_columns(df)
    changed <- FALSE
    label <- inventory_category_labels(df, sheet, definitions)
    cur <- if ("Category" %in% names(df)) trimws(as.character(df[["Category"]])) else rep("", nrow(df)); cur[is.na(cur)] <- ""
    if (!"Category" %in% names(df) || any(!nzchar(cur) & nzchar(label))) {
      if ("Category" %in% names(df)) { fill <- !nzchar(cur) & nzchar(label); df[["Category"]][fill] <- label[fill] }
      else { pos <- match("Item ID", names(df)); pos <- if (is.na(pos)) 0L else pos
        df <- cbind(df[seq_len(pos)], Category = label, df[setdiff(seq_len(ncol(df)), seq_len(pos))], stringsAsFactors = FALSE) }
      changed <- TRUE
    }
    if ("Location Code" %in% names(df) && !"Location Detail" %in% names(df)) {
      pos <- match("Location Code", names(df))
      df <- cbind(df[seq_len(pos)], `Location Detail` = rep(NA_character_, nrow(df)), df[setdiff(seq_len(ncol(df)), seq_len(pos))], stringsAsFactors = FALSE)
      changed <- TRUE
    }
    if (!changed) next
    dir.create(file.path(backup_root, "category_column", stamp), recursive = TRUE, showWarnings = FALSE)
    file.copy(path, file.path(backup_root, "category_column", stamp, basename(path)), overwrite = TRUE)
    write_module_file(df, path, sheet)
  }
  fdp <- file.path(data_root, "system", "Inventory_Field_Definitions.xlsx")
  if (file.exists(fdp)) tryCatch({
    fd <- strip_internal_columns(read_first_sheet(fdp))
    ld <- which(fd[["Field Name"]] == "Location Detail")
    if (length(ld) && "Used In" %in% names(fd) && !grepl("All inventory", fd[["Used In"]][ld[1]])) { fd[["Used In"]][ld[1]] <- "All inventory categories except Computers"; write_module_file(fd, fdp, "Inventory_Field_Definitions") }
    if (all(c("Field Name", "Definition / Use") %in% names(fd)) && !"Category" %in% fd[["Field Name"]]) {
      nr <- fd[1, , drop = FALSE]; nr[1, ] <- NA_character_
      if ("Order" %in% names(nr)) nr[["Order"]] <- as.character(suppressWarnings(max(as.numeric(fd[["Order"]]), na.rm = TRUE)) + 1)
      nr[["Field Name"]] <- "Category"; nr[["Definition / Use"]] <- "Inventory category of the record (filled automatically); lets All categories search show where an item belongs."
      if ("Example" %in% names(nr)) nr[["Example"]] <- "Antibodies"; if ("Used In" %in% names(nr)) nr[["Used In"]] <- "All inventory categories"
      if ("Data Type" %in% names(nr)) nr[["Data Type"]] <- "Text"; if ("Controlled Vocabulary / Source" %in% names(nr)) nr[["Controlled Vocabulary / Source"]] <- "Automatic"
      write_module_file(rbind(fd, nr), fdp, "Inventory_Field_Definitions")
    }
  }, error = function(e) NULL)
  invisible(TRUE)
}


# v1.8.3: single-line contextual hint shown above each core workspace (NULL for pages without one).
gulab_page_hint <- function(page) {
  txt <- if (identical(page, "dashboard")) list("Dashboard", "what needs attention today. Click a tile to open that list.")
    else if (identical(page, "inventory") || startsWith(page, "asset_")) list("Inventory", "search or pick a category, then click a row to see details, take out or edit.")
    else if (identical(page, "equipment_directory")) list("Equipment", "find an instrument, then click it to see its status, maintenance and calibration dates.")
    else if (identical(page, "requisitions")) list("Requisitions", "click New lab request; the item name or a product link is enough. Track it from Requested to ERP order to Received.")
    else if (page %in% c("ln2_1", "ln2_2")) list("Liquid nitrogen tank", "click a slot to edit it, or drag across slots to fill / copy.")
    else if (identical(page, "settings") || identical(page, "system")) list("Settings", "pick a section on the left; changes save when you press Save.")
    else NULL
  if (is.null(txt)) return(NULL)
  div(class = "page-hint", tags$b(txt[[1]]), " \u2014 ", txt[[2]])
}

# Dashboard table helper JS: full item name on hover; "Waiting" turns into a soft amber pill after 7 days.
dash_waiting_js <- function(display) {
  w <- match("Waiting", names(display)); i <- match("Item Description", names(display))
  paste0("function glDash(){table.rows({page:'current'}).every(function(){var d=this.data();",
    if (!is.na(i)) paste0("var a=$(table.cell(this.index(),", i - 1L, ").node());a.attr('title',$('<div>').html(String(d[", i - 1L, "]||'')).text());") else "",
    if (!is.na(w)) paste0("var c=$(table.cell(this.index(),", w - 1L, ").node()),n=parseInt(String(d[", w - 1L, "]||''),10);c.toggleClass('is-late',!isNaN(n)&&n>7);") else "",
    "});}table.off('draw.glDash').on('draw.glDash',glDash);glDash();")
}
