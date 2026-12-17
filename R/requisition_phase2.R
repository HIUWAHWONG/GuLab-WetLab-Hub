# Requisitions Phase 2 (v1.4.47): read-only original-request snapshot, Split, Needs Info, ERP claim pairing helpers.
# Pure helpers (no Shiny state). The UI wiring lives in module_requisitions.R; stock-in lives in module_stock_link.R.

GULAB_REQUISITIONS_PHASE2 <- "1.0"

# Written once when a request is submitted; never replaced by a later edit, ERP sync or admin change.
requisition_snapshot_columns <- c("Original Item Description", "Original Supplier Item", "Original Quantity", "Original Requester", "Original Request Date")
# Statuses that need a typed reason / question before they can be saved.
requisition_reason_statuses <- c("Canceled", "Denied", "Needs Info")
requisition_reason_message <- function(status) switch(as.character(status),
  `Needs Info` = "Add the question for the requester before returning the request (Needs Info needs a note).",
  Canceled = "Enter the cancel reason before saving. A canceled request needs a reason.",
  "Add a note explaining this status.")
# Fields that Sync with ERP must never write: the requester's own wording, delivery contact, notes and grouping.
requisition_sync_protected <- c(requisition_snapshot_columns, "Ship To", "Status Note", "Merged Group", "Split From ID", "Stocked Flag", "Stock Table", "Stock Item ID",
  "Requester", "Created By", "Record ID", "Notes", "Header Comments")
# Fields an ERP order line may update on a request it is bound to (or that claims it).
requisition_sync_whitelist <- c("Item Description", "Supplier Item #", "Supplier / Vendor", "Quantity", "Unit of Measure (UOM)", "Total Price", "Status",
  "Purchase Order(s)", "PO Date", "PO Status", "PO Supplier ID", "PO Supplier Name", "Expected Delivery", "Lead Time Days", "Fund", "Department", "PC Business Unit",
  "Activity", "Project", "ERP Business Unit", "ERP Requisition ID", "ERP Line", "ERP Requisition Name", "ERP Requisition Date", "ERP Requester", "ERP Budget Status",
  "ERP Requisition Total", "ERP Buyer", "ERP Ship To", "Manufacturer", "Manufacturer Item #", "Requisition Originator")

requisition_blank <- function(x) {x <- as.character(x); x[is.na(x)] <- ""; !nzchar(trimws(x))}

# Old workbooks: requests that are still waiting (Requested / Needs Info) get their snapshot from the current values; handled orders are left alone.
requisition_snapshot_backfill <- function(df) {
  if (!is.data.frame(df) || !nrow(df) || !"Status" %in% names(df)) return(df)
  src <- c("Original Item Description" = "Item Description", "Original Supplier Item" = "Supplier Item #", "Original Quantity" = "Quantity",
           "Original Requester" = "Requester", "Original Request Date" = "Request Date")
  st <- trimws(as.character(df$Status)); st[is.na(st)] <- ""
  hit <- st %in% c("Requested", "Needs Info") & requisition_blank(df[["Original Item Description"]]) & !requisition_blank(df[["Item Description"]])
  if (!any(hit)) return(df)
  for (o in names(src)) {
    v <- as.character(df[[src[[o]]]]); v[is.na(v)] <- ""
    cur <- as.character(df[[o]]); cur[is.na(cur)] <- ""
    cur[hit & !nzchar(trimws(cur))] <- v[hit & !nzchar(trimws(cur))]
    df[[o]] <- cur
  }
  df
}
# Submission: lock the first wording. Only blank snapshot cells are filled, so calling it twice changes nothing.
requisition_snapshot_fill <- function(row) {
  src <- c("Original Item Description" = "Item Description", "Original Supplier Item" = "Supplier Item #", "Original Quantity" = "Quantity",
           "Original Requester" = "Requester", "Original Request Date" = "Request Date")
  for (o in names(src)) if (requisition_blank(row[[o]])) row[[o]] <- requisition_text(row[[src[[o]]]])
  row
}
# Pasting only a product link is enough to submit; the description is then taken from the link.
requisition_item_from_link <- function(link) {
  x <- trimws(requisition_text(link)); if (!nzchar(x)) return("")
  if (!grepl("^https?://", x, ignore.case = TRUE)) return(paste("Product link:", substr(x, 1, 80)))
  host <- sub("^www[.]", "", sub("^https?://([^/?#]+).*$", "\\1", x, ignore.case = TRUE))
  path <- sub("[?#].*$", "", sub("^https?://[^/?#]+", "", x, ignore.case = TRUE))
  segs <- strsplit(path, "/", fixed = TRUE)[[1]]; segs <- segs[nzchar(segs)]
  seg <- paste(utils::tail(segs, 2L), collapse = " ")  # the last two path pieces usually hold the product name and its number
  seg <- trimws(gsub("[-_+]+", " ", tryCatch(utils::URLdecode(seg), error = function(e) seg)))
  if (nzchar(seg)) paste0(substr(seg, 1, 70), " (", host, ")") else paste("Product link:", host)
}

# ---- Split request (one request -> several independent requests) -----------------------------------------
requisition_split_allowed <- function(row) {
  requisition_value(row, "Status") %in% c("Requested", "Needs Info") && !nzchar(requisition_value(row, "ERP Requisition ID"))
}
# parts: data.frame(desc, qty, price). qty may be NA (a different sub-item without a count); price may be NA (shared out by quantity).
requisition_split_parts <- function(parent, parts, by_quantity = TRUE) {
  if (!requisition_split_allowed(parent)) stop("Only a Requested / Needs Info request that is not in ERP yet can be split.")
  if (!is.data.frame(parts) || nrow(parts) < 2L) stop("A split needs at least two parts.")
  parts$desc <- trimws(as.character(parts$desc)); parts$qty <- suppressWarnings(as.numeric(parts$qty)); parts$price <- suppressWarnings(as.numeric(parts$price))
  if (any(!nzchar(parts$desc))) stop("Every part needs an item description.")
  if (any(!is.na(parts$qty) & parts$qty <= 0)) stop("Part quantities must be above zero.")
  pq <- requisition_num(requisition_value(parent, "Quantity")); total <- requisition_amounts(parent)[1L]
  has_total <- nzchar(requisition_value(parent, "Total Price")) || nzchar(requisition_value(parent, "Price Per UOM"))
  if (isTRUE(by_quantity) && is.finite(pq)) {
    if (any(is.na(parts$qty))) stop("Enter a quantity for every part, or untick 'split by quantity'.")
    if (abs(sum(parts$qty) - pq) > 1e-9) stop("Part quantities add up to ", format(sum(parts$qty), trim = TRUE), " but the request is for ", format(pq, trim = TRUE), ".")
  }
  if (any(!is.na(parts$price) & parts$price < 0)) stop("Part prices must be zero or more.")
  if (has_total && is.finite(total)) {
    blank <- is.na(parts$price)
    if (any(blank)) {
      w <- if (all(!is.na(parts$qty)) && sum(parts$qty) > 0) parts$qty else rep(1, nrow(parts))
      rest <- total - sum(parts$price[!blank])
      if (rest < -0.005) stop("The entered part prices exceed the request total.")
      parts$price[blank] <- round(rest * w[blank] / sum(w[blank]), 2)
      # put the rounding remainder on the last shared part so the parts add up to the cent
      last <- tail(which(blank), 1L); parts$price[last] <- round(parts$price[last] + (rest - sum(parts$price[blank])), 2)
    }
    if (abs(sum(parts$price) - total) > 0.011) stop("Part prices add up to ", sum(parts$price), " but the request total is ", total, ". They must match.")
  }
  parts
}
# Returns the new table: the mother request is closed as Canceled ("Split into ...") and the children are appended as new Requested rows.
requisition_split_build <- function(df, record_id, parts, new_ids, actor, by_quantity = TRUE, stamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S")) {
  idx <- which(as.character(df[["Record ID"]]) == record_id)
  if (length(idx) != 1L) stop("Request not found.")
  parent <- df[idx, , drop = FALSE]
  parts <- requisition_split_parts(parent, parts, by_quantity)
  if (length(new_ids) != nrow(parts) || anyDuplicated(c(new_ids, as.character(df[["Record ID"]])))) stop("Split IDs are not unique.")
  has_total <- nzchar(requisition_value(parent, "Total Price")) || nzchar(requisition_value(parent, "Price Per UOM"))
  parent_qty <- requisition_num(requisition_value(parent, "Quantity"))
  next_row <- if (nrow(df)) max(df$.row_id, na.rm = TRUE) + 1L else 1L
  kids <- list()
  for (i in seq_len(nrow(parts))) {
    k <- parent
    for (nm in c("Status Note", "Merged Group", "Stocked Flag", "Stock Table", "Stock Item ID", "Linked Orders", "History Revisions", "Status History", "Order Date",
                 "Received Date", "Quantity Received", "Purchase Order(s)", "Expected Delivery")) if (nm %in% names(k)) k[[nm]] <- ""
    k[["Record ID"]] <- new_ids[i]; k$.row_id <- next_row + i - 1L
    k[["Item Description"]] <- parts$desc[i]
    q <- parts$qty[i]
    if (is.finite(q)) k[["Quantity"]] <- format(q, trim = TRUE, scientific = FALSE)
    if (has_total && is.finite(parts$price[i])) {
      k[["Total Price"]] <- as.character(round(parts$price[i], 2))
      k[["Price Per UOM"]] <- as.character(round(parts$price[i], 2) / if (is.finite(q) && q > 0) q else if (is.finite(parent_qty) && parent_qty > 0) parent_qty else 1)
    }
    k[["Status"]] <- "Requested"; k[["Split From ID"]] <- record_id
    k[["Status History"]] <- paste(stamp, actor, "Requested", paste0("Split from ", record_id, " (part ", i, " of ", nrow(parts), ")"), sep = " | ")
    k[["Status Updated At"]] <- stamp
    # the Original * snapshot is inherited unchanged: it still describes what the requester first wrote
    kids[[i]] <- k
  }
  parent[["Status"]] <- "Canceled"
  parent[["Status Note"]] <- paste0("Split into ", paste(new_ids, collapse = ", "))
  parent <- requisition_add_history(parent, actor, paste0("Split into ", paste(new_ids, collapse = ", ")))
  df[idx, names(parent)] <- parent
  out <- dplyr::bind_rows(df, dplyr::bind_rows(kids))
  list(df = out, children = new_ids, parent = parent)
}

# ---- Claim pairing: a new ERP order line is matched to a request someone made in the Hub ----------------
requisition_claim_candidates <- function(df) {
  if (!is.data.frame(df) || !nrow(df)) return(character())
  st <- trimws(as.character(df$Status)); st[is.na(st)] <- ""
  erp <- trimws(as.character(df[["ERP Requisition ID"]])); erp[is.na(erp)] <- ""
  keep <- st %in% c("Requested", "Needs Info") & !nzchar(erp)
  if (!any(keep)) return(character())
  d <- df[keep, , drop = FALSE]
  q <- trimws(as.character(d[["Quantity"]])); q[is.na(q)] <- ""
  who <- trimws(as.character(d[["Requester"]])); who[is.na(who)] <- ""
  lab <- paste0(d[["Record ID"]], " | ", d[["Item Description"]], if (any(nzchar(q))) paste0(" | qty ", q) else "", " | ", who, " | ", st[keep])
  stats::setNames(as.character(d[["Record ID"]]), lab)
}
requisition_merged_group_id <- function(unit, id) paste0("MG-", if (nzchar(unit)) paste0(unit, "-") else "", id)

# ---- v1.6.0: supplier lead time ------------------------------------------------------------------------------------
# PO Dispatched At / Received At are written once, the first time a request reaches the matching status (any path: Sync with ERP,
# status dropdown, full editor). Existing values are never overwritten. Lead Time (Days) is derived, never stored.
requisition_dispatched_states <- c("PO(s) Dispatched")
requisition_received_states <- c("Received", "PO(s) Completed")
requisition_lifecycle_columns <- c("Supplier ID", "Supplier Name", "PO Dispatched At", "Received At")

requisition_parse_stamp <- function(x) {
  x <- trimws(as.character(x)); x[is.na(x)] <- ""
  out <- as.POSIXct(rep(NA_real_, length(x)), origin = "1970-01-01", tz = "UTC")
  for (fmt in c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%Y-%m-%d", "%m/%d/%Y")) {
    todo <- is.na(out) & nzchar(x)
    if (!any(todo)) break
    out[todo] <- suppressWarnings(as.POSIXct(x[todo], format = fmt, tz = "UTC"))
  }
  out
}

# Lead Time (Days) = as.numeric(difftime(Received At, PO Dispatched At, units = "days")); NA when either stamp is missing.
requisition_lead_time_days <- function(df) {
  if (!is.data.frame(df) || !nrow(df)) return(numeric())
  col <- function(n) if (n %in% names(df)) df[[n]] else rep("", nrow(df))
  d <- requisition_parse_stamp(col("PO Dispatched At")); r <- requisition_parse_stamp(col("Received At"))
  round(as.numeric(difftime(r, d, units = "days")), 1)
}

# Old workbooks: fill the four columns from what already exists (blank cells only; idempotent).
requisition_lifecycle_backfill <- function(df) {
  if (!is.data.frame(df) || !nrow(df)) return(df)
  col <- function(n) { v <- if (n %in% names(df)) as.character(df[[n]]) else rep("", nrow(df)); v[is.na(v)] <- ""; trimws(v) }
  for (nm in requisition_lifecycle_columns) if (!nm %in% names(df)) df[[nm]] <- rep("", nrow(df))
  st <- col("Status")
  fill <- function(target, from, rows) { cur <- col(target); src <- col(from); h <- rows & !nzchar(cur) & nzchar(src); df[[target]][h] <<- src[h] }
  fill("Supplier ID", "PO Supplier ID", rep(TRUE, nrow(df))); fill("Supplier Name", "PO Supplier Name", rep(TRUE, nrow(df)))
  reached <- st %in% c(requisition_dispatched_states, "Partially Dispatched", "Partially Received", "PO(s) Partially Completed", requisition_received_states)
  fill("PO Dispatched At", "PO Date", reached); fill("PO Dispatched At", "Order Date", reached)
  done <- st %in% requisition_received_states
  fill("Received At", "Received Date", done)
  su <- col("Status Updated At"); cur <- col("Received At"); h <- done & !nzchar(cur) & nzchar(su); df[["Received At"]][h] <- su[h]
  df
}

# Compare with the stored sheet and stamp first-time transitions. `old` and `new` are Requisitions data frames keyed by Record ID.
requisition_stamp_lifecycle <- function(new, old = NULL, now = Sys.time()) {
  if (!is.data.frame(new) || !nrow(new) || !"Status" %in% names(new)) return(new)
  for (nm in c("PO Dispatched At", "Received At")) if (!nm %in% names(new)) new[[nm]] <- rep("", nrow(new))
  stamp <- format(now, "%Y-%m-%d %H:%M:%S")
  st <- trimws(as.character(new$Status)); st[is.na(st)] <- ""
  ids <- as.character(new[["Record ID"]])
  prev <- rep("", nrow(new))
  if (is.data.frame(old) && nrow(old) && all(c("Record ID", "Status") %in% names(old))) {
    m <- match(ids, as.character(old[["Record ID"]])); prev <- ifelse(is.na(m), "", trimws(as.character(old$Status[m]))); prev[is.na(prev)] <- ""
  }
  blank <- function(nm) { v <- as.character(new[[nm]]); is.na(v) | !nzchar(trimws(v)) }
  # v1.6.3: a scraped PO Date is the real dispatch date and wins over the "now" fallback (first time the status became Dispatched).
  pod <- if ("PO Date" %in% names(new)) requisition_parse_stamp(new[["PO Date"]]) else as.POSIXct(rep(NA_real_, nrow(new)), origin = "1970-01-01", tz = "UTC")
  pod_txt <- format(pod, "%Y-%m-%d")
  hit <- st %in% requisition_dispatched_states & st != prev & blank("PO Dispatched At"); new[["PO Dispatched At"]][hit] <- ifelse(is.na(pod[hit]), stamp, pod_txt[hit])
  # An existing stamp is replaced only when it carries a time of day (written by the "now" fallback; a PO Date stamp is date-only, so this is idempotent
  # and a hand-entered date is kept) and its date differs from the PO Date.
  cur <- trimws(as.character(new[["PO Dispatched At"]])); cur[is.na(cur)] <- ""
  fallback <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}[ T][0-9]{2}:[0-9]{2}", cur)
  fix <- st %in% c(requisition_dispatched_states, "Partially Dispatched", "Partially Received", "PO(s) Partially Completed", requisition_received_states) & !is.na(pod) & fallback & substr(cur, 1L, 10L) != pod_txt
  new[["PO Dispatched At"]][fix] <- pod_txt[fix]
  hit <- st %in% requisition_received_states & st != prev & blank("Received At"); new[["Received At"]][hit] <- stamp
  new
}

# Reports > Supplier Lead Time. Detail = one row per completed order with both stamps; summary = grouped by supplier.
supplier_lead_time_detail <- function(df, range = "All time", query = "", today = Sys.Date()) {
  empty <- data.frame(`PO Number` = character(), `Supplier ID` = character(), `Supplier Name` = character(), `Item Description` = character(), `PO Dispatched At` = character(), `Received At` = character(), `Lead Time (Days)` = numeric(), check.names = FALSE, stringsAsFactors = FALSE)
  if (!is.data.frame(df) || !nrow(df)) return(empty)
  df <- requisition_lifecycle_backfill(df)
  col <- function(n) { v <- if (n %in% names(df)) as.character(df[[n]]) else rep("", nrow(df)); v[is.na(v)] <- ""; trimws(v) }
  lead <- requisition_lead_time_days(df); recv <- requisition_parse_stamp(col("Received At"))
  keep <- col("Status") %in% requisition_received_states & is.finite(lead) & lead >= 0
  days <- switch(as.character(range), "Last 30 days" = 30, "Last 90 days" = 90, Inf)
  if (is.finite(days)) keep <- keep & !is.na(recv) & as.Date(recv) >= (today - days)
  out <- data.frame(`PO Number` = col("Purchase Order(s)"), `Supplier ID` = col("Supplier ID"), `Supplier Name` = col("Supplier Name"), `Item Description` = col("Item Description"),
    `PO Dispatched At` = col("PO Dispatched At"), `Received At` = col("Received At"), `Lead Time (Days)` = lead, check.names = FALSE, stringsAsFactors = FALSE)[keep, , drop = FALSE]
  q <- tolower(trimws(as.character(query %||% "")))
  if (nzchar(q) && nrow(out)) out <- out[grepl(q, tolower(paste(out[["Supplier Name"]], out[["Supplier ID"]], out[["PO Number"]], out[["Item Description"]])), fixed = TRUE), , drop = FALSE]
  out <- out[order(out[["Received At"]], decreasing = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}

supplier_lead_time_summary <- function(detail) {
  cols <- c("Supplier Name", "Supplier ID", "Orders", "Avg Days", "Median Days", "Min Days", "Max Days", "Last Received")
  if (!is.data.frame(detail) || !nrow(detail)) return(stats::setNames(data.frame(character(), character(), integer(), numeric(), numeric(), numeric(), numeric(), character(), stringsAsFactors = FALSE), cols))
  key <- paste(ifelse(nzchar(detail[["Supplier Name"]]), detail[["Supplier Name"]], "(Unknown supplier)"), detail[["Supplier ID"]], sep = "\r")
  rows <- lapply(split(seq_len(nrow(detail)), key), function(ix) {
    l <- detail[["Lead Time (Days)"]][ix]; nm <- detail[["Supplier Name"]][ix[1]]
    data.frame(`Supplier Name` = if (nzchar(nm)) nm else "(Unknown supplier)", `Supplier ID` = detail[["Supplier ID"]][ix[1]], Orders = length(ix), `Avg Days` = round(mean(l), 1), `Median Days` = round(stats::median(l), 1),
      `Min Days` = round(min(l), 1), `Max Days` = round(max(l), 1), `Last Received` = as.character(max(as.Date(requisition_parse_stamp(detail[["Received At"]][ix])))), check.names = FALSE, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows); out <- out[order(-out$Orders, out[["Supplier Name"]]), , drop = FALSE]; rownames(out) <- NULL; out
}
