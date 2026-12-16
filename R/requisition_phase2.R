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
