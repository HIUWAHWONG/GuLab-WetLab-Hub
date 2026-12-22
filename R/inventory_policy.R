# Inventory policy and restock loop (v1.10.0).
# Pure helpers (no Shiny state): replenishment policy columns, "On Order" matching against Requisitions, periodic restock
# candidates, receipt matching, batch policy edits and duplicate merging. Every schema helper is idempotent.

inv_policy_cols <- c("Replenishment Mode", "Target Max Stock", "Pack Multiplier", "Storage Temp")
inv_policy_modes <- c("Critical", "Scheduled", "On-Demand")
inv_policy_temps <- c("-80\u00b0C", "-20\u00b0C", "4\u00b0C", "RT")
inv_policy_excluded_sheets <- c("INV_PC", "INV_Equipment")
inv_active_order_statuses <- c("Requested", "Open", "Pending", "Approved", "PO(s) Created", "PO(s) Dispatched", "Partially Dispatched", "Partially Received")

inv_policy_applies <- function(sheet, df) {
  grepl("^INV_", sheet) && !sheet %in% inv_policy_excluded_sheets && is.data.frame(df) && !is.null(inventory_stock_column(df))
}
inv_policy_min_col <- function(df) find_col(df, c("^Minimum Stock Level$", "^Minimum Stock$", "^Min Stock$"))
inv_policy_catalog_col <- function(df) find_col(df, c("^Catalog Number$", "^Catalog #$", "^Catalog No"))
inv_num <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(x))))
inv_fmt <- function(x) ifelse(is.na(x), "", format(round(x, 4), trim = TRUE, scientific = FALSE))
inv_chr <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; trimws(x) }

# "-80" in a freezer code -> -80 C; "4C" / Fridge -> 4 C; everything else room temperature.
inv_policy_temp_from_location <- function(text) {
  t <- tolower(inv_chr(text))
  ifelse(grepl("-\\s*80|minus\\s*80|\\bult\\b|80\\s*\u00b0?\\s*c", t), "-80\u00b0C",
    ifelse(grepl("-\\s*20|minus\\s*20|20\\s*\u00b0?\\s*c\\b", t), "-20\u00b0C",
      ifelse(grepl("(^|[^0-9-])4\\s*\u00b0?\\s*c\\b|fridge|refrig|cold\\s*room", t), "4\u00b0C", "RT")))
}

# Fills the requested policy columns (only those; existing values are never overwritten) with the first-time smart defaults.
inv_policy_fill <- function(df, sheet, cols = inv_policy_cols) {
  n <- nrow(df); if (!n) return(df)
  stock <- inv_num(df[[inventory_stock_column(df)]]); stock[is.na(stock)] <- 0
  mc <- inv_policy_min_col(df); mn <- if (is.null(mc)) rep(0, n) else inv_num(df[[mc]]); mn[is.na(mn)] <- 0
  if ("Replenishment Mode" %in% cols) {
    mode <- ifelse(mn > 0, "Critical", if (identical(sheet, "INV_Consumables")) "Scheduled" else "On-Demand")
    cur <- inv_chr(df[["Replenishment Mode"]]); df[["Replenishment Mode"]] <- ifelse(nzchar(cur), cur, mode)
  }
  if ("Target Max Stock" %in% cols) {
    cur <- inv_chr(df[["Target Max Stock"]]); df[["Target Max Stock"]] <- ifelse(nzchar(cur), cur, inv_fmt(pmax(2 * mn, stock, 1)))
  }
  if ("Pack Multiplier" %in% cols) { cur <- inv_chr(df[["Pack Multiplier"]]); df[["Pack Multiplier"]] <- ifelse(nzchar(cur), cur, "1") }
  if ("Storage Temp" %in% cols) {
    loc <- paste(if ("Location Code" %in% names(df)) inv_chr(df[["Location Code"]]) else "", if ("Storage Location" %in% names(df)) inv_chr(df[["Storage Location"]]) else "",
                 if ("Location Detail" %in% names(df)) inv_chr(df[["Location Detail"]]) else "")
    cur <- inv_chr(df[["Storage Temp"]]); df[["Storage Temp"]] <- ifelse(nzchar(cur), cur, inv_policy_temp_from_location(loc))
  }
  df
}

# Effective mode per row: the stored mode, or "Critical" for old rows with a blank mode but a Minimum Stock above 0, else "".
inv_policy_mode <- function(df) {
  n <- nrow(df); if (!n) return(character())
  raw <- if ("Replenishment Mode" %in% names(df)) tolower(inv_chr(df[["Replenishment Mode"]])) else rep("", n)
  mode <- inv_policy_modes[match(raw, tolower(inv_policy_modes))]; mode[is.na(mode)] <- ""
  mc <- inv_policy_min_col(df)
  if (!is.null(mc)) { mn <- inv_num(df[[mc]]); mode[!nzchar(mode) & !is.na(mn) & mn > 0] <- "Critical" }
  mode
}

# ---- On Order (Requisitions -> Inventory) ---------------------------------------------------------------------------------
inv_norm_catalog <- function(x) gsub("[^a-z0-9]", "", tolower(inv_chr(x)))
inv_active_orders <- function(req) {
  if (is.null(req) || !is.data.frame(req) || !nrow(req) || !"Status" %in% names(req)) return(NULL)
  col <- function(nm) if (nm %in% names(req)) inv_chr(req[[nm]]) else rep("", nrow(req))
  keep <- col("Status") %in% inv_active_order_statuses & toupper(col("Stocked Flag")) %in% c("", "FALSE", "NO")
  if (!any(keep)) return(NULL)
  ordered <- inv_num(col("Quantity")); recv <- inv_num(col("Quantity Received")); ordered[is.na(ordered)] <- 0; recv[is.na(recv)] <- 0
  eta <- as.character(as.Date(substr(col("Expected Delivery"), 1, 10), optional = TRUE))
  data.frame(id = col("Record ID"), status = col("Status"), left = pmax(ordered - recv, 0), eta = ifelse(is.na(eta), "", eta),
             table = col("Stock Table"), item = col("Stock Item ID"), cat = inv_norm_catalog(col("Supplier Item #")), stringsAsFactors = FALSE)[keep, , drop = FALSE]
}
# For every inventory row: the matching active orders (same linked Stock Item ID, or same Catalog #) as a list of row indexes into `orders`.
inv_on_order_match <- function(orders, inv, sheet) {
  n <- nrow(inv); out <- vector("list", n)
  if (is.null(orders) || !n) return(out)
  ids <- if ("Item ID" %in% names(inv)) inv_chr(inv[["Item ID"]]) else rep("", n)
  cc <- inv_policy_catalog_col(inv); cat <- if (is.null(cc)) rep("", n) else inv_norm_catalog(inv[[cc]])
  for (k in seq_len(nrow(orders))) {
    hit <- (nzchar(ids) & orders$item[k] == ids & (orders$table[k] == sheet | !nzchar(orders$table[k]))) | (nzchar(cat) & nzchar(orders$cat[k]) & cat == orders$cat[k])
    for (i in which(hit)) out[[i]] <- c(out[[i]], k)
  }
  out
}
# Summary per inventory row: quantity on order (in inventory units = left to receive x Pack Multiplier), earliest ETA, order ids, tooltip text.
inv_on_order_info <- function(req, inv, sheet) {
  n <- nrow(inv)
  empty <- data.frame(qty = rep(0, n), eta = rep("", n), ids = rep("", n), detail = rep("", n), stringsAsFactors = FALSE)
  orders <- inv_active_orders(req); if (is.null(orders) || !n) return(empty)
  m <- inv_on_order_match(orders, inv, sheet)
  mult <- if ("Pack Multiplier" %in% names(inv)) inv_num(inv[["Pack Multiplier"]]) else rep(1, n); mult[is.na(mult) | mult <= 0] <- 1
  for (i in which(lengths(m) > 0L)) {
    o <- orders[m[[i]], , drop = FALSE]
    empty$qty[i] <- sum(o$left) * mult[i]
    etas <- o$eta[nzchar(o$eta)]; empty$eta[i] <- if (length(etas)) min(etas) else ""
    empty$ids[i] <- paste(o$id, collapse = ", ")
    empty$detail[i] <- paste(sprintf("%s: %s left to receive%s", o$id, inv_fmt(o$left), ifelse(nzchar(o$eta), paste0(", ETA ", o$eta), "")), collapse = "; ")
  }
  empty
}
inv_on_order_label <- function(qty, eta) ifelse(qty > 0, paste0("On Order: +", inv_fmt(qty), ifelse(nzchar(eta), paste0(" (ETA ", eta, ")"), "")), "")
inv_on_order_pill <- function(qty, eta, detail) {
  lab <- inv_on_order_label(qty, eta)
  ifelse(nzchar(lab), sprintf('<span class="inv-onorder" title="%s">%s</span>', htmltools::htmlEscape(detail), htmltools::htmlEscape(lab)), "")
}
# Active orders for one inventory item (any sheet), for the Re-order confirmation.
inv_on_order_lines <- function(req, sheets, definitions, item_id) {
  orders <- inv_active_orders(req); if (is.null(orders)) return(NULL)
  for (def in definitions) {
    inv <- sheets[[def$sheet]]; if (is.null(inv) || !is.data.frame(inv) || !"Item ID" %in% names(inv)) next
    i <- which(inv_chr(inv[["Item ID"]]) == item_id); if (length(i) != 1L) next
    m <- inv_on_order_match(orders, inv[i, , drop = FALSE], def$sheet)[[1]]
    if (length(m)) return(orders[m, c("id", "status", "left", "eta"), drop = FALSE])
  }
  NULL
}

# ---- Periodic restock -----------------------------------------------------------------------------------------------------
# Scheduled items whose stock + on-order is below Target Max Stock. Suggest = Target - Current - On Order (inventory units);
# Order Qty converts it to purchase units with Pack Multiplier (rounded up).
inv_periodic_candidates <- function(sheets, definitions) {
  req <- sheets[["Requisitions"]]; rows <- list()
  for (key in names(definitions)) {
    def <- definitions[[key]]; df <- sheets[[def$sheet]]
    if (is.null(df) || !is.data.frame(df) || !nrow(df) || !"Replenishment Mode" %in% names(df) || !inv_policy_applies(def$sheet, df)) next
    if (!is.null(def$row_filter)) df <- def$row_filter(df)
    if (!nrow(df)) next
    sc <- inventory_stock_column(df); cur <- inv_num(df[[sc]]); cur[is.na(cur)] <- 0
    tgt <- inv_num(df[["Target Max Stock"]]); mult <- inv_num(df[["Pack Multiplier"]]); mult[is.na(mult) | mult <= 0] <- 1
    oo <- inv_on_order_info(req, df, def$sheet)
    suggest <- tgt - cur - oo$qty
    keep <- inv_policy_mode(df) == "Scheduled" & !is.na(tgt) & suggest > 0
    if (!any(keep)) next
    uc <- inventory_unit_column(df); vc <- find_col(df, c("^Vendor / Supplier$", "^Supplier$", "^Vendor$")); cc <- inv_policy_catalog_col(df)
    rows[[length(rows) + 1L]] <- data.frame(Category = def$title, Sheet = def$sheet, `Item ID` = inv_chr(df[["Item ID"]])[keep], Item = record_label(df)[keep],
      Current = inv_fmt(cur[keep]), `On Order` = inv_fmt(oo$qty[keep]), Target = inv_fmt(tgt[keep]), Suggest = inv_fmt(suggest[keep]),
      `Order Qty` = ceiling(suggest[keep] / mult[keep]), Pack = inv_fmt(mult[keep]), Unit = if (is.null(uc)) "" else inv_chr(df[[uc]])[keep],
      Vendor = if (is.null(vc)) "" else inv_chr(df[[vc]])[keep], Catalog = if (is.null(cc)) "" else inv_chr(df[[cc]])[keep], check.names = FALSE, stringsAsFactors = FALSE)
  }
  if (!length(rows)) return(data.frame(Category = character(), Sheet = character(), `Item ID` = character(), Item = character(), Current = character(), `On Order` = character(),
    Target = character(), Suggest = character(), `Order Qty` = numeric(), Pack = character(), Unit = character(), Vendor = character(), Catalog = character(), check.names = FALSE, stringsAsFactors = FALSE))
  dplyr::bind_rows(rows)
}

# ---- Receiving: find the inventory item for an order, convert quantities ---------------------------------------------------
# Order of preference: the item already linked on the order, then the same Catalog # (so an ERP long name never creates a duplicate).
inv_match_for_order <- function(invs, row_table, row_item, row_catalog) {
  if (nzchar(row_table) && nzchar(row_item) && !is.null(invs[[row_table]]) && row_item %in% inv_chr(invs[[row_table]][["Item ID"]])) return(list(sheet = row_table, id = row_item, by = "link"))
  cat <- inv_norm_catalog(row_catalog)
  if (nzchar(cat)) for (sh in names(invs)) {
    inv <- invs[[sh]]; cc <- if (is.null(inv)) NULL else inv_policy_catalog_col(inv); if (is.null(cc) || !"Item ID" %in% names(inv)) next
    hit <- which(inv_norm_catalog(inv[[cc]]) == cat)
    if (length(hit)) return(list(sheet = sh, id = inv_chr(inv[["Item ID"]])[hit[1]], by = "catalog"))
  }
  NULL
}
inv_pack_multiplier <- function(inv, item_id) {
  if (is.null(inv) || !"Pack Multiplier" %in% names(inv)) return(1)
  m <- inv_num(inv[["Pack Multiplier"]][match(item_id, inv_chr(inv[["Item ID"]]))]); if (length(m) != 1L || is.na(m) || m <= 0) 1 else m
}
inv_conversion_text <- function(qty, unit, mult, total) sprintf("%s %s \u00d7 %s = +%s", inv_fmt(qty), if (nzchar(unit)) unit else "unit", inv_fmt(mult), inv_fmt(total))

# New Lot # / Expiration Date for a receipt. Expiration moves only to an earlier date (or fills a blank); Latest Inventory Date = today.
inv_apply_receipt_batch <- function(inv, item_id, lot = "", expiry = "", today = format(Sys.Date(), "%Y-%m-%d")) {
  i <- which(inv_chr(inv[["Item ID"]]) == item_id); if (length(i) != 1L) return(inv)
  lot <- trimws(lot); expiry <- trimws(expiry)
  lc <- find_col(inv, c("^Lot #$", "^Lot Number$", "^Lot$"))
  if (nzchar(lot)) { if (is.null(lc)) { inv[["Lot #"]] <- NA_character_; lc <- "Lot #" }; inv[[lc]][i] <- lot }
  ec <- find_col(inv, c("^Expiration Date$", "^Expiry Date$"))
  if (nzchar(expiry)) {
    if (is.null(ec)) { inv[["Expiration Date"]] <- NA_character_; ec <- "Expiration Date" }
    new <- as.Date(expiry, optional = TRUE); old <- parse_flexible_date(inv_chr(inv[[ec]][i]))[1]
    if (!is.na(new) && (is.na(old) || new < old)) inv[[ec]][i] <- format(new, "%Y-%m-%d")
  }
  dc <- if (gulab_inv_date_col %in% names(inv)) gulab_inv_date_col else NULL
  if (!is.null(dc)) inv[[dc]][i] <- today
  inv
}

# ---- Batch policy edits ---------------------------------------------------------------------------------------------------
# changes: named list with any of Replenishment Mode, Minimum Stock, Target Max Stock, Pack Multiplier, Storage Temp (blank = leave alone).
inv_policy_apply <- function(df, ids, changes) {
  changes <- changes[vapply(changes, function(v) length(v) == 1L && !is.na(v) && nzchar(trimws(as.character(v))), logical(1))]
  if (!length(changes)) stop("Choose at least one value to apply.")
  if (!is.null(changes[["Replenishment Mode"]]) && !changes[["Replenishment Mode"]] %in% inv_policy_modes) stop("Replenishment Mode must be Critical, Scheduled or On-Demand.")
  if (!is.null(changes[["Storage Temp"]]) && !changes[["Storage Temp"]] %in% inv_policy_temps) stop("Storage Temp must be -80\u00b0C, -20\u00b0C, 4\u00b0C or RT.")
  for (nm in intersect(c("Minimum Stock", "Target Max Stock", "Pack Multiplier"), names(changes))) {
    v <- inv_num(changes[[nm]]); if (is.na(v) || v < 0 || (nm == "Pack Multiplier" && v <= 0)) stop(nm, " must be a number", if (nm == "Pack Multiplier") " above zero." else " of zero or more.")
    changes[[nm]] <- inv_fmt(v)
  }
  idx <- which(inv_chr(df[["Item ID"]]) %in% ids); if (!length(idx)) return(df)
  for (nm in names(changes)) {
    col <- if (identical(nm, "Minimum Stock")) { mc <- inv_policy_min_col(df); if (is.null(mc)) { df[["Minimum Stock Level"]] <- NA_character_; "Minimum Stock Level" } else mc } else nm
    if (!col %in% names(df)) df[[col]] <- NA_character_
    df[[col]][idx] <- changes[[nm]]
  }
  df
}

# One row per inventory item that carries the policy columns (for the Batch Classify workbench).
inv_policy_records <- function(sheets, definitions) {
  rows <- lapply(names(definitions), function(key) {
    def <- definitions[[key]]; df <- sheets[[def$sheet]]
    if (is.null(df) || !is.data.frame(df) || !nrow(df) || !inv_policy_applies(def$sheet, df)) return(NULL)
    if (!is.null(def$row_filter)) df <- def$row_filter(df)
    if (!nrow(df)) return(NULL)
    mc <- inv_policy_min_col(df); col <- function(nm) if (nm %in% names(df)) inv_chr(df[[nm]]) else rep("", nrow(df))
    data.frame(Category = def$title, Item = record_label(df), Mode = inv_policy_mode(df), Stock = inv_chr(df[[inventory_stock_column(df)]]),
      Minimum = if (is.null(mc)) "" else inv_chr(df[[mc]]), Target = col("Target Max Stock"), Pack = col("Pack Multiplier"), Temp = col("Storage Temp"),
      `Catalog #` = { cc <- inv_policy_catalog_col(df); if (is.null(cc)) "" else inv_chr(df[[cc]]) }, `Item ID` = col("Item ID"), .sheet = def$sheet, check.names = FALSE, stringsAsFactors = FALSE)
  })
  out <- dplyr::bind_rows(rows)
  if (!nrow(out)) return(data.frame(Category = character(), Item = character(), Mode = character(), Stock = character(), Minimum = character(), Target = character(), Pack = character(),
    Temp = character(), `Catalog #` = character(), `Item ID` = character(), .sheet = character(), check.names = FALSE, stringsAsFactors = FALSE))
  out
}
inv_policy_filter <- function(d, category = "", mode = "", temp = "", query = "") {
  keep <- rep(TRUE, nrow(d))
  if (nzchar(category)) keep <- keep & d$Category == category
  if (nzchar(mode)) keep <- keep & (if (identical(mode, "Unset")) d$Mode == "" else d$Mode == mode)
  if (nzchar(temp)) keep <- keep & d$Temp == temp
  if (nzchar(trimws(query))) {
    toks <- strsplit(tolower(trimws(query)), "\\s+")[[1]]
    txt <- tolower(paste(d$Item, d$`Item ID`, d$`Catalog #`, d$Category))
    for (t in toks) keep <- keep & grepl(t, txt, fixed = TRUE)
  }
  d[keep, , drop = FALSE]
}

# ---- Duplicate Catalog # groups -------------------------------------------------------------------------------------------
# Same sheet, same non-empty Catalog #. Cell lines / PDXs are counted from the tanks and are never merged here.
inv_duplicate_groups <- function(sheets, definitions) {
  rows <- list()
  for (key in names(definitions)) {
    def <- definitions[[key]]; df <- sheets[[def$sheet]]
    if (is.null(df) || !is.data.frame(df) || !nrow(df) || def$sheet %in% c(cell_line_sheets, inv_policy_excluded_sheets) || is.null(inventory_stock_column(df))) next
    cc <- inv_policy_catalog_col(df); if (is.null(cc)) next
    cat <- inv_norm_catalog(df[[cc]]); dup <- nzchar(cat) & (duplicated(cat) | duplicated(cat, fromLast = TRUE)); if (!any(dup)) next
    sc <- inventory_stock_column(df); nm <- record_label(df)
    for (g in unique(cat[dup])) {
      i <- which(cat == g)
      rows[[length(rows) + 1L]] <- data.frame(Category = def$title, `Catalog #` = inv_chr(df[[cc]])[i[1]], Keep = inv_chr(df[["Item ID"]])[i[1]], Items = paste0(nm[i], " (", inv_chr(df[["Item ID"]])[i], ")", collapse = "; "),
        Rows = length(i), `Total Qty` = inv_fmt(sum(inv_num(df[[sc]])[i], na.rm = TRUE)), .sheet = def$sheet, .key = g, check.names = FALSE, stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(data.frame(Category = character(), `Catalog #` = character(), Keep = character(), Items = character(), Rows = integer(), `Total Qty` = character(), .sheet = character(), .key = character(), check.names = FALSE, stringsAsFactors = FALSE))
  dplyr::bind_rows(rows)
}
# Pure: adds the quantities of duplicate rows to the first row of each group and drops the others. Returns the new data frame and the removed rows.
inv_merge_duplicates <- function(df, keys, today = format(Sys.Date(), "%Y-%m-%d")) {
  cc <- inv_policy_catalog_col(df); sc <- inventory_stock_column(df); cat <- inv_norm_catalog(df[[cc]]); drop <- integer(); merged <- 0L
  for (g in keys) {
    i <- which(cat == g); if (length(i) < 2L) next
    df[[sc]][i[1]] <- inv_fmt(sum(inv_num(df[[sc]])[i], na.rm = TRUE))
    ids <- inv_chr(df[["Item ID"]])[i[-1]]
    if ("Notes" %in% names(df)) df[["Notes"]][i[1]] <- trimws(paste(inv_chr(df[["Notes"]][i[1]]), paste0("Merged duplicates ", paste(ids, collapse = ", "), " on ", today, ".")))
    dc <- if (gulab_inv_date_col %in% names(df)) gulab_inv_date_col else NULL; if (!is.null(dc)) df[[dc]][i[1]] <- today
    drop <- c(drop, i[-1]); merged <- merged + 1L
  }
  list(df = if (length(drop)) df[-drop, , drop = FALSE] else df, removed = df[drop, , drop = FALSE], groups = merged)
}
