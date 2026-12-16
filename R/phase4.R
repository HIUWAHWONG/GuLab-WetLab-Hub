# Phase 4 helpers (v1.4.49): role split for the Dashboard, Find columns (Key Specs / merged Location / Actions) and small UI utilities.
# Pure functions only: nothing here writes data.

# Dashboard / Requisitions role split. Admins = Super_Admin, Inventory_Manager (spelling tolerant) or anyone who may manage requisitions.
p4_is_admin <- function(store) {
  prof <- tryCatch(store$access_profile(), error = function(e) NULL)
  if (is.null(prof) || !isTRUE(prof$authorized)) return(FALSE)
  inventory_role_key(prof$role) %in% inventory_admin_roles || isTRUE(prof$permissions[["Manage Requisitions"]])
}

p4_clean <- function(x) { x <- trimws(as.character(x)); x[is.na(x) | toupper(x) %in% c("NA", "N/A", "NONE", "UNKNOWN", "-")] <- ""; x }
p4_col <- function(df, patterns) { cn <- find_col(df, patterns); if (is.null(cn)) rep("", nrow(df)) else p4_clean(df[[cn]]) }
p4_join <- function(...) { parts <- list(...); n <- max(lengths(parts), 0L)
  vapply(seq_len(n), function(i) paste(Filter(nzchar, vapply(parts, function(p) if (length(p) >= i) p[[i]] else "", "")), collapse = " · "), "") }

# "Key Specs": the 1-2 attributes people actually look at for each kind of item.
p4_key_specs <- function(df, key) {
  n <- nrow(df); if (!n) return(character())
  pre <- function(label, v) ifelse(nzchar(v), paste(label, v), "")
  pas <- function(v) { v <- sub("^[Pp]", "", v); ifelse(nzchar(v), paste0("P", v), "") }
  cat_no <- pre("Cat#", p4_col(df, c("^Catalog Number$", "^Catalog #$", "^Catalog No")))
  switch(as.character(key),
    cell_lines = p4_join(pas(p4_col(df, c("^Freeze Passage$", "^Passage$"))), p4_col(df, c("^Reported Subtype or Cell Type$", "^Subtype"))),
    pdx = p4_join(pas(p4_col(df, c("^PDX Passage$", "^Freeze Passage$"))), { op9 <- p4_col(df, c("OP9")); ifelse(nzchar(op9), paste("OP9:", op9), p4_col(df, c("^Reported Subtype or Cell Type$"))) }),
    antibodies = p4_join(pre("Dilution", p4_col(df, c("^Working Dilution$", "^Dilution$"))), cat_no),
    p4_join(cat_no, pre("Exp", p4_col(df, c("^Expiration Date$", "^Expiry Date$", "^Expiration$", "^Expiry$", "^Exp")))))
}

p4_last_updated <- function(df) {
  cols <- intersect(c("Last Updated", gulab_inv_date_col, "Last Verified Date"), names(df)); out <- rep("", nrow(df))
  for (cn in cols) { v <- substr(p4_clean(df[[cn]]), 1, 10); fill <- !nzchar(out) & nzchar(v); out[fill] <- v[fill] }
  out
}

# One Location column: "Fridge-1 · Box C7"; tank codes read "Tank 1 · A-3 (4)".
p4_location_text <- function(code, detail) {
  code <- p4_clean(code); detail <- p4_clean(detail); code <- sub("^LN2-TANK-", "Tank ", code)
  p4_join(code, detail)
}

# Items whose stock is not managed by a tank layout may use the one-click -1 (cell lines / PDXs are counted from the tank).
p4_can_take <- function(df, sheet) {
  if (!nrow(df)) return(logical())
  has_stock <- !is.null(inventory_stock_column(df)) && !sheet %in% c("INV_Cell_Lines", "INV_PDX_Models")
  rep(has_stock, nrow(df))
}
