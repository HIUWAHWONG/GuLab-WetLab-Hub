# v1.6.2 PO Inquiry supplier reader. For orders that already have a PO (or a status that implies one) and no recorded Supplier ID / Name, the
# PeopleSoft "PO Inquiry" page (PV_PO_LINE_INQ_FL) is opened in a background tab of the already signed-in ERP session (no new login), the
# "PO information" block is read (PO Number, PO Date, PO Status, Buyer, Supplier ID, Supplier Name) and the result is merged into the record's `po`
# field, which gulab_erp_sync_fields() already turns into Supplier ID / Supplier Name / PO columns (and now Supplier / Vendor).
gulab_erp_supplier_states <- c("PO(s) Created", "PO(s) Dispatched", "Partially Dispatched", "Partially Received", "Received", "PO(s) Partially Completed", "PO(s) Completed")
# Same extractor as gulab_erp_read_pos: page text plus the PeopleSoft element ids (PO information block), page and same-origin iframes.
gulab_erp_po_extract_js <- "(()=>{const m=[['PO Number','PV_PO_REQV_VW2_PO_ID'],['PO Date','PV_PO_REQV_VW2_PO_DT'],['PO Status','PV_PO_REQV_VW2_PO_STATUS'],['Terms','PV_PO_REQV_VW2_PYMNT_TERMS_CD'],['Buyer','PV_PO_REQV_VW2_BUYER_ID'],['Supplier ID','PV_PO_REQV_VW2_VENDOR_ID'],['Supplier Name','VENDOR_NAME1']];const ds=[document];for(const f of document.querySelectorAll('iframe')){try{ds.push(f.contentDocument)}catch(e){}}const t=[];for(const d of ds){if(!d)continue;if(d.body)t.push(d.body.innerText);const all=Array.from(d.querySelectorAll('[id]'));for(const p of m){for(const e of all){if(e.id.indexOf(p[1]+'$')===0){const v=(e.textContent||'').trim();if(v)t.push(p[0]+'\\t'+v)}}}}return t.join('\\n')})()"

gulab_erp_supplier_has <- function(po) length(po$supplier_id) > 0L && any(nzchar(po$supplier_id)) && length(po$supplier) > 0L && any(nzchar(po$supplier))

# Orders (BU/REQ) that need a supplier read: PO known or ordering status, no Supplier ID/Name in the record or already stored in `df`. At most `limit`.
gulab_erp_supplier_candidates <- function(records, df = NULL, limit = 15L) {
  stored <- character()
  if (is.data.frame(df) && nrow(df) && all(c("ERP Business Unit", "ERP Requisition ID") %in% names(df))) {
    cl <- function(n) { v <- if (n %in% names(df)) as.character(df[[n]]) else rep("", nrow(df)); v[is.na(v)] <- ""; trimws(v) }
    key <- paste(cl("ERP Business Unit"), cl("ERP Requisition ID"), sep = "/")
    stored <- unique(key[nzchar(cl("Supplier ID")) & nzchar(cl("Supplier Name"))])
  }
  seen <- character()
  for (r in records) {
    ref <- tryCatch(requisition_capture_reference(r$erp), error = function(e) list(unit = "", id = ""))
    key <- paste(ref$unit, ref$id, sep = "/")
    if (!grepl("^[0-9]{5}/[0-9]{8,12}$", key) || key %in% stored || key %in% seen) next
    has_po <- length(r$po$po) > 0L && any(nzchar(r$po$po))
    if (gulab_erp_supplier_has(r$po)) next
    if (has_po || requisition_text(r$status) %in% gulab_erp_supplier_states) seen <- c(seen, key)
  }
  utils::head(seen, max(1L, as.integer(limit)))
}

# Same origin, protocol and /psc/<site>/ path as the signed-in ERP tab; only digits are allowed in the ids.
gulab_erp_supplier_url <- function(tab_url, bu, req) {
  m <- regmatches(tab_url, regexec("^(https://[A-Za-z0-9.-]+)/ps[cp]/([A-Za-z0-9_]+)/", tab_url))[[1L]]
  if (length(m) != 3L || !grepl("^[0-9]+$", bu) || !grepl("^[0-9]+$", req)) return("")
  paste0(m[2L], "/psc/", m[3L], "/EMPLOYEE/ERP/c/PV_MOB_MENU.PV_PO_LINE_INQ_FL.GBL?Page=PV_PO_LINE_INQ_FL&Action=U&BUSINESS_UNIT=", bu, "&REQ_ID=", req)
}

# Merge a parsed PO (gulab_erp_parse_po) into every record of the order. Existing non-empty `po` parts are kept.
gulab_erp_supplier_merge <- function(records, found) {
  for (i in seq_along(records)) {
    ref <- tryCatch(requisition_capture_reference(records[[i]]$erp), error = function(e) list(unit = "", id = ""))
    p <- found[[paste(ref$unit, ref$id, sep = "/")]]; if (is.null(p)) next
    old <- records[[i]]$po; if (is.null(old)) old <- list()
    for (n in c("po", "date", "status", "buyer", "supplier_id", "supplier")) if (!length(old[[n]]) || !any(nzchar(old[[n]]))) old[[n]] <- p[[n]]
    records[[i]]$po <- old
  }
  records
}

# `reader(url, key)` returns the page text; the default opens a BACKGROUND tab, polls the extractor and closes the tab at once.
gulab_erp_sync_suppliers <- function(browser, records, df = NULL, limit = 15L, page_seconds = 20, reader = NULL, progress = function(value, detail) NULL) {
  keys <- gulab_erp_supplier_candidates(records, df, limit)
  out <- list(browser = browser, records = records, found = 0L, candidates = length(keys), failed = character())
  if (!length(keys)) return(out)
  base_url <- ""
  if (is.null(reader)) {
    targets <- gulab_erp_project_targets(browser); if (!length(targets)) stop("ERP is not connected. Open ERP and finish login/MFA first.")
    base_url <- as.character(targets[[1L]]$url)
    reader <- function(url, key) {
      tid <- tryCatch(browser$owner$Target$createTarget(url = url, background = TRUE, timeout_ = 10)$targetId, error = function(e) NULL)
      if (is.null(tid)) return("")
      on.exit(try(browser$owner$Target$closeTarget(targetId = tid, timeout_ = 3), silent = TRUE), add = TRUE)
      text <- ""; req <- strsplit(key, "/", fixed = TRUE)[[1L]][2L]; tab <- gulab_erp_project_tab(browser, tid)
      t0 <- gulab_erp_project_clock()
      repeat {
        Sys.sleep(0.6)
        text <- tryCatch(as.character(tab$Runtime$evaluate(expression = gulab_erp_po_extract_js, returnByValue = TRUE, timeout_ = 5)$result$value), error = function(e) "")
        if (grepl(req, text, fixed = TRUE) && grepl("Supplier Name", text, fixed = TRUE)) break
        if (gulab_erp_project_clock() - t0 > page_seconds) break
      }
      text
    }
  }
  found <- list()
  for (i in seq_along(keys)) {
    progress((i - 1) / length(keys), paste0("supplier ", i, "/", length(keys), " · ", keys[i]))
    part <- strsplit(keys[i], "/", fixed = TRUE)[[1L]]
    url <- gulab_erp_supplier_url(if (nzchar(base_url)) base_url else "https://erp.invalid/psc/SITE/", part[1L], part[2L])
    text <- tryCatch(reader(url, keys[i]), error = function(e) "")
    p <- gulab_erp_parse_po(text)
    if (gulab_erp_supplier_has(p)) found[[keys[i]]] <- p else out$failed <- c(out$failed, keys[i])
  }
  out$records <- gulab_erp_supplier_merge(records, found); out$found <- length(found)
  out
}
