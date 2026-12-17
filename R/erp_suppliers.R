# v1.6.2 PO Inquiry supplier reader. For orders that already have a PO (or a status that implies one) and no recorded Supplier ID / Name, the
# PeopleSoft "PO Inquiry" page (PV_PO_LINE_INQ_FL) is opened in a background tab of the already signed-in ERP session (no new login), the
# "PO information" block is read (PO Number, PO Date, PO Status, Buyer, Supplier ID, Supplier Name) and the result is merged into the record's `po`
# field, which gulab_erp_sync_fields() already turns into Supplier ID / Supplier Name / PO columns (and now Supplier / Vendor).
gulab_erp_supplier_states <- c("PO(s) Created", "PO(s) Dispatched", "Partially Dispatched", "Partially Received", "Received", "PO(s) Partially Completed", "PO(s) Completed")
# v1.6.3 extractor, run inside the PO Inquiry tab (async: Runtime.evaluate(awaitPromise = TRUE)). It walks the page and every same-origin iframe (nested too) and
# understands both renderings of PV_PO_LINE_INQ_FL:
#  A) a single request line opens straight on the "PO information" block (PO Number / PO Date / Supplier ID / Supplier Name; Line Number from "Requisition Lines", default 1);
#  B) a multi-row list with "Request Line" and "Supplier Name" headers: PO Number + Supplier Name are read from each row, then the row's chevron
#     (img[src*="PT_NUI_CHEVRON"]) is clicked once per distinct PO to reach the same detail block (Supplier ID, PO Date), and the list is restored with Back.
# Output: the page text (+ PeopleSoft element-id values) for gulab_erp_parse_po, then one "@@LINE\t{json}" per request line for gulab_erp_parse_po_lines.
# "@@INACTIVE" is returned when PeopleSoft says "tab is inactive" (the R side then activates the tab briefly and restores the previous one).
gulab_erp_po_extract_js <- r"----((async()=>{
const sleep=ms=>new Promise(r=>setTimeout(r,ms));
const IDS=[['PO Number','PV_PO_REQV_VW2_PO_ID'],['PO Date','PV_PO_REQV_VW2_PO_DT'],['PO Status','PV_PO_REQV_VW2_PO_STATUS'],['Terms','PV_PO_REQV_VW2_PYMNT_TERMS_CD'],['Buyer','PV_PO_REQV_VW2_BUYER_ID'],['Supplier ID','PV_PO_REQV_VW2_VENDOR_ID'],['Supplier Name','VENDOR_NAME1']];
const docs=(d=document,acc=[],depth=0)=>{acc.push(d);if(depth>4)return acc;for(const f of d.querySelectorAll('iframe,frame')){try{if(f.contentDocument)docs(f.contentDocument,acc,depth+1)}catch(e){}}return acc;};
const tx=e=>((e&&(e.innerText||e.textContent))||'').replace(/\s+/g,' ').trim();
const norm=s=>tx({textContent:s}).replace(/:$/,'').toLowerCase();
const inactive=()=>docs().some(d=>/tab is inactive/i.test((d.body&&d.body.innerText)||''));
// value written next to a label: the next cell / sibling / next leaf element in document order
const adjacent=(d,label)=>{const want=label.toLowerCase();const leaves=Array.from(d.querySelectorAll('td,th,span,label,div,b,strong,dt,dd')).filter(e=>(!e.querySelector('td,th,div,table')||e.children.length===0)&&e.getClientRects().length>0&&!e.closest('th'));for(let i=0;i<leaves.length;i++){if(norm(tx(leaves[i]))!==want)continue;const cell=leaves[i].closest('td,th');let n=cell&&cell.nextElementSibling;while(n&&!tx(n))n=n.nextElementSibling;if(n&&norm(tx(n))!==want)return tx(n);let s=leaves[i].nextElementSibling;while(s&&!tx(s))s=s.nextElementSibling;if(s)return tx(s);for(let j=i+1;j<Math.min(i+4,leaves.length);j++){const t=tx(leaves[j]);if(t&&!leaves[i].contains(leaves[j])&&!leaves[j].contains(leaves[i]))return t;}}return '';};
const byId=(d,prefix)=>{for(const e of d.querySelectorAll('[id]')){if(e.id.indexOf(prefix+'$')===0){const v=tx(e);if(v)return v;}}return '';};
// v1.6.5 Fluid layouts: label/value pairs inside .ps_box-edit / .ps_box-control wrappers (div/span, no table), then an innerText line fallback inside the "PO information" block
const fluid=(d,label)=>{const want=label.toLowerCase();for(const w of d.querySelectorAll('.ps_box-edit,.ps_box-control,.ps_box-group,.ps_box-value')){const l=w.querySelector('label,.ps_box-label,span.ps-label');if(!l||norm(tx(l))!==want)continue;const box=w.closest('.ps_box-edit,.ps_box-control,.ps_box-group')||w;const v=box.querySelector('.ps_box-value,.ps-text,input,textarea,select');if(v){const t=tx(v)||(v.value||'').trim();if(t&&norm(t)!==want)return t;}const t=tx(box).replace(new RegExp('^\\s*'+label.replace(/[.*+?^${}()|[\]\\]/g,'\\$&')+'\\s*:?\\s*','i'),'').trim();if(t&&norm(t)!==want)return t;}return '';};
const LABELS=['po number','po date','po status','terms','buyer','supplier id','supplier name','change order','requisition id','line number','line status'];
const byLines=(d,label)=>{const raw=((d.body&&d.body.innerText)||'').split(/\r?\n/).map(x=>x.trim()).filter(Boolean);const want=label.toLowerCase();let from=raw.findIndex(x=>/^po information$/i.test(x));if(from<0)from=0;for(let i=from;i<raw.length;i++){const x=raw[i];const same=x.toLowerCase().replace(/:$/,'');if(same===want){const n=raw[i+1];if(n&&!LABELS.includes(n.toLowerCase().replace(/:$/,'')))return n;}else if(x.toLowerCase().indexOf(want+':')===0){const t=x.slice(want.length+1).trim();if(t)return t;}}return '';};
const info=()=>{const o={po:'',date:'',supplier_id:'',supplier:'',status:'',buyer:'',line:''};const key={po:['PO Number',0],date:['PO Date',1],status:['PO Status',2],buyer:['Buyer',4],supplier_id:['Supplier ID',5],supplier:['Supplier Name',6]};
 for(const d of docs()){for(const k in key){if(o[k])continue;o[k]=byId(d,IDS[key[k][1]][1])||adjacent(d,key[k][0])||fluid(d,key[k][0])||byLines(d,key[k][0]);}
  if(!o.line){const v=adjacent(d,'Line Number');if(/^\d{1,4}$/.test(v))o.line=v;}}
 if(o.po&&!/^\d{6,}$/.test(o.po))o.po='';if(o.date&&!/^\d{1,2}\/\d{1,2}\/\d{4}$/.test(o.date))o.date='';if(o.supplier_id&&!/^\d+$/.test(o.supplier_id))o.supplier_id='';
 return o;};
const detail=()=>{const o=info();return !!(o.supplier_id||(o.po&&o.date))&&!listTable();};
const listTable=()=>{for(const d of docs()){for(const t of d.querySelectorAll('table')){const hs=Array.from(t.querySelectorAll('th,td')).map(c=>norm(tx(c)));if(hs.includes('request line')&&hs.includes('supplier name')){const hr=Array.from(t.querySelectorAll('tr')).find(r=>{const c=Array.from(r.children).map(x=>norm(tx(x)));return c.includes('request line')&&c.includes('supplier name');});if(hr&&(t.getClientRects().length>0))return {t,hr};}}}return null;};
const listRows=()=>{const L=listTable();if(!L)return [];const head=Array.from(L.hr.children).map(c=>norm(tx(c)));const ix=n=>head.indexOf(n);const out=[];let on=false;for(const r of L.t.querySelectorAll('tr')){if(r===L.hr){on=true;continue;}if(!on)continue;const c=Array.from(r.children);if(c.length<2||c.some(x=>x.querySelector&&x.querySelector('table')))continue;const line=tx(c[ix('request line')]);if(!/^\d{1,4}$/.test(line))continue;const poIx=head.findIndex(h=>h==='po number'||h==='po id'||h==='po');const po=poIx>=0?tx(c[poIx]):(tx(r).match(/\b\d{10}\b/)||[''])[0];out.push({line,po:/^\d{6,}$/.test(po)?po:'',supplier:tx(c[ix('supplier name')]),chev:r.querySelector('img[src*="PT_NUI_CHEVRON"]')});}return out;};
const click=e=>{const t=e.closest('a,button,[onclick],[role=button]')||e;t.scrollIntoView&&t.scrollIntoView({block:'center'});t.click();};
const backButton=()=>{for(const d of docs()){const e=d.querySelector('#PT_WORK_PT_BUTTON_BACK,[id$="PT_BUTTON_BACK"],[id*="PT_BACK"],a[title="Back"],button[title="Back"],[aria-label="Back"]');if(e)return e;}return null;};
const until=async(fn,ms)=>{const t0=Date.now();while(Date.now()-t0<ms){let v=false;try{v=fn();}catch(e){}if(v)return true;await sleep(250);}return false;};
const text=()=>{const t=[];for(const d of docs()){if(d.body)t.push(d.body.innerText);const all=Array.from(d.querySelectorAll('[id]'));for(const p of IDS){for(const e of all){if(e.id.indexOf(p[1]+'$')===0){const v=tx(e);if(v)t.push(p[0]+'\t'+v);}}}}return t.join('\n');};
await until(()=>listTable()||info().po||info().supplier||inactive(),6000);
if(inactive())return '@@INACTIVE';
const lines=[];let raw=text();
if(listTable()){
 const rows=listRows();const done={};
 for(let i=0;i<rows.length;i++){const r=rows[i];let d=r.po&&done[r.po];
  if(!d){d={po:r.po,date:'',supplier_id:'',supplier:r.supplier};
   const fresh=listRows()[i];const chev=fresh&&fresh.chev;
   if(chev){click(chev);if(await until(detail,9000)){const o=info();d={po:o.po||r.po,date:o.date,supplier_id:o.supplier_id,supplier:o.supplier||r.supplier};raw+='\n'+text();}
    else if(inactive())return '@@INACTIVE';
    const b=backButton();if(b)click(b);else{try{history.back()}catch(e){}}
    await until(()=>listTable()&&listRows().length>=rows.length,9000);}
   if(r.po)done[r.po]=d;}
  lines.push({line:r.line,po:d.po||r.po,date:d.date,supplier_id:d.supplier_id,supplier:d.supplier||r.supplier});}
}else{const o=info();if(o.po||o.supplier||o.supplier_id)lines.push({line:o.line||'1',po:o.po,date:o.date,supplier_id:o.supplier_id,supplier:o.supplier});}
return raw+'\n'+lines.map(l=>'@@LINE\t'+JSON.stringify(l)).join('\n');
})())----"

# Page text from the extractor -> list(po, date, status, buyer, supplier_id, supplier [, lines]). The "@@LINE" JSON rows (one per request line) win over
# the plain-text parse for PO / date / supplier; status and buyer still come from the text. Several lines with different suppliers keep every distinct one.
gulab_erp_parse_po_lines <- function(text) {
  text <- as.character(text); p <- gulab_erp_parse_po(text)
  rows <- grep("^@@LINE\t", unlist(strsplit(gsub("\r", "", text), "\n", fixed = TRUE)), value = TRUE)
  ls <- lapply(sub("^@@LINE\t", "", rows), function(x) tryCatch(jsonlite::fromJSON(x), error = function(e) NULL)); ls <- Filter(Negate(is.null), ls)
  if (!length(ls)) return(p)
  pick <- function(n) { v <- trimws(unlist(lapply(ls, function(l) as.character(l[[n]] %||% "")))); unique(v[nzchar(v)]) }
  for (n in c("po", "date", "supplier_id", "supplier")) { v <- pick(n); if (length(v)) p[[n]] <- v }
  p$lines <- ls; p
}

gulab_erp_supplier_has <- function(po) length(po$supplier_id) > 0L && any(nzchar(po$supplier_id)) && length(po$supplier) > 0L && any(nzchar(po$supplier))

# Orders (BU/REQ) that need a supplier read: PO known or ordering status, no Supplier ID/Name in the record or already stored in `df`. At most `limit`.
gulab_erp_supplier_candidates <- function(records, df = NULL, limit = 15L) {
  # v1.6.5: a stored order is complete only when Supplier ID and Supplier / Vendor are both filled. Any local row with a PO Number and an empty
  # Supplier ID or Supplier / Vendor is queued whatever its status, as is a PO known only from the ERP record.
  complete <- character(); gap <- character()
  if (is.data.frame(df) && nrow(df) && all(c("ERP Business Unit", "ERP Requisition ID") %in% names(df))) {
    cl <- function(n) { v <- if (n %in% names(df)) as.character(df[[n]]) else rep("", nrow(df)); v[is.na(v)] <- ""; trimws(v) }
    key <- paste(cl("ERP Business Unit"), cl("ERP Requisition ID"), sep = "/")
    ok <- nzchar(cl("Supplier ID")) & nzchar(cl("Supplier / Vendor"))
    complete <- unique(key[nzchar(cl("Supplier ID")) & (nzchar(cl("Supplier Name")) | nzchar(cl("Supplier / Vendor")))]); gap <- unique(key[nzchar(cl("Purchase Order(s)")) & !ok])
    complete <- setdiff(complete, gap)
  }
  seen <- character()
  for (r in records) {
    ref <- tryCatch(requisition_capture_reference(r$erp), error = function(e) list(unit = "", id = ""))
    key <- paste(ref$unit, ref$id, sep = "/")
    if (!grepl("^[0-9]{5}/[0-9]{8,12}$", key) || key %in% seen) next
    if (key %in% gap) { seen <- c(seen, key); next }
    if (key %in% complete) next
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
    restore_id <- attr(browser$owner, "gulab_erp_last_target", exact = TRUE); if (is.null(restore_id)) restore_id <- browser$tab$get_target_id()
    reader <- function(url, key) {
      tid <- tryCatch(browser$owner$Target$createTarget(url = url, background = TRUE, timeout_ = 10)$targetId, error = function(e) NULL)
      if (is.null(tid)) return("")
      activated <- FALSE
      on.exit({ try(browser$owner$Target$closeTarget(targetId = tid, timeout_ = 3), silent = TRUE); if (activated) try(browser$owner$Target$activateTarget(targetId = restore_id), silent = TRUE) }, add = TRUE)
      text <- ""; req <- strsplit(key, "/", fixed = TRUE)[[1L]][2L]; tab <- gulab_erp_project_tab(browser, tid)
      run <- function() tryCatch(as.character(tab$Runtime$evaluate(expression = gulab_erp_po_extract_js, awaitPromise = TRUE, returnByValue = TRUE, timeout_ = 90)$result$value), error = function(e) if (grepl("inactive", conditionMessage(e), ignore.case = TRUE)) "@@INACTIVE" else "")
      t0 <- gulab_erp_project_clock()
      repeat {
        Sys.sleep(0.6)
        text <- run()
        # PeopleSoft refuses to render a background tab ("tab is inactive"): bring it to the front just for the read, then put the signed-in tab back
        if (identical(trimws(text), "@@INACTIVE") && !activated) { try(browser$owner$Target$activateTarget(targetId = tid), silent = TRUE); activated <- TRUE; Sys.sleep(0.8); text <- run() }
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
    p <- gulab_erp_parse_po_lines(text)
    if (length(p$supplier) && any(nzchar(p$supplier))) found[[keys[i]]] <- p else out$failed <- c(out$failed, keys[i])
  }
  out$records <- gulab_erp_supplier_merge(records, found); out$found <- length(found)
  out
}
