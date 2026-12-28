# Smart table + form components (v1.5.0) for the Requisitions pages: display tables, column rules, status tips / flags,
# request and review forms, people / option inputs, attachment drawer. Callers pass data in; saving is done by order_service.R.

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

# One status per line, several can be ticked together (empty = all requests).
requisition_queue_choices <- function() list(Status = as.list(requisition_statuses), View = as.list(requisition_queue_views))

# Compact "Status: N selected" button + full vertical checkbox popover (www/req-extras.js). The selectize below stays in the page, hidden, as the
# single source of truth: every server-side reader / updateSelectizeInput keeps working, the popover only mirrors and drives it.
requisition_queue_input <- function(id, selected = NULL) {
  box <- function(v) tags$label(class = "req-sf-opt", tags$input(type = "checkbox", value = v), span(v))
  div(class = "req-sf",
    tags$button(type = "button", class = "req-sf-btn", `aria-haspopup` = "true", span(class = "req-sf-label", "Status: All"), span(class = "req-sf-caret", HTML("&#9662;"))),
    div(class = "req-sf-panel", style = "display:none",
      div(class = "req-sf-quick", tags$button(type = "button", `data-q` = "active", "Active"), tags$button(type = "button", `data-q` = "all", "All"), tags$button(type = "button", `data-q` = "clear", "Clear")),
      div(class = "req-sf-list",
        div(class = "req-sf-h", "Status"), lapply(requisition_statuses, box),
        div(class = "req-sf-h", "View"), lapply(requisition_queue_views, box))),
    div(class = "req-sf-native", requisition_queue_selectize(id, selected)))
}

requisition_queue_selectize <- function(id, selected = NULL) selectizeInput(id, NULL, choices = requisition_queue_choices(), selected = selected, multiple = TRUE, width = "100%",
  options = list(placeholder = "All requests", plugins = list("remove_button"), closeAfterSelect = FALSE))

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

requisition_category_guide <- function() {
  tags$details(style = "margin:8px 0 12px", tags$summary("Purchase categories: what should I choose?"),
    tags$dl(lapply(names(requisition_channel_help), function(category) tagList(
      tags$dt(category), tags$dd(requisition_channel_help[[category]])))))
}

# Two-page "copy" icon shown beside a filled-in value; www/req-extras.js does the copying.
gulab_copy_button <- function(value, label = "") tags$button(type = "button", class = "copy-btn", `data-copy` = value, title = paste("Copy", label), `aria-label` = paste("Copy", label),
  HTML('<svg viewBox="0 0 16 16" width="13" height="13" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linejoin="round"><rect x="5.5" y="5.5" width="8" height="9" rx="1.3"/><path d="M10.5 3.5V3a1.3 1.3 0 0 0-1.3-1.3H3.8A1.3 1.3 0 0 0 2.5 3v8.2a1.3 1.3 0 0 0 1.3 1.3H4"/></svg>'))

requisition_detail_fields <- function(row, fields, store = NULL) {
  if ("Lead Time (Days)" %in% fields && is.data.frame(row) && nrow(row) == 1L) { ld <- requisition_lead_time_days(row); row[["Lead Time (Days)"]] <- if (is.finite(ld)) format(ld, nsmall = 1) else "" }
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

# v1.7.1: one human-readable line per request saying whether it has an ERP order yet.
# "Awaiting ERP order" = no ERP number, PO or link; otherwise "ERP <BU/ID> | <status> | received/ordered | PO".
requisition_erp_link_text <- function(df) {
  n <- nrow(df); if (!n) return(character(0))
  col <- function(nm) { x <- if (nm %in% names(df)) as.character(df[[nm]]) else rep("", n); x[is.na(x)] <- ""; trimws(x) }
  erp <- col("ERP Requisition ID"); bu <- col("ERP Business Unit"); st <- col("Status"); po <- col("Purchase Order(s)")
  lk <- col("Linked Orders"); qty <- col("Quantity"); rec <- col("Quantity Received")
  vapply(seq_len(n), function(i) {
    if (st[i] %in% c("Canceled", "Denied") && !nzchar(erp[i])) return("Canceled")
    if (!nzchar(erp[i]) && !nzchar(po[i]) && !nzchar(lk[i])) return("Awaiting ERP order")
    head <- if (nzchar(erp[i])) paste0("ERP ", if (nzchar(bu[i])) paste0(bu[i], "/") else "", erp[i]) else if (nzchar(lk[i])) paste0("In ERP order ", lk[i]) else "PO issued"
    prog <- if (nzchar(qty[i])) paste0((if (nzchar(rec[i])) rec[i] else "0"), "/", qty[i], " received") else ""
    paste(c(head, if (nzchar(st[i])) st[i], prog, if (nzchar(po[i])) paste0("PO ", po[i])), collapse = " | ")
  }, character(1))
}

requisition_erp_cell_callback <- function(display) {
  k <- match("ERP Order", names(display)); if (is.na(k)) return("")
  rd <- match("Request Date", names(display)); ed <- match("Expected Delivery", names(display))
  rd <- if (is.na(rd)) -1L else rd - 1L; ed <- if (is.na(ed)) -1L else ed - 1L
  # v1.9.1 "ERP & PO Tracking": purple "Awaiting ERP - Nd" pill, or bold ERP id + mint PO pill + small progress / ETA line. The cell text stays the searchable source.
  paste0("var erpK=", k - 1L, ",erpRd=", rd, ",erpEd=", ed, ";function erpCells(){table.rows({page:'current'}).every(function(){var d=this.data(),c=$(table.cell(this.index(),erpK).node()),v=String(d[erpK]||'');c.removeClass('req-erp-none req-erp-linked');if(c.data('glDone')===v)return;",
    "if(v==='Awaiting ERP order'){c.addClass('req-erp-none');var rv=erpRd>=0?String(d[erpRd]||'').substr(0,10):'',t=Date.parse(rv),n=isNaN(t)?null:Math.max(0,Math.floor((Date.now()-t)/864e5));c.empty().append($('<span class=\"erp-pill is-wait\"></span>').text('Awaiting ERP'+(n===null?'':' \\u00b7 '+n+'d')));c.data('glDone',v);return;}",
    "if(v&&v!=='Canceled'){c.addClass('req-erp-linked');var p=v.split(' | '),po='',prog='',st='';p.slice(1).forEach(function(x){if(/^PO /.test(x))po=x;else if(/received$/.test(x))prog=x;else st=x;});var eta=erpEd>=0?String(d[erpEd]||'').substr(0,10):'';var sub=[prog,eta?'ETA '+eta:''].filter(Boolean).join(' \\u00b7 ');",
    "var top=$('<div class=\"erp-main\"></div>').append($('<b></b>').text(p[0]));if(po)top.append($('<span class=\"erp-pill is-po\"></span>').text(po));c.empty().append(top);if(sub)c.append($('<div class=\"req-erp-sub\"></div>').text(sub));c.data('glDone',v);}});}",
    "table.off('draw.erpCell').on('draw.erpCell',erpCells);erpCells();")
}

requisition_display <- function(df, store = NULL) {
  df <- requisition_fill_order_dates(df)
  fields <- c("Record ID", "Request Date", "Item Description", "Project", "Total Price", "Quantity", "Requester", "Requisition Originator", "Status", "Priority",
    "Order Date", "Expected Delivery", "Received Date", "Request Category", "Purchase Channel", "Unit of Measure (UOM)", "Supplier / Vendor", "Supplier ID", "Supplier Name", "Ship To", "ERP Requisition ID", "Linked Orders", "Quantity Received", "Purchase Order(s)")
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
  # v1.15.1: Order Operator reads the stored "Requisition Originator" field (same as the Edit request dropdown), never Requester.
  if ("Requisition Originator" %in% names(display)) {
    op <- trimws(sub("\\s*\\([^()]*\\)\\s*$", "", display[["Requisition Originator"]]))
    op[!nzchar(op)] <- "\u2014"
    display[["Requisition Originator"]] <- op
  }
  names(display)[names(display) == "Requisition Originator"] <- "Order Operator"
  names(display)[names(display) == "Request Category"] <- "Request type"
  erp_id <- as.character(df[["ERP Requisition ID"]]);erp_id[is.na(erp_id)] <- ""
  erp_unit <- as.character(df[["ERP Business Unit"]]);erp_unit[is.na(erp_unit)] <- ""
  display[["ERP Requisition"]] <- ifelse(nzchar(trimws(erp_id)),paste0(ifelse(nzchar(trimws(erp_unit)),paste0(erp_unit,"/"),""),erp_id),"")
  display[["ERP Order"]] <- requisition_erp_link_text(df)
  priority <- c("Record ID","Item Description","Requester","Total Price","Status","ERP Order","Priority","Project","ERP Requisition","PO Number","Request Date","Order Date","Quantity","Order Operator")
  display <- display[,c(intersect(priority,names(display)),setdiff(names(display),priority)),drop=FALSE]
  for(nm in intersect(c("Request Date","Order Date","Needed By","Expected Delivery","Received Date"),names(display))) {
    dates <- funding_parse_dates(display[[nm]]);good <- !is.na(dates)
    display[[nm]][good] <- as.character(dates[good])
  }
  names(display) <- make.unique(names(display))
  display
}

# v1.15.0: default view = six stacked columns (Item & Supplier | Requester & Date | Total & Project | Status | ERP & PO | Priority).
# The other business fields stay in the data (More > Columns) and feed the second line of the stacked cells while they are hidden.
requisition_default_columns <- function(columns) intersect(columns,c("Item Description","Requester","Total Price","Status","ERP Order","Priority"))

# Stacked two-line cells for the six-column view. A second line is only drawn while its source column is hidden,
# so ticking a raw column in More > Columns shows that column on its own without duplicating it.
requisition_stack_callback <- function(display) {
  idx <- function(nm) { k <- match(nm, names(display)); if (is.na(k)) -1L else k - 1L }
  cols <- list(item=idx("Item Description"), vendor=idx("Supplier / Vendor"), req=idx("Requester"), date=idx("Request Date"), total=idx("Total Price"),
    qty=idx("Quantity"), proj=idx("Project"), erp=idx("ERP Order"), prio=idx("Priority"), status=idx("Status"))
  paste0("var stk=", jsonlite::toJSON(cols, auto_unbox=TRUE), ";",
    "function stkVis(c){return c>=0&&table.column(c).visible();}",
    "function stkVal(d,c){var x=c<0?'':d[c];return x==null?'':String(x).trim();}",
    "function stkCell(td,mainHtml,mainTxt,subTxt,mono){var $t=$(td);$t.addClass('req-stacked');",
    "if(!$t.children('.req-stack-main').length){$t.children('.req-clamp').contents().appendTo($t);$t.children('.req-clamp').remove();$t.contents().filter(function(){return this.nodeType===3;}).remove();",
    "$t.prepend($('<div class=\"req-stack-main\"></div>'));}",
    "var m=$t.children('.req-stack-main');if(m.attr('data-k')!==mainTxt){mainHtml(m.empty());m.attr('data-k',mainTxt).attr('title',mainTxt);}",
    "var s=$t.children('.req-stack-sub');if(subTxt===null){s.remove();return;}if(!s.length)s=$('<div class=\"req-stack-sub\"></div>').insertAfter(m);s.toggleClass('is-mono',!!mono).text(subTxt||'\u00a0').attr('title',subTxt||'');}",
    "var stkNames={item:'Item & Supplier',req:'Requester & Date',total:'Total & Project',erp:'ERP & PO Tracking'};",
    "function stkHeads(){Object.keys(stkNames).forEach(function(k){var c=stk[k];if(c>=0&&table.column(c).visible()){var h=$(table.column(c).header());h.contents().filter(function(){return this.nodeType===3;}).remove();if(!h.children('.req-head-txt').length)h.prepend('<span class=\"req-head-txt\"></span>');h.children('.req-head-txt').text(stkNames[k]);}});}",
    "function stkRun(){table.rows({page:'current'}).every(function(){var d=this.data(),r=this.index();",
    "if(stkVis(stk.item)){var vend=stkVis(stk.vendor)?null:stkVal(d,stk.vendor);var it=stkVal(d,stk.item);stkCell(table.cell(r,stk.item).node(),function(m){m.text(it);},it,vend);}",
    "if(stkVis(stk.req)){var dt=stkVis(stk.date)?null:stkVal(d,stk.date).substr(0,10);var rq=stkVal(d,stk.req),rs=rq.replace(/\\s*\\([^)]*\\)\\s*$/,'')||rq;stkCell(table.cell(r,stk.req).node(),function(m){m.text(rs);},rq,dt,true);}",
    "if(stkVis(stk.total)){var parts=[];if(!stkVis(stk.qty)&&stkVal(d,stk.qty))parts.push('Qty: '+stkVal(d,stk.qty));if(!stkVis(stk.proj)&&stkVal(d,stk.proj)&&stkVal(d,stk.proj)!=='Unassigned')parts.push(stkVal(d,stk.proj));",
    "var tp=stkVal(d,stk.total);var both=stkVis(stk.qty)&&stkVis(stk.proj);stkCell(table.cell(r,stk.total).node(),function(m){m.append($('<b></b>').text(tp));},tp,both?null:parts.join(' \u00b7 '));}",
    "});stkHeads();}",
    "table.off('draw.reqStack').on('draw.reqStack',stkRun);stkRun();setTimeout(stkRun,300);")
}

requisition_column_rules <- function(display,selected=NULL) {
  columns<-names(display);visible<-if(is.null(selected))requisition_default_columns(columns)else unique(c("Item Description",as.character(selected)))
  visible<-intersect(visible,columns);hidden<-which(!columns %in% visible)-1L;shown<-which(columns %in% visible)-1L
  out<-list();po_col<-which(columns=="PO Number")-1L;if(length(po_col))out<-c(out,list(list(targets=po_col,width="104px")));if(length(hidden))out<-c(out,list(list(targets=hidden,visible=FALSE)))
  if(length(shown))out<-c(out,list(list(targets=shown,visible=TRUE)))
  out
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
    if(policy_allows(store, "inventory.edit")) div(class="record-form-grid req-stock-link",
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

requisition_dashboard_display <- function(df,store=NULL) {
  display <- requisition_display(ensure_requisition_columns(df),store)
  # v1.9.1 six tracking columns: Item | Requester | Status | ERP / PO | Waiting (days since request) | Total
  rd <- if ("Request Date" %in% names(display)) suppressWarnings(as.Date(substr(as.character(display[["Request Date"]]), 1, 10))) else rep(as.Date(NA), nrow(display))
  display[["Waiting"]] <- ifelse(is.na(rd), "", paste0(pmax(0L, as.integer(Sys.Date() - rd)), "d"))
  fields <- c("Item Description","Requester","Status","ERP Order","Waiting","Total Price")
  display[,intersect(fields,names(display)),drop=FALSE]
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

requisition_priority_callback <- function(requests,display,store,ns) {
  column<-which(names(display)=="Priority")-1L
  if(length(column)!=1L)return("")
  allowed<-vapply(seq_len(nrow(requests)),function(i)requisition_is_admin(store)||requisition_can_edit(requests[i,,drop=FALSE],store),logical(1))
  eligible<-as.character(requests[["Record ID"]])[allowed]
  tokens<-stats::setNames(lapply(seq_len(nrow(requests)),function(i)requisition_row_token(requests[i,,drop=FALSE])),as.character(requests[["Record ID"]]))
  paste0("var priorityColumn=",column,",priorityOptions=",jsonlite::toJSON(requisition_priorities),",priorityAllowed=",jsonlite::toJSON(eligible),",priorityTokens=",jsonlite::toJSON(tokens,auto_unbox=TRUE),";",
    "table.off('.reqPriority');function drawPriority(){table.cells(null,priorityColumn).every(function(){var c=this,r=table.row(c.index().row).data(),value=String(c.data());if(priorityAllowed.indexOf(r[0])<0){if(value)$(c.node()).empty().append($('<span class=\"req-priority-tag\"></span>').attr('data-value',value).text($('<div>').html(value).text()));return;}var s=$('<select class=\"req-inline-priority\" aria-label=\"Update priority\"></select>').attr('data-record-id',r[0]).attr('data-value',value);if(priorityOptions.indexOf(value)<0)s.append($('<option>').val(value).text(value||'Choose priority'));priorityOptions.forEach(function(v){s.append($('<option>').val(v).text(v));});s.val(value);$(c.node()).empty().append(s);});}",
    "table.on('mousedown.reqPriority click.reqPriority dblclick.reqPriority','select.req-inline-priority',function(e){e.stopPropagation();});table.on('change.reqPriority','select.req-inline-priority',function(){var s=$(this),id=s.attr('data-record-id'),old=table.cell(s.closest('td')[0]).data(),v=s.val();s.val(old);if(v!==old)Shiny.setInputValue(",jsonlite::toJSON(ns("priority_inline_change"),auto_unbox=TRUE),",{record_id:id,priority:v,token:priorityTokens[id],nonce:Date.now()},{priority:'event'});});drawPriority();table.on('draw.reqPriority',drawPriority);")
}

requisition_inline_admin_callback <- function(requests,display,store,ns) {
  if(!requisition_is_admin(store)) {
    own<-setNames(lapply(seq_len(nrow(requests)),function(i)isTRUE(requisition_can_edit(requests[i,,drop=FALSE],store))),as.character(requests[["Record ID"]]))
    cols<-match(c("Item Description","Total Price","Request Date","Quantity","Requester"),names(display))-1L
    return(paste0("var ownEdit=",jsonlite::toJSON(own,auto_unbox=TRUE),",ownCols=",jsonlite::toJSON(cols[!is.na(cols)]),",ownBtn=",jsonlite::toJSON(ns("edit_request"),auto_unbox=TRUE),";",
      "function ownMark(){table.rows().every(function(){var d=this.data(),i=this.index();if(d&&ownEdit[String(d[0])])ownCols.forEach(function(c){var n=table.cell(i,c).node();if(n)$(n).attr('title','Double-click this row to edit your request (until it is Approved)').addClass('req-own-editable').css('border-bottom','1px dashed #9db0e8');});});}",
      "table.off('.ownEdit');table.on('dblclick.ownEdit','tbody tr',function(){var d=table.row(this).data();if(d&&ownEdit[String(d[0])])setTimeout(function(){var b=document.getElementById(ownBtn);if(b)b.click();},500);});table.on('draw.ownEdit',ownMark);ownMark();"))
  }
  columns<-setNames(match(c("Total Price","ERP Order"),names(display))-1L,c("total","erp"))
  tokens<-setNames(lapply(seq_len(nrow(requests)),function(i)requisition_row_token(requests[i,,drop=FALSE])),as.character(requests[["Record ID"]]))
  values<-setNames(lapply(seq_len(nrow(requests)),function(i){row<-requests[i,,drop=FALSE];known<-nzchar(requisition_value(row,"Total Price"))||nzchar(requisition_value(row,"Price Per UOM"));list(total=if(known)as.character(requisition_amounts(row)[1L])else"",erp=requisition_capture_reference(requisition_value(row,"ERP Requisition ID"),requisition_value(row,"ERP Business Unit"))$display)}),as.character(requests[["Record ID"]]))
  paste0("var adminColumns=",jsonlite::toJSON(as.list(columns),auto_unbox=TRUE),",adminTokens=",jsonlite::toJSON(tokens,auto_unbox=TRUE),",adminValues=",jsonlite::toJSON(values,auto_unbox=TRUE),";",
    "var adminNode=table.table().node();if(adminNode._adminEditGuard)['mousedown','click'].forEach(function(t){adminNode.removeEventListener(t,adminNode._adminEditGuard,true);});adminNode._adminEditGuard=function(e){var td=$(e.target).closest('td');if(!td.length)return;var ix=table.cell(td[0]).index();if(ix&&(ix.column===adminColumns.total||ix.column===adminColumns.erp)){e.stopImmediatePropagation();e.stopPropagation();}};['mousedown','click'].forEach(function(t){adminNode.addEventListener(t,adminNode._adminEditGuard,true);});",
    "table.off('.adminInline');table.on('dblclick.adminInline','tbody td',function(e){var cell=table.cell(this),ix=cell.index();if(!ix)return;var key=ix.column===adminColumns.total?'total':ix.column===adminColumns.erp?'erp':null;if(!key)return;e.stopImmediatePropagation();e.stopPropagation();var td=$(this);if(td.find('input').length)return;var r=table.row(ix.row).data(),id=String(r[0]),old=adminValues[id][key]||'',html=td.html(),input=$('<input type=\"text\" class=\"req-admin-inline-editor\" autocomplete=\"off\">').attr('aria-label',key==='total'?'Edit Total Price':'Edit ERP Requisition').attr('placeholder',key==='total'?'Total USD':'30000/9300315602').css({width:'100%',minWidth:'150px',padding:'5px',border:'1px solid #3157d5',borderRadius:'5px'}).val(old),done=false;td.empty().append(input);function finish(save){if(done)return;done=true;var value=input.val();td.html(html);if(save&&value!==old)Shiny.setInputValue(",jsonlite::toJSON(ns("admin_inline_change"),auto_unbox=TRUE),",{record_id:id,field:key,value:value,token:adminTokens[id],nonce:Date.now()},{priority:'event'});}input.on('mousedown click dblclick',function(x){x.stopPropagation();});input.on('keydown',function(x){if(x.key==='Enter'){x.preventDefault();finish(true);}if(x.key==='Escape'){x.preventDefault();finish(false);}});input.on('blur',function(){finish(true);});input.trigger('focus').trigger('select');});",
    "[adminColumns.total,adminColumns.erp].forEach(function(c){if(c>=0)table.cells(null,c).nodes().to$().attr('title','Double-click to edit. Enter saves; Escape cancels.').addClass('req-admin-editable');});",
    if(isTRUE(tryCatch(identical(as.character(store$access_profile()$role),"Super_Admin"),error=function(e)FALSE)))paste0("table.off('.superRow');table.on('dblclick.superRow','tbody tr',function(e){var td=$(e.target).closest('td');if(!td.length||$(e.target).closest('input,select,a,button,textarea').length)return;var ix=table.cell(td[0]).index();if(!ix||ix.column===adminColumns.total||ix.column===adminColumns.erp)return;var tries=16;(function go(){var b=document.getElementById(",jsonlite::toJSON(ns("review"),auto_unbox=TRUE),");if(b)b.click();else if(--tries>0)setTimeout(go,250);})();});") else "")
}

requisition_project_usage_card <- function(store,requests,ns) {
  if(!policy_allows(store, "funding.view"))return(tagList(tags$style(HTML(paste0("/* req-metrics-3col */ #main_page.gulab-list-page #", ns("metrics"), "{grid-template-columns:repeat(3,minmax(0,1fr))}"))),metric_card("Received / completed",sum(as.character(requests$Status) %in% requisition_completed),"Delivered or closed","teal")))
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

req_att_remove_ui <- function(ns, row) {
  f <- req_att_files(row); if (!length(f)) return(NULL)
  checkboxGroupInput(ns("review_att_remove"), "Existing attachments: tick to remove", choices = f)
}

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
    div(style = "margin-top:8px", requisition_detail_fields(row, c("Purchase Order(s)", "PO Date", "PO Status", "Supplier ID", "Supplier Name", "PO Dispatched At", "Received At", "Lead Time (Days)"))),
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


# ---- Merged-request visibility (v1.6.15) ----------------------------------------------------------------------
# All relations come from the single Requisitions sheet. For every row we compute:
#   out  = rows it points to (Linked Orders holding an ERP key, ERP id or Record ID)
#   inn  = rows that point to it
#   same = other rows with the same ERP Business Unit + Requisition ID, or the same Merged Group
requisition_relations <- function(df) {
  n <- nrow(df)
  empty <- function() rep(list(integer()), n)
  rel <- list(out = empty(), inn = empty(), same = empty())
  if (!n) return(rel)
  col <- function(nm) { x <- if (nm %in% names(df)) as.character(df[[nm]]) else rep("", n); x[is.na(x)] <- ""; trimws(x) }
  erp <- col("ERP Requisition ID"); ids <- col("Record ID"); groups <- col("Merged Group")
  keys <- ifelse(nzchar(erp), paste0(ifelse(nzchar(col("ERP Business Unit")), paste0(col("ERP Business Unit"), "/"), ""), erp), "")
  links <- lapply(col("Linked Orders"), requisition_link_split)
  for (m in which(lengths(links) > 0L)) {
    l <- links[[m]]
    hit <- setdiff(which((nzchar(keys) & keys %in% l) | (nzchar(erp) & erp %in% l) | (nzchar(ids) & ids %in% l)), m)
    rel$out[[m]] <- hit
    for (j in hit) rel$inn[[j]] <- c(rel$inn[[j]], m)
  }
  by_key <- split(seq_len(n)[nzchar(keys)], keys[nzchar(keys)])
  by_grp <- split(seq_len(n)[nzchar(groups)], groups[nzchar(groups)])
  for (i in seq_len(n)) {
    mem <- c(if (nzchar(keys[i])) by_key[[keys[i]]], if (nzchar(groups[i])) by_grp[[groups[i]]])
    rel$same[[i]] <- setdiff(unique(mem), i)
  }
  rel
}

# Per-request pieces shared by the table badges and the drawer cards.
requisition_merge_text <- function(df, idx, what) {
  x <- if (what %in% names(df)) as.character(df[[what]][idx]) else rep("", length(idx)); x[is.na(x)] <- ""; trimws(x)
}

# Badges for the table: list(Record ID = list(m = merged-request badge, e = ERP-order badge)); each badge is list(text, tip).
requisition_merge_badges <- function(df, store = NULL) {
  n <- nrow(df); if (!n) return(list())
  rel <- requisition_relations(df)
  g <- function(nm, idx = seq_len(n)) requisition_merge_text(df, idx, nm)
  st <- g("Status"); id <- g("Record ID"); erp <- g("ERP Requisition ID"); lk <- g("Linked Orders")
  rid <- if (".row_id" %in% names(df)) as.integer(df$.row_id) else rep(NA_integer_, n)
  # v1.7.0 inline sub-chips: one clickable chip per linked record; chips open the drawer on that record's .row_id
  chip_set <- function(idx, label) { idx <- utils::head(idx, 4L); lapply(seq_along(idx), function(k) list(label = label[k], row = rid[idx[k]])) }
  out <- list()
  for (i in seq_len(n)) {
    if (!nzchar(id[i])) next
    b <- list()
    if (st[i] == "Merged") {
      tg <- rel$out[[i]]
      if (length(tg)) {
        lab <- unique(ifelse(nzchar(erp[tg]), erp[tg], id[tg]))
        eta <- g("Expected Delivery", tg); eta[!nzchar(eta)] <- "n/a"
        stt <- st[tg]; stt[!nzchar(stt)] <- "no status"
        tip <- paste0("Merged into ", ifelse(nzchar(erp[tg]), "ERP order ", "request "), ifelse(nzchar(erp[tg]), erp[tg], id[tg]), "\nStatus: ", stt, "\nExpected delivery: ", eta)
        b$m <- list(text = paste0("\u21b3 ", paste(lab, collapse = ", ")), tip = paste(tip, collapse = "\n\n"))
        b$s <- chip_set(tg, ifelse(nzchar(erp[tg]), paste0(erp[tg], " (", id[tg], ")"), id[tg]))
      } else if (nzchar(lk[i])) {
        b$m <- list(text = paste0("\u21b3 ", paste(requisition_link_split(lk[i]), collapse = ", ")), tip = paste0("Linked order(s): ", lk[i], "\nNot found in this table."))
      }
    } else if (nzchar(erp[i])) {
      inc <- sort(unique(c(rel$inn[[i]], rel$same[[i]])))
      if (length(inc)) {
        who <- requisition_person_labels(g("Requester", inc), store)
        orig <- g("Original Item Description", inc); orig[!nzchar(orig)] <- g("Item Description", inc)[!nzchar(orig)]
        shown <- utils::head(seq_along(inc), 12L)
        tip <- paste0(id[inc][shown], " \u00b7 ", ifelse(nzchar(who[shown]), who[shown], "?"), " \u00b7 ", substr(orig[shown], 1L, 70L))
        if (length(inc) > 12L) tip <- c(tip, paste0("... and ", length(inc) - 12L, " more"))
        if (length(inc) >= 2L) b$e <- list(text = paste0("Merged: ", length(inc), if (length(inc) == 1L) " req" else " reqs"), tip = paste(tip, collapse = "\n"))
        b$s <- chip_set(inc, paste0(id[inc], ifelse(nzchar(who), paste0(" (", sub("\\s*\\([^()]*\\)$", "", who), ")"), "")))
        if (length(inc) > 4L) b$more <- length(inc) - 4L
      } else if (!st[i] %in% c("Canceled", "Denied")) b$link <- TRUE
    }
    if (length(b)) out[[id[i]]] <- b
  }
  out
}

requisition_merge_badge_callback <- function(df, display, store = NULL, jump_input = "", link_ok = FALSE) {
  ic <- match("Record ID", names(display)); if (is.na(ic)) return("")
  map <- tryCatch(requisition_merge_badges(df, store), error = function(e) list())
  if (!link_ok) map <- Filter(length, lapply(map, function(b) { b$link <- NULL; b }))
  if (!length(map)) return("")
  idx <- function(nm) { k <- match(nm, names(display)); if (is.na(k)) -1L else k - 1L }
  paste0("if(window.gulabMergeBadges){window.gulabMergeBadges(table,", as.character(jsonlite::toJSON(map, auto_unbox = TRUE)), ",",
    ic - 1L, ",", idx("Status"), ",", idx("ERP Requisition"), ",", idx("Item Description"), ",", jsonlite::toJSON(jump_input, auto_unbox = TRUE), ");}")
}

# v1.8.3: "1. Lab Requested -> 2. ERP Ordered [id / PO] -> 3. Received" for one request (data frame of 1 row).
requisition_stage_line <- function(row) {
  g <- function(nm) { x <- if (nm %in% names(row)) as.character(row[[nm]][1]) else ""; if (is.na(x)) "" else trimws(x) }
  erp <- g("ERP Requisition ID"); po <- g("Purchase Order(s)"); st <- g("Status"); lk <- g("Linked Orders")
  ordered <- nzchar(erp) || nzchar(po) || nzchar(lk)
  got <- st %in% c("Received", "PO(s) Completed", "Completed")
  ref <- paste(c(if (nzchar(erp)) erp else if (nzchar(lk)) lk, if (nzchar(po)) paste0("PO ", po)), collapse = " / ")
  div(class = "req-stage-line",
    span(class = "st is-on", "1. Lab Requested"), span(class = "sep", "\u2192"),
    if (ordered) span(class = "st is-on", paste0("2. ERP Ordered", if (nzchar(ref)) paste0(" [", ref, "]") else ""))
    else span(class = "st is-wait", "2. Awaiting ERP order"),
    span(class = "sep", "\u2192"), span(class = paste("st", if (got) "is-on"), "3. Received"))
}

# Always-visible relationship card for the drawer. Jump links send the target's .row_id to input$drawer_jump_id.
requisition_relation_card <- function(df, row, ns, store = NULL) {
  i <- match(row$.row_id[1], df$.row_id); if (is.na(i)) return(NULL)
  card <- requisition_relation_card_body(df, row, ns, store, i)
  if (is.null(card)) return(div(class = "req-rel-card", requisition_stage_line(df[i, , drop = FALSE])))
  tagList(div(style = "margin:0 0 6px", requisition_stage_line(df[i, , drop = FALSE])), card)
}
requisition_relation_card_body <- function(df, row, ns, store = NULL, i) {
  rel <- requisition_relations(df)
  g <- function(nm, idx) requisition_merge_text(df, idx, nm)
  jump <- function(idx, label, cls) tags$button(type = "button", class = cls,
    onclick = sprintf("Shiny.setInputValue('%s',%s,{priority:'event'})", ns("drawer_jump_id"), as.integer(df$.row_id[idx])), label)
  req_line <- function(j) div(class = "req-rel-row",
    tags$b(g("Record ID", j)), span(class = "req-rel-desc", { d <- g("Original Item Description", j); if (!nzchar(d)) d <- g("Item Description", j); d }),
    span(class = "req-rel-meta", requisition_person_labels(g("Requester", j), store)), jump(j, "View", "req-rel-view"))
  if (identical(g("Status", i), "Merged")) {
    tg <- rel$out[[i]]
    sib <- setdiff(unique(c(unlist(rel$inn[tg]), rel$same[[i]])), c(i, tg))
    return(div(class = "req-rel-card is-merged",
      div(class = "req-rel-title", "Merged into an ERP order"),
      if (length(tg)) lapply(tg, function(t) div(class = "req-rel-target",
        tags$b(paste0(g("ERP Business Unit", t), if (nzchar(g("ERP Business Unit", t))) "/" else "", g("ERP Requisition ID", t), if (!nzchar(g("ERP Requisition ID", t))) g("Record ID", t) else "")),
        span(class = "req-rel-meta", paste0("Status: ", if (nzchar(g("Status", t))) g("Status", t) else "n/a")),
        span(class = "req-rel-meta", paste0("PO: ", if (nzchar(g("Purchase Order(s)", t))) g("Purchase Order(s)", t) else "n/a")),
        span(class = "req-rel-meta", paste0("Expected delivery: ", if (nzchar(g("Expected Delivery", t))) g("Expected Delivery", t) else "n/a")),
        jump(t, "Open ERP Order", "btn btn-primary-soft btn-sm")))
      else div(class = "req-rel-target", tags$b(g("Linked Orders", i)), span(class = "req-rel-meta", "This order is not in the table yet.")),
      if (length(sib)) tagList(div(class = "req-rel-sub", paste0("Also merged into this order (", length(sib), ")")), lapply(sib, req_line))))
  }
  inc <- sort(unique(c(rel$inn[[i]], rel$same[[i]])))
  if (!length(inc)) {
    txt <- requisition_erp_link_text(df[i, , drop = FALSE])
    if (identical(txt, "Canceled")) return(NULL)
    linked <- !identical(txt, "Awaiting ERP order")
    erp <- g("ERP Requisition ID", i); po <- g("Purchase Order(s)", i); q <- g("Quantity", i); qr <- g("Quantity Received", i)
    return(div(class = paste("req-rel-card is-request", if (linked) "is-linked"),
      div(class = "req-rel-title", if (linked) "Request linked to an ERP order" else "Request - not ordered in ERP yet"),
      if (linked) div(class = "req-rel-target",
        tags$b(if (nzchar(erp)) paste0(g("ERP Business Unit", i), if (nzchar(g("ERP Business Unit", i))) "/" else "", erp) else g("Linked Orders", i)),
        span(class = "req-rel-meta", paste0("Order status: ", if (nzchar(g("Status", i))) g("Status", i) else "n/a")),
        span(class = "req-rel-meta", paste0("Received: ", if (nzchar(qr)) qr else "0", if (nzchar(q)) paste0(" / ", q) else "")),
        span(class = "req-rel-meta", paste0("PO: ", if (nzchar(po)) po else "n/a")))
      else div(class = "req-rel-target", span(class = "req-rel-meta", "No ERP requisition or PO number yet. An admin must place this order in ERP and link it here."))))
  }
  tot <- currency_text(requisition_amounts(df[inc, , drop = FALSE]))
  tot[!nzchar(g("Total Price", inc)) & !nzchar(g("Price Per UOM", inc))] <- ""
  div(class = "req-rel-card is-erp",
    div(class = "req-rel-title", paste0("Included Requests (", length(inc), ")")),
    lapply(seq_along(inc), function(k) { j <- inc[k]
      div(class = "req-rel-row", tags$b(g("Record ID", j)),
        span(class = "req-rel-desc", { d <- g("Original Item Description", j); if (!nzchar(d)) d <- g("Item Description", j); d }),
        span(class = "req-rel-meta", requisition_person_labels(g("Requester", j), store)),
        span(class = "req-rel-meta", tot[k]),
        span(class = "req-rel-meta", if (nzchar(g("ERP Line", j))) paste0("Line ", g("ERP Line", j)) else ""),
        jump(j, "View", "req-rel-view")) }))
}
