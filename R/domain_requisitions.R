# Gu Lab requisition domain logic (v1.6.11): Shiny-free capture parsers moved verbatim from module_requisitions.R.
# No input/output/session use; names and signatures unchanged.

requisition_capture_word_boxes <- function(path) {
  mode<-requisition_capture_ocr_mode()
  if(mode=="tesseract executable") {
    base<-tempfile();on.exit(unlink(paste0(base,c(".tsv",".log"))),add=TRUE)
    status<-system2(gulab_ocr_executable(),c(shQuote(path),shQuote(base),"-l","eng","--psm","3","tsv"),stdout=FALSE,stderr=paste0(base,".log"),timeout=30)
    if(status!=0L||!file.exists(paste0(base,".tsv")))return(NULL)
    words<-read.delim(paste0(base,".tsv"),quote="",comment.char="",fill=TRUE,stringsAsFactors=FALSE,check.names=FALSE)
  }else if(mode=="R tesseract"&&"ocr_data"%in%getNamespaceExports("tesseract")) {
    data<-tesseract::ocr_data(path,engine=tesseract::tesseract("eng",options=list(tessedit_pageseg_mode=3)))
    boxes<-strsplit(as.character(data$bbox),",",fixed=TRUE)
    if(!length(boxes)||any(lengths(boxes)!=4L))return(NULL)
    boxes<-matrix(as.numeric(unlist(boxes)),ncol=4L,byrow=TRUE)
    words<-data.frame(text=data$word,conf=data$confidence,left=boxes[,1],top=boxes[,2],width=boxes[,3]-boxes[,1],height=boxes[,4]-boxes[,2],stringsAsFactors=FALSE)
  }else return(NULL)
  required<-c("text","left","top","width","height")
  if(!all(required%in%names(words)))return(NULL)
  words$text<-trimws(as.character(words$text));words<-words[!is.na(words$text)&nzchar(words$text)&words$width>0&words$height>0,,drop=FALSE]
  if(!nrow(words))return(NULL)
  words
}
requisition_capture_layout_text <- function(words,origin="Screenshot OCR",strict_items=FALSE) {
  if(is.null(words)||!nrow(words))return("")
  key<-function(x)tolower(gsub("[^A-Za-z0-9]","",x))
  words$cy<-words$top+words$height/2;words$cx<-words$left+words$width/2
  words<-words[order(words$cy,words$left),,drop=FALSE]
  tolerance<-max(6,median(words$height)*1.1)
  group<-integer(nrow(words));centers<-numeric()
  for(i in seq_len(nrow(words))) {
    if(!length(centers)||abs(words$cy[i]-tail(centers,1))>tolerance)centers<-c(centers,words$cy[i])
    group[i]<-length(centers)
    centers[group[i]]<-median(words$cy[group==group[i]])
  }
  rows<-lapply(split(words,group),function(row)row[order(row$left),,drop=FALSE])
  row_text<-vapply(rows,function(row)paste(row$text,collapse=" "),character(1))
  if(!any(grepl("Requisition Name",row_text,ignore.case=TRUE))||!any(grepl("Item Description",row_text,ignore.case=TRUE)))return("")
  # Match complete header phrases; choose the longest at each word position.
  headings<-function(row,aliases) {
    lookup<-unlist(aliases,use.names=FALSE);owners<-rep(names(aliases),lengths(aliases))
    out<-list();i<-1L
    while(i<=nrow(row)) {
      found<-FALSE
      for(count in rev(seq_len(min(5L,nrow(row)-i+1L)))) {
        at<-match(key(paste(row$text[seq.int(i,i+count-1L)],collapse=" ")),key(lookup))
        if(!is.na(at)) {
          out[[length(out)+1L]]<-list(name=owners[at],first=i,last=i+count-1L,left=row$left[i],right=max(row$left[seq.int(i,i+count-1L)]+row$width[seq.int(i,i+count-1L)]))
          i<-i+count;found<-TRUE;break
        }
      }
      if(!found)i<-i+1L
    }
    out
  }
  values<-list();put<-function(name,value) {
    value<-trimws(value);if(!nzchar(value)||startsWith(name,"."))return()
    if(name%in%c("ERP Requisition ID","ERP Business Unit","Requester","PC Business Unit","Department","Fund","Project","Activity"))value<-sub("[.,:;]+$","",value)
    if(name=="Project"&&!is.null(values[[name]])&&nzchar(values[[name]]))values[[name]]<<-paste(values[[name]],value,sep=" / ")else if(is.null(values[[name]])||!nzchar(values[[name]]))values[[name]]<<-value
  }
  summary_aliases<-list(`ERP Business Unit`="Business Unit",`ERP Requisition ID`="Requisition ID",`ERP Requisition Name`="Requisition Name",`ERP Requisition Date`="Date",Status="Request State",Requester="Requested For",`ERP Requisition Type`=c("Requisition Type","Req n Type","Req Type"),`Header Total`="Total Amount",`.balance`="Pre-Encumbrance Balance",`.custom`="Header Custom Fields")
  line_at<-which(grepl("Item Description",row_text,ignore.case=TRUE))[1L]
  for(row in rows[seq_len(max(0L,line_at-1L))]) {
    heads<-headings(row,summary_aliases)
    for(j in seq_along(heads)) {
      h<-heads[[j]];end<-if(j<length(heads))heads[[j+1L]]$first-1L else nrow(row)
      if(end>h$last)put(h$name,paste(row$text[seq.int(h$last+1L,end)],collapse=" "))
    }
  }
  line_aliases<-list(`ERP Line`="Line",`Item Description`="Item Description",`.source`="Source Status",`.amount_only`="Amount Only",Quantity="Quantity",`Unit Price`="Price",Status="Status",`Total Price`="Total")
  line_heads<-headings(rows[[line_at]],line_aliases)
  if(!all(c("Item Description","Quantity","Total Price")%in%vapply(line_heads,`[[`,character(1),"name")))return("")
  extract_cells<-function(row,heads) {
    left<-vapply(heads,`[[`,numeric(1),"left");right<-vapply(heads,`[[`,numeric(1),"right")
    edges<-if(length(heads)>1L)(head(right,-1L)+tail(left,-1L))/2 else numeric()
    bounds<-c(-Inf,edges,Inf)
    out<-list()
    for(j in seq_along(heads)) {
      cell<-row[row$cx>=bounds[j]&row$cx<bounds[j+1L],,drop=FALSE]
      cell<-cell[!grepl("^[=|]+$",cell$text),,drop=FALSE]
      if(heads[[j]]$name=="ERP Line"&&("conf"%in%names(cell))&&any(cell$conf<70))next
      out[[heads[[j]]$name]]<-paste(cell$text,collapse=" ")
    }
    out
  }
  next_rows<-seq.int(line_at+1L,length(rows))
  if(strict_items) {
    candidates<-lapply(rows[next_rows],extract_cells,heads=line_heads)
    count<-sum(vapply(candidates,function(x)grepl("^[0-9]+$",requisition_text(x[["ERP Line"]]))&&nzchar(requisition_text(x[["Item Description"]]))&&is.finite(requisition_capture_number(x$Quantity))&&is.finite(requisition_capture_number(x[["Total Price"]]))&&requisition_text(x$Status)%in%requisition_statuses,logical(1)))
    if(count>1L)stop("This PDF contains several item lines. Print one expanded item and its accounting details at a time.")
  }
  stops<-next_rows[grepl("Line Custom Fields|Shipping Line|Accounting Lines",row_text[next_rows],ignore.case=TRUE)]
  end<-if(length(stops))stops[1L]-1L else line_at+1L
  candidates<-if(end>line_at)seq.int(line_at+1L,end)else integer()
  item_rows<-list()
  for(i in candidates) {
    cells<-extract_cells(rows[[i]],line_heads)
    if(nzchar(requisition_text(cells[["Item Description"]]))&&is.finite(requisition_capture_number(cells$Quantity)))item_rows[[length(item_rows)+1L]]<-cells
  }
  if(length(item_rows)>1L)stop("This screenshot contains several item lines. Import one item line at a time, keeping its accounting details visible.")
  if(length(item_rows)!=1L)return("")
  continuation<-vapply(candidates,function(i){cell<-extract_cells(rows[[i]],line_heads);if(!is.finite(requisition_capture_number(cell$Quantity))&&!nzchar(requisition_text(cell$Status))&&!nzchar(requisition_text(cell[["ERP Line"]])))requisition_text(cell[["Item Description"]])else""},character(1))
  if(any(nzchar(continuation)))item_rows[[1L]][["Item Description"]]<-paste(c(item_rows[[1L]][["Item Description"]],continuation[nzchar(continuation)]),collapse=" ")
  header_state<-requisition_text(values$Status)
  for(name in names(item_rows[[1L]]))put(name,item_rows[[1L]][[name]])
  line_state<-requisition_normalize_status(requisition_text(item_rows[[1L]]$Status));if(nzchar(line_state)&&!line_state%in%requisition_statuses)gulab_register_erp_status(line_state)
  if(line_state%in%requisition_statuses)values$Status<-if(header_state=="Canceled"||line_state=="Canceled")"Canceled"else if(header_state=="Denied"||line_state=="Denied")"Denied"else line_state
  if(nzchar(header_state)&&header_state!=requisition_text(values$Status))values[["ERP Header State"]]<-header_state
  accounting_aliases<-list(`Operating Unit`="Oper Unit",Fund="Fund",Department="Dept",`PC Business Unit`="PC Bus Unit",Project="Project",Activity="Activity",`.source_type`="Source Type",`.category`="Category",`.subcategory`="Subcategory",`.cost_share`="Cost Share")
  account_at<-which(grepl("Project",row_text,ignore.case=TRUE)&grepl("Fund|PC Bus Unit",row_text,ignore.case=TRUE))
  for(at in account_at) {
    heads<-headings(rows[[at]],accounting_aliases)
    if(!"Project"%in%vapply(heads,`[[`,character(1),"name")||at>=length(rows))next
    for(i in seq.int(at+1L,length(rows))) {
      cells<-extract_cells(rows[[i]],heads)
      if(!grepl("(?<![0-9])[0-9]{7}(?![0-9])",requisition_text(cells$Project),perl=TRUE))next
      for(name in names(cells))put(name,cells[[name]])
    }
  }
  delivery_aliases<-list(`ERP Ship To`=c("Ship To","ShipTo"),`Deliver To`="Attention To",`Expected Delivery`="Due Date",`.quantity`="Quantity",`.price`="Price",`.adjust`="Price Adjustment",`.comments`="Ship To Comments")
  for(i in next_rows) {
    row<-rows[[i]];heads<-headings(row,delivery_aliases)
    for(j in seq_along(heads)) {
      h<-heads[[j]];end<-if(j<length(heads))heads[[j+1L]]$first-1L else nrow(row)
      if(end>h$last)put(h$name,paste(row$text[seq.int(h$last+1L,end)],collapse=" "))
    }
    if(grepl("^Comment 1:",row_text[i]))put("Delivery Location",sub("^Comment 1:[ ]*","",row_text[i]))
  }
  aliases<-c(`ERP Business Unit`="Business Unit",`ERP Requisition ID`="Requisition ID",`ERP Requisition Name`="Requisition Name",`ERP Requisition Date`="Requisition Date",`Header Total`="Total Amount",`Unit Price`="Unit Price",`ERP Line`="ERP Line",`ERP Ship To`="Ship To",`Deliver To`="Attention To")
  canonical<-vapply(names(values),function(name)paste0(if(name%in%names(aliases))aliases[[name]]else name,": ",values[[name]]),character(1))
  paste(c(paste("ERP import source:",origin),canonical,"Original page text (for review):",row_text),collapse="\n")
}

requisition_capture_pdf_words<-function(path) {
  if(requireNamespace("pdftools",quietly=TRUE)&&isTRUE(pdftools::poppler_config()$has_pdf_data)) {
    pages<-suppressMessages(pdftools::pdf_data(path));if(length(pages)>20L)stop("Use a PDF with at most 20 pages for one requisition item.")
    out<-list();offset<-0
    for(page in pages)if(nrow(page)){
      out[[length(out)+1L]]<-data.frame(text=page$text,left=page$x,top=page$y+offset,width=page$width,height=page$height,conf=100,stringsAsFactors=FALSE)
      offset<-offset+max(page$y+page$height)+50
    }
    return(dplyr::bind_rows(out))
  }
  exe<-gulab_pdf_executable()
  if(nzchar(exe)) {
    out<-tempfile(fileext=".html");log<-tempfile();on.exit(unlink(c(out,log)),add=TRUE)
    code<-system2(exe,c("-bbox",shQuote(path),shQuote(out)),stdout=FALSE,stderr=log,timeout=30)
    if(code!=0L||!file.exists(out))stop("PDF positions could not be read.")
    lines<-readLines(out,encoding="UTF-8",warn=FALSE);offset<-0;bottom<-0;page_count<-0L;words<-list()
    decode<-function(x){for(k in c('&quot;','&apos;','&lt;','&gt;','&amp;'))x<-gsub(k,switch(k,'&quot;'='"','&apos;'="'",'&lt;'='<','&gt;'='>','&amp;'='&'),x,fixed=TRUE);x}
    for(line in lines) {
      if(grepl('<page ',line,fixed=TRUE)){page_count<-page_count+1L;if(page_count>20L)stop("Use a PDF with at most 20 pages.");offset<-bottom+50}
      if(!grepl('<word ',line,fixed=TRUE))next
      attr<-function(name)as.numeric(sub(paste0('.*',name,'="([0-9.-]+)".*'),'\\1',line))
      x<-attr('xMin');y<-attr('yMin');right<-attr('xMax');end<-attr('yMax')
      text<-decode(sub('.*<word[^>]*>(.*)</word>.*','\\1',line))
      words[[length(words)+1L]]<-data.frame(text=text,left=x,top=y+offset,width=right-x,height=end-y,conf=100,stringsAsFactors=FALSE)
      bottom<-max(bottom,end+offset)
    }
    return(dplyr::bind_rows(words))
  }
  # Native text fallback retains physical character positions, without OCR.
  lines<-strsplit(gulab_pdf_native_text(path),"\n",fixed=TRUE)[[1L]];out<-list()
  for(i in seq_along(lines)) {
    at<-gregexpr("\\S+",lines[i],perl=TRUE)[[1L]];if(at[1L]<0)next
    size<-attr(at,"match.length")
    out[[length(out)+1L]]<-data.frame(text=regmatches(lines[i],list(at))[[1L]],left=at*8,top=i*20,width=size*8,height=12,conf=100,stringsAsFactors=FALSE)
  }
  dplyr::bind_rows(out)
}

requisition_capture_web_text<-function(rows,plain="") {
  if(length(rows)>1000L)stop("Copy one expanded item and its accounting details, rather than many orders.")
  labels<-c(requisition_capture_labels,list(`ERP Requisition Date`="Date",`ERP Line`="Line",`.source`="Source Status",`.amount`="Amount Only",`.balance`="Pre-Encumbrance Balance",`.cost`="Cost Share",`.category`="Category",`.subcategory`="Subcategory",`.type`="Source Type"))
  keys<-unlist(labels,use.names=FALSE);owners<-rep(names(labels),lengths(labels))
  key<-function(x)tolower(gsub("[^[:alnum:]]","",x))
  lookup<-function(x){i<-match(key(x),key(keys));if(is.na(i))""else owners[i]}
  values<-list();header<-NULL;items<-list()
  put<-function(n,v){v<-trimws(v);if(!nzchar(v)||!nzchar(n)||startsWith(n,"."))return();if(n=="Project"&&!is.null(values[[n]]))values[[n]]<<-paste(values[[n]],v,sep=" / ")else if(is.null(values[[n]])||!nzchar(values[[n]]))values[[n]]<<-v}
  for(row in rows) {
    cells<-as.character(unlist(row,use.names=FALSE));cells[is.na(cells)]<-"";cells<-gsub("[\\r\\n\\t]+"," ",cells,perl=TRUE)
    if(!length(cells))next
    names<-vapply(cells,lookup,character(1))
    is_header<-sum(nzchar(names))>=3L&&(("Item Description"%in%names&&"Quantity"%in%names)||("Project"%in%names&&any(c("Fund","Department","PC Business Unit")%in%names)))
    if(is_header){header<-names;next}
    if(!is.null(header)&&length(cells)>=length(header)-1L&&sum(nzchar(names))<2L) {
      part<-list();for(i in which(nzchar(header)))if(i<=length(cells))part[[header[i]]]<-cells[i]
      if("Item Description"%in%header&&is.finite(requisition_capture_number(part$Quantity))&&nzchar(requisition_text(part[["Item Description"]]))) {
        at<-which(header=="Quantity")[1L]
        if(at<length(cells)&&at<length(header)&&!nzchar(header[at+1L])&&grepl("^[A-Za-z]+$",cells[at+1L]))part$Quantity<-paste(part$Quantity,cells[at+1L])
        items[[length(items)+1L]]<-part
      }else if("Project"%in%header&&grepl("^[0-9]{7}$",requisition_text(part$Project)))for(n in names(part))put(n,part[[n]])
      next
    }
    header<-NULL
    for(i in seq_along(cells))if(nzchar(names[i])&&i<length(cells)&&!nzchar(names[i+1L]))put(names[i],cells[i+1L])
  }
  if(length(items)>1L)stop("The copied table contains several items. Copy one item line with its requisition header and accounting details.")
  header_state<-requisition_text(values$Status)
  if(length(items)) {
    for(n in names(items[[1L]]))put(n,items[[1L]][[n]])
    line_state<-requisition_normalize_status(requisition_text(items[[1L]]$Status))
    if(line_state%in%requisition_statuses)values$Status<-if(header_state=="Canceled"||line_state=="Canceled")"Canceled"else if(header_state=="Denied"||line_state=="Denied")"Denied"else line_state
    if(nzchar(header_state)&&header_state!=requisition_text(values$Status))values[["ERP Header State"]]<-header_state
  }
  if(!length(values))return(plain)
  aliases<-c(`ERP Requisition Name`="Requisition Name",`ERP Requisition Date`="Requisition Date",`ERP Business Unit`="Business Unit",`ERP Requisition ID`="Requisition ID",`Header Total`="Total Amount",`ERP Line`="ERP Line")
  fields<-vapply(names(values),function(n)paste0(if(n%in%names(aliases))aliases[[n]]else n,": ",values[[n]]),character(1))
  paste(c("ERP import source: Web page copy",fields,"Original page text (for review):",plain),collapse="\n")
}



# ERP browser sync 1.9.6: per-session authenticated reader; no ERP mutations.
gulab_erp_xfer_js <- "(function(){\n  if(window.__gulabReviewSimple)return;window.__gulabReviewSimple=true;\n  const esc=x=>String(x==null?'':x).replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;').replace(/\"/g,'&quot;');\n  function build(g){\n    g.dataset.simpleReview='1';g.style.display='none';\n    const ui=document.createElement('div');ui.className='erp-simple-transfer';\n    ui.innerHTML='<section class=\"erp-simple-side\"><div class=\"erp-simple-side-title\"><b>Available</b><span class=\"erp-count-left\"></span></div><p>Not selected. Unchanged records stay here.</p><input class=\"erp-simple-search form-control\" placeholder=\"Find an order…\" aria-label=\"Find available orders\"><div class=\"erp-simple-list\" data-side=\"0\"></div></section><div class=\"erp-simple-moves\"><button type=\"button\" data-action=\"add\" title=\"Add highlighted orders to the selection\">Add →</button><button type=\"button\" data-action=\"remove\" title=\"Remove highlighted orders from the selection\">← Remove</button></div><section class=\"erp-simple-side is-selected\"><div class=\"erp-simple-side-title\"><b>Selected to import / update</b><span class=\"erp-count-right\"></span></div><p>Highlighted field changes will be saved.</p><input class=\"erp-simple-search form-control\" placeholder=\"Find an order…\" aria-label=\"Find selected orders\"><div class=\"erp-simple-list\" data-side=\"1\"></div></section>';\n    g.parentNode.insertBefore(ui,g);\n    let picked={},signature='',opened=new Set();\n    const boxes=()=>Array.from(g.querySelectorAll('input[type=checkbox]'));\n    function model(){const panel=g.closest('.erp-sync-simple'),node=panel&&panel.querySelector('.erp-simple-model');if(!node)return {};try{return JSON.parse(node.getAttribute('data-model')||'{}');}catch(_){return {};}}\n    const changeLine=c=>'<div class=\"erp-simple-change\"><b>'+esc(c.field)+'</b><span class=\"old\">'+esc(c.before)+'</span><span class=\"arrow\" aria-label=\"changes to\">→</span><strong>'+esc(c.after)+'</strong></div>';\n    function render(force){\n      const data=model(),filters=Array.from(ui.querySelectorAll('.erp-simple-search')).map(x=>x.value.toLowerCase());\n      const bs=boxes(),next=JSON.stringify(data)+'|'+filters.join('|')+'|'+bs.map(b=>b.value+':'+b.checked+':'+!!picked[b.value]).join('|');\n      if(!force&&next===signature)return;signature=next;\n      ui.querySelectorAll('details[open]').forEach(x=>opened.add(x.dataset.key));\n      const html=['',''],totals=[0,0];\n      bs.forEach(b=>{\n        const e=data[b.value],side=b.checked?1:0;totals[side]++;if(!e)return;\n        const searchable=[e.item,e.erp,e.note,...(e.changes||[]).map(c=>c.field+' '+c.before+' '+c.after)].join(' ').toLowerCase();if(filters[side]&&!searchable.includes(filters[side]))return;\n        const diffs=e.changes||[],details=e.details||[],title=e.category==='update'?'Update':e.category==='new'?'New':e.category==='same'?'Unchanged':e.kind==='New'?'New · needs review':'Needs review';\n        const info=e.kind==='New'?'<div class=\"erp-simple-new-values\">'+esc(e.new_summary)+'</div><div class=\"erp-simple-note\">'+esc(e.note)+'</div>':e.category==='same'?'<div class=\"erp-simple-note\">'+esc(e.note)+'</div>':diffs.slice(0,2).map(changeLine).join('');\n        const more=details.length?'<details data-key=\"'+esc(b.value)+'\" '+(opened.has(b.value)?'open':'')+'><summary>'+(e.kind==='New'?'View new record':diffs.length===1?'View 1 field change':'View all '+diffs.length+' field changes')+'</summary><table><thead><tr><th>Field</th>'+(e.kind==='New'?'':'<th>Current</th>')+'<th>'+(e.kind==='New'?'Import value':'ERP replacement')+'</th></tr></thead><tbody>'+details.map(c=>'<tr><td>'+esc(c.field)+'</td>'+(e.kind==='New'?'':'<td>'+esc(c.before)+'</td>')+'<td>'+esc(c.after)+'</td></tr>').join('')+'</tbody></table></details>':'';\n        html[side]+='<article class=\"erp-simple-order is-'+esc(e.category)+(picked[b.value]?' is-picked':'')+'\" data-key=\"'+esc(b.value)+'\" tabindex=\"0\" role=\"group\" aria-label=\"'+esc(title+' '+e.item)+'\"><div class=\"erp-simple-order-heading\"><span class=\"erp-simple-badge is-'+esc(e.category)+'\">'+title+'</span><strong>'+esc(e.item)+'</strong></div><div class=\"erp-simple-reference\">'+esc(e.erp)+(e.line?' · Line '+esc(e.line):'')+(e.record?' · '+esc(e.record):'')+'</div>'+info+(e.category==='review'?'<div class=\"erp-simple-warning\">'+esc(e.note)+(e.kind==='New'?' <button type=\"button\" data-action=\"settings\">New order settings</button>':'')+'</div>':'')+(e.price_note?'<div class=\"erp-simple-price-note\">'+esc(e.price_note)+'</div>':'')+more+'</article>';\n      });\n      ui.querySelectorAll('.erp-simple-list').forEach((x,i)=>x.innerHTML=html[i]||'<div class=\"erp-simple-empty\">'+(i?'No orders selected.':'No other orders.')+'</div>');\n      ui.querySelector('.erp-count-left').textContent=totals[0];ui.querySelector('.erp-count-right').textContent=totals[1];\n    }\n    function move(on){let changed=false;boxes().forEach(b=>{if(picked[b.value]&&b.checked!==on){b.checked=on;changed=true;}});picked={};if(changed)g.dispatchEvent(new Event('change',{bubbles:true}));render(true);}\n    ui.addEventListener('click',e=>{\n      const bt=e.target.closest('button');if(bt){if(bt.dataset.action==='settings'){const d=g.closest('.erp-sync-simple').querySelector('.erp-simple-new');if(d){d.open=true;d.scrollIntoView({block:'nearest',behavior:'smooth'});}return;}move(bt.dataset.action==='add');return;}\n      if(e.target.closest('details'))return;const card=e.target.closest('.erp-simple-order');if(card){picked[card.dataset.key]=!picked[card.dataset.key];render(true);}\n    });\n    ui.addEventListener('dblclick',e=>{if(e.target.closest('details,button'))return;const card=e.target.closest('.erp-simple-order');if(!card)return;picked={};picked[card.dataset.key]=true;move(card.parentNode.dataset.side==='0');});\n    ui.addEventListener('keydown',e=>{if(e.key!==' '&&e.key!=='Enter')return;const card=e.target.closest('.erp-simple-order');if(!card||e.target!==card)return;e.preventDefault();picked[card.dataset.key]=!picked[card.dataset.key];render(true);});\n    ui.addEventListener('input',()=>render(true));\n    ui.addEventListener('toggle',e=>{if(e.target.tagName==='DETAILS'&&!e.target.open)opened.delete(e.target.dataset.key);},true);\n    g.addEventListener('change',()=>render(false));\n    const timer=setInterval(()=>{if(!document.body.contains(g)){clearInterval(timer);return;}render(false);},300);\n    render(true);\n  }\n  function scan(){document.querySelectorAll('.erp-sync-simple .shiny-input-checkboxgroup[id*=\"erp_sync_selected_\"]:not([data-simple-review])').forEach(build);}\n  new MutationObserver(scan).observe(document.body,{childList:true,subtree:true});scan();\n})();\n"
gulab_erp_sync_url <- "https://@@erp_host@@/psc/@@erp_site@@/EMPLOYEE/ERP/c/PV_MOB_MENU.PV_MOB_855_MNG.GBL"
