# ERP workflow 1.4. Keep the original list extractor and financial review/commit functions.
GULAB_ERP_FLOW_VERSION <- '1.4.0'
if(exists('gulab_erp_sync_read_orders_only',inherits=TRUE))gulab_erp_flow_read_headers <- get('gulab_erp_sync_read_orders_only',inherits=TRUE)
gulab_erp_flow_active_states <- c('Open','Pending','Approved','PO(s) Dispatched','Partially Dispatched','Partially Received','PO(s) Partially Completed')
gulab_erp_flow_select <- function(records,df=NULL,scope='active') {
  if(identical(scope,'all'))return(records)
  Filter(function(r){
    if(requisition_text(r$status)%in%gulab_erp_flow_active_states)return(TRUE)
    if(is.null(df)||!nrow(df))return(FALSE)
    ix<-gulab_erp_sync_match(df,r)
    if(length(ix)<1L)return(FALSE)
    if(any(as.character(df$Status[ix])%in%gulab_erp_flow_active_states))return(TRUE)
    # gulab_erp_flow3: a requisition that should already have a PO but has none recorded is read as well (Received, Completed, ...)
    po<-if('Purchase Order(s)'%in%names(df))trimws(as.character(df[['Purchase Order(s)']][ix]))else rep('',length(ix));po[is.na(po)]<-''  # gulab_erp_flow5
    # v1.6.5: any matched row with a PO Number but an empty Supplier ID or Supplier / Vendor is read regardless of status
    sv<-function(n){v<-if(n%in%names(df))trimws(as.character(df[[n]][ix]))else rep('',length(ix));v[is.na(v)]<-'';v}
    if(any(nzchar(po)&(!nzchar(sv('Supplier ID'))|!nzchar(sv('Supplier / Vendor')))))return(TRUE)
    any(as.character(df$Status[ix])%in%c('PO(s) Created','PO(s) Dispatched','Partially Dispatched','Partially Received','Received','PO(s) Partially Completed','PO(s) Completed')&!nzchar(po))
  },records)
}
gulab_erp_flow_projects <- function(records,df=NULL,recheck=FALSE) {
  lapply(records,function(r){
    if(isTRUE(recheck)){r$project_read_verified<-FALSE;r$project_cached<-FALSE;return(r)}
    if(grepl('^[0-9]{7}$',requisition_text(r$project))&&!isTRUE(r$project_partial)&&!isTRUE(r$project_conflict)){r$project_read_verified<-TRUE;return(r)}
    if(is.null(df)||!nrow(df))return(r)
    ix<-gulab_erp_sync_match(df,r)
    # Header-to-multiple-line and allocation conflicts remain for explicit review.
    if(length(ix)!=1L)return(r)
    p<-funding_request_project(df[ix,,drop=FALSE])
    if(grepl('^[0-9]{7}$',p)){
      r$project<-p;r$project_cached<-TRUE
      r$project_note<-'Saved project retained. Select Recheck saved projects to verify ERP accounting again.'
    }
    r
  })
}
gulab_erp_flow_progress <- function(progress,value,detail) {
  if(is.function(progress))progress(max(0,min(1,value)),detail)
  invisible(NULL)
}
gulab_erp_orders_url <- function(current='') {
  if(grepl('^https://@@erp_host_rx@@/ps[cp]/[A-Za-z0-9_]+/EMPLOYEE/ERP/',current)){
    root<-sub('^(https://@@erp_host_rx@@)/ps[cp]/([A-Za-z0-9_]+)/EMPLOYEE/ERP/.*$','\\1/psc/\\2/EMPLOYEE/ERP/',current)
    return(paste0(root,'c/PV_MOB_MENU.PV_MOB_855_MNG.GBL'))
  }
  gulab_erp_sync_url
}
gulab_erp_login_check <- function(browser,force=FALSE) {
  tab<-browser$tab
  r<-tab$Runtime$evaluate(expression=gulab_erp_login_program,returnByValue=TRUE,timeout_=2)$result$value
  if(is.null(r)||!isTRUE(r$allowed))return(list(ready=FALSE,waiting=TRUE))
  if(isTRUE(r$orders)){attr(browser$owner,'gulab_erp_login_pending')<-FALSE;return(list(ready=TRUE,waiting=FALSE))}
  if(isTRUE(r$authentication)&&isTRUE(gulab_erp_autologin_try(browser)))return(list(ready=FALSE,waiting=TRUE))
  if(!isTRUE(r$loggedIn)||isTRUE(r$authentication))return(list(ready=FALSE,waiting=TRUE))
  count<-attr(browser$owner,'gulab_erp_login_redirects');if(is.null(count))count<-0L
  if(count>=2L&&!force)return(list(ready=FALSE,waiting=FALSE))
  target<-gulab_erp_orders_url(requisition_text(r$url))
  tab$Page$navigate(url=target,timeout_=5)
  attr(browser$owner,'gulab_erp_login_redirects')<-count+1L
  list(ready=FALSE,waiting=TRUE,routed=TRUE)
}
gulab_erp_sync_read <- function(browser,df=NULL,scope='active',recheck=FALSE,progress=function(value,detail)NULL) {
  gulab_erp_flow_progress(progress,.02,'Reading the visible ERP order list')
  result<-gulab_erp_flow_read_headers(browser)
  result$visible_count<-length(result$records)
  result$records<-gulab_erp_flow_select(result$records,df,scope)
  result$scope_skipped<-result$visible_count-length(result$records)
  result$records<-gulab_erp_flow_projects(result$records,df,recheck)
  gulab_erp_flow_progress(progress,.08,paste(length(result$records),'orders/lines selected for comparison'))
  projects<-tryCatch(gulab_erp_sync_projects(result$browser,result$records,progress=function(v,d)gulab_erp_flow_progress(progress,.08+.9*v,d)),error=function(e)list(browser=result$browser,records=result$records,found=0L,available=0L,pending=character(),failed=character(),partial=character(),unopened=character(),remaining=character(),timed_out=FALSE,error=conditionMessage(e)))
  result$browser<-projects$browser;result$records<-projects$records;result$project_result<-projects
  # v1.6.2: Supplier ID / Name from the PO Inquiry page (background tab, at most 15 orders; a failure never blocks the sync)
  suppliers<-tryCatch(gulab_erp_sync_suppliers(result$browser,result$records,df=df,progress=function(v,d)gulab_erp_flow_progress(progress,.9+.08*v,d)),error=function(e)list(browser=result$browser,records=result$records,found=0L,candidates=0L,failed=character(),error=conditionMessage(e)))
  result$browser<-suppliers$browser;result$records<-suppliers$records;result$supplier_result<-suppliers
  gulab_erp_flow_progress(progress,1,'Batch finished. Review new records and changes before saving.')
  result
}

gulab_erp_entry_url <- function (url = gulab_erp_sync_url) 
{
    if (length(url) != 1L || is.na(url) || !grepl("^https://@@erp_host_rx@@/psc/[A-Za-z0-9_]+/EMPLOYEE/ERP/c/PV_MOB_MENU\\.PV_MOB_855_MNG\\.GBL(?:[?#]|$)", 
        url, perl = TRUE)) 
        stop("The My Requisitions entry address is not recognized.")
    url
}

gulab_erp_sync_open <- function () 
{
    path <- gulab_erp_sync_setup()
    if (!requireNamespace("processx", quietly = TRUE) || !requireNamespace("httpuv", quietly = TRUE)) 
        stop("ERP browser dependencies are missing. Enable ERP browser support first.")
    # v1.6.1 session reuse: keep ONE persistent browser profile on the host so a still-valid ERP/SSO session is read directly
    # instead of signing in again. If another reader holds it (lock), fall back to a throw-away profile.
    persist_lock <- file.path(Sys.getenv("GULAB_APP_ROOT", getwd()), "erp_browser_profile.lock")
    persistent <- tryCatch({ gulab_acquire_lock(persist_lock, wait = 0, stale = 3600); TRUE }, error = function(e) FALSE)
    profile <- if (persistent) file.path(Sys.getenv("GULAB_APP_ROOT", getwd()), "erp_browser_profile") else tempfile("gulab_erp_visible_")
    dir.create(profile, showWarnings = FALSE, recursive = TRUE)
    port <- httpuv::randomPort(host = "127.0.0.1")
    process <- processx::process$new(path, args = gulab_erp_visible_args(port, profile), stdout = NULL, stderr = NULL, cleanup = TRUE, 
        cleanup_tree = TRUE, windows_hide_window = FALSE)
    complete <- FALSE
    raw_owner <- NULL
    on.exit(if (!complete) {
        try(if (!is.null(raw_owner)) raw_owner$close(), silent = TRUE)
        try(process$kill_tree(), silent = TRUE)
        if (persistent) unlink(persist_lock, recursive = TRUE) else unlink(profile, recursive = TRUE)
    }, add = TRUE)
    ready <- FALSE
    deadline <- unname(proc.time()[["elapsed"]]) + 15
    while (unname(proc.time()[["elapsed"]]) < deadline && process$is_alive()) {
        conn <- tryCatch(suppressWarnings(socketConnection("127.0.0.1", port = port, blocking = TRUE, open = "a+b", timeout = 0.25)), 
            error = function(e) NULL)
        if (!is.null(conn)) {
            close(conn)
            ready <- TRUE
            break
        }
        Sys.sleep(0.15)
    }
    if (!ready) 
        stop("The visible ERP browser could not start. Close the ERP window opened by this app and reconnect.")
    raw_owner <- chromote::Chromote$new(browser = chromote::ChromeRemote$new(host = "127.0.0.1", port = port))
    raw_owner$debug_messages(FALSE)
    owner <- new.env(parent = emptyenv())
    owner$Target <- raw_owner$Target
    owner$Browser <- raw_owner$Browser
    owner$new_session <- function(...) raw_owner$new_session(...)
    owner$debug_messages <- function(...) raw_owner$debug_messages(...)
    owner$is_active <- function() process$is_alive() && raw_owner$is_active()
    closed <- FALSE
    owner$close <- function() {
        if (closed) 
            return(invisible(NULL))
        closed <<- TRUE
        try(raw_owner$close(), silent = TRUE)
        try(process$kill_tree(), silent = TRUE)
        if (persistent) unlink(persist_lock, recursive = TRUE) else unlink(profile, recursive = TRUE)
        invisible(NULL)
    }
    targets <- owner$Target$getTargets()$targetInfos
    tabs <- Filter(function(t) identical(t$type, "page") && identical(t$url, "about:blank"), targets)
    tab <- if (length(tabs)) 
        owner$new_session(targetId = tabs[[1L]]$targetId)
    else owner$new_session(width = 1360, height = 900)
    tab$Page$navigate(url = gulab_erp_entry_url(), timeout_ = 20)
    browser <- list(owner = owner, tab = tab, attached = stats::setNames(list(tab), tab$get_target_id()), mode = "visible", 
        viewer = "chromote", connection_version = "1.4.0")
    gulab_erp_browser_show(browser)
    complete <- TRUE
    browser
}

gulab_erp_browser_show <- function(browser, viewer = FALSE) {
    id <- attr(browser$owner, "gulab_erp_last_target", exact = TRUE)
    if (is.null(id)) 
        id <- browser$tab$get_target_id()
    tab <- tryCatch({
        selected <- gulab_erp_project_tab(browser, id)
        browser$owner$Target$activateTarget(targetId = id)
        selected$Page$bringToFront()
        selected
    }, error = function(e) {
        browser$owner$Target$activateTarget(targetId = browser$tab$get_target_id())
        browser$tab$Page$bringToFront()
        browser$tab
    })
    if (isTRUE(viewer) && !identical(browser$mode, "visible")) 
        tab$view()
    invisible(NULL)
}

gulab_erp_project_tab_program <- r"------((async function(cfg){
  'use strict';
  cfg=cfg||{};
  const deadline=Date.now()+Math.min(45000,Math.max(200,Number(cfg.timeoutMs)||45000));
  const clean=t=>String(t||'').replace(/\u00a0/g,' ').replace(/\s+/g,' ').trim();
  const allowed=doc=>{try{return doc.location.protocol==='https:'&&doc.location.hostname==='@@erp_host@@';}catch(_){return false;}};
  const out={ok:allowed(document),bu:'',req:'',state:'',lines:[],clicks:0,partial:false,inactive:false,timedOut:false,tabs:'',trace:[],reason:'',action:'',blockedFrames:0,headless:/HeadlessChrome/i.test(navigator.userAgent),windowName:String(window.name||'').slice(0,80),visibility:document.visibilityState,hasFocus:document.hasFocus()};
  if(!out.ok){out.reason='outside_erp';return out;}
  const seen={};
  const over=()=>Date.now()>=deadline;
  const pause=async ms=>{const left=deadline-Date.now();if(left<=0)return false;await new Promise(r=>setTimeout(r,Math.min(ms,left)));return !over();};
  const all=(s,doc)=>Array.from((doc||document).querySelectorAll(s));
  const visible=e=>{try{const s=e.ownerDocument.defaultView.getComputedStyle(e);return !!e.getClientRects().length&&s.display!=='none'&&s.visibility!=='hidden';}catch(_){return false;}};
  function docs(){
    const list=[],visited=new Set();let blocked=0;
    function visit(doc,depth){if(!doc||visited.has(doc)||depth>6||!allowed(doc))return;visited.add(doc);list.push(doc);
      all('iframe,frame',doc).forEach(f=>{try{if(f.contentDocument)visit(f.contentDocument,depth+1);else blocked++;}catch(_){blocked++;}});}
    visit(document,0);out.blockedFrames=blocked;return list;
  }
  const key=t=>clean(t).toLowerCase().replace(/[^a-z0-9]/g,'');
  function identity(){
    const values={bu:[],req:[],state:[]};
    for(const doc of docs()){
      [['bu','BUSINESS_UNIT'],['req','REQ_ID'],['state','PSXLATITEM_XLATLONGNAME']].forEach(([k,id])=>{const e=doc.getElementById(id);if(e&&visible(e))values[k].push(clean(e.innerText||e.textContent));});
      if(!values.bu.length||!values.req.length){
        const aliases={businessunit:'bu',requisitionid:'req',requeststate:'state'};
        all('tr',doc).slice(0,500).forEach(tr=>{const cells=Array.from(tr.children).filter(e=>/^(TD|TH)$/.test(e.tagName));cells.forEach((c,i)=>{const k=aliases[key(c.innerText||c.textContent)];if(k&&cells[i+1]&&visible(cells[i+1]))values[k].push(clean(cells[i+1].innerText||cells[i+1].textContent));});});
      }
    }
    const unique=k=>[...new Set(values[k].filter(v=>k==='bu'?/^\d{5}$/.test(v):k==='req'?/^\d{8,12}$/.test(v):!!v))];
    for(const k of ['bu','req','state']){const v=unique(k);out[k]=v.length===1?v[0]:'';if(k!=='state'&&v.length>1)out.reason='conflicting_order_identity';}
    out.inactive=docs().some(doc=>/tab is inactive/i.test(doc.body&&doc.body.innerText||doc.body&&doc.body.textContent||''));
  }
  identity();
  const matches=()=>!!out.bu&&!!out.req&&(!cfg.bu||out.bu===cfg.bu)&&(!cfg.req||out.req===cfg.req);
  const label=e=>clean([e.innerText||e.textContent,e.getAttribute('aria-label'),e.getAttribute('title'),e.tagName==='INPUT'?e.value:'',...all('img',e).map(i=>(i.getAttribute('alt')||'')+' '+(i.getAttribute('title')||''))].filter(Boolean).join(' '));
  const denied=e=>/\b(cancel|submit|save|delete|approve|deny|payment|checkout)\b/i.test(label(e)+' '+(e.id||'')+' '+(e.name||''));
  const viewDetails=e=>[e.innerText||e.textContent,e.getAttribute('aria-label'),e.getAttribute('title'),e.tagName==='INPUT'?e.value:'',...all('img',e).map(i=>i.getAttribute('alt'))].some(t=>/^(details|view details|view requisition|requisition details|open requisition|›|>|❯|chevron_right)$/i.test(clean(t)));
  function controls(){return docs().flatMap(doc=>all('a,button,[role="button"],input[type="button"]',doc)).filter(visible);}
  function nativeLink(names){return controls().find(e=>!denied(e)&&names.some(n=>key(e.innerText||e.textContent)===n||key(e.getAttribute('aria-label'))===n||all('img',e).some(i=>key(i.getAttribute('alt'))===n)));}
  function activate(e,action){
    out.action=action;out.trace.push('open '+label(e));
    out.expectsNewTab=action==='requisition_lifeline'||action==='native_new_window'||!!(e.target&&!['_self','_parent','_top'].includes(e.target));
    if(cfg.nativeInput){
      if(typeof e.scrollIntoView==='function')e.scrollIntoView({block:'center',inline:'nearest'});
      const r=e.getBoundingClientRect();let x=r.left+r.width/2,y=r.top+r.height/2,w=e.ownerDocument.defaultView;
      while(w!==window){const frame=w.frameElement;if(!frame){out.action='';out.reason='view_control_not_visible';return out;}if(typeof frame.scrollIntoView==='function')frame.scrollIntoView({block:'center',inline:'nearest'});const f=frame.getBoundingClientRect();x+=f.left+(frame.clientLeft||0);y+=f.top+(frame.clientTop||0);w=w.parent;}
      if(!(r.width>0&&r.height>0&&x>=0&&y>=0&&x<window.innerWidth&&y<window.innerHeight)){out.action='';out.reason='view_control_not_visible';return out;}
      out.clickTarget={x:x,y:y};return out;
    }
    e.click();out.clicks=1;return out;
  }
  if(cfg.mode==='probe')return out;
  if(out.headless){out.reason='headless_erp_connection';return out;}
  if(cfg.mode==='open'){
    if(out.inactive){out.reason='erp_tab_inactive';return out;}
    if(out.bu&&out.req&&!matches()){
      const dialog=docs().flatMap(doc=>all('[role="dialog"],[aria-modal="true"]',doc)).find(visible);
      const close=dialog&&all('a,button,[role="button"]',dialog).find(e=>visible(e)&&!denied(e)&&/^(close|close details)$/i.test(clean(e.getAttribute('aria-label')||e.getAttribute('title')||e.innerText||e.textContent)));
      if(close)return activate(close,'close_details');
      out.reason='different_order_in_tab';return out;
    }
    if(matches()){
      // These are ERP view controls observed in the user's Requisition Lifeline.
      const a=nativeLink(['requisition'])||nativeLink(['newwindow']);
      if(a)return activate(a,key(a.innerText||a.textContent)==='requisition'||all('img',a).some(i=>key(i.getAttribute('alt'))==='requisition')?'requisition_lifeline':'native_new_window');
    }
    const ref=String(cfg.bu||'')+'/'+String(cfg.req||'');
    if(cfg.bu&&cfg.req&&!out.req){
      for(const doc of docs())for(const tr of all('tr',doc)){
        const cells=Array.from(tr.children).filter(e=>/^(TD|TH)$/.test(e.tagName));
        const texts=cells.map(e=>clean(e.innerText||e.textContent));
        if(!texts.includes(ref)&&!(texts.includes(cfg.bu)&&texts.includes(cfg.req)))continue;
        const last=cells[cells.length-1];
        const a=last&&all('a,button,[role="button"],input[type="button"]',last).find(e=>visible(e)&&!denied(e)&&viewDetails(e));
        if(a)return activate(a,'view_order_details');
      }
    }
    for(const doc of docs())for(const a of all('a[href]',doc)){
      if(!visible(a)||denied(a))continue;
      try{const u=new URL(a.getAttribute('href'),doc.location.href);
        if(u.protocol!=='https:'||u.hostname!=='@@erp_host@@'||!/PV_REQ_PO_DTLS/i.test(u.pathname))continue;
        if(u.searchParams.get('BUSINESS_UNIT')!==cfg.bu||u.searchParams.get('REQ_ID')!==cfg.req)continue;
        // Let ERP's own handler create the window and its application-tab state.
        out.url=u.href;return activate(a,'observed_native_detail_link');
      }catch(_){}
    }
    out.reason='open_requisition_tab_in_erp';return out;
  }
  if(!matches()){out.reason=out.reason||'order_identity_not_ready';return out;}
  if(out.inactive){out.reason='erp_tab_inactive';return out;}
  const busy=()=>docs().some(doc=>all('.PTCPWAITDIV',doc).some(visible));
  async function settle(){if(!await pause(350))return;for(let i=0;i<20&&busy()&&!over();i++)if(!await pause(200))return;await pause(150);}
  async function click(e,phase){
    if(over()||!visible(e)||denied(e))return false;
    const di=docs().indexOf(e.ownerDocument),id=di+'|'+(e.id||e.name||label(e));
    seen[id]=(seen[id]||0)+1;
    if(seen[id]>2){out.partial=true;out.reason='view_control_did_not_change';return false;}
    out.clicks++;out.trace.push(phase+' '+(e.id||label(e)));if(phase==='expand line')e.dataset.gulabExpandedOnce='yes';if(phase==='accounting')e.dataset.gulabAccountingOnce='yes';
    try{e.click();await settle();return !over();}catch(_){out.partial=true;out.reason='view_control_not_available';return false;}
  }
  const find=(selector,test)=>docs().flatMap(doc=>all(selector,doc)).find(e=>visible(e)&&test(e));
  const phase=cfg.phase||'all';
  const only=p=>phase==='all'||phase===p;
  const lineClosed=e=>{
    const state=e.getAttribute('aria-expanded')||e.querySelector('[aria-expanded]')?.getAttribute('aria-expanded');
    if(state)return state==='false';
    const imgs=all('img',e),hint=imgs.map(i=>(i.getAttribute('title')||'')+' '+(i.getAttribute('alt')||'')).join(' ');
    if(/expand/i.test(hint))return true;if(/collapse/i.test(hint))return false;
    const group=e.closest('div[id*="divPV_REQ_DTLS_WRK_GROUP_BOX$"]');
    const details=group&&all('a[id^="PV_REQ_SCH_WRK_GROUP_BOX_1$"],a[id^="ICTAB_"],span[id^="PROJECT_ID$"]',group).some(visible);
    return !details&&e.dataset.gulabExpandedOnce!=='yes';
  };
  if(only('lines'))for(let n=0;n<40&&!over();n++){const a=find('a[id^="PV_REQ_DTLS_WRK_COLLAPSE_SECT$"]',lineClosed);if(!a)break;if(!await click(a,'expand line'))break;}

  if(only('lines')&&!over()){
    const hasProj=()=>docs().some(doc=>all('span[id^="PROJECT_ID$"]',doc).some(visible));
    const generic=e=>{
      if(e.dataset.gulabGeneric==='yes')return false;
      const id=e.id||'',st=e.getAttribute('aria-expanded');
      const hint=all('img',e).map(i=>(i.getAttribute('title')||'')+' '+(i.getAttribute('alt')||'')).join(' ')+' '+(e.getAttribute('title')||'')+' '+(e.getAttribute('aria-label')||'');
      const row=e.closest('tr,div[id*="divPV_REQ_DTLS_WRK_GROUP_BOX"]');
      const inLine=!!(row&&row.querySelector('span[id^="REQ_LINE_VW_LINE_NBR$"]'));
      return (st==='false'&&(inLine||/COLLAPSE|EXPAND|SECT|GROUP_BOX/i.test(id)))||(/expand/i.test(hint)&&!/collapse/i.test(hint)&&(inLine||/COLLAPSE|EXPAND|SECT/i.test(id)));
    };
    for(let n=0;n<20&&!over()&&!hasProj();n++){
      const a=find('a,button,[role="button"],[role="treeitem"],img,span[id*="COLLAPSE"],div[id*="COLLAPSE"]',generic);
      if(!a)break;a.dataset.gulabGeneric='yes';
      if(!await click(a,'expand line (generic)'))break;
    }
  }
  const accountingClosed=e=>{
    const state=e.getAttribute('aria-expanded')||e.querySelector('[aria-expanded]')?.getAttribute('aria-expanded');if(state)return state==='false';
    const hint=all('img',e).map(i=>(i.title||'')+' '+(i.alt||'')).join(' ');if(/expand/i.test(hint))return true;if(/collapse/i.test(hint))return false;
    const group=e.closest('div[id*="divPV_REQ_DTLS_WRK_GROUP_BOX$"]')||e.ownerDocument;
    return !all('a[id^="ICTAB_"]',group).some(visible)&&e.dataset.gulabAccountingOnce!=='yes';
  };
  if(only('accounting'))for(let n=0;n<40&&!over();n++){const a=find('a[id^="PV_REQ_SCH_WRK_GROUP_BOX_1$"]',accountingClosed);if(!a)break;if(!await click(a,'accounting'))break;}
  if(only('details'))for(let n=0;n<40&&!over();n++){const a=find('a[id^="ICTAB_"]',e=>key(e.getAttribute('aria-label')||e.innerText||e.textContent)==='moredetails'&&e.getAttribute('aria-selected')!=='true'&&!all('span[id^="PROJECT_ID$"]',e.closest('div[id*="divPV_REQ_DTLS_WRK_GROUP_BOX$"]')||e.ownerDocument).some(visible));if(!a)break;if(!await click(a,'more details'))break;}
  const hasProject=()=>docs().some(doc=>all('span[id^="PROJECT_ID$"]',doc).some(e=>visible(e)&&/^\d{7}$/.test(clean(e.innerText||e.textContent))));
  if(only('details')&&!hasProject()&&!over()){const a=find('a[id^="ICTAB_HIDE_"]',e=>all('img',e).some(i=>/show all columns/i.test((i.getAttribute('alt')||'')+' '+(i.getAttribute('title')||''))));if(a)await click(a,'show accounting columns');}
  identity();
  if(!matches()){out.lines=[];out.reason='order_changed_while_reading';out.partial=true;return out;}
  const groups='div[id*="divPV_REQ_DTLS_WRK_GROUP_BOX$"]',lines=new Map();
  for(const doc of docs())for(const g of all(groups,doc)){
    const ln=all('span[id^="REQ_LINE_VW_LINE_NBR$"]',g).find(e=>e.closest(groups)===g&&visible(e));
    if(!ln)continue;
    const line=clean(ln.innerText||ln.textContent);if(!/^\d+$/.test(line))continue;
    if(!lines.has(line))lines.set(line,{line:line,rows:[]});
    const rows=lines.get(line).rows;
    for(const p of all('span[id^="PROJECT_ID$"]',g)){
      if(p.closest(groups)!==g||!visible(p))continue;
      const v=clean(p.innerText||p.textContent);if(!/^\d{7}$/.test(v))continue;
      const tr=p.closest('tr');const f=pre=>{const e=tr&&tr.querySelector('span[id^="'+pre+'"]');return e?clean(e.innerText||e.textContent):'';};
      const row={project:v,fund:f('FUND_CODE$'),department:f('DEPTID$'),pc_unit:f('BUSINESS_UNIT_PC$'),activity:f('ACTIVITY_ID$')};
      if(!rows.some(r=>JSON.stringify(r)===JSON.stringify(row)))rows.push(row);
    }
    if(all('select[id^="PV_REQ_DIST_VW$hpage$"]',g).some(s=>s.options.length>1))out.partial=true;
  }
  out.lines=Array.from(lines.values());
  out.tabs=docs().flatMap(doc=>all('a[id^="ICTAB_"]',doc)).map(a=>clean(a.innerText||a.textContent)+(a.getAttribute('aria-selected')==='true'?'*':'')).join('|');
  out.timedOut=over();
  if(out.timedOut){out.partial=true;out.reason='page_read_timeout';}
  if(find('a[id^="PV_REQ_DTLS_WRK_COLLAPSE_SECT$"]',lineClosed)||find('a[id^="PV_REQ_SCH_WRK_GROUP_BOX_1$"]',e=>e.getAttribute('aria-expanded')==='false'))out.partial=true;
  if(out.blockedFrames)out.partial=true;
  if(!out.lines.some(l=>l.rows.length)&&!out.reason)out.reason='no_project_in_rendered_accounting';
  return out;
})

)------"

gulab_erp_login_program <- r"------((() => {
 const out={allowed:location.protocol==='https:'&&location.hostname==='@@erp_host@@',url:location.href,orders:false,loggedIn:false,authentication:false};
 if(!out.allowed)return out;
 const visible=e=>!!e.getClientRects().length&&getComputedStyle(e).display!=='none'&&getComputedStyle(e).visibility!=='hidden';
 const docs=[document];for(const f of document.querySelectorAll('iframe,frame')){try{if(f.contentDocument&&f.contentDocument.location.hostname===location.hostname)docs.push(f.contentDocument);}catch{}}
 const text=docs.map(d=>d.body?.innerText||'').join(' ');
 out.authentication=docs.some(d=>Array.from(d.querySelectorAll('input[type="password"]')).some(visible))||/\/signon|\/login|\/signin/i.test(location.pathname)||/sign[ -]?in|log[ -]?in/i.test(document.title);
 out.orders=/PV_MOB_MENU\.PV_MOB_855_MNG\.GBL/i.test(location.pathname)&&/My Requisitions|Requisition Search/i.test(text);
 const identity=docs.some(d=>{const e=d.getElementById('pt_envinfo');return !!e?.getAttribute('user')?.trim();});
 const logout=docs.some(d=>!!d.querySelector('a[href*="cmd=logout" i],[id*="SIGNOUT" i],[id*="LOGOUT" i]'));
 out.loggedIn=!out.authentication&&(out.orders||identity||logout||(/\/EMPLOYEE\/ERP\/h\//i.test(location.pathname)&&text.trim().length>40));
 return out;
})())------"

gulab_erp_project_tab_eval <- function (tab, mode, order = "", seconds = 3, phase = 'all') 
{
    parts <- strsplit(order, "/", fixed = TRUE)[[1L]]
    cfg <- list(mode = mode, timeoutMs = max(200L, min(45000L, as.integer(seconds * 1000))))
    cfg$phase<-phase
    if (identical(mode, "open")) 
        cfg$nativeInput <- TRUE
    if (length(parts) == 2L) {
        cfg$bu <- parts[1L]
        cfg$req <- parts[2L]
    }
    expression <- paste0("(", gulab_erp_project_tab_program, ")(", jsonlite::toJSON(cfg, auto_unbox = TRUE), ")")
    result <- tab$Runtime$evaluate(expression = expression, returnByValue = TRUE, awaitPromise = TRUE, userGesture = identical(mode, 
        "open"), timeout_ = max(1, seconds + 1))
    if (!is.null(result$exceptionDetails) || is.null(result$result$value)) 
        stop("ERP tab could not be read.")
    value <- result$result$value
    if (identical(mode, "open") && nzchar(requisition_text(value$action))) {
        point <- value$clickTarget
        if (is.null(point) || !is.finite(as.numeric(point$x)) || !is.finite(as.numeric(point$y))) 
            stop("The ERP view control is not visible.")
        tab$Input$dispatchMouseEvent(type = "mouseMoved", x = as.numeric(point$x), y = as.numeric(point$y), timeout_ = 2)
        tab$Input$dispatchMouseEvent(type = "mousePressed", x = as.numeric(point$x), y = as.numeric(point$y), button = "left", 
            clickCount = 1, timeout_ = 2)
        tab$Input$dispatchMouseEvent(type = "mouseReleased", x = as.numeric(point$x), y = as.numeric(point$y), button = "left", 
            clickCount = 1, timeout_ = 2)
    }
    value
}

gulab_erp_sync_projects <- function (browser, records, limit = 10L, batch_seconds = 90, page_seconds = 45, progress = function(value, detail) NULL) 
{
    start <- gulab_erp_project_clock()
    end <- start + max(1, min(90, batch_seconds))
    left <- function(stop = end) max(0, stop - gulab_erp_project_clock())
    needs <- Filter(function(r) (!isTRUE(r$project_read_verified) && !isTRUE(r$project_cached)) || !grepl("^[0-9]{7}$", requisition_text(r$project)), records)
    orders <- unique(vapply(needs, function(r) requisition_text(r$erp), character(1)))
    orders <- orders[grepl("^[0-9]{5}/[0-9]{8,12}$", orders)]
    limit <- max(1L, min(30L, as.integer(limit)))
    selected <- utils::head(orders, limit)
    failed <- partial <- unopened <- character()
    info <- list()
    found <- read <- 0L
    timed_out <- FALSE
    owned_tabs<-character();foreground_used<-FALSE
    on.exit({for(id in owned_tabs)try(browser$owner$Target$closeTarget(targetId=id),silent=TRUE)
      if(foreground_used)try(browser$owner$Target$activateTarget(targetId=browser$tab$get_target_id()),silent=TRUE)},add=TRUE)
    progress_last<-0
    notify<-function(value,detail){value<-max(progress_last,value);progress_last<<-value;elapsed<-round(gulab_erp_project_clock()-start);gulab_erp_flow_progress(progress,value,paste0(detail,' (',elapsed,'s elapsed)'))}
    notify(0,paste(length(selected),'orders need accounting details'))
    initial <- gulab_erp_project_targets(browser)
    if (length(selected) && !length(initial)) 
        stop("ERP is not connected. Open ERP and finish login/MFA first.")
    for (order_index in seq_along(selected)) {
        order<-selected[order_index]
        if (left() < 1) {
            timed_out <- TRUE
            break
        }
        stop <- min(end, gulab_erp_project_clock() + max(1, min(45, page_seconds)))
        snapshots <- list()
        tried <- character()
        why <- character()
        inactive_tabs <- character()
        order_progress<-function(stage,fraction=0)notify((order_index-1+fraction)/max(1,length(selected)),paste0(order_index,'/',length(selected),' · ',order,' · ',stage))
        order_progress('Finding the order')
        read_tab <- function(target) {
            id <- target$targetId
            if (id %in% tried || left(stop) < 0.3) 
                return(invisible(NULL))
            tried <<- c(tried, id)
            result <- tryCatch({
                tab <- gulab_erp_project_tab(browser, id)
                probe <- gulab_erp_project_tab_eval(tab, "probe", order, min(2, left(stop)))
                if (isTRUE(probe$headless)) 
                  stop("headless_erp_connection")
                if (!isTRUE(probe$ok) || isTRUE(probe$inactive)) {
                  if (isTRUE(probe$inactive)) 
                    inactive_tabs <<- unique(c(inactive_tabs, id))
                  stop(if (isTRUE(probe$inactive)) 
                    "erp_tab_inactive"
                  else "outside_erp")
                }
                if (!identical(paste(probe$bu, probe$req, sep = "/"), order)) 
                  stop("different_order_in_tab")
                attr(browser$owner, "gulab_erp_last_target") <- id
                value<-NULL
                phases<-c(lines='Expanding order lines',accounting='Expanding Accounting Lines',details='Opening More Details',collect='Reading Project, Fund and Department')
                for(pass in 1:2){
                  for(phase in names(phases)){
                    if(left(stop)<.3)break
                    order_progress(phases[[phase]],.15+.6*match(phase,names(phases))/4)
                    value<-gulab_erp_project_tab_eval(tab,'read',order,min(5,left(stop)),phase=phase)
                    if(isTRUE(value$inactive))stop('erp_tab_inactive')
                  }
                  if(!is.null(value)&&any(vapply(value$lines,function(x)length(x$rows)>0L,logical(1))))break
                  if(left(stop)>.5)Sys.sleep(.35)
                }
                value
            }, error = function(e) list(reason = conditionMessage(e)))
            if (isTRUE(result$ok) && identical(paste(result$bu, result$req, sep = "/"), order) && !isTRUE(result$inactive)) 
                snapshots[[id]] <<- result
            if (nzchar(requisition_text(result$reason))) 
                why <<- c(why, requisition_text(result$reason))
            invisible(NULL)
        }
        targets <- gulab_erp_project_targets(browser, min(3, max(1, left(stop))))
        ordered <- Filter(function(t) identical(gulab_erp_project_url_order(requisition_text(t$url)), order), targets)
        for (t in ordered) read_tab(t)
        if (!length(snapshots)) 
            for (t in targets) {
                if (t$targetId %in% tried || left(stop) < 1) 
                  next
                probe <- tryCatch(gulab_erp_project_tab_eval(gulab_erp_project_tab(browser, t$targetId), "probe", order, 
                  min(2, left(stop))), error = function(e) NULL)
                if (!is.null(probe) && identical(paste(probe$bu, probe$req, sep = "/"), order)) 
                  read_tab(t)
            }
        has_rows <- function() any(vapply(snapshots, function(s) any(vapply(s$lines, function(l) length(l$rows) > 0L, logical(1))), 
            logical(1)))
        direct_id <- ""
        if (!has_rows() && left(stop) > 4) {
            for (u in utils::head(tryCatch(gulab_erp_project_direct_urls(browser, order, records), error = function(e) character()), 
                1L)) {
                if (has_rows() || left(stop) < 4) 
                  break
                id <- tryCatch(browser$owner$Target$createTarget(url = u, background = TRUE, timeout_ = 5)$targetId, error = function(e) "")
                if (!nzchar(id)) {
                  why <- c(why, "direct_open_failed")
                  break
                }
                direct_id <- id;owned_tabs<-unique(c(owned_tabs,id));order_progress("Reading an accounting tab in the background",.1)
                give_up <- min(stop, gulab_erp_project_clock() + 15)
                repeat {
                  Sys.sleep(0.8)
                  tried <- setdiff(tried, id)
                  read_tab(list(targetId = id))
                  if (has_rows() || id %in% inactive_tabs || left(give_up) < 0.5) 
                    break
                }
                if (has_rows()) 
                  break
                try(browser$owner$Target$closeTarget(targetId = id), silent = TRUE)
                direct_id <- ""
            }
        }
        for (attempt in 1:3) {
            if (has_rows() || left(stop) < 1) 
                break
            targets <- gulab_erp_project_targets(browser, min(3, max(1, left(stop))))
            opened <- FALSE
            for (t in targets) {
                if (left(stop) < 1) 
                  break
                action <- tryCatch({
                  foreground_used<-TRUE;order_progress("ERP needs its native detail window",.1)
                  browser$owner$Target$activateTarget(targetId = t$targetId, timeout_ = min(2, left(stop)))
                  gulab_erp_project_tab_eval(gulab_erp_project_tab(browser, t$targetId), "open", order, min(3, left(stop)))
                }, error = function(e) NULL)
                if (is.null(action) || !nzchar(requisition_text(action$action))) 
                  next
                opened <- TRUE
                tried <- setdiff(tried, t$targetId)
                inactive_before <- inactive_tabs
                child_expected <- isTRUE(action$expectsNewTab) || action$action %in% c("requisition_lifeline", "native_new_window")
                poll_end <- if (child_expected) 
                  stop
                else min(stop, gulab_erp_project_clock() + if (action$action %in% c("close_details", "view_order_details")) 1 else 5)
                repeat {
                  current <- gulab_erp_project_targets(browser, min(2, max(0.3, left(poll_end))))
                  fresh <- Filter(function(x) !x$targetId %in% vapply(targets, function(z) z$targetId, character(1)), current)
                  known <- Filter(function(x) identical(gulab_erp_project_url_order(requisition_text(x$url)), order) || (!child_expected && 
                    identical(x$targetId, t$targetId)), current)
                  candidates <- c(fresh, Filter(function(x) !x$targetId %in% vapply(fresh, function(z) z$targetId, character(1)), 
                    known))
                  candidates <- Filter(function(x) !x$targetId %in% inactive_tabs && (!child_expected || !identical(x$targetId, 
                    t$targetId)), candidates)
                  for (candidate in candidates) {
                    probe <- tryCatch(gulab_erp_project_tab_eval(gulab_erp_project_tab(browser, candidate$targetId), "probe", 
                      order, min(1, max(0.2, left(stop)))), error = function(e) NULL)
                    if (!is.null(probe) && identical(paste(probe$bu, probe$req, sep = "/"), order)) {
                      tried <- setdiff(tried, candidate$targetId)
                      read_tab(candidate)
                    }
                  }
                  if (has_rows() || length(setdiff(inactive_tabs, inactive_before)) || left(poll_end) < 0.3) 
                    break
                  Sys.sleep(min(0.2, left(poll_end)))
                }
                if (child_expected && !has_rows() && !length(setdiff(inactive_tabs, inactive_before))) 
                  why <- c(why, "native_detail_not_ready")
                break
            }
            if (!opened) {
                unopened <- c(unopened, order)
                break
            }
            if (child_expected) 
                break
        }
        if (nzchar(direct_id)) {
            try(browser$owner$Target$closeTarget(targetId = direct_id), silent = TRUE)
            attr(browser$owner, "gulab_erp_last_target") <- NULL
        }
        overlay <- gulab_erp_project_overlay(records, order, snapshots)
        records <- overlay$records
        found <- found + overlay$found
        if (length(snapshots)) 
            read <- read + 1L
        if (isTRUE(overlay$partial)) 
            partial <- c(partial, order)
        if (!has_rows() || isTRUE(overlay$conflict)) 
            failed <- c(failed, order)
        info[[order]] <- list(tabs = names(snapshots), reason = unique(why), inactive_tabs = inactive_tabs, partial = overlay$partial, 
            conflict = overlay$conflict)
        if (!has_rows() && any(c("erp_tab_inactive", "headless_erp_connection") %in% why)) 
            attr(browser$owner, "gulab_erp_needs_reconnect") <- TRUE
        order_progress(if(order%in%failed)"Project needs review"else"Order read",1)
        if (left() < 0.3) 
            timed_out <- TRUE
    }
    notify(1,paste(length(info),"orders checked;",length(setdiff(orders,names(info))),"remaining for another batch"))
    pending <- unique(vapply(Filter(function(r) !grepl("^[0-9]{7}$", requisition_text(r$project)) || isTRUE(r$project_partial) || 
        isTRUE(r$project_conflict), records), function(r) requisition_text(r$erp), character(1)))
    list(browser = browser, records = records, read = read, found = found, available = sum(vapply(records, function(r) grepl("^[0-9]{7}$", 
        requisition_text(r$project)), logical(1))), failed = unique(failed), partial = unique(partial), unopened = unique(unopened), 
        pending = pending, info = info, timed_out = timed_out, remaining = setdiff(orders, names(info)))
}
GULAB_ERP_PROJECT_TABS_VERSION <- "1.4.0"

# ---- ERP auto-login (BETA, added by gulab_erp_autologin) ----
# Credentials live in the Windows Credential Manager (keyring service "GuLab_ERP"); nothing is written to disk or logged.
gulab_erp_cred <- function() {
  if (file.exists("erp_autologin_off.txt") || !requireNamespace("keyring", quietly = TRUE)) return(NULL)
  tryCatch({
    k <- keyring::key_list("GuLab_ERP"); if (!nrow(k)) return(NULL)
    list(user = k$username[1], pass = keyring::key_get("GuLab_ERP", k$username[1]))
  }, error = function(e) NULL)
}
gulab_erp_autologin_js <- function(user, pass) {
  q <- function(x) gsub("</", "<\\\\/", jsonlite::toJSON(x, auto_unbox = TRUE), fixed = TRUE)
  paste0("(() => { const U=", q(user), ", P=", q(pass), ";",
 "const vis=e=>!!e.getClientRects().length&&getComputedStyle(e).visibility!=='hidden';",
 "const docs=[document];for(const f of document.querySelectorAll('iframe,frame')){try{if(f.contentDocument)docs.push(f.contentDocument);}catch(e){}}",
 "for(const d of docs){const pw=Array.from(d.querySelectorAll('input[type=\"password\"]')).find(vis);if(!pw)continue;",
 "const scope=pw.form||d;const ins=Array.from(scope.querySelectorAll('input')).filter(i=>vis(i)&&/^(text|email|)$/i.test(i.type||''));",
 "const un=ins.find(i=>/user|login|name|id/i.test((i.name||'')+(i.id||'')))||ins[0];if(!un)return 'no_user_field';",
 "const set=(el,v)=>{const s=Object.getOwnPropertyDescriptor(HTMLInputElement.prototype,'value').set;s.call(el,v);el.dispatchEvent(new Event('input',{bubbles:true}));el.dispatchEvent(new Event('change',{bubbles:true}));};",
 "set(un,U);set(pw,P);",
 "const btn=Array.from(scope.querySelectorAll('button,input[type=\"submit\"],input[type=\"button\"],a')).filter(vis).find(b=>/sign ?in|log ?in|submit|continue/i.test((b.value||'')+(b.innerText||'')+(b.name||'')+(b.id||'')));",
 "if(btn)btn.click();else if(pw.form)pw.form.submit();else return 'no_submit';return 'submitted';}",
 "return 'no_login_form';})()")
}
gulab_erp_autologin_try <- function(browser) {
  tries <- attr(browser$owner, "gulab_erp_autologin_tries"); if (is.null(tries)) tries <- 0L
  if (tries >= 2L) return(FALSE)
  cred <- gulab_erp_cred(); if (is.null(cred)) return(FALSE)
  if (!requireNamespace("jsonlite", quietly = TRUE)) return(FALSE)
  res <- tryCatch(browser$tab$Runtime$evaluate(expression = gulab_erp_autologin_js(cred$user, cred$pass), returnByValue = TRUE, timeout_ = 3)$result$value, error = function(e) "error")
  cred <- NULL
  attr(browser$owner, "gulab_erp_autologin_tries") <- tries + 1L
  isTRUE(identical(res, "submitted"))
}

