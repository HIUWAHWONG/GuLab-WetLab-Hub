# gulab_help v2: Help page (role guides + What's new). Guides are plain text files in docs/help/<Role>.md
gulab_help_dir <- function() {
  for (d in c(file.path(APP_ROOT, "docs", "help"), "docs/help")) if (dir.exists(d)) return(d)
  ""
}
gulab_help_default_roles <- c("Lab_User", "Inventory_Editor", "Inventory_Manager", "Super_Admin")
gulab_help_roles <- function(store = NULL) {
  r <- tryCatch({
    sh <- get_sheet(store, "Role_Permissions"); col <- find_col(sh, c("^Role$"))
    v <- trimws(as.character(sh[[col]])); v[nzchar(v) & !is.na(v)]
  }, error = function(e) character())
  if (!length(r)) return(gulab_help_default_roles)
  r <- unique(r); c(intersect(gulab_help_default_roles, r), setdiff(r, gulab_help_default_roles))
}
gulab_help_file <- function(role) {
  dir <- gulab_help_dir(); if (!nzchar(dir)) return("")
  key <- gsub("[^A-Za-z0-9]+", "_", trimws(role %||% ""))
  for (k in c(key, "Lab_User")) { f <- file.path(dir, paste0(k, ".md")); if (nzchar(k) && file.exists(f)) return(f) }
  ""
}
gulab_help_read <- function(f) {
  r <- readBin(f, "raw", file.info(f)$size); t <- rawToChar(r); Encoding(t) <- "UTF-8"
  t <- gsub("\r\n", "\n", sub("^\ufeff", "", t), fixed = TRUE)
  strsplit(t, "\n", fixed = TRUE)[[1]]
}
gulab_help_md <- function(lines) {
  h <- commonmark::markdown_html(paste(lines, collapse = "\n"), extensions = TRUE)
  h <- gsub("<table>", "<div class=\"help-tbl\"><table>", h, fixed = TRUE); h <- gsub("</table>", "</table></div>", h, fixed = TRUE)
  HTML(h)
}
gulab_help_role_ui <- function(role, hidden = FALSE) {
  f <- gulab_help_file(role)
  if (!nzchar(f)) return(list(hero = NULL, body = div(class = "settings-info-note", "No help file was found in docs\\help.")))
  x <- gulab_help_read(f); x <- x[!grepl("^<!--", x)]
  title <- sub("^# +", "", x[grepl("^# ", x)][1]); if (is.na(title)) title <- paste("Help for", role)
  x <- x[!grepl("^# ", x)]
  starts <- grep("^## ", x)
  intro <- if (length(starts)) x[seq_len(starts[1] - 1L)] else x
  secs <- lapply(seq_along(starts), function(i) {
    e <- if (i < length(starts)) starts[i + 1L] - 1L else length(x)
    tags$details(class = "help-sec", open = if (i == 1L) NA else NULL,
      tags$summary(span(class = "help-num"), span(class = "help-sec-title", sub("^## +", "", x[starts[i]]))),
      div(class = "help-body", gulab_help_md(if (starts[i] < e) x[(starts[i] + 1L):e] else "")))
  })
  toc <- lapply(seq_along(starts), function(i) tags$a(href = "#", class = "help-toc-item", `data-i` = i - 1L, span(class = "help-toc-t", sub("^## +", "", x[starts[i]]))))
  list(
    hero = div(class = "help-hero", `data-role` = role, style = if (hidden) "display:none" else NULL, span(class = "help-badge", gsub("_", " ", role)), h2(class = "help-title", title), if (any(nzchar(trimws(intro)))) div(class = "help-intro", gulab_help_md(intro))),
    body = div(class = "help-role", `data-role` = role, style = if (hidden) "display:none" else NULL,
      div(class = "help-layout", div(class = "help-toc", div(class = "help-toc-h", "On this page"), toc), div(class = "help-secs", secs))))
}
gulab_help_css <- function() tags$style(HTML("
.gulab-help-page{--hb:#2f6fed;--hbg:#f3f7ff;--hline:#e3eaf6;--hink:#26324a;--hsoft:#64718b;width:100%}
.gulab-help-page *{min-width:0}
.help-bar{display:flex;gap:8px;align-items:center;flex-wrap:wrap;margin:0 0 10px}.help-bar .help-chips{margin:0 0 0 auto}
.help-bar .gcl-wrap{display:block;width:300px;max-width:100%}.help-bar input{width:100%;border-radius:999px;border:1px solid var(--hline);background:#fff;padding-left:14px}
.help-link{background:none;border:0;color:var(--hb);font-size:13px;cursor:pointer;padding:2px 6px}.help-link:hover{text-decoration:underline}
.help-chips{display:flex;gap:6px;flex-wrap:wrap}
.help-chip{border:1px solid var(--hline);background:#fff;color:var(--hink);border-radius:999px;padding:3px 12px;font-size:13px;cursor:pointer;white-space:nowrap}.help-chip:hover{background:var(--hbg)}.help-chip.is-on{background:var(--hb);color:#fff;border-color:var(--hb)}
.gulab-help-page .page-header{align-items:center}.gulab-help-page .page-actions{flex:1 1 auto;max-width:900px;min-width:0}.help-heroes{min-width:0}
.help-hero{display:flex;flex-wrap:wrap;align-items:center;gap:3px 10px;background:linear-gradient(135deg,#eef4ff 0%,#f1fbf7 100%);border:1px solid var(--hline);border-radius:12px;padding:8px 14px;margin:0}
.help-badge{display:inline-block;background:#fff;color:var(--hb);border:1px solid #cfe0ff;border-radius:999px;font-size:11px;font-weight:700;letter-spacing:.06em;text-transform:uppercase;padding:2px 10px}
.help-title{font-size:16px;font-weight:700;margin:0;color:var(--hink)}
.help-intro{flex-basis:100%;color:var(--hsoft);font-size:13px;max-width:90ch}.help-intro p{margin:0}
.help-layout{display:grid;grid-template-columns:220px minmax(0,1fr);gap:14px;align-items:start}
.help-toc{position:sticky;top:8px;background:#fff;border:1px solid var(--hline);border-radius:14px;padding:10px 8px;counter-reset:htoc;box-shadow:0 1px 6px rgba(47,111,237,.05)}
.help-toc-h{font-size:11px;font-weight:700;letter-spacing:.08em;text-transform:uppercase;color:var(--hsoft);padding:2px 8px 8px}
.help-toc-item{display:flex;align-items:center;gap:9px;padding:6px 8px;margin:1px 0;border-radius:9px;color:var(--hink);font-size:13px;text-decoration:none;line-height:1.25;transition:background .12s}
.help-toc-item::before{counter-increment:htoc;content:counter(htoc);flex:none;width:20px;height:20px;border-radius:50%;background:var(--hbg);color:var(--hb);font-size:11px;font-weight:700;display:inline-flex;align-items:center;justify-content:center}
.help-toc-item:hover{background:var(--hbg);color:var(--hb)}
.help-toc-item.is-active{background:#e8f0ff;color:#1f4fc4;font-weight:600}.help-toc-item.is-active::before{background:var(--hb);color:#fff}
.help-secs{counter-reset:hsec}
.help-sec{background:#fff;border:1px solid var(--hline);border-radius:12px;margin:0 0 10px;overflow:hidden}
.help-sec[open]{box-shadow:0 2px 10px rgba(47,111,237,.07)}
.help-sec>summary{list-style:none;cursor:pointer;display:flex;gap:12px;align-items:center;padding:12px 16px;font-weight:600;color:var(--hink)}
.help-sec>summary::-webkit-details-marker{display:none}
.help-sec>summary::after{content:'+';margin-left:auto;color:var(--hsoft);font-size:18px;line-height:1}.help-sec[open]>summary::after{content:'\\2212'}
.help-num{counter-increment:hsec;width:26px;height:26px;border-radius:50%;background:var(--hbg);color:var(--hb);display:inline-flex;align-items:center;justify-content:center;font-size:13px;font-weight:700;flex:none}
.help-num::before{content:counter(hsec)}
.help-sec[open]>summary{background:#fafcff;border-bottom:1px solid var(--hline)}
.help-body{padding:12px 18px 14px;line-height:1.6;color:var(--hink);overflow-wrap:anywhere}
.help-body p{margin:0 0 8px}.help-body ul,.help-body ol{padding-left:22px;margin:0 0 8px}.help-body li{margin:4px 0}.help-body li::marker{color:var(--hb)}
.help-body strong{background:#eef3ff;color:#1f4fc4;padding:0 5px;border-radius:5px;font-weight:600}
.help-body code{background:#f3f5f9;color:#3b4660;border-radius:5px;padding:1px 5px;font-size:.92em}
.help-body a{color:var(--hb)}
.help-body blockquote{margin:10px 0 4px;padding:9px 14px;background:#fff8e6;border-left:4px solid #f2b94b;border-radius:8px;color:#5b4a1a}.help-body blockquote p{margin:0}.help-body blockquote strong{background:none;color:#8a5a00;padding:0}
.help-tbl{overflow-x:auto;margin:6px 0 10px}.help-body table{border-collapse:separate;border-spacing:0;width:100%;font-size:13.5px;border:1px solid var(--hline);border-radius:10px;overflow:hidden}
.help-body th{background:#f1f5fc;color:#41506e;text-align:left;font-weight:600;padding:8px 12px}.help-body td{padding:8px 12px;border-top:1px solid var(--hline)}.help-body tr:nth-child(even) td{background:#fafbfe}
.help-empty{margin-top:8px}
@media (max-width:820px){.help-layout{grid-template-columns:1fr}.help-toc{display:none}}
"))
gulab_help_ui <- function(profile, store = NULL) {
  role <- profile$role %||% ""
  is_admin <- identical(tolower(role), "super_admin")
  roles <- gulab_help_roles(store)
  chips <- if (is_admin) div(class = "help-chips", lapply(roles, function(r) tags$button(type = "button", class = paste("help-chip", if (identical(r, role)) "is-on"), `data-role` = r, gsub("_", " ", r))))
  parts <- if (is_admin) lapply(roles, function(r) gulab_help_role_ui(r, hidden = !identical(r, role))) else list(gulab_help_role_ui(role))
  guide <- lapply(parts, function(p) p$body); heroes <- lapply(parts, function(p) p$hero)
  tagList(
    gulab_help_css(),
    div(class = "gulab-help-page", page_header("Help", paste0("Guide for your role: ", gsub("_", " ", role), " - version ", APP_VERSION), actions = div(class = "help-heroes", heroes)),
      bslib::navset_card_tab(id = "help_tab",
        bslib::nav_panel("User guide",
          div(class = "help-bar", tags$input(type = "text", id = "help_filter", class = "form-control form-control-sm", placeholder = "Search this guide"),
            tags$button(type = "button", class = "help-link", id = "help_expand", "Expand all"), tags$button(type = "button", class = "help-link", id = "help_collapse", "Collapse all"), chips),
          guide, div(class = "help-empty settings-info-note", style = "display:none", "Nothing matches your search.")),
        bslib::nav_panel("What's new", gulab_update_history_ui()))),
    tags$script(HTML("(function(){var f=document.getElementById('help_filter');if(!f||f.dataset.hb)return;f.dataset.hb=1;
function cur(){var r=null;document.querySelectorAll('.help-role').forEach(function(x){if(x.style.display!=='none')r=x;});return r;}
function run(){var q=f.value.toLowerCase().trim(),n=0,r=cur();if(r)r.querySelectorAll('.help-sec').forEach(function(s,i){var ok=!q||s.textContent.toLowerCase().indexOf(q)>=0;s.style.display=ok?'':'none';var t=r.querySelectorAll('.help-toc-item')[i];if(t)t.style.display=ok?'':'none';if(q&&ok)s.open=true;if(ok)n++;});var em=document.querySelector('.help-empty');if(em)em.style.display=n?'none':'';}
f.addEventListener('input',run);f.addEventListener('change',run);
function all(o){var r=cur();if(r)r.querySelectorAll('.help-sec').forEach(function(s){if(s.style.display!=='none')s.open=o;});}
document.getElementById('help_expand').addEventListener('click',function(){all(true);});document.getElementById('help_collapse').addEventListener('click',function(){all(false);});
document.addEventListener('click',function(e){var a=e.target.closest&&e.target.closest('.help-toc-item');if(!a)return;e.preventDefault();var r=a.closest('.help-role'),s=r.querySelectorAll('.help-sec')[+a.dataset.i];if(s){s.open=true;s.scrollIntoView({behavior:'smooth',block:'start'});}});
document.querySelectorAll('.help-chip').forEach(function(b){b.addEventListener('click',function(){document.querySelectorAll('.help-chip').forEach(function(x){x.classList.toggle('is-on',x===b);});document.querySelectorAll('.help-role,.help-hero').forEach(function(r){r.style.display=r.getAttribute('data-role')===b.getAttribute('data-role')?'':'none';});run();setTimeout(function(){document.dispatchEvent(new Event('scroll'));},50);});});})();")),
    tags$script(HTML("(function(){if(window.__gulabHelpSpy)return;window.__gulabHelpSpy=1;var raf=0;function spy(){raf=0;var r=null;document.querySelectorAll('.help-role').forEach(function(x){if(x.style.display!=='none')r=x;});if(!r)return;var secs=r.querySelectorAll('.help-sec'),tocs=r.querySelectorAll('.help-toc-item'),cur=-1;secs.forEach(function(s,i){if(s.style.display==='none')return;if(s.getBoundingClientRect().top<=140)cur=i;});if(cur<0){for(var k=0;k<secs.length;k++){if(secs[k].style.display!=='none'){cur=k;break;}}}tocs.forEach(function(t,i){t.classList.toggle('is-active',i===cur);});}
document.addEventListener('scroll',function(){if(!raf)raf=requestAnimationFrame(spy);},true);document.addEventListener('click',function(){setTimeout(spy,350);});setTimeout(spy,500);})();"))
  )
}
