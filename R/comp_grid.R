# Grid components (v1.5.0): reusable UI pieces for spatial containers - rack map SVG, box grid, hover bubble, Dymo label sheet, page shells.
# Pure rendering: callers pass data in, nothing here reads or writes files.

# Top-view picture of a tank: square racks laid out as they stand in the tank. Each rack is clickable.
# layout "cols": columns of racks (cfg$cols, e.g. c(2,3,2)); layout "quad": a cross splits the tank into 4 areas of `group` racks each.
ln2_rack_rects <- function(n, layout = "cols", cols = NULL, group = 3L) {
  rects <- list()
  if (identical(layout, "quad") && n == 12L && group == 3L) {
    w <- 36; base <- list(c(16, 58), c(56, 18), c(56, 58))      # 3 racks fill one quarter of the tank
    for (q in 1:4) for (j in 1:3) {
      x <- base[[j]][1]; y <- base[[j]][2]
      if (q %in% c(2L, 3L)) x <- 200 - x - w
      if (q %in% c(3L, 4L)) y <- 200 - y - w
      rects[[(q - 1L) * 3L + j]] <- c(x = x, y = y, w = w, h = w)
    }
    return(rects)
  }
  if (is.null(cols) || sum(cols) != n) { k <- ceiling(sqrt(n)); cols <- rep(k, ceiling(n / k)); cols[length(cols)] <- n - sum(cols[-length(cols)]) }
  sz <- min(50, 156 / max(cols), 156 / length(cols)); gap <- 3; nc <- length(cols); i <- 0L
  tw <- nc * sz + (nc - 1) * gap; x0 <- 100 - tw / 2
  for (c in seq_len(nc)) { th <- cols[c] * sz + (cols[c] - 1) * gap; y0 <- 100 - th / 2
    for (r in seq_len(cols[c])) { i <- i + 1L; rects[[i]] <- c(x = x0 + (c - 1) * (sz + gap), y = y0 + (r - 1) * (sz + gap), w = sz, h = sz) } }
  rects
}

# Rack colours: racks in the same column (cols layout) or quarter (quad layout) of the tank share a colour,
# so the tank picture, the Rack label and the box chips all point to the same place.
ln2_hues <- c(222, 152, 28, 286, 188)

ln2_rack_groups <- function(n, layout = "cols", cols = NULL, group = 3L) {
  if (identical(layout, "quad") && n == 12L && group == 3L) return(rep(1:4, each = 3L))
  if (is.null(cols) || sum(cols) != n) { k <- ceiling(sqrt(n)); cols <- rep(k, ceiling(n / k)); cols[length(cols)] <- n - sum(cols[-length(cols)]) }
  rep(seq_along(cols), cols)
}

ln2_rack_hue <- function(rack, racks, layout = "cols", cols = NULL, group = 3L) {
  i <- match(rack, racks); if (is.na(i)) return(222)
  g <- ln2_rack_groups(length(racks), layout, cols, group); ln2_hues[(g[i] - 1L) %% length(ln2_hues) + 1L]
}

ln2_tank_svg <- function(racks, counts, selected, input_id, compact = FALSE, layout = "cols", cols = NULL, group = 3L, occ = NULL, toggle = TRUE) {   # occ: named 0..1 occupancy per rack (sector fill); toggle = FALSE keeps the picked sector picked
  n <- length(racks); rects <- ln2_rack_rects(n, layout, cols, group)
  secs <- lapply(seq_len(n), function(i) {
    r <- rects[[i]]; k <- counts[racks[i]]; k <- if (is.na(k)) 0L else as.integer(k); on <- identical(selected, racks[i])
    tags$g(class = paste("ln2-sector", if (on) "is-on" else if (k == 0L) "is-empty" else ""), style = paste0("--rk-h:", ln2_rack_hue(racks[i], racks, layout, cols, group), if (!is.null(occ)) paste0(";--occ:", format(round(min(1, max(0, as.numeric(occ[racks[i]] %||% 0))), 2), nsmall = 2))), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", input_id, if (on && toggle) "all" else racks[i]),
      tags$title(paste0("Rack ", racks[i], ": ", k, " vial", if (k == 1L) "" else "s", if (!is.null(occ)) paste0(" (", round(100 * min(1, max(0, as.numeric(occ[racks[i]] %||% 0)))), "% full)"))),
      tags$rect(x = r[["x"]], y = r[["y"]], width = r[["w"]], height = r[["h"]], rx = 3),
      tags$text(x = r[["x"]] + r[["w"]] / 2, y = r[["y"]] + r[["h"]] / 2 + if (compact) 6 else 1, class = "ln2-sec-l", `text-anchor` = "middle", racks[i]),
      if (!compact) tags$text(x = r[["x"]] + r[["w"]] / 2, y = r[["y"]] + r[["h"]] / 2 + 14, class = "ln2-sec-n", `text-anchor` = "middle", k))
  })
  tags$svg(viewBox = "0 0 200 200", class = "ln2-svg", role = "img", `aria-label` = "Tank racks, top view",
    tags$circle(cx = 100, cy = 100, r = 96, class = "ln2-wall"),
    if (identical(layout, "quad")) tagList(tags$line(x1 = 4, y1 = 100, x2 = 196, y2 = 100, class = "ln2-cross"), tags$line(x1 = 100, y1 = 4, x2 = 100, y2 = 196, class = "ln2-cross")),
    secs)
}

# ---- UI ----------------------------------------------------------------------------------------------------
ln2_ui <- function(id, tank, label) {
  ns <- NS(id)
  div(class = "gulab-ln2-page",
    tags$head(tags$script(src = paste0("ln2-tip.js?v=", tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0")), defer = NA),
      tags$script(src = paste0("ln2-find.js?v=", tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0")), defer = NA),
      tags$script(src = paste0("ln2-select.js?v=", tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0")), defer = NA)),
    uiOutput(ns("alerts")),
    # v1.5.1: 3-column grid (92px 1fr auto, ~88 px high): left = 84px circular tank radar (spans both rows); centre row 1 = owner switch + rack pills,
    # centre row 2 = box buttons (B1 (67)); right row 1 = status + Quick guide, right row 2 = Box map | List | Tank care + vial search.
    div(class = "ln2-p4-nav",
      div(class = "ln2-nv-radar", uiOutput(ns("p4_radar"))),
      div(class = "ln2-nv-l1 ln2-rowlab ln2-rowlab-rack", "Rack"),
      div(class = "ln2-nv-r1c", uiOutput(ns("p4_row1"))),
      div(class = "ln2-nv-r1r", uiOutput(ns("p4_status"))),
      div(class = "ln2-nv-l2 ln2-rowlab ln2-rowlab-box", "Box"),
      div(class = "ln2-nv-r2c", uiOutput(ns("p4_boxes"), class = "ln2-p4-boxes")),
      div(class = "ln2-nv-r2r", uiOutput(ns("p4_tabs"), inline = TRUE),
        conditionalPanel("input.tab != 'items' && input.tab != 'care'", ns = ns,
          # v1.5.2: prominent Find a vial box - magnifier prefix, light-gray border, deep-blue focus glow, x clear button, result card under it
          div(class = "asset-find-filter ln2-search p4-vsearch ln2-sbox", `data-clear` = ns("vsearch"),
            span(class = "ln2-sicon", `aria-hidden` = "true", HTML('<svg viewBox="0 0 24 24" width="15" height="15" fill="none" stroke="currentColor" stroke-width="2.2" stroke-linecap="round"><circle cx="10.5" cy="10.5" r="6.5"/><path d="M15.5 15.5L21 21"/></svg>')),
            textInput(ns("vsearch"), NULL, placeholder = "Find a vial...", width = "100%"),
            tags$button(type = "button", class = "ln2-sclear", title = "Clear search (Esc)", `aria-label` = "Clear search", HTML("&times;")),
            uiOutput(ns("vpop")))))),
    tabsetPanel(id = ns("tab"), type = "tabs", selected = "map",
      tabPanel("Box map", value = "map",
        div(class = "ln2-map-grid",
          div(class = "ln2-map-main",
            div(class = "ln2-toolbar ln2-toolbar-map", uiOutput(ns("map_title"))),
            uiOutput(ns("map_guide")), uiOutput(ns("map_actions")), uiOutput(ns("boxgrid"))),   # v1.8.0: map_actions = selection bar (fixed-height slot, so the grid never jumps while dragging)
          div(class = "ln2-map-side",
            conditionalPanel("input.vsearch", ns = ns,
              div(class = "ln2-sub", "Found", span(class = "ln2-hint", "click a row to jump to that slot")),
              div(class = "full-table-panel ln2-panel", DTOutput(ns("vfound")))),
            uiOutput(ns("out_now_m")),
            div(class = "ln2-sub ln2-sub-log", "Recent activity", div(class = "ln2-logfilter", selectInput(ns("log_rng_sel_m"), NULL, choices = c("Today" = "today", "Last 7 days" = "7d", "Last 30 days" = "30d", "All time" = "all"), selected = "7d", width = "118px"), uiOutput(ns("log_who_m"), inline = TRUE))),
            uiOutput(ns("log_note_m")),
            div(class = "full-table-panel ln2-panel ln2-log", DTOutput(ns("log_m")))))),
      tabPanel("List", value = "items",
        div(class = "ln2-grid ln2-grid-main",
          div(class = "ln2-left",
            div(class = "ln2-itemsbar", uiOutput(ns("rackbar")), div(class = "asset-find-filter ln2-search", textInput(ns("search"), NULL, placeholder = paste0("Search ", label, " (name, rack, box...)"), width = "100%")),
              actionButton(ns("loc_open"), "Locations", icon = icon("location-dot"), class = "btn-light ln2-loc-btn", title = "Browse the tank by rack and box"),
              actionLink(ns("other"), "Item not listed?", class = "ln2-guide")),
            div(class = "full-table-panel ln2-panel", DTOutput(ns("items")))),
          div(class = "ln2-right",
            uiOutput(ns("out_now")),
            div(class = "ln2-sub ln2-sub-log", "Recent activity", div(class = "ln2-logfilter", selectInput(ns("log_rng_sel"), NULL, choices = c("Today" = "today", "Last 7 days" = "7d", "Last 30 days" = "30d", "All time" = "all"), selected = "7d", width = "118px"), uiOutput(ns("log_who"), inline = TRUE))),
            uiOutput(ns("log_note")),
            div(class = "full-table-panel ln2-panel ln2-log", DTOutput(ns("log")))))),
      tabPanel("Tank care", value = "care",
        div(class = "ln2-care-actions",
          actionButton(ns("c_level"), "Log level / refill", class = "btn-light"),
          actionButton(ns("c_report"), "Report a problem", class = "btn-light"),
          uiOutput(ns("c_admin"), inline = TRUE)),
        uiOutput(ns("care_id")),
        uiOutput(ns("care_tiles")),
        div(class = "ln2-sub", "Alerts", span(class = "ln2-hint", "admins: double-click an open alert to resolve it")),
        div(class = "full-table-panel ln2-panel", DTOutput(ns("alerts_tbl"))),
        div(class = "ln2-sub", "Maintenance and checks"),
        div(class = "full-table-panel ln2-panel", DTOutput(ns("maint_tbl"))))))
}

ln2_procedure_ui <- function(label) {
  tagList(
    tags$ol(class = "ln2-sop",
      tags$li(tags$b("Find it: "), "click a rack at the top, then a box; or type in the search box and click a row in ", tags$b("Found"), " to jump straight to that slot."),
      tags$li(tags$b("Take out: "), "click the filled slot on the Box map (a tick appears; the message beside the search box shows its number), then press ", tags$b("Take out"), ". Add a note if you like. Do it right away so the count stays true."),
      tags$li(tags$b("Bringing it back? "), "tick the box. It waits in ", tags$b("Out now"), " until you tap ", tags$b("Put back"), "."),
      tags$li(tags$b("Put in: "), "click an empty slot, then press ", tags$b("Put in"), " and fill in the material, passage and amount."),
      tags$li(tags$b("Details: "), "double-click a slot to see or edit that vial."),
      tags$li(tags$b("Slipped? "), "tap ", tags$b("Undo"), " in the message that appears, or double-click the entry in Activity."),
      tags$li(tags$b("Something wrong with the tank? "), "Tank care > ", tags$b("Report a problem"), ". An admin will pick it up.")),
    div(class = "ln2-note", "Safety: cryo gloves and face shield, never alone, keep the lid closed. Full procedure: Protocols > GL-PRO-003."))
}

ln2_guide_card_ui <- function() {
  step <- function(n, svg, title, sub) div(class = "ln2-gstep", div(class = "ln2-gico", HTML(svg)), div(class = "ln2-gtxt", tags$b(paste0(n, "  ", title)), span(sub)))
  arrow <- div(class = "ln2-garrow", HTML('<svg viewBox="0 0 30 20" width="30" height="20"><path d="M3 10h20M17 4l7 6-7 6" fill="none" stroke="#9aa6d8" stroke-width="2.4" stroke-linecap="round" stroke-linejoin="round"/></svg>'))
  tank <- '<svg viewBox="0 0 64 64" width="64" height="64"><circle cx="32" cy="32" r="29" fill="#f6f8fc" stroke="#27358f" stroke-width="2"/><g fill="#e8edff" stroke="#27358f"><rect x="14" y="20" width="11" height="11" rx="2"/><rect x="14" y="34" width="11" height="11" rx="2" fill="#27358f"/><rect x="27" y="12" width="11" height="11" rx="2"/><rect x="27" y="26" width="11" height="11" rx="2"/><rect x="27" y="40" width="11" height="11" rx="2"/><rect x="40" y="20" width="11" height="11" rx="2"/><rect x="40" y="34" width="11" height="11" rx="2"/></g></svg>'
  boxes <- paste0('<svg viewBox="0 0 64 64" width="64" height="64"><g font-family="Inter,Arial,sans-serif" text-anchor="middle">', paste(unlist(lapply(0:2, function(r) lapply(0:2, function(c) { k <- r * 3 + c + 1; on <- k == 5; x <- 4 + c * 19; y <- 6 + r * 19
    sprintf('<rect x="%d" y="%d" width="17" height="17" rx="4" fill="%s" stroke="#27358f" stroke-width="1.2"/><text x="%.1f" y="%d" font-size="8" font-weight="700" fill="%s">%d</text><rect x="%d" y="%d" width="%d" height="2" rx="1" fill="%s"/>', x, y, if (on) "#27358f" else "#eef2ff", x + 8.5, y + 10, if (on) "#fff" else "#27358f", k, x + 3, y + 13, if (on) 11 else 4 + (k * 5) %% 9, if (on) "#ffb86b" else "#27358f") }))), collapse = ""), '</g></svg>')
  grid <- paste0('<svg viewBox="0 0 64 64" width="64" height="64"><g stroke="#27358f" fill="#fff">', paste(unlist(lapply(0:4, function(r) lapply(0:4, function(c) sprintf('<rect x="%d" y="%d" width="10" height="10" fill="%s"/>', 7 + c * 11, 7 + r * 11, if (r == 2 && c == 2) "#ffb86b" else "#fff")))), collapse = ""), '</g></svg>')
  btns <- '<svg viewBox="0 0 64 64" width="64" height="64"><rect x="6" y="14" width="52" height="16" rx="8" fill="#fff4e0" stroke="#d97706"/><text x="32" y="26" text-anchor="middle" font-size="9" font-weight="700" fill="#b45309">Take out</text><rect x="6" y="36" width="52" height="16" rx="8" fill="#e8f7ee" stroke="#16a34a"/><text x="32" y="48" text-anchor="middle" font-size="9" font-weight="700" fill="#15803d">Put in</text></svg>'
  div(class = "ln2-guide-card", div(class = "ln2-guide-h", "How to find and log a vial"),
    div(class = "ln2-gsteps", step("1", tank, "Pick a rack", "the rack buttons at the top"), arrow, step("2", boxes, "Pick a box", "the Box buttons under the racks"), arrow, step("3", grid, "Click or drag over slots", "to select them (double-click for details)"), arrow, step("4", btns, "Take out / Put in", "buttons beside the search box, above the map")),
    div(class = "ln2-guide-or", "Or type in the search box to find a vial anywhere in the tank."))

}

label_html_doc <- function(labels, preset, copies = 1L, title = "Labels", autoprint = FALSE) {
  copies <- max(1L, min(50L, as.integer(copies)))
  esc <- function(x) htmltools::htmlEscape(x); f <- preset$font
  one <- function(l) sprintf('<div class="lbl"><div class="l1" style="font-size:%.2fpt">%s</div><div class="l2" style="font-size:%.2fpt">%s</div><div class="l3" style="font-size:%.2fpt">%s</div><div class="l4" style="font-size:%.2fpt">%s</div></div>',
    f * 1.18, esc(l[1]), f * 0.96, esc(l[2]), f * 0.9, esc(l[3]), f * 0.7, esc(l[4]))
  body <- paste(unlist(lapply(labels, function(l) rep(one(l), copies))), collapse = "")
  css <- sprintf("@page{size:%.1fmm %.1fmm;margin:0}*{box-sizing:border-box}html,body{margin:0;padding:0;font-family:Arial,Helvetica,sans-serif;color:#000}.lbl{width:%.1fmm;height:%.1fmm;padding:%.1fmm %.1fmm;overflow:hidden;page-break-after:always;break-after:page;display:flex;flex-direction:column;justify-content:space-between}.lbl div{white-space:nowrap;overflow:hidden;text-overflow:clip;line-height:1.12}.l1{font-weight:800}.l2{font-weight:600}.l3{font-weight:400}.l4{font-weight:400;color:#222}@media screen{body{background:#f3f4f6;padding:6px}.lbl{background:#fff;border:1px solid #cfd4dc;margin:0 6px 6px 0;display:inline-flex;vertical-align:top;page-break-after:auto;break-after:auto}}",
    preset$w, preset$h, preset$w, preset$h, min(1.2, preset$h * 0.06), min(1.6, preset$w * 0.06))
  paste0('<!DOCTYPE html><html><head><meta charset="utf-8"><title>', esc(title), '</title><style>', css, '</style></head><body>', body,
    if (isTRUE(autoprint)) '<script>window.onload=function(){setTimeout(function(){window.print();},250);};</script>' else '', '</body></html>')
}

# Hover card shared by every grid: title, optional passage chip and a list of (label, value) rows; empty values are dropped.
grid_bubble_html <- function(name, passage = "", rows = list(), badges = character()) {
  rows <- Filter(function(r) nzchar(trimws(as.character(r[[2]] %||% ""))), rows)
  paste0('<div class="lt-h"><span class="lt-t">', htmltools::htmlEscape(name), '</span>', if (nzchar(label_passage_text(passage))) paste0('<span class="lt-p">', htmltools::htmlEscape(label_passage_text(passage)), '</span>') else "", '</div>',
    paste(vapply(rows, function(r) ln2_tip_row(r[[1]], as.character(r[[2]])), ""), collapse = ""),
    if (length(badges)) paste0('<div class="lt-q">', paste(badges, collapse = ""), '</div>') else "")
}

# Renders one box. s = slot rows of this box (Slot, Material, Passage, Date, Person, Amount, Note, "Item ID"); tips = named character vector slot -> bubble html.
# v1.6.12: shared click / batch-select scripts. Batch mode = class "ln2-batch" on the grid: a click toggles one slot and keeps the others.
grid_click_js <- function(ns_sel) sprintf("var b=this;var g=b.closest('.ln2-slotgrid');var was=b.classList.contains('is-sel');if(!g.classList.contains('ln2-batch'))[].forEach.call(g.querySelectorAll('.is-sel'),function(x){x.classList.remove('is-sel')});b.classList.toggle('is-sel',!was);Shiny.setInputValue('%s',[].map.call(g.querySelectorAll('.is-sel'),function(x){return x.getAttribute('data-k')}),{priority:'event'});", ns_sel)
grid_batch_js <- function(ns_sel, what = c("empty", "occupied", "clear")) { what <- match.arg(what)
  cond <- switch(what, empty = "x.classList.contains('is-empty')", occupied = "!x.classList.contains('is-empty')", clear = "false")
  sprintf("var g=document.querySelector('.ln2-slotgrid');if(!g)return;[].forEach.call(g.querySelectorAll('.ln2-slot'),function(x){x.classList.toggle('is-sel',%s)});Shiny.setInputValue('%s',[].map.call(g.querySelectorAll('.is-sel'),function(x){return x.getAttribute('data-k')}),{priority:'event'});", cond, ns_sel) }
# v1.6.13 mode-switch toolbar. Normal: [normal buttons] + Batch toggle. Batch: "N selected" pill (slots in tooltip), one Select menu, Put In (N) / Take Out (N) only when relevant, Exit Batch.
# ks = selected slots, filled = slots in use in this box, normal = list of tags shown (before the Batch toggle) when batch is off. Returns a list of tags.
grid_batch_bar <- function(ns_sel, ns_evt, on, ks, filled, normal = list()) {
  nf <- sum(ks %in% filled); ne <- sum(!ks %in% filled)
  ev <- function(evt) sprintf("Shiny.setInputValue('%s',Date.now(),{priority:'event'})", ns_evt(evt))
  btn <- function(lbl, js, cls = "", ok = TRUE, ttl = NULL) htmltools::tags$button(type = "button", class = paste("btn btn-sm ln2-rowbtn", cls), disabled = if (!ok) NA else NULL, title = ttl, onclick = js, lbl)
  if (!on) return(c(normal, list(btn("Batch", ev("batch_toggle"), "ln2-batch-btn", TRUE, "Pick several slots at once"))))
  ks <- ks[order(suppressWarnings(as.integer(ks)))]
  item <- function(lbl, what) htmltools::tags$button(type = "button", class = "ln2-selmenu-item", onclick = paste0("this.closest('details').removeAttribute('open');", grid_batch_js(ns_sel, what)), lbl)
  list(htmltools::tags$span(class = "ln2-selpill", title = if (length(ks)) paste(ln2_slot_name(ks), collapse = ", ") else "Click slots to select them", sprintf("%d selected", length(ks))),
    htmltools::tags$details(class = "ln2-selmenu", htmltools::tags$summary(class = "btn btn-sm ln2-rowbtn ln2-batch-sel", "Select \u25BE"),
      htmltools::tags$div(class = "ln2-selmenu-list", item("Select Empty", "empty"), item("Select Occupied", "occupied"), item("Clear", "clear"))),
    if (ne > 0L) btn(sprintf("Put In (%d)", ne), ev("batch_put"), "ln2-in"),
    if (nf > 0L) btn(sprintf("Take Out (%d)", nf), ev("batch_take"), "ln2-out"),
    btn("Exit Batch", ev("batch_toggle"), "ln2-batch-btn is-on"))
}

grid_box_ui <- function(s, rows, cols, ns_sel, ns_dbl, tips = character(), dim_tokens = character(), selected = character(), batch = FALSE) {
  hue <- if (nrow(s)) ln2_hue(s$Material) else integer()
  txt <- if (nrow(s)) tolower(paste(s$Material, s$Passage, s$Person, s$Date, s$Note)) else character()
  cells <- lapply(seq_len(rows * cols), function(k) {
    i <- match(as.character(k), s$Slot); nm <- grid_slot_name(k, cols)
    click <- grid_click_js(ns_sel)
    dbl <- sprintf("Shiny.setInputValue('%s',%d,{priority:'event'})", ns_dbl, k); sel <- as.character(k) %in% selected
    if (is.na(i)) return(htmltools::tags$button(type = "button", class = paste("ln2-slot is-empty", if (length(dim_tokens)) "is-dim", if (sel) "is-sel"), onclick = click, ondblclick = dbl, `data-k` = k, title = paste0("Slot ", nm, " - empty"), htmltools::tags$span(class = "ln2-slot-n", nm)))
    hit <- length(dim_tokens) && all(vapply(dim_tokens, function(t) grepl(t, txt[i], fixed = TRUE), logical(1)))
    sub <- paste(c(label_passage_text(s$Passage[i]), if (!is.na(suppressWarnings(as.Date(s$Date[i])))) format(as.Date(s$Date[i]), "%m/%d/%y")), collapse = " ")
    htmltools::tags$button(type = "button", class = paste("ln2-slot", if (sel) "is-sel", if (length(dim_tokens) && hit) "is-hit" else if (length(dim_tokens)) "is-dim"), style = sprintf("--h:%d", hue[i]), onclick = click, ondblclick = dbl, `data-k` = k,
      `data-ln2tip` = paste0('<div class="lt-slot">Slot ', nm, '</div>', (if (as.character(k) %in% names(tips)) tips[[as.character(k)]] else htmltools::htmlEscape(s$Material[i])), '<div class="lt-foot">Click to select, double-click for details</div>'),
      htmltools::tags$span(class = "ln2-slot-n", nm), htmltools::tags$span(class = "ln2-slot-m", s$Material[i]), htmltools::tags$span(class = "ln2-slot-d", sub))
  })
  htmltools::tags$div(class = paste("ln2-slotgrid", if (batch) "ln2-batch"), style = sprintf("grid-template-columns:repeat(%d,minmax(0,1fr));grid-auto-rows:clamp(44px,calc((100vh - 330px) / %d - 5px),84px)", cols, rows), cells)
}

freezer_layout_ui <- function(id) {
  ns <- shiny::NS(id)
  v <- tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "0")
  shiny::div(class = "gulab-ln2-page freezer-layout",
    htmltools::tags$head(htmltools::tags$script(src = paste0("ln2-tip.js?v=", v), defer = NA)),
    shiny::div(class = "ln2-toolbar", shiny::uiOutput(ns("pickers"), inline = TRUE), shiny::div(class = "asset-find-filter ln2-search", shiny::textInput(ns("vsearch"), NULL, placeholder = "Find a vial or item...", width = "100%")), shiny::div(class = "ln2-map-actions", shiny::uiOutput(ns("actions"))), shiny::div(class = "freezer-wizard-slot", shiny::uiOutput(ns("wizard_btn")))),
    shiny::uiOutput(ns("summary")), shiny::uiOutput(ns("grid")))
}

