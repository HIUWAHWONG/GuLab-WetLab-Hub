



# ---- Server ------------------------------------------------------------------------------------------------
ln2_server <- function(id, store, definitions, tank, label, active = function() TRUE) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    tick <- reactiveVal(0L); void_id <- reactiveVal(""); rack_f <- reactiveVal("all"); box_f <- reactiveVal("all"); dlg <- reactiveVal(""); pre_sel <- reactiveVal(NULL); sel_slot <- reactiveVal(NULL); slot_ops <- reactiveVal(NULL); edit_id <- reactiveVal(NULL)
    last_entry <- reactiveVal(NULL); undo_stack <- reactiveVal(list()); copy_src <- reactiveVal(NULL); last_pos <- reactiveVal(list(rack = "", box = "")); resolve_id <- reactiveVal("")
    me <- function() tryCatch(stock_user(store), error = function(e) "")
    can_manage <- function() policy_allows(store, "inventory.edit")
    is_super <- function() identical(tryCatch(as.character(store$access_profile()$role), error = function(e) ""), "Super_Admin")
    defs <- function() active_asset_definitions(store, definitions)
    today <- function() format(Sys.Date(), "%Y-%m-%d")
    # Phase 3: the slot file is the single source of truth; after any slot change the stock, location summary and dates of the touched Cell Line / PDX items are recomputed from it.
    sync_items <- function(ids, verified = FALSE) tryCatch(ln2_sync_inventory(store, ids, verified = verified), error = function(e) showNotification(paste("Inventory sync failed:", conditionMessage(e)), type = "warning", duration = 8))
    owner_f <- reactiveVal(NULL)   # NULL = not chosen yet (default: all boxes), "mine" or "all"
    open_label <- label_dialog_server(input, output, session, store)

    ledger <- reactive({ req(active()); tick(); ln2_ledger(store, tank) })
    care <- reactive({ req(active()); tick(); d <- ln2_care_read(); d[d$Tank == tank, , drop = FALSE] })
    cfg <- reactive({ tick(); ln2_cfg(tank) })
    slots <- reactive({ req(active()); tick(); ln2_slots_read(tank) })
    boxnotes <- reactive({ tick(); ln2_boxes_read(tank) })
    rack_labels <- function() ln2_rack_labels(cfg()$racks, cfg()$style)
    rk_hue <- function(r) ln2_rack_hue(r, rack_labels(), cfg()$layout, unlist(cfg()$cols), cfg()$group)
    items_all <- reactive({
      req(active()); tick(); ensure_all_data_loaded(store)
      d <- ln2_items(store, defs(), tank)
      if (!nrow(d)) { e <- character(); return(data.frame(Item = e, Available = e, Rack = e, Box = e, Slot = e, Vials = integer(), Where = e, Category = e, `Item ID` = e, Identifier = e, `Location Detail` = e, .asset_key = e, check.names = FALSE, stringsAsFactors = FALSE)) }
      for (k in c("Available", "Identifier", "Location Detail", "Category")) if (!k %in% names(d)) d[[k]] <- ""
      p <- ln2_pos_parse(d[["Location Detail"]])
      d$Rack <- p$rack; d$Box <- p$box; d$Slot <- ln2_slot_show(p$slot)
      d$Vials <- 0L; d$Where <- ifelse(nzchar(d$Rack), paste(c(d$Rack), d$Box, sep = "-"), "")
      sl <- slots(); sl <- sl[nzchar(sl[["Item ID"]]), , drop = FALSE]
      if (nrow(sl)) {
        cnt <- table(sl[["Item ID"]]); m <- match(d[["Item ID"]], names(cnt)); d$Vials <- ifelse(is.na(m), 0L, as.integer(cnt[m]))
        w <- vapply(split(paste(sl$Rack, sl$Box, sep = "-"), sl[["Item ID"]]), function(x) { t <- table(x); paste0(names(t), " (", as.integer(t), ")", collapse = ", ") }, character(1))
        j <- match(d[["Item ID"]], names(w)); d$Where <- ifelse(is.na(j), d$Where, w[j])
      }
      d
    })
    in_rack <- function(d, rf, bf) {
      if (rf == "all") return(rep(TRUE, nrow(d)))
      if (rf == "__none") return(d$Vials == 0L & !nzchar(d$Rack))
      sl <- slots(); s <- sl[sl$Rack == rf & (bf == "all" | sl$Box == bf), , drop = FALSE]
      d[["Item ID"]] %in% s[["Item ID"]][nzchar(s[["Item ID"]])] | (d$Vials == 0L & d$Rack == rf & (bf == "all" | d$Box == bf))
    }
    items <- reactive({
      d <- items_all(); d <- d[in_rack(d, rack_f(), box_f()), , drop = FALSE]
      q <- trimws(input$search %||% "")
      if (nzchar(q) && nrow(d)) { txt <- tolower(paste(d$Item, d[["Item ID"]], d$Identifier, d[["Location Detail"]], d$Where, d$Category)); for (tk in inventory_search_tokens(q)) d <- d[grepl(tk, txt, fixed = TRUE), , drop = FALSE] }
      d
    })
    out_rows <- reactive({ led <- ledger(); if (!nrow(led)) return(led); led[ln2_status(led) == "Out now", , drop = FALSE] })
    open_alerts <- reactive({ d <- care(); d[d$Kind == "Alert" & d$Status == "Open", , drop = FALSE] })

    # ---- banner, chips ----------------------------------------------------------------------------------------
    output$alerts <- renderUI({
      if (!can_manage()) return(NULL); a <- open_alerts(); if (!nrow(a)) return(NULL)
      a <- a[order(match(a$Severity, c("Critical", "Warning", "Info"))), , drop = FALSE]
      div(class = "ln2-alerts", lapply(seq_len(min(3L, nrow(a))), function(i)
        div(class = paste("ln2-alert", paste0("sev-", tolower(a$Severity[i]))),
          span(class = "ln2-alert-ico", "!"),
          span(class = "ln2-alert-main", tags$b(a$Title[i]), span(class = "ln2-alert-sub", paste0(" - ", ln2_user_name(store, a$By[i]), ", ", a$Date[i]))),
          if (can_manage()) tags$button(type = "button", class = "btn btn-light btn-sm", onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("resolve_btn"), a$ID[i]), "Resolve"))),
        if (nrow(a) > 3L) div(class = "ln2-alert-more", paste0("+", nrow(a) - 3L, " more in Tank care")))
    })
    output$summary <- renderUI({
      d <- items_all(); o <- out_rows(); cr <- care(); last <- ln2_last_check(ln2_care_read(), tank); cf <- cfg()
      due <- if (is.na(last)) "No level check logged yet" else { n <- as.integer(Sys.Date() - last); if (n <= 0L) "Level checked today" else paste0("Level checked ", n, " d ago") }
      late <- !is.na(last) && cf$check_days > 0L && Sys.Date() > last + cf$check_days
      div(class = "ln2-chips",
        span(class = "ln2-chip", paste0(nrow(d), " item", if (nrow(d) == 1L) "" else "s", " in tank")),
        span(class = paste("ln2-chip", if (nrow(o)) "is-warn" else ""), paste0("Out now: ", nrow(o))),
        if (can_manage()) span(class = paste("ln2-chip ln2-chip-quiet", if (late) "is-bad" else ""), if (late) paste0(due, " - check due") else due))
    })

    # ---- Box Owner filter ("My boxes" / "All boxes") and rack occupancy bars -----------------------------------------------------
    owner_keys <- reactive({ ln2_owner_keys(store, me()) })
    box_owner <- reactive({ tick(); ln2_box_owners(slots(), boxnotes()) })
    mine_keys <- reactive({ o <- box_owner(); names(o)[ln2_is_mine(o, owner_keys())] })
    owner_mode <- reactive({ m <- owner_f(); if (is.null(m)) "all" else m })   # v1.7.5: default view is All boxes
    show_box <- function(rack, box) { if (!identical(owner_mode(), "mine")) return(TRUE); k <- paste(rack, box, sep = "|"); k %in% mine_keys() || !(k %in% names(box_owner())) }   # empty boxes always stay visible
    observeEvent(input$owner_pick, { owner_f(as.character(input$owner_pick)); pre_sel(NULL); rf <- rack_f(); box_f(if (rf %in% c("all", "__none")) "all" else first_box(rf)) }, ignoreInit = TRUE)
    output$owner_bar <- renderUI({
      req(active()); sl <- slots(); racks <- rack_labels(); m <- owner_mode()
      pill <- function(val, txt) tags$button(type = "button", class = paste("ln2-owner-pill", if (identical(m, val)) "is-on"), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("owner_pick"), val), txt)
      occ <- lapply(racks, function(r) { cap <- ln2_boxes_for(cfg(), racks, r) * 81L; n <- sum(sl$Rack == r); pct <- if (cap > 0L) as.integer(round(100 * n / cap)) else 0L
        tags$button(type = "button", class = paste("ln2-occ", if (pct >= 90L) "is-full" else if (pct >= 70L) "is-high"), title = paste0("Rack ", r, ": ", n, " of ", cap, " slots (", pct, "%)"), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("rack_pick"), r),
          span(class = "ln2-occ-l", r), span(class = "ln2-occ-b", span(style = sprintf("width:%d%%", pct))), span(class = "ln2-occ-p", paste0(pct, "%"))) })
      div(class = "ln2-ownerbar", div(class = "ln2-owner-toggle", span(class = "ln2-owner-k", "Boxes"), pill("mine", "My boxes"), pill("all", "All boxes"),
        if (identical(m, "mine") && !length(mine_keys())) span(class = "ln2-hint", "no box is registered to you yet")), div(class = "ln2-occs", span(class = "ln2-owner-k", "Occupancy"), occ))
    })
    # "View in Layout" from the inventory lists: jump to the rack / box of the item and highlight all of its vials
    observeEvent(store$layout_focus, { f <- store$layout_focus; req(!is.null(f), identical(f$tank, tank))
      owner_f("all"); pre_sel(NULL); rack_f(as.character(f$rack)); box_f(as.character(f$box))
      updateTabsetPanel(session, "tab", selected = "map")
      if (nzchar(as.character(f$slot %||% ""))) { pre_sel(as.character(f$slot)); session$sendCustomMessage("ln2_pulse_slot", list(k = as.character(f$slot), root = ns(""))) } }, ignoreInit = TRUE)
    observeEvent(active(), { if (isTRUE(active())) session$onFlushed(function() tryCatch(if (can_manage()) showTab("tab", "care", session = session) else hideTab("tab", "care", session = session), error = function(e) NULL), once = TRUE) }, ignoreInit = FALSE)
    output$diagram <- renderUI({
      sl <- slots(); racks <- rack_labels(); cnt <- table(sl$Rack)
      div(class = if (rack_f() %in% c("all", "__none")) "ln2-nosel" else "", ln2_tank_svg(racks, setNames(as.integer(cnt), names(cnt)), rack_f(), ns("rack_pick"), compact = TRUE, layout = cfg()$layout, cols = unlist(cfg()$cols), group = cfg()$group))
    })
    output$diagram_big <- renderUI({
      sl <- slots(); cnt <- table(sl$Rack); rf <- rack_f()
      boxes <- if (rf %in% c("all", "__none")) div(class = "ln2-tm-empty", tags$b("Pick a rack"), span("click it on the tank picture, then pick a box here.")) else {
        nb <- ln2_boxes_for(cfg(), rack_labels(), rf); sr <- sl[sl$Rack == rf, , drop = FALSE]; bx <- as.character(seq_len(nb)); bx <- bx[vapply(bx, function(v) show_box(rf, v), TRUE)]; bc <- table(factor(sr$Box, levels = bx))
        div(style = paste0("--rk-h:", rk_hue(rf)),
          div(class = "ln2-tm-title", span(class = "ln2-rack-pill", paste0("Rack ", rf)), span(class = "ln2-hint", paste0(sum(bc), " vials")),
            tags$button(type = "button", class = "ln2-lvl-clear", onclick = sprintf("Shiny.setInputValue('%s','all',{priority:'event'})", ns("rack_pick")), "Show all racks")),
          div(class = "ln2-tm-boxes", lapply(bx, function(v) { n <- as.integer(bc[[v]])
            tags$button(type = "button", class = paste("ln2-lvl", if (identical(box_f(), v)) "is-on" else if (n == 0L) "is-empty" else ""), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("box_pick"), v), title = paste0("Rack ", rf, ", Box ", v, ": ", n, " of 81 slots in use"),
              span(class = "ln2-lvl-t", v), span(class = "ln2-lvl-n", if (n == 0L) "-" else n), span(class = "ln2-lvl-m", span(style = sprintf("width:%d%%", as.integer(round(100 * n / 81)))))) })))
      }
      div(class = paste("ln2-tm-grid", if (rf %in% c("all", "__none")) "ln2-nosel" else ""),
        ln2_tank_svg(rack_labels(), setNames(as.integer(cnt), names(cnt)), rf, ns("rack_pick"), compact = TRUE, layout = cfg()$layout, cols = unlist(cfg()$cols), group = cfg()$group),
        boxes)
    })
    # ---- items tab ---------------------------------------------------------------------------------------------
    output$rackbar <- renderUI({
      d <- items_all(); if (!nrow(d)) return(NULL); rf <- rack_f()
      chip <- function(val, text, n) tags$button(type = "button", class = paste("ln2-rack", if (identical(rf, val)) "is-on" else ""), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("rack_pick"), val), text, span(class = "ln2-rack-n", n))
      none <- sum(in_rack(d, "__none", "all"))
      div(class = "ln2-racks", chip("all", "All", nrow(d)), if (!rf %in% c("all", "__none")) chip(rf, if (box_f() == "all") paste("Rack", rf) else paste0("Rack ", rf, ", Box ", box_f()), sum(in_rack(d, rf, box_f()))), if (none) chip("__none", "No position", none))
    })
    # Phase 4: picking a rack opens its first used box straight away, so the slot grid is on screen after one click.
    first_box <- function(rf) {
      nb <- ln2_boxes_for(cfg(), rack_labels(), rf); bx <- as.character(seq_len(nb)); bx <- bx[vapply(bx, function(v) show_box(rf, v), TRUE)]
      if (!length(bx)) return("all"); used <- bx[bx %in% slots()$Box[slots()$Rack == rf]]; if (length(used)) used[1] else bx[1]
    }
    observeEvent(input$rack_pick, { pre_sel(NULL); rf <- as.character(input$rack_pick); rack_f(rf); box_f(if (rf %in% c("all", "__none")) "all" else first_box(rf)); updateTabsetPanel(session, "tab", selected = "map") })
    observeEvent(input$box_pick, { pre_sel(NULL); box_f(as.character(input$box_pick)); updateTabsetPanel(session, "tab", selected = "map") })
    # ---- Phase 4 navigation: two compact rows, last position remembered per user and tank ----------------------------------------
    output$p4_row1 <- renderUI({
      req(active()); sl <- slots(); racks <- rack_labels(); m <- owner_mode(); rf <- rack_f(); o <- out_rows()
      pill <- function(val, txt) tags$button(type = "button", class = paste("ln2-owner-pill", if (identical(m, val)) "is-on"), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("owner_pick"), val), txt)
      pills <- lapply(racks, function(r) { cap <- ln2_boxes_for(cfg(), racks, r) * 81L; n <- sum(sl$Rack == r); pct <- if (cap > 0L) as.integer(round(100 * n / cap)) else 0L
        tags$button(type = "button", class = paste("ln2-rk", if (identical(rf, r)) "is-on", if (pct >= 90L) "is-full" else if (pct >= 70L) "is-high"), title = paste0("Rack ", r, ": ", n, " of ", cap, " slots (", pct, "%)"),
          onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("rack_pick"), r), span(class = "ln2-rk-t", paste0(r, " · ", pct, "%")), span(class = "ln2-rk-b", span(style = sprintf("width:%d%%", min(100L, pct))))) })
      div(class = "ln2-p4-row1",
        div(class = "ln2-owner-toggle", pill("mine", "My boxes"), pill("all", "All boxes")),
        div(class = paste("ln2-p4-racks", if (length(racks) > 8L) "is-dense"), pills))
    })
    ctx_nbox <- function() { r <- rack_labels(); stats::setNames(vapply(r, function(x) ln2_boxes_for(cfg(), r, x), 1L), r) }
    spatial_owner_server(input, session, store, list(tank = function() tank, racks = rack_labels, nbox = ctx_nbox, cur_rack = function() { rf <- rack_f(); if (rf %in% c("all", "__none")) rack_labels()[1] else rf },
      cur_box = box_f, boxes = boxnotes, after = function() { tick(tick() + 1L) }))
    output$p4_status <- renderUI({
      req(active()); o <- out_rows(); rf <- rack_f(); ro <- if (rf %in% c("all", "__none")) "" else spatial_rack_owner(boxnotes(), rf, ctx_nbox()[[rf]] %||% 0L)
      div(class = "ln2-p4-status", if (inventory_can_add(store)) tags$button(type = "button", class = "ln2-own-btn", title = "Assign rack / box owners (admin)", onclick = sprintf("Shiny.setInputValue('%s',Date.now(),{priority:'event'})", ns("own_open")), paste0("\U0001F464 Owner: ", if (nzchar(ro)) ro else "Assign")), span(class = paste("ln2-p4-stat", if (nrow(o)) "is-warn"), paste0(nrow(items_all()), " items · Out: ", nrow(o))),
        actionLink(ns("sop"), tagList(icon("circle-question"), "Quick guide"), class = "ln2-guide-pill"))
    })
    # v1.5.1: circular tank radar, 84 px, far left. Sector fill = occupancy; clicking a sector picks that rack (same input as the rack pills, so both stay in step).
    output$p4_radar <- renderUI({
      req(active()); sl <- slots(); racks <- rack_labels(); cnt <- table(factor(sl$Rack, levels = racks))
      occ <- vapply(racks, function(r) { cap <- ln2_boxes_for(cfg(), racks, r) * 81L; if (cap > 0L) as.integer(cnt[[r]]) / cap else 0 }, numeric(1))
      div(class = if (rack_f() %in% c("all", "__none")) "ln2-nosel" else "", ln2_tank_svg(racks, setNames(as.integer(cnt), names(cnt)), rack_f(), ns("rack_pick"), compact = TRUE, layout = cfg()$layout, cols = unlist(cfg()$cols), group = cfg()$group, occ = occ, toggle = FALSE))
    })
    output$p4_boxes <- renderUI({
      req(active()); rf <- rack_f()
      if (rf %in% c("all", "__none")) return(span(class = "ln2-hint", "Pick a rack"))
      nb <- ln2_boxes_for(cfg(), rack_labels(), rf); bx <- as.character(seq_len(nb)); bx <- bx[vapply(bx, function(v) show_box(rf, v), TRUE)]
      sr <- slots(); sr <- sr[sr$Rack == rf, , drop = FALSE]; cnt <- table(factor(sr$Box, levels = bx))
      tagList(tags$script(HTML("(function(){var e=document.querySelector('.ln2-nv-r2c .ln2-bx.is-on'),w=e&&e.parentNode;if(w)w.scrollLeft=Math.max(0,e.offsetLeft-w.clientWidth/2+e.offsetWidth/2);})();")),   # keep the picked box in view when the row scrolls
      div(class = "ln2-bxwrap", style = paste0("--rk-h:", rk_hue(rf)), lapply(bx, function(v) { n <- as.integer(cnt[[v]])
        tags$button(type = "button", class = paste("ln2-bx", if (identical(box_f(), v)) "is-on", if (n == 0L) "is-empty"), title = paste0("Rack ", rf, ", Box ", v, ": ", n, " of 81 slots in use, ", 81L - n, " free"),
          onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("box_pick"), v), span(class = "ln2-bx-t", paste0("B", v)), span(class = "ln2-bx-p", paste0(as.integer(round(100 * n / 81)), "%")),
          span(class = "ln2-bx-b", span(style = sprintf("width:%d%%", min(100L, as.integer(round(100 * n / 81))))))) })))
    })
    output$p4_tabs <- renderUI({
      cur <- input$tab %||% "map"; tb <- function(val, txt) tags$button(type = "button", class = paste("ln2-tabbtn", if (identical(cur, val)) "is-on"), onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("p4_tab"), val), txt)
      div(class = "ln2-tabseg", tb("map", "Box map"), tb("items", "List"), if (can_manage()) tb("care", "Tank care"))
    })
    observeEvent(input$p4_tab, updateTabsetPanel(session, "tab", selected = as.character(input$p4_tab)), ignoreInit = TRUE)
    ln2_mem_key <- function() paste0("gulab.ln2.", tolower(me()), ".", tank)
    mem_asked <- reactiveVal(FALSE)
    observeEvent(active(), { if (isTRUE(active()) && !mem_asked()) { mem_asked(TRUE); session$sendCustomMessage("gulab.p4.ln2_load", list(input = ns("p4_saved"), key = ln2_mem_key())) } }, ignoreInit = FALSE)
    observeEvent(input$p4_saved, {
      if (!identical(rack_f(), "all")) return()   # "View in Layout" / a dashboard shortcut already chose a position
      sv <- input$p4_saved; racks <- rack_labels(); sl <- slots(); rf <- as.character(sv$rack %||% "")
      if (!rf %in% racks) { used <- racks[racks %in% sl$Rack]; rf <- if (length(used)) used[1] else racks[1] }
      rack_f(rf); bx <- as.character(sv$box %||% ""); nb <- ln2_boxes_for(cfg(), racks, rf)
      box_f(if (identical(rf, as.character(sv$rack %||% "")) && bx %in% as.character(seq_len(nb))) bx else first_box(rf))
    }, ignoreInit = TRUE)
    observeEvent(list(rack_f(), box_f()), { if (!rack_f() %in% c("all", "__none")) session$sendCustomMessage("gulab.p4.ln2_save", list(key = ln2_mem_key(), rack = rack_f(), box = box_f())) }, ignoreInit = TRUE)
    observeEvent(tick(), { store$slots_rev <- (store$slots_rev %||% 0L) + 1L }, ignoreInit = TRUE)   # slot changes reach the Dashboard / other pages at once
    output$nav_title <- renderUI({
      rf <- rack_f()
      if (rf %in% c("all", "__none")) return(div(class = "ln2-nav-h", tags$b("Choose a rack"), span(class = "ln2-nav-s", "click it on the tank picture, top right"), HTML('<svg viewBox="0 0 40 16" width="34" height="14" aria-hidden="true"><path d="M2 8h30M26 2l8 6-8 6" fill="none" stroke="#27358f" stroke-width="2.4" stroke-linecap="round" stroke-linejoin="round"/></svg>')))
      div(class = "ln2-nav-h", span(class = "ln2-rack-pill", style = paste0("--rk-h:", rk_hue(rf)), paste0("Rack ", rf)), 
        tags$button(type = "button", class = "ln2-lvl-clear", onclick = sprintf("Shiny.setInputValue('%s','all',{priority:'event'})", ns("rack_pick")), "Show all racks"))
    })
    output$boxbar <- renderUI({
      rf <- rack_f(); if (rf %in% c("all", "__none")) return(NULL)
      nb <- ln2_boxes_for(cfg(), rack_labels(), rf); sl <- slots(); sl <- sl[sl$Rack == rf, , drop = FALSE]
      bx <- as.character(seq_len(nb)); cnt <- table(factor(sl$Box, levels = bx)); bx <- bx[vapply(bx, function(v) show_box(rf, v), TRUE)]
      cell <- function(v) { n <- as.integer(cnt[[v]])
        tags$button(type = "button", class = paste("ln2-lvl", if (identical(box_f(), v)) "is-on" else if (n == 0L) "is-empty" else ""),
          onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("box_pick"), v), title = paste0("Rack ", rf, ", Box ", v, ": ", n, " of 81 slots in use"),
          span(class = "ln2-lvl-t", v), span(class = "ln2-lvl-n", if (n == 0L) "-" else n), span(class = "ln2-lvl-m", span(style = sprintf("width:%d%%", as.integer(round(100 * n / 81)))))) }
      div(class = "ln2-levels", style = paste0("--rk-h:", rk_hue(rf)),
        div(class = "ln2-lvgrid", style = sprintf("grid-template-columns:repeat(%d,minmax(0,1fr))", length(bx)), lapply(bx, cell)))
    })
    output$items <- renderDT({
      d <- items(); act <- if (nrow(d)) rep('<button type="button" class="btn btn-sm ln2-rowbtn ln2-out" data-act="out">Take out</button><button type="button" class="btn btn-sm ln2-rowbtn ln2-in" data-act="in">Put in</button>', nrow(d)) else character()
      cell <- if (nrow(d)) paste0('<div class="ln2-it">', htmltools::htmlEscape(d$Item), '</div>', ifelse(nzchar(d$Where), paste0('<div class="ln2-where" title="Rack-Box (vials)">', htmltools::htmlEscape(d$Where), '</div>'), '<div class="ln2-where ln2-nopos">no position yet</div>')) else character()
      show <- data.frame(Item = cell, `In stock` = d$Available, `On map` = ifelse(d$Vials > 0L, d$Vials, ""), ` ` = act, `Item ID` = d[["Item ID"]], check.names = FALSE, stringsAsFactors = FALSE)
      opts <- compact_dt_options(pageLength = 15, scrollX = FALSE, columns = names(show)); opts$scrollX <- FALSE; opts$autoWidth <- FALSE; opts$scrollY <- "calc(100vh - 330px)"
      opts$columnDefs <- c(opts$columnDefs, list(list(visible = FALSE, targets = ncol(show) - 1L), list(orderable = FALSE, searchable = FALSE, className = "ln2-actcol", width = "150px", targets = ncol(show) - 2L), list(width = "62px", targets = 1:2)))
      datatable(show, rownames = FALSE, selection = "none", escape = 2:3, options = opts, class = "stripe hover",
        callback = JS(sprintf("table.on('click','button.ln2-rowbtn',function(e){e.stopPropagation();var r=table.row($(this).closest('tr')).data();Shiny.setInputValue('%s',{id:r[r.length-1],act:$(this).data('act'),t:Date.now()},{priority:'event'});});table.on('dblclick','tbody tr',function(){var r=table.row(this).data();if(r)Shiny.setInputValue('%s',{id:r[r.length-1],t:Date.now()},{priority:'event'});});", ns("row_act"), ns("row_move"))))
    }, server = FALSE)
    out_now_ui <- function() {
      o <- out_rows(); if (!nrow(o)) return(NULL)
      div(class = "ln2-out", div(class = "ln2-sub", "Out now - waiting to be put back"),
        lapply(seq_len(nrow(o)), function(i) {
          days <- suppressWarnings(as.integer(Sys.Date() - as.Date(o[["Usage Date"]][i]))); late <- !is.na(days) && days >= 1L
          div(class = paste("ln2-out-row", if (late) "is-late" else ""),
            span(class = "ln2-out-main", paste0(o[["Item Name"]][i], " x", stock_fmt(abs(stock_num(o[["Quantity"]][i])))),
              span(class = "ln2-out-sub", paste0(ln2_user_name(store, o[["User"]][i]), " - ", o[["Usage Date"]][i], if (late) paste0(" (", days, " d)") else ""))),
            tags$button(type = "button", class = "btn btn-light btn-sm", onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("back_id"), o[["Usage ID"]][i]), "Put back"))
        }))
    }
    output$out_now <- renderUI(out_now_ui())
    output$out_now_m <- renderUI(out_now_ui())

    # ---- activity tab -------------------------------------------------------------------------------------------
    # v1.5.2: time range (default Last 7 days) + person filter. Person defaults to ME; when I have nothing in the range it falls back to Everyone with a light notice.
    log_range <- reactiveVal("7d"); log_pick <- reactiveVal(NULL)   # log_pick: NULL = automatic (me, else Everyone), "" = Everyone, or a user id
    log_days <- c(today = 0L, `7d` = 6L, `30d` = 29L, all = NA_integer_)
    in_range <- function(led, rng) { d <- unname(log_days[rng]); if (!length(d) || is.na(d) || !nrow(led)) return(rep(TRUE, nrow(led))); dt <- suppressWarnings(as.Date(led[["Usage Date"]])); !is.na(dt) & dt >= Sys.Date() - d }
    led_ranged <- reactive({ led <- ledger(); led <- led[in_range(led, log_range()), , drop = FALSE]; led[order(paste(led[["Usage Date"]], led[["Entry Time"]], led[["Usage ID"]]), decreasing = TRUE), , drop = FALSE] })   # newest first
    mine_n <- function(led) { u <- me(); if (!nzchar(u) || !nrow(led)) 0L else sum(tolower(trimws(led$User)) == tolower(u)) }
    log_eff <- reactive({ p <- log_pick(); if (!is.null(p)) p else if (mine_n(led_ranged()) > 0L) tolower(me()) else "" })
    log_fallback <- reactive({ is.null(log_pick()) && nzchar(me()) && mine_n(led_ranged()) == 0L && nrow(led_ranged()) > 0L })
    led_view <- reactive({ led <- led_ranged(); w <- log_eff(); if (nzchar(w) && nrow(led)) led[tolower(trimws(led$User)) == tolower(w), , drop = FALSE] else led })
    who_select <- function(id) renderUI({
      led <- ledger(); u <- unique(trimws(led$User[nzchar(trimws(led$User))])); m <- me(); if (nzchar(m) && !tolower(m) %in% tolower(u)) u <- c(u, m)
      u <- c(u[tolower(u) == tolower(m)], u[tolower(u) != tolower(m)])   # me first
      ch <- c("Everyone" = "", setNames(u, vapply(u, function(x) sub(" .*$", "", ln2_user_name(store, x)), character(1))))
      cur <- isolate(log_eff()); selectInput(ns(id), NULL, choices = ch, selected = if (tolower(cur) %in% tolower(ch)) ch[match(tolower(cur), tolower(ch))] else "", width = "130px")
    })
    output$log_who <- who_select("log_who_sel"); output$log_who_m <- who_select("log_who_sel_m")
    for (nm in c("log_who_sel", "log_who_sel_m")) local({ nm <- nm
      observeEvent(input[[nm]], { v <- input[[nm]] %||% ""; if (!identical(tolower(v), tolower(log_eff()))) log_pick(v) }, ignoreInit = TRUE) })
    observe({ w <- log_eff(); for (nm in c("log_who_sel", "log_who_sel_m")) { cur <- isolate(input[[nm]]); if (!is.null(cur) && !identical(tolower(cur), tolower(w))) updateSelectInput(session, nm, selected = w) } })
    for (nm in c("log_rng_sel", "log_rng_sel_m")) local({ nm <- nm
      observeEvent(input[[nm]], { v <- input[[nm]] %||% "7d"; if (!identical(v, log_range())) log_range(v) }, ignoreInit = TRUE) })
    observe({ r <- log_range(); for (nm in c("log_rng_sel", "log_rng_sel_m")) { cur <- isolate(input[[nm]]); if (!is.null(cur) && !identical(cur, r)) updateSelectInput(session, nm, selected = r) } })
    log_note_ui <- function() renderUI({ if (!log_fallback()) return(NULL)
      rn <- switch(log_range(), today = "today", `7d` = "the last 7 days", `30d` = "the last 30 days", "this period"); div(class = "ln2-lognote", paste0("You have no entries in ", rn, " - showing Everyone.")) })
    output$log_note <- log_note_ui(); output$log_note_m <- log_note_ui()
    log_dt <- function(scroll) {
      full <- ledger(); led <- led_view()
      if (!nrow(full)) return(datatable(data.frame(Message = "Nothing logged yet - it will appear here."), rownames = FALSE, selection = "none", options = list(dom = "t")))
      if (!nrow(led)) return(datatable(data.frame(Message = if (nzchar(log_eff())) "No entries for this person in this time range." else "No entries in this time range."), rownames = FALSE, selection = "none", options = list(dom = "t")))
      st <- ln2_status(full)[match(led[["Usage ID"]], full[["Usage ID"]])]
      q <- ifelse(nzchar(trimws(led[["Quantity"]])), paste0(" x", stock_fmt(abs(stock_num(led[["Quantity"]])))), "")
      itm <- ifelse(nzchar(led[["Item Name"]]), led[["Item Name"]], led[["Item ID"]])
      txt <- paste0(sub("^Tank ", "", led[["Entry Type"]]), ": ", itm, q, ifelse(nzchar(st), paste0(" [", st, "]"), ""))
      pos <- trimws(led[["Position"]]); ps <- lapply(pos, ln2_pos_slot); has <- vapply(ps, function(x) nzchar(x$rack) && nzchar(x$box), logical(1))
      entry <- paste0(htmltools::htmlEscape(txt), ifelse(has, paste0('<div class="ln2-where"><a href="#" class="ln2-goslot" title="Click to find this slot on the Box map (double-click the row to void or edit)" data-i="', seq_len(nrow(led)), '">', htmltools::htmlEscape(pos), '</a></div>'), ""))
      typ_ok <- led[["Entry Type"]] %in% c(ln2_types[["out"]], ln2_types[["in"]], ln2_types[["move"]]); st_v <- st == "Voided"
      has_u <- ln2_undo_has(led[["Usage ID"]])
      occ <- ln2_slot_key(ln2_slots_read(tank))   # legacy take-outs without a recorded undo can still restore their slot
      fb_u <- vapply(seq_len(nrow(led)), function(k) !has_u[k] && ln2_undo_can_fallback(led[k, , drop = FALSE], tank, occ), logical(1))
      mine_ok <- can_manage() | (tolower(trimws(led[["User"]])) == tolower(me()) & led[["Usage Date"]] == today())
      can_u <- typ_ok & !st_v & st != "Returned" & (nzchar(trimws(led[["Item ID"]])) | has_u | fb_u) & mine_ok
      undo_col <- ifelse(st_v, '<span class="ln2-undone">Undone</span>', ifelse(can_u, paste0('<a href="#" class="ln2-undo" title="Undo this entry (restores the slots and stock; the entry stays in the log)" data-i="', seq_len(nrow(led)), '">Undo</a>'), ""))
      show <- data.frame(When = htmltools::htmlEscape(paste(substring(led[["Usage Date"]], 6), led[["Entry Time"]])), Entry = entry,
        Who = htmltools::htmlEscape(sub(" .*$", "", ln2_user_name(store, led[["User"]]))), Undo = undo_col, check.names = FALSE, stringsAsFactors = FALSE)
      opts <- compact_dt_options(pageLength = 15, scrollX = FALSE, columns = names(show)); opts$scrollX <- FALSE; opts$scrollY <- scroll; opts$order <- list(); opts$columnDefs <- list(list(className = "ln2-wrap", targets = "_all"))   # order = list(): keep the server order, newest first
      datatable(show, rownames = FALSE, selection = "single", escape = FALSE, options = opts, class = "stripe hover",
        callback = JS(sprintf("table.on('dblclick','tbody tr',function(){Shiny.setInputValue('%s',{i:table.row(this).index()+1,t:Date.now()},{priority:'event'});});table.on('click','a.ln2-undo',function(e){e.preventDefault();e.stopPropagation();Shiny.setInputValue('%s',{i:parseInt($(this).attr('data-i'),10),t:Date.now()},{priority:'event'});});table.on('click','a.ln2-goslot',function(e){e.preventDefault();e.stopPropagation();Shiny.setInputValue('%s',{i:parseInt($(this).attr('data-i'),10),t:Date.now()},{priority:'event'});});", ns("log_dbl"), ns("log_undo"), ns("log_go"))))
    }
    observeEvent(input$log_go, {
      v <- led_view(); i <- as.integer(input$log_go$i); if (length(i) != 1L || is.na(i) || i < 1L || i > nrow(v)) return()
      p <- ln2_pos_slot(v[["Position"]][i]); if (!nzchar(p$rack) || !nzchar(p$box)) return()
      if (!p$rack %in% rack_labels()) return(showNotification(paste0("Rack ", p$rack, " is not in this tank any more."), type = "warning"))
      pre_sel(if (nzchar(p$slot)) p$slot else NULL); rack_f(p$rack); box_f(p$box); updateTabsetPanel(session, "tab", selected = "map")
      sl <- slots(); if (nzchar(p$slot) && !any(sl$Rack == p$rack & sl$Box == p$box & sl$Slot == p$slot)) showNotification(paste0("Slot ", ln2_slot_show(p$slot), " is empty now (the vial was taken out or moved)."), type = "message", duration = 5)
    })
    output$log <- renderDT(log_dt("calc(100vh - 480px)"), server = FALSE)
    output$log_m <- renderDT(log_dt("calc(100vh - 560px)"), server = FALSE)

    # ---- dialogs ------------------------------------------------------------------------------------------------
    item_choices <- function(include_out = FALSE) {
      d <- ln2_items(store, defs(), tank)
      ch <- if (nrow(d)) setNames(d[["Item ID"]], paste0(d$Item, "  (", d$Available, ")")) else character()
      if (include_out) { o <- out_rows(); if (nrow(o)) {
        oc <- setNames(ifelse(nzchar(o[["Item ID"]]), o[["Item ID"]], o[["Item Name"]]), paste0("OUT NOW: ", o[["Item Name"]], " x", stock_fmt(abs(stock_num(o[["Quantity"]])))))
        ch <- c(oc[!duplicated(oc)], ch[!ch %in% oc]) } }
      ch
    }
    who_ui <- function() {
      cur <- me(); dir <- tryCatch(inventory_user_directory(get_sheet(store, "User_Access")), error = function(e) NULL)
      if (can_manage() && !is.null(dir) && nrow(dir)) selectInput(ns("f_who"), "Logging for", setNames(dir$id, paste0(dir$name, " (", dir$id, ")")), selected = if (cur %in% dir$id) cur else NULL, width = "100%")
      else div(class = "ln2-who", "Logging as ", tags$b(ln2_user_name(store, cur)))
    }
    item_ui <- function(selected = NULL, include_out = FALSE, create = TRUE) selectizeInput(ns("f_item"), "Item", choices = c(`Pick an item` = "", item_choices(include_out)), selected = selected, width = "100%",
      options = list(create = create, createOnBlur = create, persist = FALSE, placeholder = if (create) "Pick an item, or type a new name" else "Pick an item",
        render = I("{option_create: function(data, escape){return '<div class=\"create\">Not in the list? Use <strong>' + escape(data.input) + '</strong></div>';}}")))
    box_choices <- function(rack) { cf <- cfg(); n <- if (nzchar(rack)) ln2_boxes_for(cf, rack_labels(), rack) else max(unlist(cf$boxes)); as.character(seq_len(n)) }
    slot_choices <- function(rack, box, occupied) {
      sl <- slots(); s <- sl[sl$Rack == rack & sl$Box == box, , drop = FALSE]; k <- as.character(1:81)
      if (occupied) { s <- s[order(as.integer(s$Slot)), , drop = FALSE]; setNames(s$Slot, paste0(ln2_slot_name(s$Slot), " - ", s$Material)) } else { free <- setdiff(k, s$Slot); setNames(free, ln2_slot_name(free)) }
    }
    pos_ui <- function(rack = "", box = "", slot = "") {
      cf <- cfg(); lp <- last_pos(); if (!nzchar(rack)) rack <- lp$rack; if (!nzchar(box)) box <- lp$box
      mk <- function(id, lab, ch, cur) selectizeInput(ns(id), lab, choices = c("", unique(c(ch, cur[nzchar(cur)]))), selected = cur, width = "100%", options = list(create = FALSE, placeholder = lab))
      div(class = "ln2-three", mk("f_rack", "Rack", rack_labels(), rack), mk("f_box", "Box", box_choices(rack), box), selectizeInput(ns("f_slot"), "Slot (A1-I9)", choices = c(c(" " = ""), if (nzchar(rack) && nzchar(box)) slot_choices(rack, box, FALSE) else setNames(as.character(1:81), ln2_slot_name(1:81))), selected = if (nzchar(slot) && !is.na(ln2_slot_num(slot))) as.character(ln2_slot_num(slot)) else "", width = "100%", options = list(create = FALSE, placeholder = "Slot")))
    }
    item_position <- function(id) { d <- items_all(); i <- match(id, d[["Item ID"]]); if (is.na(i)) NULL else list(rack = d$Rack[i], box = d$Box[i], slot = d$Slot[i]) }
    open_dialog <- function(kind, selected = NULL) {
      dlg(kind); pre <- if (!is.null(selected) && nzchar(selected)) item_position(selected) else NULL
      title <- switch(kind, out = paste("Take out of", label), `in` = paste("Put into", label), move = "Change position")
      showModal(modalDialog(size = "m", easyClose = FALSE, title = title,
        who_ui(), item_ui(selected, include_out = identical(kind, "in"), create = !identical(kind, "move")),
        if (kind == "out") div(id = ns("from_wrap"), selectizeInput(ns("f_from"), "Slots you took from (optional)", choices = character(), multiple = TRUE, width = "100%", options = list(placeholder = "Pick the slots on the Box map"))),
        if (kind != "move") numericInput(ns("f_qty"), "How many (vials / tubes / boxes)", value = 1, min = 0, step = 1, width = "180px"),
        if (kind != "out") pos_ui(pre$rack %||% "", pre$box %||% "", ""),
        if (kind == "in") div(class = "ln2-hint", "Slot is optional. With more than one vial the next free slots are used."),
        if (kind != "move") textAreaInput(ns("f_note"), "Note (optional)", rows = 2, width = "100%", placeholder = if (kind == "out") "e.g. 50 uL from one tube, for the Friday experiment" else "e.g. new freeze, passage 5"),
        if (kind == "out") checkboxInput(ns("f_back"), "I'll bring it back to this tank", FALSE),
        footer = tagList(modalButton("Cancel"), actionButton(ns("save_move"), switch(kind, out = "Save", `in` = "Save", move = "Save position"), class = "btn btn-primary"))))
      if (kind == "out" && !is.null(selected) && nzchar(selected)) { fill_from(selected) }
    }
    fill_from <- function(id) {
      sl <- slots(); s <- sl[sl[["Item ID"]] == id & nzchar(id), , drop = FALSE]
      ch <- if (nrow(s)) setNames(paste(s$Rack, s$Box, s$Slot, sep = "|"), paste0(ln2_slot_label(s$Rack, s$Box, s$Slot), if_else_blank(s$Passage, " - P"), if_else_blank(s$Date, " - "))) else character()
      updateSelectizeInput(session, "f_from", choices = ch, selected = character())
    }
    if_else_blank <- function(x, pre) ifelse(nzchar(x), paste0(pre, x), "")
    observeEvent(input$f_from, { if (dlg() == "out" && length(input$f_from)) updateNumericInput(session, "f_qty", value = length(input$f_from)) }, ignoreNULL = TRUE)
    observeEvent(input$other, open_dialog("in"))
    observeEvent(input$row_act, open_dialog(if (identical(input$row_act$act, "in")) "in" else "out", input$row_act$id), ignoreInit = TRUE)
    observeEvent(input$row_move, item_info(input$row_move$id), ignoreInit = TRUE)
    observeEvent(input$info_move, open_dialog("move", input$info_move), ignoreInit = TRUE)
    observeEvent(input$info_act, open_dialog(if (identical(input$info_act$act, "in")) "in" else "out", input$info_act$id), ignoreInit = TRUE)
    observeEvent(input$back_id, {
      led <- ledger(); r <- led[led[["Usage ID"]] == input$back_id, , drop = FALSE]; if (!nrow(r)) return()
      open_dialog("in", if (nzchar(r[["Item ID"]][1])) r[["Item ID"]][1] else r[["Item Name"]][1])
      updateNumericInput(session, "f_qty", value = abs(stock_num(r[["Quantity"]][1])))
    })
    # choosing an item that already has a position fills Rack / Box; for a take-out the item's slots are offered
    observeEvent(input$f_item, {
      if (dlg() == "out") { fill_from(input$f_item %||% ""); return() }
      if (!dlg() %in% c("in", "move")) return(); p <- item_position(input$f_item %||% ""); if (is.null(p)) return()
      if (nzchar(p$rack)) updateSelectizeInput(session, "f_rack", choices = c("", rack_labels()), selected = p$rack)
      if (nzchar(p$box)) updateSelectizeInput(session, "f_box", choices = c("", box_choices(p$rack)), selected = p$box)
    }, ignoreInit = TRUE)
    observeEvent(input$f_rack, { if (!dlg() %in% c("in", "move")) return(); r <- input$f_rack %||% ""; updateSelectizeInput(session, "f_box", choices = c("", box_choices(r)), selected = if ((input$f_box %||% "") %in% box_choices(r)) input$f_box else "") }, ignoreInit = TRUE)
    observeEvent(list(input$f_rack, input$f_box), {
      if (dlg() != "in") return(); r <- input$f_rack %||% ""; b <- input$f_box %||% ""; if (!nzchar(r) || !nzchar(b)) return()
      fr <- slot_choices(r, b, FALSE); updateSelectizeInput(session, "f_slot", choices = c(c(" " = ""), fr), selected = if (length(fr)) unname(fr)[1] else "")
    }, ignoreInit = TRUE)

    resolve_item <- function(value) {
      value <- trimws(as.character(value %||% "")); if (!nzchar(value)) return(NULL)
      d <- ln2_items(store, defs(), tank); i <- match(value, d[["Item ID"]])
      if (!is.na(i)) return(list(linked = TRUE, id = value, name = d$Item[i], key = d$.asset_key[i]))
      all <- inventory_all_records(store$sheets, defs(), value); j <- which(all[["Item ID"]] == value)
      if (length(j)) return(list(linked = TRUE, id = value, name = all$Item[j[1]], key = all$.asset_key[j[1]]))
      list(linked = FALSE, id = "", name = value, key = "")
    }
    actor_id <- function() { w <- input$f_who; if (!is.null(w) && nzchar(w) && can_manage()) w else me() }
    log_entry <- function(kind, it, qty, note, extra = list()) {
      row <- c(list(`Item ID` = it$id, `Item Name` = it$name, User = actor_id(), Quantity = if (is.na(qty)) "" else stock_fmt(qty), Purpose = note, `Entry Type` = ln2_types[[kind]],
        Category = if (it$linked) definitions[[it$key]]$sheet else "", `Source ID` = tank, `Entry Time` = format(Sys.time(), "%H:%M")), extra)
      stock_ledger_append(store, list(row)); tail(stock_ledger_normalize(get_sheet(store, "Usage"))[["Usage ID"]], 1)
    }
    push_undo <- function(ids) undo_stack(head(c(list(as.character(ids)), undo_stack()), 3L))   # v1.8.0: the toolbar Undo keeps the last 3 changes of this session
    toast <- function(msg, undo_id = NULL, type = "message") {
      if (!is.null(undo_id)) { last_entry(list(id = tail(undo_id, 1), ids = undo_id, t = Sys.time())); push_undo(undo_id) }
      showNotification(tagList(msg, if (!is.null(undo_id)) actionLink(ns("undo_last"), "Undo", style = "margin-left:10px;font-weight:700")), type = type, id = ns("toast"), duration = 5)
    }
    person_name <- function() ln2_user_name(store, actor_id())
    # Put vials into free slots / take vials out of slots. Validates first, then writes. Returns the slot rows added or removed.
    slots_put <- function(rack, box, first, n, it, note, person, date) {
      rows <- NULL
      ln2_slots_edit(function(d) {
        used <- d$Slot[d$Tank == tank & d$Rack == rack & d$Box == box]
        free <- setdiff(as.character(seq.int(first, 81L)), used)
        if (length(free) < n) stop(paste0("Not enough free slots in Rack ", rack, ", Box ", box, " from slot ", ln2_slot_name(first), " (need ", n, ", free ", length(free), ")."))
        free <- free[seq_len(n)]
        rows <<- data.frame(Tank = tank, Rack = rack, Box = box, Slot = free, Material = it$name, Passage = "", Amount = "", Source = "", Person = person, Date = date, `Item ID` = it$id, Note = note, Original = "", Updated = format(Sys.time(), "%Y-%m-%d %H:%M"), `Updated By` = actor_id(), check.names = FALSE, stringsAsFactors = FALSE)
        rows <<- ln2_fill_cols(rows)
        rbind(d, rows)
      })
      rows
    }
    slots_take <- function(keys) {
      removed <- NULL
      ln2_slots_edit(function(d) { k <- paste(d$Rack, d$Box, d$Slot, sep = "|"); hit <- d$Tank == tank & k %in% keys
        if (sum(hit) < length(keys)) stop("One of those slots was already emptied. Refresh and try again.")
        removed <<- d[hit, , drop = FALSE]; d[!hit, , drop = FALSE] })
      removed
    }
    save_move <- function() {
      kind <- dlg()
      tryCatch({
        it <- resolve_item(input$f_item); if (is.null(it)) stop("Pick an item first.")
        if (kind == "move" && !it$linked) stop("Pick an item from the list to change its position.")
        from <- if (kind == "out") as.character(input$f_from %||% character()) else character()
        q <- if (kind == "move") 0 else if (length(from)) length(from) else suppressWarnings(as.numeric(input$f_qty)); if (kind != "move" && (is.na(q) || q <= 0)) stop("Enter how many (more than 0).")
        sl1 <- suppressWarnings(as.integer(input$f_slot %||% "")); if (kind != "out" && !is.na(sl1) && (sl1 < 1L || sl1 > 81L)) stop("Slot must be between A1 and I9.")
        rk <- trimws(input$f_rack %||% ""); bx <- trimws(input$f_box %||% "")
        if (kind == "in" && !is.na(sl1) && (!nzchar(rk) || !nzchar(bx))) stop("Pick the rack and box for that slot.")
        note <- trimws(input$f_note %||% ""); pos <- if (kind == "out") "" else ln2_pos_compose(rk, bx, if (is.na(sl1)) "" else as.character(sl1))
        if (kind == "move" && !nzchar(pos)) stop("Pick a rack and box.")
        # box map first (it checks that the slots are free / taken), then stock and log
        added <- NULL; removed <- NULL
        if (kind == "in" && !is.na(sl1)) added <- slots_put(rk, bx, sl1, as.integer(q), it, note, person_name(), today())
        if (kind == "out" && length(from)) { removed <- slots_take(from); pos <- paste(ln2_slot_label(removed$Rack, removed$Box, removed$Slot), collapse = "; ") }
        stock <- NULL; msg <- NULL
        if (it$linked) stock <- ln2_adjust_stock(store, defs(), it$key, it$id, if (kind == "out") -q else if (kind == "in") q else 0, tank = if (kind != "out") tank else NULL, position = if (kind == "in" && !is.na(sl1)) ln2_pos_compose(rk, bx, "") else pos)
        if (!is.null(stock) && stock$clamped) { note <- trimws(paste0(note, " [stock was ", stock_fmt(stock$old), ", set to 0 - please recount]")); msg <- "The stock was lower than the amount taken, so it is now 0. An inventory manager will recount." }
        extra <- list(`Will Return` = if (kind == "out" && isTRUE(input$f_back)) "Y" else "N", Position = pos,
          `Book Quantity` = if (is.null(stock)) "" else stock_fmt(stock$old), `Counted Quantity` = if (is.null(stock)) "" else stock_fmt(stock$new))
        new_id <- log_entry(kind, it, if (kind == "move") NA_real_ else if (kind == "out") -q else q, note, extra)
        slot_ops(if (!is.null(added) || !is.null(removed)) list(id = new_id, added = added, removed = removed) else NULL)
        tryCatch(ln2_undo_save(new_id, tank, added, removed), error = function(e) NULL)
        if (kind == "in") { ln2_close_returns(store, tank, it, q, new_id); last_pos(list(rack = rk, box = bx)) }
        safe_append_audit_log(store, paste("LN2", switch(kind, out = "take out", `in` = "put in", move = "move")), "LN2", record_id = if (nzchar(it$id)) it$id else it$name,
          field = "Quantity", old_value = if (is.null(stock)) "" else stock_fmt(stock$old), new_value = if (is.null(stock)) "" else stock_fmt(stock$new), details = paste0(tank, if (nzchar(pos)) paste0(" ", pos) else "", ": ", note))
        if (it$linked) sync_items(it$id, verified = identical(kind, "out"))
        removeModal(); tick(tick() + 1L)
        toast(paste0("Logged: ", it$name, if (kind == "move") paste0(" is now at ", pos) else paste0(" x", stock_fmt(q), if (!is.null(stock)) paste0(" (", stock_fmt(stock$new), " in stock now)") else " - an inventory manager will add it to the inventory")), new_id, if (is.null(msg)) "message" else "warning")
        if (!is.null(msg)) showNotification(msg, type = "warning", duration = 10)
      }, error = function(e) showNotification(conditionMessage(e), type = "error"))
    }
    observeEvent(input$save_move, save_move())

    # ---- box map (81 slots per box) ---------------------------------------------------------------------------
    vq <- reactive({ q <- trimws(input$vsearch %||% ""); if (nzchar(q)) inventory_search_tokens(q) else character() })
    slot_text <- function(d) tolower(paste(d$Material, d$Passage, d$Amount, d$Source, d$Person, d$Date, d$Note, d$Original, d$Rack, d$Box))
    ico <- function(d) HTML(sprintf('<svg viewBox="0 0 24 24" width="14" height="14" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">%s</svg>', d))
    ico_paths <- list(undo = '<path d="M9 14L4 9l5-5"/><path d="M4 9h10a6 6 0 010 12h-3"/>', note = '<path d="M5 3h10l4 4v14H5z"/><path d="M9 12h6M9 16h6"/>', copy = '<rect x="9" y="9" width="11" height="11" rx="2"/><path d="M5 15V6a2 2 0 012-2h9"/>',
      move = '<path d="M5 9l-3 3 3 3M19 9l3 3-3 3M2 12h20M12 2v20"/>', print = '<path d="M6 9V3h12v6M6 18H4v-7h16v7h-2"/><rect x="6" y="14" width="12" height="7"/>')
    tbtn <- function(id, lbl, key, ttl, disabled = FALSE, on = FALSE, dot = FALSE) actionButton(ns(id), tagList(ico(ico_paths[[key]]), span(lbl), if (dot) span(class = "ln2-tbtn-dot")), class = paste("ln2-tbtn", if (on) "is-on"), title = ttl, disabled = if (disabled) NA else NULL)
    output$map_title <- renderUI({
      rf <- rack_f(); bf <- box_f()
      if (rf %in% c("all", "__none") || bf == "all") return(NULL)
      sl <- slots(); n <- sum(sl$Rack == rf & sl$Box == bf); bn <- boxnotes(); nt <- bn[bn$Rack == rf & bn$Box == bf, , drop = FALSE]
      note <- if (nrow(nt) && nzchar(nt$Note[1])) nt$Note[1] else ""; upd <- if (nrow(nt) && nzchar(nt$Updated[1])) paste0("updated ", nt$Updated[1]) else ""
      ow <- spatial_owner_of(box_owner(), rf, bf); lab <- paste0("Owner: ", if (nzchar(ow)) ow else "Unassigned")
      can_mv <- can_manage() || paste(rf, bf, sep = "|") %in% mine_keys()
      div(class = "ln2-map-title ln2-tb", style = paste0("--rk-h:", rk_hue(rf)),
        div(class = "ln2-tb-l", span(class = "ln2-rack-pill", paste0("Rack ", rf, " / Box ", bf)),
          span(class = "ln2-cap ln2-cap-n", title = paste(c(paste0(n, " of 81 slots in use"), upd), collapse = " - "), paste0(n, " / 81")),
          if (inventory_can_add(store)) tags$button(type = "button", class = "ln2-cap ln2-cap-own is-admin", title = "Change this box's owner", onclick = sprintf("Shiny.setInputValue('%s',Date.now(),{priority:'event'})", ns("own_open_box")), lab) else span(class = "ln2-cap ln2-cap-own", lab)),
        div(class = "ln2-tb-r",
          tbtn("tb_undo", "Undo", "undo", if (length(undo_stack())) paste0("Undo the last change (", length(undo_stack()), " step", if (length(undo_stack()) == 1L) "" else "s", " kept this session)") else "Nothing to undo yet", disabled = !length(undo_stack())),
          if (can_manage()) tbtn("box_note", "Note", "note", if (nzchar(note)) paste0("Box note: ", note) else "Add a box note", dot = nzchar(note)),
          tbtn("tb_copy", "Copy", "copy", "Pick a source vial, then click or drag over the target slots", on = !is.null(copy_src())),
          if (can_mv) tbtn("box_move", "Move", "move", "Move or swap this box"),
          tbtn("tb_print", "Print", "print", "Dymo labels for the selected vials (or every vial in this box when nothing is selected)")))
    })
    sel_info <- function() {   # the current selection against what the box really holds
      rf <- rack_f(); bf <- box_f(); ks <- as.character(unlist(input$slot_sel)); sl <- slots(); filled <- sl$Slot[sl$Rack == rf & sl$Box == bf]
      ks <- ks[order(suppressWarnings(as.integer(ks)))]; list(rf = rf, bf = bf, ks = ks, fk = ks[ks %in% filled], ek = ks[!ks %in% filled], filled = filled)
    }
    output$map_actions <- renderUI({
      rf <- rack_f(); bf <- box_f(); if (rf %in% c("all", "__none") || bf == "all") return(NULL)
      si <- sel_info(); nf <- length(si$fk); ne <- length(si$ek); n <- nf + ne; cs <- copy_src(); sl <- slots()
      ev <- function(evt) sprintf("Shiny.setInputValue('%s',Date.now(),{priority:'event'})", ns(evt))
      fb <- function(lbl, evt, cls = "", ttl = NULL, ok = TRUE) tags$button(type = "button", class = paste("ln2-fbtn", cls), title = ttl, disabled = if (!ok) NA else NULL, onclick = ev(evt), lbl)
      counter <- span(class = "ln2-selcount", title = if (n) paste(ln2_slot_name(c(si$ek, si$fk)), collapse = ", ") else NULL, sprintf("%d selected (%d empty / %d filled)", n, ne, nf))
      if (!is.null(cs)) {   # Copy mode: a source vial is picked, the person clicks / drags the targets
        src <- sl[sl$Rack == cs$rack & sl$Box == cs$box & sl$Slot == cs$slot, , drop = FALSE]
        lab <- if (nrow(src)) paste0(src$Material[1], if (nzchar(src$Passage[1])) paste0(" P", src$Passage[1]), " from ", ln2_slot_label(cs$rack, cs$box, cs$slot)) else "(source is gone)"
        return(div(class = "ln2-floatbar is-copy", span(class = "ln2-fcap", paste0("Copy ", lab)), if (n) counter else span(class = "ln2-selcount", "Click or drag over the target slots"),
          if (nf > 0L) tags$label(class = "ln2-over", checkboxInput(ns("cp_over"), "Overwrite existing", value = isolate(input$cp_over %||% FALSE), width = "auto")),
          fb(if (n) paste0("Paste into ", if (isTRUE(input$cp_over)) n else ne, " slot", if ((if (isTRUE(input$cp_over)) n else ne) == 1L) "" else "s") else "Paste", "act_copy_do", "is-primary", if (nf > 0L && !isTRUE(input$cp_over)) paste0("Only the ", ne, " empty slot(s) are filled; ", nf, " occupied slot(s) are skipped") else NULL, ok = n > 0L && (isTRUE(input$cp_over) || ne > 0L)),
          fb("Cancel", "act_copy_cancel", "")))
      }
      if (n == 0L) return(div(class = "ln2-floatbar is-idle", span(class = "ln2-selcount is-idle", "Click a slot to edit, or drag across slots to fill/copy. Ctrl / Shift adds to the selection; Esc clears it.")))
      btns <- if (n == 1L && nf == 1L) list(fb("Details / Edit", "act_edit", "", "Open this vial"), fb("Copy to...", "act_copy_start", "", "Copy this vial's details into other slots"), fb("Take out", "act_take", "is-out", "Take this vial out (Undo is one click away)"), fb("Print", "act_label", "", "Dymo label"))
        else if (n == 1L) list(fb("Put in", "act_put", "is-in", "Put a vial into this slot"))
        else list(if (ne > 0L) fb(paste0("Fill ", ne, " empty"), "act_put", "is-in", if (nf > 0L) paste0(nf, " occupied slot(s) are skipped unless you tick Overwrite in the form") else "Put the same vial into every selected empty slot"),
          if (nf == 1L && ne > 0L) fb("Copy to empties", "act_copy_sel", "", "Copy the selected vial into the selected empty slots"),
          if (nf > 0L) fb("Clear", "act_clear", "is-out", paste0("Empty ", nf, " slot(s); you are asked to confirm first")), if (nf > 0L) fb("Print", "act_label", "", "Dymo labels for the selected vials"))
      div(class = "ln2-floatbar", counter, btns, tags$button(type = "button", class = "ln2-fbtn is-x", title = "Deselect (Esc)", onclick = "window.ln2ClearSel&&window.ln2ClearSel()", HTML("&times;")))
    })
    output$map_guide <- renderUI(NULL)   # Phase 4: the illustrated how-to lives in the Quick guide popup
    observeEvent(list(rack_f(), box_f()), sel_slot(NULL), ignoreInit = TRUE)
    open_act <- function(kind, only = c("any", "empty", "filled")) {
      only <- match.arg(only)
      rf <- rack_f(); bf <- box_f(); ks <- as.character(unlist(input$slot_sel)); req(length(ks) > 0L)
      sl0 <- slots(); used <- sl0$Slot[sl0$Rack == rf & sl0$Box == bf]; n_used <- sum(ks %in% used)
      if (only != "any") { ks <- if (only == "empty") ks[!ks %in% used] else ks[ks %in% used]; req(length(ks) > 0L) }
      ks <- ks[order(as.integer(ks))]; sel_slot(list(rack = rf, box = bf, slot = ks[1], slots = ks, filled = identical(kind, "take")))
      sl <- slots(); s0 <- sl[sl$Rack == rf & sl$Box == bf & sl$Slot %in% ks, , drop = FALSE]; s0 <- s0[order(as.integer(s0$Slot)), , drop = FALSE]
      where <- paste0("Rack ", rf, ", Box ", bf)
      if (identical(kind, "take")) {
        showModal(modalDialog(size = "m", easyClose = FALSE, title = paste0("Take out ", nrow(s0), " vial", if (nrow(s0) == 1L) "" else "s", " - ", where), who_ui(),
          div(class = "ln2-sel-list", lapply(seq_len(nrow(s0)), function(i) div(span(class = "ln2-sel-n", paste0("Slot ", ln2_slot_name(s0$Slot[i]))), span(paste(c(s0$Material[i], if (nzchar(s0$Passage[i])) paste0("P", s0$Passage[i]), s0$Date[i]), collapse = "  "))))),
          textAreaInput(ns("sl_note"), "Note (optional)", rows = 2, width = "100%", placeholder = "e.g. 50 uL from one tube, for the Friday experiment"),
          footer = tagList(modalButton("Cancel"), actionButton(ns("sl_take"), "Take out", class = "btn ln2-out-btn"))))
      } else {
        showModal(modalDialog(size = "m", easyClose = FALSE, title = paste0("Put in ", length(ks), " vial", if (length(ks) == 1L) "" else "s", " - ", where, ", slot", if (length(ks) == 1L) " " else "s ", paste(ln2_slot_name(ks), collapse = ", ")), who_ui(), slot_fields(NULL),
          div(class = "ln2-hint", "One vial goes into each selected slot."),
          if (n_used > 0L) div(class = "ln2-warnbox", paste0(length(ks) - n_used, " empty slot(s) will be filled; ", n_used, " slot(s) already hold a sample and are skipped."), checkboxInput(ns("sl_over"), paste0("Overwrite existing (replace the ", n_used, " sample(s) already there)"), FALSE)),
          footer = tagList(modalButton("Cancel"), actionButton(ns("sl_put"), "Put in", class = "btn btn-primary"))))
      }
    }
    observeEvent(input$act_label, do_label(), ignoreInit = TRUE)
    do_label <- function() {
      rf <- rack_f(); bf <- box_f(); if (rf %in% c("all", "__none") || bf == "all") return(); ks <- as.character(unlist(input$slot_sel)); sl <- slots(); s0 <- sl[sl$Rack == rf & sl$Box == bf & (sl$Slot %in% ks | !length(ks)), , drop = FALSE]   # nothing selected = every vial in this box
      if (!nrow(s0)) return(showNotification("This box has no vials to print labels for.", type = "warning"))
      s0 <- s0[order(as.integer(s0$Slot)), , drop = FALSE]
      open_label(lapply(seq_len(nrow(s0)), function(i) label_lines(s0$Material[i], s0$Passage[i], s0$Date[i], label_position_text(tank, s0$Rack[i], s0$Box[i], s0$Slot[i]), s0$Person[i])))
    }
    observeEvent(input$act_take, {   # v1.5.0: no confirmation dialog - take out now, the toast offers Undo for 5 seconds
      si <- sel_info(); ks <- si$fk; req(length(ks) > 0L)
      sel_slot(list(rack = si$rf, box = si$bf, slot = ks[1], slots = ks, filled = TRUE)); do_take()
    }, ignoreInit = TRUE)
    observeEvent(input$act_put, open_act("put"), ignoreInit = TRUE)
    observeEvent(input$act_edit, { si <- sel_info(); req(length(si$fk) == 1L); open_slot(si$fk[1]) }, ignoreInit = TRUE)
    output$boxgrid <- renderUI({
      rf <- rack_f(); bf <- box_f(); if (rf %in% c("all", "__none") || bf == "all") return(NULL)
      pre <- pre_sel(); sl <- slots(); s <- sl[sl$Rack == rf & sl$Box == bf, , drop = FALSE]; tk <- vq(); hue <- ln2_hue(s$Material); txt <- slot_text(s)
      cl_all <- ln2_cell_lines(store); bkey <- function(d) paste(ifelse(nzchar(d[["Item ID"]]), d[["Item ID"]], d$Material), d$Batch, d$Date, d$Passage, sep = "|"); bcount <- table(bkey(sl))
      tip_for <- function(i) { id <- trimws(s[["Item ID"]][i]); j <- if (nzchar(id)) match(id, cl_all[["Item ID"]]) else NA_integer_
        tryCatch(ln2_slot_tip_html(s[i, , drop = FALSE], if (is.na(j)) NULL else cl_all[j, , drop = FALSE], as.integer(bcount[[bkey(s[i, , drop = FALSE])]] %||% 1L)), error = function(e) htmltools::htmlEscape(paste(s$Material[i], s$Passage[i]))) }
      cells <- lapply(1:81, function(k) {
        i <- match(as.character(k), s$Slot); dbl <- sprintf("Shiny.setInputValue('%s',%d,{priority:'event'})", ns("slot_click"), k)
        if (is.na(i)) return(tags$button(type = "button", class = paste("ln2-slot is-empty", if (length(tk)) "is-dim" else "", if (identical(pre, as.character(k))) "is-sel" else ""), ondblclick = dbl, `data-k` = k, title = paste0("Slot ", ln2_slot_name(k), " - empty. Click or drag to select, double-click to put a vial in."), span(class = "ln2-slot-n", ln2_slot_name(k))))
        hit <- length(tk) && all(vapply(tk, function(t) grepl(t, txt[i], fixed = TRUE), logical(1)))
        sub <- paste(c(if (nzchar(s$Passage[i])) paste0("P", s$Passage[i]), if (!is.na(suppressWarnings(as.Date(s$Date[i])))) format(as.Date(s$Date[i]), "%m/%d/%y")), collapse = " ")
        tags$button(type = "button", class = paste("ln2-slot", if (identical(pre, as.character(k))) "is-sel" else "", if (length(tk) && hit) "is-hit" else if (length(tk)) "is-dim" else ""), style = sprintf("--h:%d", hue[i]), ondblclick = dbl, `data-k` = k,
          `data-ln2tip` = paste0('<div class="lt-slot">Slot ', ln2_slot_name(k), '</div>', tip_for(i), '<div class="lt-foot">Click or drag to select, double-click for details</div>'), `aria-label` = paste0("Slot ", ln2_slot_name(k), ": ", s$Material[i]),
          span(class = "ln2-slot-n", ln2_slot_name(k)), span(class = "ln2-slot-m", s$Material[i]), span(class = "ln2-slot-d", sub))
      })
      div(class = "ln2-slotgrid", `data-sel-input` = ns("slot_sel"), `data-esc-input` = ns("sel_esc"), cells, tags$script(HTML(sprintf("Shiny.setInputValue('%s',%s,{priority:'event'});", ns("slot_sel"), if (is.null(pre)) "[]" else sprintf("['%s']", pre)))))
    })
    output$vfound <- renderDT({
      tk <- vq(); sl <- slots()
      if (!length(tk)) return(datatable(data.frame(Message = "Type in the search box to find a vial anywhere in this tank."), rownames = FALSE, selection = "none", options = list(dom = "t")))
      txt <- slot_text(sl); ok <- rep(TRUE, nrow(sl)); for (t in tk) ok <- ok & grepl(t, txt, fixed = TRUE); d <- sl[ok, , drop = FALSE]
      if (!nrow(d)) return(datatable(data.frame(Message = "No vial matches."), rownames = FALSE, selection = "none", options = list(dom = "t")))
      d <- d[order(d$Rack, as.integer(d$Box), as.integer(d$Slot)), , drop = FALSE]
      show <- data.frame(Rack = d$Rack, Box = d$Box, Slot = ln2_slot_name(d$Slot), Material = d$Material, Passage = d$Passage, Date = d$Date, Person = d$Person, check.names = FALSE, stringsAsFactors = FALSE)
      opts <- compact_dt_options(pageLength = 15, scrollX = FALSE, columns = names(show)); opts$scrollX <- FALSE; opts$scrollY <- "calc(100vh - 360px)"
      datatable(show, rownames = FALSE, selection = "single", escape = TRUE, options = opts, class = "stripe hover")
    }, server = FALSE)
    observeEvent(input$vfound_rows_selected, {
      i <- input$vfound_rows_selected; tk <- vq(); if (!length(i) || !length(tk)) return()
      sl <- slots(); txt <- slot_text(sl); ok <- rep(TRUE, nrow(sl)); for (t in tk) ok <- ok & grepl(t, txt, fixed = TRUE); d <- sl[ok, , drop = FALSE]; d <- d[order(d$Rack, as.integer(d$Box), as.integer(d$Slot)), , drop = FALSE]
      if (i > nrow(d)) return(); pre_sel(as.character(d$Slot[i])); rack_f(d$Rack[i]); box_f(d$Box[i])
    })

    # v1.5.2: result card under the Find a vial box - every match in the whole tank (hit count, name + P number, Rack - Box - Slot); a click jumps to that box and pulses the slot
    vhits <- reactive({
      tk <- vq(); store$slots_rev; tick(); tanks <- names(ln2_tanks)
      sl <- tryCatch(ln2_slots_read(), error = function(e) NULL)
      if (is.null(sl) || !length(tk) || !nrow(sl)) return(data.frame(Tank = character(), Rack = character(), Box = character(), Slot = character(), Material = character(), Passage = character(), stringsAsFactors = FALSE))
      sl <- sl[sl$Tank %in% tanks, , drop = FALSE]; if (!nrow(sl)) return(sl)
      txt <- slot_text(sl); ok <- rep(TRUE, nrow(sl)); for (t in tk) ok <- ok & grepl(t, txt, fixed = TRUE)
      d <- sl[ok, , drop = FALSE]
      d[order(d$Tank != tank, d$Tank, d$Rack, suppressWarnings(as.integer(d$Box)), suppressWarnings(as.integer(d$Slot))), , drop = FALSE]
    })
    output$vpop <- renderUI({
      tk <- vq(); if (!length(tk)) return(NULL)
      d <- vhits(); n <- nrow(d); cap <- 6L   # at most 6 rows per tank, so a long list in one tank never hides the other tank
      shown_i <- if (n) sort(unlist(lapply(split(seq_len(n), factor(d$Tank, levels = unique(d$Tank))), utils::head, cap))) else integer()
      body <- if (!n) div(class = "ln2-pop-empty", "No vial matches in any tank.") else tagList(
        div(class = "ln2-pop-head", span(class = "ln2-pop-n", n), paste0(" vial", if (n == 1L) "" else "s", " found across all tanks")),
        div(class = "ln2-pop-list", lapply(shown_i, function(i) {
          pp <- trimws(d$Passage[i])
          tags$button(type = "button", class = "ln2-pop-row", `data-i` = i, `data-k` = d$Slot[i], onclick = if (identical(as.character(d$Tank[i]), tank)) sprintf("Shiny.setInputValue('%s',{i:%d,t:Date.now()},{priority:'event'})", ns("vhit"), i) else
              sprintf("Shiny.setInputValue('p4_open_box',{tank:'%s',rack:'%s',box:'%s',slot:'%s',t:Date.now()},{priority:'event'})", d$Tank[i], d$Rack[i], d$Box[i], d$Slot[i]),
            span(class = "ln2-pop-name", d$Material[i], if (nzchar(pp)) span(class = "ln2-pop-p", paste0("P", sub("^[Pp]", "", pp)))),
            span(class = "ln2-pop-pos", paste0("Tank ", sub("^.*-", "", d$Tank[i]), " \u00b7 Rack ", d$Rack[i], " \u00b7 Box ", d$Box[i], " \u00b7 Slot ", ln2_slot_name(d$Slot[i]))))
        })),
        if (n > length(shown_i)) div(class = "ln2-pop-more", paste0("+ ", n - length(shown_i), " more - type a longer search to narrow it down")))
      div(class = "ln2-pop", role = "listbox", body)
    })
    observeEvent(input$vhit, {
      d <- vhits(); i <- as.integer(input$vhit$i); if (length(i) != 1L || is.na(i) || i < 1L || i > nrow(d)) return()
      k <- as.character(d$Slot[i])
      if (!identical(as.character(d$Tank[i]), tank)) return()   # other-tank rows switch tank from the browser (p4_open_box in app.R)
      pre_sel(k); rack_f(d$Rack[i]); box_f(d$Box[i]); updateTabsetPanel(session, "tab", selected = "map")
      session$sendCustomMessage("ln2_pulse_slot", list(k = k, root = ns("")))
    })

    # ---- one place to find things: item details + Locations browser ---------------------------------------------
    sel_js <- function(...) sprintf("var p=this.parentNode;p.querySelectorAll('.is-on').forEach(function(x){x.classList.remove('is-on')});this.classList.add('is-on');Shiny.setInputValue('%s',%s,{priority:'event'});", ...)
    item_info <- function(id) {
      d <- items_all(); i <- match(id, d[["Item ID"]]); if (is.na(i)) return()
      sl <- slots(); s <- sl[sl[["Item ID"]] == id & nzchar(id), , drop = FALSE]; s <- s[order(s$Rack, suppressWarnings(as.integer(s$Box)), suppressWarnings(as.integer(s$Slot))), , drop = FALSE]
      body <- if (nrow(s)) div(class = "ln2-poslist",
        div(class = "ln2-hint", "Double-click a row to open that box on the Box map."),
        tags$table(class = "ln2-mini", tags$thead(tags$tr(lapply(c("Rack", "Box", "Slot", "Passage", "Date", "Person"), tags$th))),
          tags$tbody(lapply(seq_len(nrow(s)), function(k) tags$tr(ondblclick = sprintf("Shiny.setInputValue('%s','%s|%s',{priority:'event'})", ns("loc_go"), s$Rack[k], s$Box[k]),
            tags$td(s$Rack[k]), tags$td(s$Box[k]), tags$td(ln2_slot_name(s$Slot[k])), tags$td(s$Passage[k]), tags$td(s$Date[k]), tags$td(s$Person[k])))))) else
        div(class = "ln2-hint", if (nzchar(d$Rack[i])) paste0("Recorded position: ", d[["Location Detail"]][i]) else "No position recorded yet. Use Change position, or click an empty slot on the Box map.")
      btn <- function(act, txt, cls) tags$button(type = "button", class = paste("btn btn-sm", cls), onclick = sprintf("Shiny.setInputValue('%s',{id:'%s',act:'%s',t:Date.now()},{priority:'event'})", ns("info_act"), id, act), txt)
      showModal(modalDialog(size = "m", easyClose = TRUE, title = d$Item[i],
        div(class = "ln2-info-top", span(class = "ln2-chip", paste0("In stock: ", d$Available[i])), span(class = "ln2-chip", paste0(nrow(s), " vial", if (nrow(s) == 1L) "" else "s", " on the map"))), body,
        footer = tagList(modalButton("Close"), tags$button(type = "button", class = "btn btn-light", onclick = sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("info_move"), id), "Change position"), btn("in", "Put in", "ln2-in"), btn("out", "Take out", "ln2-out"))))
    }
    loc_r <- reactiveVal(""); loc_b <- reactiveVal("")
    observeEvent(input$loc_open, {
      rf <- rack_f(); loc_r(if (rf %in% c("all", "__none")) "" else rf); loc_b(if (rf %in% c("all", "__none")) "" else if (box_f() == "all") "" else box_f())
      showModal(modalDialog(size = "l", easyClose = TRUE, title = paste("Locations -", label),
        div(class = "ln2-loc-hint", tags$b("Click"), " a rack or a box to see what is inside.  ", tags$b("Double-click"), " a rack to list its items, or a box to open its 81-slot map."),
        div(class = "ln2-loc-racks", uiOutput(ns("loc_racks"))), uiOutput(ns("loc_boxes")), uiOutput(ns("loc_contents")),
        footer = modalButton("Close")))
    })
    output$loc_racks <- renderUI({
      sl <- slots(); racks <- rack_labels(); cnt <- table(factor(sl$Rack, levels = racks)); cur <- isolate(loc_r())
      div(class = "ln2-loc-row", span(class = "ln2-loc-lab", "Rack"), lapply(racks, function(r) tags$button(type = "button", class = paste("ln2-lvl ln2-loc-rack", if (identical(cur, r)) "is-on" else if (cnt[[r]] == 0L) "is-empty" else ""), style = paste0("--rk-h:", rk_hue(r)),
        title = paste0("Rack ", r, ": ", cnt[[r]], " vials. Double-click to list its items."),
        onclick = sel_js(ns("loc_rack"), sprintf("'%s'", r)), ondblclick = sprintf("Shiny.setInputValue('%s','%s|',{priority:'event'})", ns("loc_go"), r),
        span(class = "ln2-lvl-t", r), span(class = "ln2-lvl-n", cnt[[r]]))))
    })
    observeEvent(input$loc_rack, { loc_r(as.character(input$loc_rack)); loc_b("") })
    observeEvent(input$loc_box, loc_b(as.character(input$loc_box)))
    output$loc_boxes <- renderUI({
      r <- loc_r(); if (!nzchar(r)) return(NULL)
      nb <- ln2_boxes_for(cfg(), rack_labels(), r); sl <- slots(); sl <- sl[sl$Rack == r, , drop = FALSE]; bx <- as.character(seq_len(nb)); cnt <- table(factor(sl$Box, levels = bx)); cur <- isolate(loc_b())
      div(class = "ln2-loc-row", style = paste0("--rk-h:", rk_hue(r)), span(class = "ln2-loc-lab", "Box"), div(class = "ln2-loc-boxes", lapply(bx, function(v) { n <- as.integer(cnt[[v]])
        tags$button(type = "button", class = paste("ln2-lvl", if (identical(cur, v)) "is-on" else if (n == 0L) "is-empty" else ""), title = paste0("Rack ", r, ", Box ", v, ": ", n, " of 81 slots in use. Double-click to open the map."),
          onclick = sel_js(ns("loc_box"), sprintf("'%s'", v)), ondblclick = sprintf("Shiny.setInputValue('%s','%s|%s',{priority:'event'})", ns("loc_go"), r, v),
          span(class = "ln2-lvl-t", v), span(class = "ln2-lvl-n", if (n == 0L) "-" else n), span(class = "ln2-lvl-m", span(style = sprintf("width:%d%%", as.integer(round(100 * n / 81)))))) })))
    })
    output$loc_contents <- renderUI({
      r <- loc_r(); b <- loc_b(); if (!nzchar(r)) return(div(class = "ln2-loc-empty", "Pick a rack above."))
      sl <- slots(); sl <- sl[sl$Rack == r, , drop = FALSE]
      if (nzchar(b)) {
        s <- sl[sl$Box == b, , drop = FALSE]; s <- s[order(as.integer(s$Slot)), , drop = FALSE]; bn <- boxnotes(); nt <- bn[bn$Rack == r & bn$Box == b, , drop = FALSE]
        meta <- paste(c(paste0(nrow(s), " of 81 slots used"), if (nrow(nt) && nzchar(nt$Updated[1])) paste0("box updated ", nt$Updated[1]), if (nrow(nt) && nzchar(nt$Note[1])) nt$Note[1]), collapse = " - ")
        div(class = "ln2-loc-box", div(class = "ln2-loc-title", paste0("Rack ", r, ", Box ", b), span(class = "ln2-hint", meta)),
          if (!nrow(s)) div(class = "ln2-loc-empty", "This box is empty.") else div(class = "ln2-loc-scroll", tags$table(class = "ln2-mini", tags$thead(tags$tr(lapply(c("Slot", "Material", "Passage", "Amount", "Person", "Date"), tags$th))),
            tags$tbody(lapply(seq_len(nrow(s)), function(k) tags$tr(tags$td(ln2_slot_name(s$Slot[k])), tags$td(s$Material[k]), tags$td(s$Passage[k]), tags$td(s$Amount[k]), tags$td(s$Person[k]), tags$td(s$Date[k])))))))
      } else {
        m <- sl[nzchar(sl$Material), , drop = FALSE]
        if (!nrow(m)) return(div(class = "ln2-loc-empty", paste0("Rack ", r, " has no vials recorded.")))
        agg <- do.call(rbind, lapply(split(m, tolower(m$Material)), function(x) data.frame(Material = x$Material[1], Vials = nrow(x), Boxes = paste(unique(x$Box[order(as.integer(x$Box))]), collapse = ", "), stringsAsFactors = FALSE)))
        agg <- agg[order(-agg$Vials, agg$Material), , drop = FALSE]
        div(class = "ln2-loc-box", div(class = "ln2-loc-title", paste0("Rack ", r, " - everything inside"), span(class = "ln2-hint", paste0(nrow(m), " vials, ", nrow(agg), " materials. Click a box above for its slots."))),
          div(class = "ln2-loc-scroll", tags$table(class = "ln2-mini", tags$thead(tags$tr(lapply(c("Material", "Vials", "In boxes"), tags$th))),
            tags$tbody(lapply(seq_len(nrow(agg)), function(k) tags$tr(tags$td(agg$Material[k]), tags$td(agg$Vials[k]), tags$td(agg$Boxes[k])))))))
      }
    })
    observeEvent(input$loc_go, {
      v <- strsplit(as.character(input$loc_go), "|", fixed = TRUE)[[1]]; r <- v[1]; b <- if (length(v) > 1L) v[2] else ""; if (is.na(b)) b <- ""
      rack_f(r); box_f(if (nzchar(b)) b else "all"); removeModal(); updateTabsetPanel(session, "tab", selected = if (nzchar(b)) "map" else "items")
      showNotification(if (nzchar(b)) paste0("Rack ", r, ", Box ", b, " - click a slot to see or take out the vial.") else paste0("Showing the items in Rack ", r, ". Click All to go back."), type = "message", duration = 5)
    })
    observeEvent(input$box_move, {
      rf <- rack_f(); bf <- box_f(); if (rf %in% c("all", "__none") || bf == "all") return()
      if (!(can_manage() || paste(rf, bf, sep = "|") %in% mine_keys())) return()   # managers, or the box owner
      n <- sum(slots()$Rack == rf & slots()$Box == bf)
      showModal(modalDialog(size = "s", easyClose = TRUE, title = paste0("Move or swap Rack ", rf, ", Box ", bf),
        div(class = "ln2-note", paste0("The whole box (", n, " vial", if (n == 1L) "" else "s", ", with its note) goes to the place you pick. If that place already holds a box, the two boxes swap.")),
        div(class = "ln2-two", selectInput(ns("bm_rack"), "To rack", rack_labels(), selected = rf, width = "100%"), uiOutput(ns("bm_box_ui"))),
        uiOutput(ns("bm_info")),
        footer = tagList(modalButton("Cancel"), actionButton(ns("bm_ok"), "Move box", class = "btn btn-primary"))))
    })
    output$bm_box_ui <- renderUI({
      tr <- input$bm_rack %||% rack_f(); nb <- ln2_boxes_for(cfg(), rack_labels(), tr); sl <- slots(); cnt <- table(factor(sl$Box[sl$Rack == tr], levels = as.character(seq_len(nb))))
      ch <- setNames(as.character(seq_len(nb)), paste0(seq_len(nb), ifelse(as.integer(cnt) > 0L, paste0(" - ", as.integer(cnt), " vials"), "")))
      selectInput(ns("bm_box"), "To box", ch, selected = if (identical(tr, rack_f())) box_f() else "1", width = "100%")
    })
    output$bm_info <- renderUI({
      tr <- input$bm_rack %||% ""; tb <- input$bm_box %||% ""; if (!nzchar(tr) || !nzchar(tb)) return(NULL)
      sl <- slots(); n <- sum(sl$Rack == tr & sl$Box == tb)
      if (identical(c(tr, tb), c(rack_f(), box_f()))) return(div(class = "ln2-note", "That is where the box is now. Pick another place."))
      div(class = "ln2-note", if (n) paste0("Rack ", tr, ", Box ", tb, " holds ", n, " vial", if (n == 1L) "" else "s", ": the two boxes will swap places.") else paste0("Rack ", tr, ", Box ", tb, " is empty: the box will move there."))
    })
    observeEvent(input$bm_ok, tryCatch({
      rf <- rack_f(); bf <- box_f()
      if (!(can_manage() || paste(rf, bf, sep = "|") %in% mine_keys())) stop("Only an inventory manager or the box owner can move boxes.")
      tr <- as.character(input$bm_rack %||% ""); tb <- as.character(input$bm_box %||% "")
      if (!nzchar(tr) || !nzchar(tb)) stop("Pick the place to move the box to.")
      if (identical(c(tr, tb), c(rf, bf))) stop("That is where the box is now.")
      stamp <- format(Sys.time(), "%Y-%m-%d %H:%M"); swapped <- FALSE; moved <- 0L
      touched <- { sl0 <- slots(); sl0[["Item ID"]][(sl0$Rack == rf & sl0$Box == bf) | (sl0$Rack == tr & sl0$Box == tb)] }
      before_rows <- NULL; after_rows <- NULL
      ln2_slots_edit(function(d) {
        a <- d$Tank == tank & d$Rack == rf & d$Box == bf; b <- d$Tank == tank & d$Rack == tr & d$Box == tb
        moved <<- sum(a); swapped <<- any(b)
        if (!any(a) && !any(b)) stop("Both boxes are empty - nothing to move.")
        before_rows <<- d[a | b, , drop = FALSE]   # snapshot before the move (for Undo)
        d$Rack[a] <- tr; d$Box[a] <- tb; d$Rack[b] <- rf; d$Box[b] <- bf
        d$Updated[a | b] <- stamp; d[["Updated By"]][a | b] <- actor_id(); after_rows <<- d[a | b, , drop = FALSE]; d })
      ln2_boxes_edit(function(d) {
        a <- d$Tank == tank & d$Rack == rf & d$Box == bf; b <- d$Tank == tank & d$Rack == tr & d$Box == tb
        d$Rack[a] <- tr; d$Box[a] <- tb; d$Rack[b] <- rf; d$Box[b] <- bf; d })
      what <- paste0("Box ", bf, " (Rack ", rf, ") ", if (swapped) "swapped with" else "moved to", " Rack ", tr, ", Box ", tb)
      mv_id <- log_entry("move", list(id = "", name = what, linked = FALSE, key = ""), NA_real_, "", list(Position = ln2_pos_compose(tr, tb, "")))
      tryCatch(ln2_undo_save(mv_id, tank, added = after_rows, removed = before_rows), error = function(e) NULL); push_undo(mv_id)
      safe_append_audit_log(store, "LN2 box move", "LN2", record_id = paste0(tank, " ", rf, "-", bf), details = what)
      sync_items(touched)
      rack_f(tr); box_f(tb); pre_sel(NULL); removeModal(); tick(tick() + 1L)
      showNotification(paste0(what, "."), type = "message", duration = 6)
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$box_note, {
      if (!can_manage()) return(); bn <- boxnotes(); nt <- bn[bn$Rack == rack_f() & bn$Box == box_f(), , drop = FALSE]
      showModal(modalDialog(size = "s", easyClose = TRUE, title = paste0("Box note - Rack ", rack_f(), ", Box ", box_f()),
        textInput(ns("bn_text"), "Note", value = if (nrow(nt)) nt$Note[1] else "", placeholder = "e.g. from Yanan", width = "100%"),
        dateInput(ns("bn_date"), "Last updated", value = if (nrow(nt) && nzchar(nt$Updated[1])) as.Date(nt$Updated[1]) else Sys.Date(), width = "100%"),
        footer = tagList(modalButton("Cancel"), actionButton(ns("bn_ok"), "Save", class = "btn btn-primary"))))
    })
    observeEvent(input$bn_ok, tryCatch({
      rk <- rack_f(); bx <- box_f(); nt <- trimws(input$bn_text %||% ""); up <- if (length(input$bn_date) && !is.na(input$bn_date)) as.character(input$bn_date) else ""
      ln2_boxes_edit(function(d) { ow <- d$Owner[d$Tank == tank & d$Rack == rk & d$Box == bx]; ow <- if (length(ow)) ow[1] else ""; d <- d[!(d$Tank == tank & d$Rack == rk & d$Box == bx), , drop = FALSE]; rbind(d, data.frame(Tank = tank, Rack = rk, Box = bx, Note = nt, Updated = up, Owner = ow, stringsAsFactors = FALSE)) })
      removeModal(); tick(tick() + 1L)
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))

    # click a slot: details / edit / take out, or put a vial in an empty slot
    people_choices <- function(cur = "") {
      dir <- tryCatch(inventory_user_directory(get_sheet(store, "User_Access")), error = function(e) NULL)
      nm <- if (!is.null(dir) && nrow(dir)) dir$name else character()
      unique(c("", nm, cur[nzchar(cur)]))
    }
    # Material dropdown: cell lines from the Cell Line sheet (value = Item ID, searchable by name / alias / species / ID), then other items and typed names
    mat_choices <- function(cur_name = "") {
      cl <- ln2_cell_lines(store); it <- ln2_items(store, defs(), tank); on <- if (nrow(it)) it$Item[!it[["Item ID"]] %in% cl[["Item ID"]]] else character()
      ln2_material_choices(cl, on, cur_name)
    }
    mat_value <- function(r) { if (is.null(r)) return(""); id <- trimws(r[["Item ID"]]); if (nzchar(id) && id %in% ln2_cell_lines(store)[["Item ID"]]) id else r$Material }
    slot_fields <- function(r = NULL) tagList(
      selectizeInput(ns("sl_material"), "Cell line / material", choices = mat_choices(if (is.null(r)) "" else r$Material), selected = mat_value(r), width = "100%",
        options = list(create = TRUE, createOnBlur = TRUE, placeholder = "Search a cell line, or type a name", onInitialize = I('function() { if (!this.getValue()) this.setValue(""); }'))),
      uiOutput(ns("nl_hint")),
      div(class = "ln2-two ln2-passage-row", textInput(ns("sl_passage"), "Passage (P number)", if (is.null(r)) "" else r$Passage, placeholder = "e.g. P5", width = "100%"), textInput(ns("sl_amount"), "Amount", if (is.null(r)) "" else r$Amount, placeholder = "e.g. 10 x 10^6 cells", width = "100%")),
      div(class = "ln2-two", selectizeInput(ns("sl_person"), "Person", choices = people_choices(if (is.null(r)) "" else r$Person), selected = if (is.null(r)) person_name() else r$Person, width = "100%", options = list(create = TRUE, createOnBlur = TRUE)),
        suppressWarnings(dateInput(ns("sl_date"), "Date frozen", value = if (is.null(r) || !nzchar(r$Date) || is.na(suppressWarnings(as.Date(r$Date)))) Sys.Date() else as.Date(r$Date), width = "100%"))),
      tags$details(class = "more-details", tags$summary("More details (Optional)"),
      div(class = "ln2-two", textInput(ns("sl_source"), "Source", if (is.null(r)) "" else r$Source, placeholder = "e.g. DSMZ", width = "100%"), textInput(ns("sl_cells"), "Cells per vial", if (is.null(r)) "" else r[["Cell Number"]], placeholder = "e.g. 5 x 10^6", width = "100%")),
      div(class = "ln2-two", textInput(ns("sl_fmed"), "Freezing medium", if (is.null(r)) "" else r[["Freeze Medium"]], placeholder = "e.g. 90% FBS + 10% DMSO", width = "100%"), textInput(ns("sl_batch"), "Freeze batch", if (is.null(r)) "" else r$Batch, placeholder = "e.g. B2026-03", width = "100%")),
      div(class = "ln2-two", selectInput(ns("sl_myco"), "Mycoplasma tested at freeze", c("", "Negative", "Positive", "Not tested"), selected = if (is.null(r)) "" else r[["Myco Tested"]], width = "100%"), selectInput(ns("sl_legacy"), "Legacy status", c("", "Legacy", "Verified"), selected = if (is.null(r)) "" else r[["Legacy Status"]], width = "100%"))),
      textInput(ns("sl_note"), "Note (optional)", if (is.null(r)) "" else r$Note, width = "100%"))
    observeEvent(input$slot_click, open_slot(as.character(input$slot_click)))
    open_slot <- function(k) {
      rf <- rack_f(); bf <- box_f(); sl <- slots(); r <- sl[sl$Rack == rf & sl$Box == bf & sl$Slot == k, , drop = FALSE]
      sel_slot(list(rack = rf, box = bf, slot = k, filled = nrow(r) > 0L))
      if (!nrow(r)) {
        showModal(modalDialog(size = "m", easyClose = FALSE, title = paste0("Put a vial in ", ln2_slot_label(rf, bf, k)), who_ui(), slot_fields(NULL),
          footer = tagList(modalButton("Cancel"), actionButton(ns("sl_put"), "Put in", class = "btn btn-primary"))))
      } else {
        r <- r[1, , drop = FALSE]
        showModal(modalDialog(size = "m", easyClose = FALSE, title = ln2_slot_label(rf, bf, k),
          if (nzchar(r$Original)) div(class = "ln2-orig", tags$b("As written: "), r$Original), who_ui(), { q <- cell_line_qc_line(store, r[["Item ID"]]); if (nzchar(q)) div(class = "ln2-orig", tags$b("Cell line QC: "), q) }, slot_fields(r),
          div(class = "ln2-three", selectizeInput(ns("sl_rack"), "Move to rack", rack_labels(), selected = rf, width = "100%"), selectizeInput(ns("sl_box"), "Box", box_choices(rf), selected = bf, width = "100%"), selectizeInput(ns("sl_slotno"), "Slot", setNames(as.character(1:81), ln2_slot_name(1:81)), selected = k, width = "100%")),
          footer = tagList(modalButton("Cancel"), actionButton(ns("sl_take"), "Take out", class = "btn ln2-out-btn"), actionButton(ns("sl_save"), "Save changes", class = "btn btn-primary"))))
      }
    }
    slots_after_item <- function(r, b, k) { d <- ln2_slots_read(tank); v <- d[["Item ID"]][d$Rack == r & d$Box == b & d$Slot == k]; if (length(v)) v[1] else "" }
    sl_item <- function() { m <- trimws(input$sl_material %||% ""); if (!nzchar(m)) stop("Enter the material name.")
      if (m %in% ln2_cell_lines(store)[["Item ID"]]) return(resolve_item(m))   # picked from the Cell Line sheet: linked by Item ID
      chk <- tryCatch(nl_check(m), error = function(e) list(action = "use", name = m, suggestions = character())); if (identical(chk$action, "use")) m <- chk$name   # name library: spelling variants and aliases are saved under the approved name
      resolve_item_name(m) }
    # live name check under the Material box (name library, soft: suggestions only, the person may keep the typed spelling)
    output$nl_hint <- renderUI({
      m <- trimws(input$sl_material %||% ""); if (!nzchar(m)) return(NULL)
      if (m %in% ln2_cell_lines(store)[["Item ID"]]) return(div(class = "nl-hint nl-ok", "Linked to the cell line record ", tags$b(m)))
      chk <- tryCatch(nl_check(m), error = function(e) NULL); if (is.null(chk)) return(NULL)
      if (identical(chk$action, "use")) return(if (!identical(chk$name, m)) div(class = "nl-hint nl-ok", "Will be saved as ", tags$b(chk$name)) else div(class = "nl-hint nl-ok", "In the name library"))
      div(class = "nl-hint nl-warn", "Not in the name library. ", if (length(chk$suggestions)) tagList("Did you mean ", lapply(chk$suggestions, function(x) tags$a(href = "#", class = "nl-sug", onclick = sprintf("Shiny.setInputValue('%s',%s,{priority:'event'});return false;", ns("nl_pick"), jsonlite::toJSON(x, auto_unbox = TRUE)), x)), "? ") else NULL, "You can keep your spelling; an admin will review it.")
    })
    observeEvent(input$nl_pick, { x <- as.character(input$nl_pick); updateSelectizeInput(session, "sl_material", choices = mat_choices(x), selected = x) })
    # a typed material name links to an inventory item of this tank when it has the same name
    resolve_item_name <- function(m) {
      d <- ln2_items(store, defs(), tank); i <- which(tolower(trimws(d$Item)) == tolower(m)); if (length(i) == 1L) return(resolve_item(d[["Item ID"]][i]))
      resolve_item(m)
    }
    sl_when <- function() if (length(input$sl_date) && !is.na(input$sl_date)) as.character(input$sl_date) else today()
    observeEvent(input$sl_put, tryCatch({
      ss <- sel_slot(); req(!is.null(ss)); it <- sl_item(); person <- trimws(input$sl_person %||% ""); ks <- as.character(ss$slots %||% ss$slot)
      used_now <- { d0 <- ln2_slots_read(tank); d0$Slot[d0$Rack == ss$rack & d0$Box == ss$box] }; clash <- ks[ks %in% used_now]; skipped <- 0L; rep_ids <- character()
      if (length(clash)) {   # v1.8.0 safety: occupied slots are skipped unless Overwrite is ticked (then they are cleared, logged and undoable)
        if (isTRUE(input$sl_over)) rep_ids <- take_core(ss$rack, ss$box, clash, "Replaced by a new vial")$ids else { skipped <- length(clash); ks <- setdiff(ks, clash) }
        if (!length(ks)) stop("Every selected slot already holds a sample. Tick Overwrite existing to replace them.")
      }
      n <- length(ks)
      rows <- NULL
      ln2_slots_edit(function(d) { if (any(d$Tank == tank & d$Rack == ss$rack & d$Box == ss$box & d$Slot %in% ks)) stop("One of those slots was just filled by someone else. Refresh.")
        rows <<- do.call(rbind, lapply(ks, function(k) data.frame(Tank = tank, Rack = ss$rack, Box = ss$box, Slot = k, Material = it$name, Passage = trimws(input$sl_passage %||% ""), Amount = trimws(input$sl_amount %||% ""), Source = trimws(input$sl_source %||% ""), Person = person, Date = sl_when(), `Item ID` = it$id, Note = trimws(input$sl_note %||% ""), Original = "", Updated = format(Sys.time(), "%Y-%m-%d %H:%M"), `Updated By` = actor_id(), `Freeze Medium` = trimws(input$sl_fmed %||% ""), `Cell Number` = trimws(input$sl_cells %||% ""), Batch = trimws(input$sl_batch %||% ""), `Myco Tested` = trimws(input$sl_myco %||% ""), `Legacy Status` = trimws(input$sl_legacy %||% ""), check.names = FALSE, stringsAsFactors = FALSE)))
        rbind(d, ln2_fill_cols(rows)) })
      pos <- if (n == 1L) ln2_slot_label(ss$rack, ss$box, ks) else paste0("Rack ", ss$rack, ", Box ", ss$box, ", Slots ", paste(ln2_slot_name(ks), collapse = ", ")); stock <- NULL
      if (it$linked) stock <- ln2_adjust_stock(store, defs(), it$key, it$id, n, tank = tank, position = ln2_pos_compose(ss$rack, ss$box, ""))
      { raw_m <- trimws(input$sl_material %||% ""); chk <- if (raw_m %in% ln2_cell_lines(store)[["Item ID"]]) NULL else tryCatch(nl_check(raw_m), error = function(e) NULL)
        if (!is.null(chk) && identical(chk$action, "confirm")) tryCatch(nl_record_pending(raw_m, paste(tank, "put in"), chk$suggestions, person), error = function(e) NULL) }
      new_id <- log_entry("in", it, n, trimws(input$sl_note %||% ""), list(`Will Return` = "N", Position = pos, `Book Quantity` = if (is.null(stock)) "" else stock_fmt(stock$old), `Counted Quantity` = if (is.null(stock)) "" else stock_fmt(stock$new)))
      slot_ops(list(id = new_id, ids = new_id, added = rows, removed = NULL)); tryCatch(ln2_undo_save(new_id, tank, rows, NULL), error = function(e) NULL)
      if (it$linked) sync_items(it$id)
      safe_append_audit_log(store, "LN2 put in", "LN2", record_id = if (nzchar(it$id)) it$id else it$name, details = paste0(tank, " ", pos))
      pre_sel(NULL); removeModal(); tick(tick() + 1L); toast(paste0("Logged: ", it$name, " x", n, " in ", pos, if (skipped > 0L) paste0(". Filled ", n, " empty slot(s), skipped ", skipped, " occupied slot(s)") else if (length(rep_ids)) paste0(" (replaced ", length(clash), ")") else ""), c(rep_ids, new_id))
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    take_core <- function(rack, box, ks, note = "") {   # shared by Take out, Clear and Overwrite: removes the slots, adjusts stock, logs one entry per item. Returns ids + removed rows.
      removed <- slots_take(paste(rack, box, ks, sep = "|"))
      grp <- ifelse(nzchar(removed[["Item ID"]]), removed[["Item ID"]], paste0("name:", removed$Material)); ids <- character(); lastname <- ""
      for (g in unique(grp)) {
        r <- removed[grp == g, , drop = FALSE]; n <- nrow(r)
        it <- if (nzchar(r[["Item ID"]][1])) resolve_item(r[["Item ID"]][1]) else list(linked = FALSE, id = "", name = r$Material[1], key = "")
        pos <- if (n == 1L) ln2_slot_label(r$Rack, r$Box, r$Slot) else paste0("Rack ", r$Rack[1], ", Box ", r$Box[1], ", Slots ", paste(ln2_slot_name(r$Slot), collapse = ", ")); stock <- NULL
        if (it$linked) stock <- ln2_adjust_stock(store, defs(), it$key, it$id, -n)
        eid <- log_entry("out", it, -n, note, list(`Will Return` = "N", Position = pos, `Book Quantity` = if (is.null(stock)) "" else stock_fmt(stock$old), `Counted Quantity` = if (is.null(stock)) "" else stock_fmt(stock$new)))
        tryCatch(ln2_undo_save(eid, tank, NULL, r), error = function(e) NULL); ids <- c(ids, eid)
        safe_append_audit_log(store, "LN2 take out", "LN2", record_id = if (nzchar(it$id)) it$id else it$name, details = paste0(tank, " ", pos)); lastname <- it$name
      }
      slot_ops(list(id = tail(ids, 1), ids = ids, added = NULL, removed = removed))
      sync_items(removed[["Item ID"]], verified = TRUE)
      list(ids = ids, removed = removed, lastname = lastname)
    }
    take_toast <- function(res) toast(if (length(res$ids) == 1L && nrow(res$removed) == 1L) paste0("Logged: ", res$lastname, " taken out of ", ln2_slot_label(res$removed$Rack, res$removed$Box, res$removed$Slot)) else paste0("Logged: ", nrow(res$removed), " vials taken out"), res$ids)
    do_take <- function() tryCatch({   # v1.5.0: shared by the zero-confirm "Take out" button and the legacy confirm dialog
      ss <- sel_slot(); req(!is.null(ss)); ks <- as.character(ss$slots %||% ss$slot); res <- take_core(ss$rack, ss$box, ks, trimws(input$sl_note %||% ""))
      pre_sel(NULL); removeModal(); tick(tick() + 1L); take_toast(res)
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
    observeEvent(input$sl_take, do_take())
    observeEvent(input$sl_rack, { r <- input$sl_rack %||% ""; if (nzchar(r)) updateSelectizeInput(session, "sl_box", choices = box_choices(r), selected = if ((input$sl_box %||% "") %in% box_choices(r)) input$sl_box else box_choices(r)[1]) }, ignoreInit = TRUE)
    observeEvent(input$sl_save, tryCatch({
      ss <- sel_slot(); req(!is.null(ss)); m <- trimws(input$sl_material %||% ""); if (!nzchar(m)) stop("Enter the material name.")
      pick <- if (m %in% ln2_cell_lines(store)[["Item ID"]]) resolve_item(m) else NULL; if (!is.null(pick)) m <- pick$name
      nr <- as.character(input$sl_rack %||% ss$rack); nb <- as.character(input$sl_box %||% ss$box); ns_ <- as.character(input$sl_slotno %||% ss$slot)
      moved <- !identical(c(nr, nb, ns_), c(ss$rack, ss$box, ss$slot))
      d0 <- NULL; old_item <- NULL; before_row <- NULL; after_row <- NULL
      ln2_slots_edit(function(d) {
        i <- which(d$Tank == tank & d$Rack == ss$rack & d$Box == ss$box & d$Slot == ss$slot); if (length(i) != 1L) stop("The slot changed. Refresh and try again.")
        old_item <<- trimws(d[["Item ID"]][i]); before_row <<- d[i, , drop = FALSE]   # snapshot before any edit (for Undo)
        if (moved && any(d$Tank == tank & d$Rack == nr & d$Box == nb & d$Slot == ns_)) stop(paste0(ln2_slot_label(nr, nb, ns_), " is not empty."))
        if (!is.null(pick)) d[["Item ID"]][i] <- pick$id else if (!identical(m, d$Material[i])) d[["Item ID"]][i] <- tryCatch(resolve_item_name(m)$id, error = function(e) "")
        d[["Legacy Status"]][i] <- trimws(input$sl_legacy %||% "")
        d$Material[i] <- m; d$Passage[i] <- trimws(input$sl_passage %||% ""); d$Amount[i] <- trimws(input$sl_amount %||% ""); d$Source[i] <- trimws(input$sl_source %||% ""); d$Person[i] <- trimws(input$sl_person %||% ""); d$Date[i] <- sl_when(); d$Note[i] <- trimws(input$sl_note %||% ""); d[["Freeze Medium"]][i] <- trimws(input$sl_fmed %||% ""); d[["Cell Number"]][i] <- trimws(input$sl_cells %||% ""); d$Batch[i] <- trimws(input$sl_batch %||% ""); d[["Myco Tested"]][i] <- trimws(input$sl_myco %||% "")
        d$Rack[i] <- nr; d$Box[i] <- nb; d$Slot[i] <- ns_; d$Updated[i] <- format(Sys.time(), "%Y-%m-%d %H:%M"); d[["Updated By"]][i] <- actor_id()
        after_row <<- d[i, , drop = FALSE]; d })
      if (moved) tryCatch({   # log the move in Recent activity and keep one-click Undo
        it <- (if (nzchar(old_item)) resolve_item(old_item) else NULL) %||% list(id = "", name = m, linked = FALSE, key = "")
        new_id <- log_entry("move", it, NA_real_, trimws(input$sl_note %||% ""), list(Position = paste0(ln2_slot_label(ss$rack, ss$box, ss$slot), " -> ", ln2_slot_label(nr, nb, ns_))))
        ln2_undo_save(new_id, tank, added = after_row, removed = before_row)
      }, error = function(e) showNotification(paste("Moved, but could not log it:", conditionMessage(e)), type = "warning"))
      sync_items(c(old_item, if (!is.null(pick)) pick$id else trimws(slots_after_item(nr, nb, ns_))))
      safe_append_audit_log(store, "LN2 slot edit", "LN2", record_id = m, details = paste0(tank, " ", ln2_slot_label(ss$rack, ss$box, ss$slot), if (moved) paste0(" -> ", ln2_slot_label(nr, nb, ns_)) else ""))
      removeModal(); tick(tick() + 1L); showNotification(if (moved) paste0("Moved to ", ln2_slot_label(nr, nb, ns_)) else "Saved.", type = "message", duration = 4)
      if (moved) { rack_f(nr); box_f(nb) }
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))

    # ---- void / undo ---------------------------------------------------------------------------------------------
    void_entry <- function(usage_id, slots = FALSE) {   # slots = TRUE (v1.6.14 Undo): also put the recorded slots back; refuses on conflict before anything is written
      led <- stock_ledger_normalize(get_sheet(store, "Usage")); r <- led[led[["Usage ID"]] == usage_id, , drop = FALSE]; if (!nrow(r)) stop("Entry not found.")
      mine <- identical(tolower(trimws(r[["User"]][1])), tolower(me())) && identical(r[["Usage Date"]][1], today())
      if (!(can_manage() || mine)) stop("Only the person who made the entry (same day) or an inventory manager can void it.")
      if (usage_id %in% trimws(led[["Source Qty"]][led[["Entry Type"]] == ln2_types[["void"]]])) stop("This entry is already voided.")
      if (nzchar(trimws(r[["Return ID"]][1]))) stop("This take-out was already put back. Void the put-in first.")
      touched <- if (slots) ln2_undo_slots(usage_id) else NULL
      if (slots && is.null(touched) && ln2_undo_can_fallback(r[1, , drop = FALSE], tank)) touched <- ln2_undo_fallback_slots(r[1, , drop = FALSE], tank)   # legacy entry: rebuild the slot from the ledger row
      q <- stock_num(r[["Quantity"]][1]); bk <- stock_num(r[["Book Quantity"]][1]); ct <- stock_num(r[["Counted Quantity"]][1])
      if (!is.na(bk) && !is.na(ct)) q <- ct - bk
      if (is.na(q)) q <- 0
      if (nzchar(r[["Item ID"]][1]) && nzchar(r[["Category"]][1]) && q != 0) { key <- names(definitions)[match(r[["Category"]][1], vapply(definitions, `[[`, character(1), "sheet"))]
        if (!is.na(key)) ln2_adjust_stock(store, defs(), key, r[["Item ID"]][1], -q) }
      stock_ledger_append(store, list(list(`Item ID` = r[["Item ID"]][1], `Item Name` = r[["Item Name"]][1], User = me(), Quantity = if (q == 0) "" else stock_fmt(-q), Purpose = paste("Voided", usage_id),
        `Entry Type` = ln2_types[["void"]], Category = r[["Category"]][1], `Source ID` = tank, `Source Qty` = usage_id, `Entry Time` = format(Sys.time(), "%H:%M"))))
      safe_append_audit_log(store, if (slots) "LN2 undo" else "LN2 void", "LN2", record_id = usage_id, details = paste(tank, r[["Item Name"]][1], if (length(touched)) "(slots restored)" else ""))
      if (length(touched)) sync_items(touched[nzchar(touched)]); tick(tick() + 1L)
    }
    do_undo_last <- function() {   # v1.8.0: one Undo for the toast link and the toolbar button; walks back through the last 3 changes of this session
      st <- undo_stack(); if (!length(st)) return(invisible(NULL))
      tryCatch({ for (vid in rev(st[[1]])) void_entry(vid, slots = TRUE)
        undo_stack(st[-1]); last_entry(NULL); removeNotification(ns("toast")); sel_slot(NULL); pre_sel(NULL); tick(tick() + 1L)
        showNotification(paste0("Undone.", if (length(st) > 1L) paste0(" ", length(st) - 1L, " more step(s) can still be undone.") else ""), type = "message", duration = 3) }, error = function(e) showNotification(conditionMessage(e), type = "error"))
    }
    observeEvent(input$undo_last, do_undo_last())
    observeEvent(input$tb_undo, do_undo_last(), ignoreInit = TRUE)
    observeEvent(input$sel_esc, copy_src(NULL), ignoreInit = TRUE)
    observeEvent(input$tb_print, do_label(), ignoreInit = TRUE)
    # ---- Copy (v1.8.0): pick a source vial, then click / drag the targets. Occupied targets are skipped unless Overwrite is ticked. ----------
    start_copy <- function(si) {
      if (length(si$fk) != 1L) return(showNotification("Select one filled slot as the source first, then press Copy.", type = "warning"))
      copy_src(list(rack = si$rf, box = si$bf, slot = si$fk[1])); sel_slot(NULL); session$sendCustomMessage("ln2_clear_sel", list(root = ns("")))
      showNotification("Copy mode: click or drag over the target slots. Esc cancels.", type = "message", duration = 4)
    }
    observeEvent(input$tb_copy, { if (!is.null(copy_src())) copy_src(NULL) else start_copy(sel_info()) }, ignoreInit = TRUE)
    observeEvent(input$act_copy_start, start_copy(sel_info()), ignoreInit = TRUE)
    observeEvent(input$act_copy_cancel, copy_src(NULL), ignoreInit = TRUE)
    do_copy <- function(src_k_rack, src_k_box, src_k, rack, box, ks, over) {
      d <- ln2_slots_read(tank); src <- d[d$Rack == src_k_rack & d$Box == src_k_box & d$Slot == src_k, , drop = FALSE]
      if (nrow(src) != 1L) stop("The source vial is no longer there. Pick the source again.")
      src[["Material"]] <- trimws(src$Material); if (!nzchar(src$Material)) stop("The source has no name - fix it first.")
      ks <- setdiff(ks, if (identical(c(src_k_rack, src_k_box), c(rack, box))) src_k else character())
      used <- d$Slot[d$Rack == rack & d$Box == box]; clash <- ks[ks %in% used]; empt <- ks[!ks %in% used]
      tgt <- if (over) ks else empt; skipped <- if (over) 0L else length(clash)
      if (!length(tgt)) stop("Every selected slot already holds a sample - nothing was changed. Tick Overwrite existing to replace them.")
      ids <- character(); if (over && length(clash)) ids <- take_core(rack, box, clash, "Replaced by copy")$ids
      stamp <- format(Sys.time(), "%Y-%m-%d %H:%M")
      rows <- do.call(rbind, lapply(tgt, function(k) { r <- src; r$Rack <- rack; r$Box <- box; r$Slot <- k; r$Original <- ""; r$Updated <- stamp; r[["Updated By"]] <- actor_id(); r }))
      ln2_slots_edit(function(dd) { if (any(dd$Tank == tank & dd$Rack == rack & dd$Box == box & dd$Slot %in% tgt)) stop("One of those slots was just filled by someone else. Refresh."); rbind(dd, ln2_fill_cols(rows)) })
      it <- if (nzchar(src[["Item ID"]])) resolve_item(src[["Item ID"]]) else list(linked = FALSE, id = "", name = src$Material, key = ""); n <- length(tgt)
      pos <- if (n == 1L) ln2_slot_label(rack, box, tgt) else paste0("Rack ", rack, ", Box ", box, ", Slots ", paste(ln2_slot_name(tgt[order(as.integer(tgt))]), collapse = ", ")); stock <- NULL
      if (it$linked) stock <- ln2_adjust_stock(store, defs(), it$key, it$id, n, tank = tank, position = ln2_pos_compose(rack, box, ""))
      new_id <- log_entry("in", it, n, paste("Copied from", ln2_slot_label(src_k_rack, src_k_box, src_k)), list(`Will Return` = "N", Position = pos, `Book Quantity` = if (is.null(stock)) "" else stock_fmt(stock$old), `Counted Quantity` = if (is.null(stock)) "" else stock_fmt(stock$new)))
      tryCatch(ln2_undo_save(new_id, tank, rows, NULL), error = function(e) NULL)
      safe_append_audit_log(store, "LN2 copy", "LN2", record_id = if (nzchar(it$id)) it$id else it$name, details = paste0(tank, " ", pos))
      if (it$linked) sync_items(it$id)
      list(ids = c(ids, new_id), n = n, skipped = skipped, name = it$name)
    }
    run_copy <- function(si, ks) tryCatch({
      cs <- copy_src(); req(!is.null(cs)); res <- do_copy(cs$rack, cs$box, cs$slot, si$rf, si$bf, ks, isTRUE(input$cp_over))
      copy_src(NULL); pre_sel(NULL); sel_slot(NULL); tick(tick() + 1L)
      toast(paste0("Copied ", res$name, " into ", res$n, " slot(s)", if (res$skipped > 0L) paste0(", skipped ", res$skipped, " occupied slot(s)") else ""), res$ids)
    }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 8))
    observeEvent(input$act_copy_do, { si <- sel_info(); run_copy(si, si$ks) }, ignoreInit = TRUE)
    observeEvent(input$act_copy_sel, { si <- sel_info(); req(length(si$fk) == 1L, length(si$ek) > 0L); copy_src(list(rack = si$rf, box = si$bf, slot = si$fk[1])); run_copy(si, si$ek) }, ignoreInit = TRUE)
    # ---- Clear: one vial goes straight away (Undo is in the toolbar); two or more ask first ----------------------------------------------------
    pending_clear <- reactiveVal(NULL)
    observeEvent(input$act_clear, {
      si <- sel_info(); req(length(si$fk) > 0L); sl <- slots(); s0 <- sl[sl$Rack == si$rf & sl$Box == si$bf & sl$Slot %in% si$fk, , drop = FALSE]
      if (nrow(s0) == 1L) return(tryCatch({ res <- take_core(si$rf, si$bf, si$fk, ""); pre_sel(NULL); sel_slot(NULL); tick(tick() + 1L); take_toast(res) }, error = function(e) showNotification(conditionMessage(e), type = "error")))
      nm <- unique(s0$Material); shown <- paste(head(nm, 3), collapse = ", ")
      pending_clear(list(rack = si$rf, box = si$bf, ks = si$fk))
      showModal(modalDialog(size = "s", easyClose = TRUE, title = "Clear these slots?",
        div(class = "ln2-note", paste0("About to clear ", nrow(s0), " vials from Rack ", si$rf, " / Box ", si$bf, " (incl. ", shown, if (length(nm) > 3L) paste0(" and ", length(nm) - 3L, " more"), ").")),
        div(class = "ln2-hint", "They are logged as taken out and can be restored with Undo."),
        footer = tagList(modalButton("Keep them"), actionButton(ns("clear_ok"), paste0("Clear ", nrow(s0), " vials"), class = "btn ln2-out-btn"))))
    }, ignoreInit = TRUE)
    observeEvent(input$clear_ok, tryCatch({ pc <- pending_clear(); req(!is.null(pc)); res <- take_core(pc$rack, pc$box, pc$ks, ""); pending_clear(NULL); removeModal(); pre_sel(NULL); sel_slot(NULL); tick(tick() + 1L); take_toast(res) }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$log_dbl, {
      led <- ledger(); v <- led_view(); i <- as.integer(input$log_dbl$i); if (length(i) != 1L || is.na(i) || i < 1L || i > nrow(v)) return()
      r <- v[i, , drop = FALSE]; st <- ln2_status(led)[match(r[["Usage ID"]], led[["Usage ID"]])]
      voidable <- r[["Entry Type"]] %in% c(ln2_types[["out"]], ln2_types[["in"]], ln2_types[["move"]]) && nzchar(trimws(r[["Item ID"]])) && !(st %in% c("Voided", "Returned"))
      title_txt <- paste0(sub("^Tank ", "", r[["Entry Type"]]), ": ", r[["Item Name"]], " (", r[["Usage Date"]], " ", r[["Entry Time"]], ")")
      if (can_manage()) {   # v1.4.14: managers may correct note, person and date of a history entry
        void_id(r[["Usage ID"]]); edit_id(r[["Usage ID"]])
        dir <- tryCatch(inventory_user_directory(get_sheet(store, "User_Access")), error = function(e) NULL)
        who_choices <- if (!is.null(dir) && nrow(dir)) setNames(dir$id, paste0(dir$name, " (", dir$id, ")")) else character()
        cur_u <- trimws(r[["User"]]); if (nzchar(cur_u) && !cur_u %in% who_choices) who_choices <- c(who_choices, setNames(cur_u, cur_u))
        d0 <- suppressWarnings(as.Date(r[["Usage Date"]])); if (is.na(d0)) d0 <- Sys.Date()
        showModal(modalDialog(size = "m", easyClose = TRUE, title = "History entry", div(class = "ln2-hint", title_txt),
          div(class = "ln2-two", selectInput(ns("h_user"), "Person", who_choices, selected = cur_u, width = "100%"), dateInput(ns("h_date"), "Date", value = d0, width = "100%")),
          textAreaInput(ns("h_note"), "Note", value = r[["Purpose"]], rows = 2, width = "100%"),
          div(class = "ln2-note", "Item and quantity cannot be edited here; void the entry and log it again if they were wrong. Edits are recorded in the Audit log."),
          footer = tagList(modalButton("Close"), if (is_super()) actionButton(ns("h_delete"), "Delete entry", class = "btn btn-danger-soft"), if (voidable) actionButton(ns("do_void"), "Void entry", class = "btn btn-danger-soft"), actionButton(ns("h_save"), "Save changes", class = "btn btn-primary"))))
        return()
      }
      if (!voidable) return()
      void_id(r[["Usage ID"]])
      showModal(modalDialog(size = "s", easyClose = TRUE, title = "Void this entry?",
        div(title_txt),
        div(class = "ln2-note", "The stock is put right and the entry stays in the log as voided. The Box map is not changed - fix the slot there if needed."),
        footer = tagList(modalButton("Keep"), actionButton(ns("do_void"), "Void entry", class = "btn btn-danger"))))
    })
    observeEvent(input$log_undo, {
      v <- led_view(); i <- as.integer(input$log_undo$i); if (length(i) != 1L || is.na(i) || i < 1L || i > nrow(v)) return()
      r <- v[i, , drop = FALSE]; void_id(r[["Usage ID"]])
      has_u <- ln2_undo_has(r[["Usage ID"]]) || ln2_undo_can_fallback(r[1, , drop = FALSE], tank)
      showModal(modalDialog(size = "s", easyClose = TRUE, title = "Undo this entry?",
        div(paste0(sub("^Tank ", "", r[["Entry Type"]]), ": ", r[["Item Name"]], " (", r[["Usage Date"]], " ", r[["Entry Time"]], ")")),
        div(class = "ln2-note", if (has_u) "The vial slot(s) and the stock are put back. If someone changed those slots since, nothing is changed. The entry stays in the log, marked Undone." else "The stock is put right and the entry stays in the log as Undone. No slot was recorded for this older entry, so the Box map is not changed - fix the slot there if needed."),
        footer = tagList(modalButton("Keep"), actionButton(ns("do_undo"), "Undo entry", class = "btn btn-danger"))))
    })
    observeEvent(input$do_undo, { tryCatch({ void_entry(void_id(), slots = TRUE); removeModal(); showNotification("Undone. A new entry was added to the log.", type = "message", duration = 4) }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 8)) })
    observeEvent(input$h_save, {
      tryCatch({
        if (!can_manage()) stop("Only an inventory manager can edit history.")
        id <- edit_id(); req(!is.null(id))
        led <- stock_ledger_normalize(get_sheet(store, "Usage")); k <- match(id, led[["Usage ID"]]); if (is.na(k)) stop("Entry not found.")
        before <- paste(led[["User"]][k], led[["Usage Date"]][k], led[["Purpose"]][k], sep = " | ")
        led[["User"]][k] <- trimws(input$h_user %||% led[["User"]][k]); led[["Usage Date"]][k] <- format(as.Date(input$h_date), "%Y-%m-%d"); led[["Purpose"]][k] <- trimws(input$h_note %||% "")
        set_sheet(store, "Usage", led)
        safe_append_audit_log(store, "LN2 history edit", "LN2", record_id = id, details = paste0(tank, " | before: ", before, " | after: ", led[["User"]][k], " | ", led[["Usage Date"]][k], " | ", led[["Purpose"]][k]))
        tick(tick() + 1L); removeModal(); showNotification("History entry updated.", type = "message", duration = 4)
      }, error = function(e) showNotification(conditionMessage(e), type = "error"))
    })
    observeEvent(input$h_delete, {
      if (!is_super()) return()
      led <- stock_ledger_normalize(get_sheet(store, "Usage")); id <- edit_id(); k <- match(id, led[["Usage ID"]]); if (is.na(k)) return()
      pair <- sum(trimws(led[["Source Qty"]]) == id & led[["Entry Type"]] == ln2_types[["void"]])
      showModal(modalDialog(size = "s", easyClose = TRUE, title = "Delete this log entry?",
        div(paste0(led[["Entry Type"]][k], ": ", led[["Item Name"]][k], " (", led[["Usage Date"]][k], " ", led[["Entry Time"]][k], ")")),
        div(class = "ln2-note", "The entry is removed from the log for good", if (pair) " together with its void entry", ". Stock and the Box map are not changed. To correct a mistake, use Void entry instead. The deletion is recorded in the Audit log."),
        footer = tagList(modalButton("Keep"), actionButton(ns("do_delete"), "Delete entry", class = "btn btn-danger"))))
    })
    observeEvent(input$do_delete, {
      tryCatch({
        if (!is_super()) stop("Only a Super Admin can delete log entries.")
        led <- stock_ledger_normalize(get_sheet(store, "Usage")); id <- edit_id(); k <- match(id, led[["Usage ID"]]); if (is.na(k)) stop("Entry not found.")
        drop <- (led[["Usage ID"]] == id) | (trimws(led[["Source Qty"]]) == id & led[["Entry Type"]] == ln2_types[["void"]])
        what <- paste(led[["Entry Type"]][k], led[["Item Name"]][k], led[["Usage Date"]][k])
        set_sheet(store, "Usage", led[!drop, , drop = FALSE])
        safe_append_audit_log(store, "LN2 history delete", "LN2", record_id = id, details = paste0(tank, " | ", what, " | rows removed: ", sum(drop)))
        tick(tick() + 1L); removeModal(); showNotification("Log entry deleted.", type = "message", duration = 4)
      }, error = function(e) showNotification(conditionMessage(e), type = "error"))
    })
    observeEvent(input$do_void, { tryCatch({ void_entry(void_id()); removeModal(); showNotification("Entry voided.", type = "message", duration = 4) }, error = function(e) showNotification(conditionMessage(e), type = "error")) })
    observeEvent(input$sop, showModal(modalDialog(size = "l", easyClose = TRUE, title = paste(label, "- quick guide"), ln2_guide_card_ui(), ln2_procedure_ui(label), footer = modalButton("Close"))))

    # ---- tank care -------------------------------------------------------------------------------------------------
    output$c_admin <- renderUI(if (can_manage()) tagList(actionButton(ns("c_maint"), "Add maintenance", class = "btn-primary-soft"), actionButton(ns("c_setup"), "Tank setup", class = "btn-light")))
    dir.create(ln2_photo_dir(), recursive = TRUE, showWarnings = FALSE); ln2_photo_read(); shiny::addResourcePath("tankphotos", ln2_photo_dir())
    photos_tick <- reactiveVal(0L)
    output$care_id <- renderUI({
      cfg(); tick(); id <- cfg()$ident %||% list(); photos_tick(); ph <- ln2_photo_read(); ph <- ph[ph$Tank == tank, , drop = FALSE]
      cell <- function(f) { v <- trimws(as.character(id[[f$k]] %||% "")); div(class = "ln2-id-cell", div(class = "ln2-id-k", f$l), div(class = paste("ln2-id-v", if (!nzchar(v)) "is-empty"), title = v, if (nzchar(v)) v else "-")) }
      ct <- id$contacts %||% list(); ct <- Filter(function(z) nzchar(trimws(z$name %||% "")), ct)
      div(class = "ln2-idcard",
        div(class = "ln2-idcard-head", div(class = "ln2-sub", "Tank identity"), span(class = "ln2-hint", "as registered at City of Hope"),
          div(class = "ln2-idcard-btns", downloadButton(ns("af_dl"), "Alarm form", class = "btn-secondary-soft", title = "Download the COH Alarmed Equipment Data sheet for this tank, ready to print"),
            if (can_manage()) tagList(actionButton(ns("ph_add"), "Add photo", class = "btn-light"), actionButton(ns("id_edit"), "Edit", class = "btn-primary-soft")))),
        div(class = "ln2-idcard-body",
          div(class = "ln2-idcard-left",
            div(class = "ln2-id-grid", lapply(ln2_ident_fields, cell)),
            if (length(ct)) div(class = "ln2-contacts", div(class = "ln2-id-k", "Call in an emergency (in this order)"),
              lapply(seq_along(ct), function(i) div(class = "ln2-contact", span(class = "ln2-contact-n", i), span(class = "ln2-contact-name", ct[[i]]$name), span(ct[[i]]$phone %||% ""), span(class = "ln2-contact-mail", ct[[i]]$email %||% ""))))),
          div(class = "ln2-idcard-right", if (nrow(ph)) tagList(
            tags$a(href = paste0("tankphotos/", tank, "/", ph$File[1]), target = "_blank", tags$img(class = "ln2-photo-main", src = paste0("tankphotos/", tank, "/", ph$File[1]), alt = ph$Caption[1])),
            div(class = "ln2-photo-cap", ph$Caption[1]),
            if (nrow(ph) > 1L) div(class = "ln2-photo-strip", lapply(2:nrow(ph), function(i) tags$a(href = paste0("tankphotos/", tank, "/", ph$File[i]), target = "_blank", title = ph$Caption[i], tags$img(src = paste0("tankphotos/", tank, "/", ph$File[i]), alt = ph$Caption[i])))))
          else div(class = "ln2-photo-empty", "No photo yet. Admins: Add photo."))))
    })
    output$af_dl <- downloadHandler(filename = function() af_file_name(af_from_tank(tank)), content = function(file) af_fill(af_from_tank(tank), file))
    observeEvent(input$id_edit, {
      if (!can_manage()) return(); id <- cfg()$ident %||% list(); ct <- id$contacts %||% list()
      ct <- c(ct, rep(list(list(name = "", phone = "", email = "")), max(0L, 3L - length(ct))))[1:3]
      showModal(modalDialog(size = "l", easyClose = FALSE, title = paste("Tank identity -", label),
        div(class = "ln2-hint", "As registered at City of Hope (asset tag, Alarmed Equipment Data form)."),
        div(class = "ln2-id-form", lapply(ln2_ident_fields, function(f) textInput(ns(paste0("id_", f$k)), f$l, as.character(id[[f$k]] %||% ""), width = "100%"))),
        div(class = "ln2-sub", "Emergency contacts (in order)"),
        lapply(1:3, function(i) div(class = "ln2-ct-row", textInput(ns(paste0("ct_name", i)), NULL, ct[[i]]$name %||% "", placeholder = "Name", width = "100%"),
          textInput(ns(paste0("ct_phone", i)), NULL, ct[[i]]$phone %||% "", placeholder = "Cell phone", width = "100%"), textInput(ns(paste0("ct_mail", i)), NULL, ct[[i]]$email %||% "", placeholder = "Email", width = "100%"))),
        footer = tagList(modalButton("Cancel"), actionButton(ns("id_ok"), "Save", class = "btn btn-primary"))))
    })
    observeEvent(input$id_ok, tryCatch({
      if (!can_manage()) stop("Only admins can change the tank identity.")
      v <- lapply(setNames(nm = vapply(ln2_ident_fields, `[[`, "", "k")), function(f) trimws(input[[paste0("id_", f)]] %||% ""))
      v$contacts <- lapply(1:3, function(i) list(name = trimws(input[[paste0("ct_name", i)]] %||% ""), phone = trimws(input[[paste0("ct_phone", i)]] %||% ""), email = trimws(input[[paste0("ct_mail", i)]] %||% "")))
      cf <- cfg(); cf$ident <- v; ln2_cfg_save(tank, cf)
      safe_append_audit_log(store, "LN2 tank identity", "LN2", record_id = tank, details = paste(v$coh_name, v$coh_asset, v$building, v$room, sep = " | ")); care_done("Tank identity saved.")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$ph_add, {
      if (!can_manage()) return()
      showModal(modalDialog(size = "s", easyClose = FALSE, title = "Add tank photo",
        fileInput(ns("ph_file"), NULL, accept = c("image/jpeg", "image/png"), buttonLabel = "Choose photo", placeholder = "JPG or PNG", width = "100%"),
        textInput(ns("ph_cap"), NULL, placeholder = "Caption (e.g. whole tank, label)", width = "100%"),
        footer = tagList(modalButton("Cancel"), actionButton(ns("ph_ok"), "Save", class = "btn btn-primary"))))
    })
    observeEvent(input$ph_ok, tryCatch({
      if (!can_manage()) stop("Only admins can add photos.")
      f <- input$ph_file; if (is.null(f)) stop("Choose a photo first.")
      ext <- tolower(tools::file_ext(f$name)); if (!ext %in% c("jpg", "jpeg", "png")) stop("Use a JPG or PNG photo.")
      dd <- file.path(ln2_photo_dir(), tank); dir.create(dd, recursive = TRUE, showWarnings = FALSE)
      fn <- paste0(format(Sys.time(), "%Y%m%d-%H%M%S"), ".", ext); file.copy(f$datapath, file.path(dd, fn))
      d <- ln2_photo_read(); d <- rbind(d, data.frame(Tank = tank, File = fn, Caption = trimws(input$ph_cap %||% ""), Date = today(), By = me(), stringsAsFactors = FALSE)); ln2_photo_write(d)
      safe_append_audit_log(store, "LN2 tank photo", "LN2", record_id = tank, details = fn); photos_tick(photos_tick() + 1L); removeModal(); showNotification("Photo added.", type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    output$care_tiles <- renderUI({
      d <- ln2_care_read(); d <- d[d$Tank == tank, , drop = FALSE]; cf <- cfg(); last <- ln2_last_check(d, tank)
      nxt <- if (!is.na(last) && cf$check_days > 0L) last + cf$check_days else as.Date(NA); late <- !is.na(nxt) && Sys.Date() > nxt
      svc <- d[d$Kind == "Maintenance" & !d$Type %in% c("Level check", "Refill"), , drop = FALSE]; svd <- suppressWarnings(max(as.Date(svc$Date), na.rm = TRUE)); if (!is.finite(svd)) svd <- as.Date(NA)
      nd <- suppressWarnings(as.Date(d[["Next Due"]][d$Kind == "Maintenance" & nzchar(d[["Next Due"]])])); nd <- nd[!is.na(nd)]; nd <- if (length(nd)) min(nd[nd >= Sys.Date() - 365]) else as.Date(NA)
      tile <- function(k, v, sub = "", cls = "") div(class = paste("ln2-tile", cls), div(class = "ln2-tile-k", k), div(class = "ln2-tile-v", v), if (nzchar(sub)) div(class = "ln2-tile-s", sub))
      div(class = "ln2-tiles",
        tile("Level check", if (is.na(last)) "Not logged" else format(last), if (!is.na(nxt)) paste0(if (late) "Overdue since " else "Next by ", format(nxt)) else "", if (late) "is-bad" else ""),
        tile("Open alerts", nrow(open_alerts()), if (nrow(open_alerts())) "see below" else "all clear", if (nrow(open_alerts())) "is-warn" else "is-ok"),
        tile("Last service", if (is.na(svd)) "-" else format(svd), if (nrow(svc)) svc$Type[which.max(as.Date(svc$Date))] else ""),
        tile("Next scheduled", if (is.na(nd)) "-" else format(nd), "", if (!is.na(nd) && nd < Sys.Date()) "is-bad" else ""))
    })
    output$alerts_tbl <- renderDT({
      d <- care(); d <- d[d$Kind == "Alert", , drop = FALSE]
      if (!nrow(d)) return(datatable(data.frame(Message = "No alerts. Use Report a problem if something looks wrong."), rownames = FALSE, selection = "none", options = list(dom = "t")))
      d <- d[order(d$Status != "Open", paste(d$Date, d$ID), decreasing = c(FALSE, TRUE), method = "radix"), , drop = FALSE]
      show <- data.frame(Date = d$Date, Severity = c(Info = "Heads-up", Warning = "Needs attention", Critical = "Urgent")[d$Severity], Title = d$Title, Note = d$Note, By = ln2_user_name(store, d$By), Status = d$Status,
        Resolution = ifelse(nzchar(d[["Resolved Date"]]), paste0(d[["Resolved Date"]], " ", ln2_user_name(store, d[["Resolved By"]]), ": ", d$Resolution), ""), ID = d$ID, check.names = FALSE, stringsAsFactors = FALSE)
      opts <- compact_dt_options(pageLength = 10, scrollX = TRUE, columns = names(show)); opts$scrollY <- "260px"; opts$scrollCollapse <- TRUE
      opts$columnDefs <- c(opts$columnDefs, list(list(visible = FALSE, targets = ncol(show) - 1L)))
      dt <- datatable(show, rownames = FALSE, selection = "none", escape = TRUE, options = opts, class = "stripe hover",
        callback = JS(sprintf("table.on('dblclick','tbody tr',function(){var r=table.row(this).data();if(r)Shiny.setInputValue('%s',r[r.length-1],{priority:'event'});});", ns("alert_dbl"))))
      formatStyle(dt, "Status", color = styleEqual(c("Open", "Resolved"), c("#b3261e", "#0f7b4a")), fontWeight = "600")
    }, server = FALSE)
    output$maint_tbl <- renderDT({
      d <- care(); d <- d[d$Kind == "Maintenance", , drop = FALSE]
      if (!nrow(d)) return(datatable(data.frame(Message = "No maintenance or level checks logged yet."), rownames = FALSE, selection = "none", options = list(dom = "t")))
      d <- d[order(paste(d$Date, d$ID), decreasing = TRUE), , drop = FALSE]
      show <- data.frame(Date = d$Date, Type = d$Type, Detail = d$Title, By = ln2_user_name(store, d$By), Note = d$Note, `Next due` = d[["Next Due"]], check.names = FALSE, stringsAsFactors = FALSE)
      opts <- compact_dt_options(pageLength = 10, scrollX = TRUE, columns = names(show)); opts$scrollY <- "260px"; opts$scrollCollapse <- TRUE
      datatable(show, rownames = FALSE, selection = "none", escape = TRUE, options = opts, class = "stripe hover")
    }, server = FALSE)
    care_done <- function(msg) { removeModal(); tick(tick() + 1L); showNotification(msg, type = "message", duration = 4) }
    observeEvent(input$c_level, showModal(modalDialog(size = "s", easyClose = FALSE, title = paste("Level check -", label),
      radioButtons(ns("l_type"), NULL, c("Level check" = "Level check", "Tank was refilled" = "Refill"), inline = TRUE),
      textInput(ns("l_level"), "LN2 level", placeholder = "e.g. 70% or 12 in", width = "100%"),
      textAreaInput(ns("l_note"), "Note (optional)", rows = 2, width = "100%"),
      footer = tagList(modalButton("Cancel"), actionButton(ns("l_ok"), "Save", class = "btn btn-primary")))))
    observeEvent(input$l_ok, tryCatch({
      lv <- trimws(input$l_level %||% ""); if (!nzchar(lv) && input$l_type == "Level check") stop("Enter the level you read.")
      ln2_care_add(list(Tank = tank, Kind = "Maintenance", Type = input$l_type, Title = lv, Note = trimws(input$l_note %||% ""), Date = today(), By = me(), Status = "Done"))
      safe_append_audit_log(store, paste("LN2", tolower(input$l_type)), "LN2", record_id = tank, details = lv); care_done("Saved.")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$c_report, showModal(modalDialog(size = "m", easyClose = FALSE, title = paste("Report a problem -", label),
      radioButtons(ns("a_sev"), "How urgent?", c("Heads-up" = "Info", "Needs attention" = "Warning", "Urgent" = "Critical"), selected = "Warning", inline = TRUE),
      textInput(ns("a_title"), "What is wrong?", placeholder = "e.g. Level looks low, damaged rack, alarm beeping", width = "100%"),
      textAreaInput(ns("a_note"), "Details (optional)", rows = 2, width = "100%"),
      footer = tagList(modalButton("Cancel"), actionButton(ns("a_ok"), "Send to admins", class = "btn btn-primary")))))
    observeEvent(input$a_ok, tryCatch({
      t <- trimws(input$a_title %||% ""); if (!nzchar(t)) stop("Say briefly what is wrong.")
      ln2_care_add(list(Tank = tank, Kind = "Alert", Type = "Alert", Severity = input$a_sev, Title = t, Note = trimws(input$a_note %||% ""), Date = today(), By = me(), Status = "Open"))
      safe_append_audit_log(store, "LN2 alert", "LN2", record_id = tank, details = t); care_done("Thanks - the admins can see it now.")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    resolve_open <- function(id) {
      if (!can_manage()) return(showNotification("Only admins can resolve alerts.", type = "warning"))
      d <- ln2_care_read(); r <- d[d$ID == id & d$Status == "Open", , drop = FALSE]; if (!nrow(r)) return(); resolve_id(id)
      showModal(modalDialog(size = "s", easyClose = TRUE, title = "Resolve alert", div(class = "ln2-sum", tags$b(r$Title[1]), div(class = "ln2-hint", paste(ln2_user_name(store, r$By[1]), r$Date[1]))),
        textAreaInput(ns("r_note"), "What was done?", rows = 2, width = "100%", placeholder = "e.g. Refilled, alarm reset, rack replaced"),
        footer = tagList(modalButton("Cancel"), actionButton(ns("r_ok"), "Mark resolved", class = "btn btn-primary"))))
    }
    observeEvent(input$resolve_btn, resolve_open(as.character(input$resolve_btn)))
    observeEvent(input$alert_dbl, resolve_open(as.character(input$alert_dbl)))
    observeEvent(input$r_ok, tryCatch({
      ln2_care_update(resolve_id(), list(Status = "Resolved", `Resolved By` = me(), `Resolved Date` = today(), Resolution = trimws(input$r_note %||% "")))
      safe_append_audit_log(store, "LN2 alert resolved", "LN2", record_id = resolve_id(), details = trimws(input$r_note %||% "")); care_done("Alert resolved.")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$c_maint, {
      if (!can_manage()) return(); dir <- tryCatch(inventory_user_directory(get_sheet(store, "User_Access")), error = function(e) NULL); cur <- me()
      showModal(modalDialog(size = "m", easyClose = FALSE, title = paste("Add maintenance -", label),
        div(class = "ln2-two", selectInput(ns("m_type"), "Type", ln2_maint_types, width = "100%"), dateInput(ns("m_date"), "Date", value = Sys.Date(), format = "yyyy-mm-dd", autoclose = TRUE, width = "100%")),
        if (!is.null(dir) && nrow(dir)) selectInput(ns("m_by"), "Done by", setNames(dir$id, paste0(dir$name, " (", dir$id, ")")), selected = if (cur %in% dir$id) cur else NULL, width = "100%"),
        textInput(ns("m_title"), "Summary", placeholder = "e.g. LN2 delivery 160 L, vendor service visit", width = "100%"),
        textAreaInput(ns("m_note"), "Note (optional)", rows = 2, width = "100%"),
        suppressWarnings(dateInput(ns("m_next"), "Next due (optional)", value = NA, format = "yyyy-mm-dd", autoclose = TRUE, width = "220px")),
        footer = tagList(modalButton("Cancel"), actionButton(ns("m_ok"), "Save", class = "btn btn-primary"))))
    })
    observeEvent(input$m_ok, tryCatch({
      if (!can_manage()) stop("Only admins can add maintenance records.")
      dd <- function(z) if (length(z) && !is.na(z)) as.character(z) else ""
      ln2_care_add(list(Tank = tank, Kind = "Maintenance", Type = input$m_type, Title = trimws(input$m_title %||% ""), Note = trimws(input$m_note %||% ""), Date = dd(input$m_date), By = input$m_by %||% me(), Status = "Done", `Next Due` = dd(input$m_next)))
      safe_append_audit_log(store, "LN2 maintenance", "LN2", record_id = tank, details = paste(input$m_type, trimws(input$m_title %||% ""))); care_done("Maintenance saved.")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$c_setup, {
      if (!can_manage()) return(); cf <- cfg()
      showModal(modalDialog(size = "s", easyClose = FALSE, title = paste("Tank setup -", label),
        div(class = "ln2-hint", "These numbers fill the Rack and Box lists."),
        numericInput(ns("s_racks"), "Number of racks", cf$racks, min = 1, max = 60, step = 1), textInput(ns("s_boxes"), "Boxes per rack (one number, or one per rack)", paste(unlist(cf$boxes), collapse = ", "), width = "100%"),
        numericInput(ns("s_days"), "Level check every (days, 0 = off)", cf$check_days, min = 0, max = 365, step = 1),
        footer = tagList(modalButton("Cancel"), actionButton(ns("s_ok"), "Save", class = "btn btn-primary"))))
    })
    observeEvent(input$s_ok, tryCatch({
      if (!can_manage()) stop("Only admins can change the tank setup.")
      n <- function(z, lo, hi, d) { z <- suppressWarnings(as.integer(z)); if (is.na(z)) d else max(lo, min(hi, z)) }
      nr <- n(input$s_racks, 1L, 60L, cfg()$racks)
      bz <- suppressWarnings(as.integer(trimws(strsplit(input$s_boxes %||% "", "[,; ]+")[[1]]))); bz <- bz[!is.na(bz)]
      if (!length(bz) || any(bz < 1L | bz > 40L)) stop("Boxes per rack: enter numbers from 1 to 40.")
      if (length(bz) == 1L) bz <- rep(bz, nr) else if (length(bz) != nr) stop(paste0("Boxes per rack: enter one number, or ", nr, " numbers (one per rack)."))
      ln2_cfg_save(tank, utils::modifyList(cfg(), list(racks = nr, boxes = as.list(bz), check_days = n(input$s_days, 0L, 365L, 7L))))
      safe_append_audit_log(store, "LN2 tank setup", "LN2", record_id = tank); care_done("Tank setup saved.")
    }, error = function(e) showNotification(conditionMessage(e), type = "error")))
  })
}

