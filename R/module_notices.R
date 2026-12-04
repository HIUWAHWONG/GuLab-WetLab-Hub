# Notification center (bell in the top bar).
# Tasks   = things waiting for this person, worked out live (purchase requests to order, protocols to review / approve).
# Updates = what other people did recently, taken from the Audit log; unread until the panel has been opened and closed.
NOTICE_DAYS <- 14L
NOTICE_MAX_UPDATES <- 12L
.notice_cache <- new.env(parent = emptyenv())

notice_user_key <- function(store) {
  p <- tryCatch(store$access_profile(), error = function(e) NULL)
  k <- tolower(gsub("[^A-Za-z0-9_.-]", "_", as.character(p$username %||% "")))
  if (length(k) != 1L || !nzchar(k)) "" else k
}
notice_seen_path <- function(store, key) file.path(store$backup_root, "notices", paste0("seen_", key, ".txt"))
notice_seen_get <- function(store, key) {
  f <- notice_seen_path(store, key)
  if (!nzchar(key)) return(format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  if (!file.exists(f)) { notice_seen_set(store, key); }
  tryCatch(trimws(readLines(f, n = 1L, warn = FALSE)), error = function(e) format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
}
notice_seen_set <- function(store, key) {
  if (!nzchar(key)) return(invisible())
  f <- notice_seen_path(store, key)
  tryCatch({ dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); writeLines(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), f) }, error = function(e) NULL)
  invisible()
}

notice_audit_rows <- function(store) {
  path <- audit_log_path(store)
  if (!file.exists(path)) return(NULL)
  sig <- paste(file.info(path)$mtime, file.info(path)$size)
  if (identical(.notice_cache$sig, sig) && identical(.notice_cache$path, path)) return(.notice_cache$rows)
  rows <- tryCatch(read_audit_log(store, 600), error = function(e) NULL)
  .notice_cache$sig <- sig; .notice_cache$path <- path; .notice_cache$rows <- rows
  rows
}

notice_ago <- function(t) {
  t <- as.POSIXct(t, format = "%Y-%m-%d %H:%M:%S"); if (is.na(t)) return("")
  s <- as.numeric(difftime(Sys.time(), t, units = "secs"))
  if (s < 90) "just now" else if (s < 3600) paste0(round(s / 60), " min ago") else if (s < 86400) paste0(round(s / 3600), " h ago")
  else if (s < 172800) "yesterday" else format(t, "%b %d")
}

notice_tasks <- function(store) {
  out <- list(); add <- function(title, text, page) out[[length(out) + 1L]] <<- list(title = title, text = text, page = page)
  if (has_permission(store, "Manage Requisitions")) {
    n <- tryCatch({ d <- get_sheet(store, "Requisitions"); if (is.null(d) || !"Status" %in% names(d)) 0L else sum(trimws(as.character(d$Status)) == "Requested", na.rm = TRUE) }, error = function(e) 0L)
    if (n > 0L) add(paste0(n, " purchase request", if (n > 1L) "s" else "", " to order"), "Requested in the Hub, waiting to be ordered in ERP", "requisitions")
  }
  if (has_permission(store, "Manage Inventory")) {
    od <- tryCatch(cell_line_overdue(store), error = function(e) list(str = 0L, myco = 0L))
    if (od$str > 0L) add(paste0(od$str, " cell line", if (od$str > 1L) "s" else "", " due for STR"), paste0("Last STR test is more than ", cell_line_str_months, " months old"), "inventory")
    if (od$myco > 0L) add(paste0(od$myco, " cell line", if (od$myco > 1L) "s" else "", " due for mycoplasma test"), paste0("Last test is more than ", cell_line_myco_months, " months old"), "inventory")
  }
  canr <- has_permission(store, "Manage Inventory"); cana <- has_permission(store, "Manage Users")
  if ((canr || cana) && exists("protocols_root", mode = "function")) {
    root <- protocols_root()
    ids <- if (dir.exists(root)) list.dirs(root, recursive = FALSE, full.names = FALSE) else character()
    for (id in ids) {
      x <- tryCatch(protocol_read(id), error = function(e) NULL); if (is.null(x) || isTRUE(x$retired) || !length(x$versions)) next
      v <- x$versions[[length(x$versions)]]; if (!identical(v$status, "Draft")) next
      reviewed <- nzchar(v$reviewed_by %||% "")
      if (!reviewed && canr) add(paste0(x$doc_no, " needs review"), paste0(x$title, " (v", v$version, ")"), "protocols")
      if (reviewed && cana) add(paste0(x$doc_no, " needs approval"), paste0(x$title, " (v", v$version, ", reviewed by ", v$reviewed_by, ")"), "protocols")
    }
  }
  # LN2 tank log: items I took out and have not put back; entries not linked to the inventory (managers)
  if (exists("ln2_tanks")) tryCatch({
    led <- stock_ledger_normalize(get_sheet(store, "Usage")); led <- led[led[["Entry Type"]] %in% unname(ln2_types), , drop = FALSE]
    if (nrow(led)) {
      st <- ln2_status(led); me <- tolower(tryCatch(stock_user(store), error = function(e) ""))
      mine <- which(st == "Out now" & tolower(trimws(led[["User"]])) == me & nzchar(me))
      for (i in mine) { pg <- paste0("ln2_", sub("^.*-", "", led[["Source ID"]][i]))
        d <- suppressWarnings(as.integer(Sys.Date() - as.Date(led[["Usage Date"]][i])))
        if (!is.na(d) && d >= 1L) add(paste0(led[["Item Name"]][i], " is still out of ", ln2_tanks[[led[["Source ID"]][i]]] %||% "the tank"), paste0("Taken out ", led[["Usage Date"]][i], " - put it back or log it"), pg) }
      if (canr) {
        nl <- sum(led[["Entry Type"]] %in% c(ln2_types[["out"]], ln2_types[["in"]]) & !nzchar(trimws(led[["Item ID"]])) & !led[["Usage ID"]] %in% trimws(led[["Source Qty"]][led[["Entry Type"]] == ln2_types[["void"]]]))
        if (nl > 0L) add(paste0(nl, " tank log entr", if (nl > 1L) "ies" else "y", " not in the inventory"), "Typed names in the LN2 log - add them as items", "inventory")
      }
    }
  }, error = function(e) NULL)
  if (canr && exists("ln2_care_tasks")) tryCatch(for (t in ln2_care_tasks()) add(t$title, t$text, t$page), error = function(e) NULL)
  out
}

notice_updates <- function(store, seen) {
  rows <- notice_audit_rows(store); if (is.null(rows) || !nrow(rows)) return(list())
  me <- tryCatch(as.character(audit_actor(store)), error = function(e) "")
  since <- format(Sys.time() - NOTICE_DAYS * 86400, "%Y-%m-%d %H:%M:%S")
  rows <- rows[as.character(rows$Time) >= since & as.character(rows$User) != me, , drop = FALSE]
  vp <- has_permission(store, "View Inventory"); vr <- has_permission(store, "View Requisitions")
  out <- list()
  for (i in seq_len(nrow(rows))) {
    r <- rows[i, ]; a <- as.character(r$Action); m <- as.character(r$Module); id <- as.character(r[["Item ID"]]); who <- as.character(r$User)
    nv <- as.character(r[["New Value"]]); title <- NULL; page <- NULL
    if (identical(m, "Protocols") && vp) {
      page <- "protocols"
      title <- switch(a,
        "Protocol imported" = paste0(id, " added as a draft"),
        "Protocol new version" = paste0(id, " new version ", nv, " (draft)"),
        "Protocol reviewed" = paste0(id, " reviewed"),
        "Protocol approved" = paste0(id, " v", nv, " approved"),
        "Protocol retired" = paste0(id, " retired"),
        "Protocol restored" = paste0(id, " restored"), NULL)
    } else if (identical(m, "Requisitions") && vr) {
      page <- "requisitions"
      title <- if (identical(a, "Submit Request")) paste0("New purchase request ", id)
        else if (a %in% c("Update Request", "Update Own Request") && identical(as.character(r$Field), "Status") && nzchar(nv)) paste0(id, " status: ", nv) else NULL
    }
    if (is.null(title)) next
    out[[length(out) + 1L]] <- list(title = title, text = paste0(who, " - ", notice_ago(r$Time)), page = page, unread = as.character(r$Time) > seen)
    if (length(out) >= NOTICE_MAX_UPDATES) break
  }
  out
}

notices_ui_bell <- function() shiny::uiOutput("notice_bell", inline = TRUE)

notices_server <- function(input, output, session, store) {
  seen_tick <- shiny::reactiveVal(0L)
  data <- shiny::reactive({
    shiny::invalidateLater(30000, session); seen_tick()
    key <- notice_user_key(store); seen <- notice_seen_get(store, key)
    list(tasks = tryCatch(notice_tasks(store), error = function(e) list()),
         updates = tryCatch(notice_updates(store, seen), error = function(e) list()))
  })
  item <- function(z, unread = FALSE) shiny::tags$a(href = "#", class = paste("nb-item", if (isTRUE(unread)) "nb-unread"), `data-page` = z$page,
    shiny::span(class = "nb-title", z$title), shiny::span(class = "nb-text", z$text))
  output$notice_bell <- shiny::renderUI({
    d <- data(); nt <- length(d$tasks); nu <- sum(vapply(d$updates, function(z) isTRUE(z$unread), NA)); n <- nt + nu
    shiny::div(class = "nb-wrap",
      shiny::tags$button(type = "button", id = "nb_btn", class = "nb-btn", title = "Notifications", `aria-label` = "Notifications",
        shiny::HTML('<svg viewBox="0 0 24 24" width="18" height="18" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M18 8a6 6 0 0 0-12 0c0 7-3 9-3 9h18s-3-2-3-9"/><path d="M13.7 21a2 2 0 0 1-3.4 0"/></svg>'),
        if (n > 0) shiny::span(class = "nb-badge", if (n > 9) "9+" else n)),
      shiny::div(id = "nb_panel", class = "nb-panel", style = "display:none",
        shiny::div(class = "nb-head", "Notifications"),
        if (nt) shiny::tagList(shiny::div(class = "nb-sec", "Needs your action"), lapply(d$tasks, item)),
        if (length(d$updates)) shiny::tagList(shiny::div(class = "nb-sec", "Recent updates"), lapply(d$updates, function(z) item(z, z$unread))),
        if (!nt && !length(d$updates)) shiny::div(class = "nb-empty", "You are all caught up.")))
  })
  shiny::observeEvent(input$notice_closed, {
    notice_seen_set(store, notice_user_key(store)); seen_tick(seen_tick() + 1L)
  }, ignoreInit = TRUE)
}
