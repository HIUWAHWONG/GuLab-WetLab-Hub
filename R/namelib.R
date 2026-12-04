# Name library - one place for the approved names of materials (cell lines, reagents, ...).
# Built as a small pipeline, every stage a plain function that takes data and returns data:
#     nl_ingest()  ->  nl_normalize()  ->  nl_match()  ->  nl_decide()  ->  nl_record()
# so each stage can be tested, replaced or reused (tank Put in today; New item, Find and locations next).
# Files (in DATA_ROOT/system): name_library.csv (approved names + aliases), name_pending.csv (spellings people kept).

nl_lib_cols <- c("Name", "Type", "Aliases", "Status", "Added By", "Added")
nl_pend_cols <- c("Name", "Where", "Closest", "By", "Date", "Status")
nl_lib_path <- function() file.path(DATA_ROOT, "system", "name_library.csv")
nl_pend_path <- function() file.path(DATA_ROOT, "system", "name_pending.csv")

# ---- stage 0: storage ---------------------------------------------------------------------------------------------
nl_read <- function(path, cols) {
  if (!file.exists(path)) return(as.data.frame(setNames(rep(list(character()), length(cols)), cols), stringsAsFactors = FALSE, check.names = FALSE))
  d <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character", check.names = FALSE, fileEncoding = "UTF-8"), error = function(e) NULL)
  if (is.null(d)) d <- as.data.frame(setNames(rep(list(character()), length(cols)), cols), stringsAsFactors = FALSE, check.names = FALSE)
  for (n in setdiff(cols, names(d))) d[[n]] <- ""
  d[is.na(d)] <- ""; d[, cols, drop = FALSE]
}
nl_write <- function(d, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE); tmp <- paste0(path, ".tmp")
  utils::write.csv(d, tmp, row.names = FALSE, fileEncoding = "UTF-8"); file.rename(tmp, path); invisible(d)
}
nl_library <- function() { if (!file.exists(nl_lib_path())) nl_seed(); nl_read(nl_lib_path(), nl_lib_cols) }
nl_pending <- function() nl_read(nl_pend_path(), nl_pend_cols)
nl_seed <- function() {   # first start: copy the calibrated library shipped with the app (never overwrites)
  src <- file.path(APP_ROOT, "docs", "namelib_seed", "name_library.csv")
  if (!file.exists(nl_lib_path()) && file.exists(src)) { dir.create(dirname(nl_lib_path()), recursive = TRUE, showWarnings = FALSE); file.copy(src, nl_lib_path()) }
  invisible(TRUE)
}

# ---- stage 1: ingest + normalize ----------------------------------------------------------------------------------
nl_ingest <- function(x) { x <- trimws(gsub("[[:space:]]+", " ", as.character(x %||% ""))); x[is.na(x)] <- ""; x }
nl_key <- function(x) gsub("[^a-z0-9]", "", tolower(nl_ingest(x)))     # "Nalm 6", "NALM-6", "nalm6" -> "nalm6"
nl_normalize <- function(x, lib) {
  alias <- strsplit(lib$Aliases, "\\s*;\\s*")
  list(input = nl_ingest(x), key = nl_key(x), lib_key = nl_key(lib$Name),
       alias_key = unlist(lapply(alias, function(a) nl_key(a))), alias_of = rep(lib$Name, vapply(alias, length, integer(1))))
}

# ---- stage 2: match -----------------------------------------------------------------------------------------------
nl_match <- function(n, lib, max_suggest = 4L) {
  if (!nzchar(n$key)) return(list(kind = "empty", name = n$input, suggestions = character()))
  hit <- which(n$lib_key == n$key); if (length(hit)) return(list(kind = if (identical(lib$Name[hit[1]], n$input)) "exact" else "same", name = lib$Name[hit[1]], suggestions = character()))
  ah <- which(n$alias_key == n$key); if (length(ah)) return(list(kind = "alias", name = n$alias_of[ah[1]], suggestions = character()))
  tol <- if (nchar(n$key) >= 4L) max(2L, floor(nchar(n$key) * 0.2)) else 1L; cand <- which(abs(nchar(n$lib_key) - nchar(n$key)) <= tol)
  if (!length(cand)) return(list(kind = "new", name = n$input, suggestions = character()))
  dist <- as.vector(utils::adist(n$key, n$lib_key[cand]))
  keep <- which(dist <= tol); keep <- keep[order(dist[keep])]
  sug <- unique(lib$Name[cand[keep]])[seq_len(min(max_suggest, length(unique(lib$Name[cand[keep]]))))]
  # a name that merely starts like a library name ("K562 clone 3" vs "K562") is also offered
  pre <- which(startsWith(n$key, n$lib_key) & nchar(n$lib_key) >= 3); if (length(pre)) sug <- unique(c(sug, lib$Name[pre[order(-nchar(n$lib_key[pre]))]]))[seq_len(min(max_suggest, length(unique(c(sug, lib$Name[pre])))))]
  list(kind = if (length(sug)) "similar" else "new", name = n$input, suggestions = sug)
}

# ---- stage 3: decide (what the caller should do) ------------------------------------------------------------------
# use     : the name is in the library (or an alias) - use `name` silently
# confirm : not in the library - ask the person (suggestions may be empty)
nl_decide <- function(m) if (m$kind %in% c("exact", "same", "alias")) list(action = "use", name = m$name, suggestions = character()) else if (identical(m$kind, "empty")) list(action = "empty", name = "", suggestions = character()) else list(action = "confirm", name = m$name, suggestions = m$suggestions)

# the whole pipe in one call: nl_check("Nalm6") -> list(action, name, suggestions)
nl_check <- function(x, lib = nl_library()) { if (!nrow(lib)) return(list(action = "use", name = nl_ingest(x), suggestions = character())); x |> nl_normalize(lib) |> nl_match(lib) |> nl_decide() }

# ---- stage 4: record ----------------------------------------------------------------------------------------------
nl_record_pending <- function(name, where, closest = "", by = "") {
  p <- nl_pending(); if (nrow(p) && any(p$Status == "Pending" & nl_key(p$Name) == nl_key(name))) return(invisible(FALSE))
  p <- rbind(p, data.frame(Name = nl_ingest(name), Where = where, Closest = paste(closest, collapse = "; "), By = by, Date = format(Sys.Date(), "%Y-%m-%d"), Status = "Pending", stringsAsFactors = FALSE, check.names = FALSE))
  nl_write(p, nl_pend_path()); invisible(TRUE)
}
nl_add_name <- function(name, type = "Cell line", aliases = "", by = "") {
  lib <- nl_library(); name <- nl_ingest(name); if (!nzchar(name)) stop("Enter a name.")
  if (any(nl_key(lib$Name) == nl_key(name))) stop("This name (or one that differs only in spaces, hyphens or capitals) is already in the library.")
  lib <- rbind(lib, data.frame(Name = name, Type = type, Aliases = aliases, Status = "Approved", `Added By` = by, Added = format(Sys.Date(), "%Y-%m-%d"), stringsAsFactors = FALSE, check.names = FALSE))
  nl_write(lib[order(tolower(lib$Name)), , drop = FALSE], nl_lib_path()); invisible(TRUE)
}
nl_add_alias <- function(name, alias) {
  lib <- nl_library(); i <- match(name, lib$Name); if (is.na(i)) stop("Pick a library name.")
  a <- strsplit(lib$Aliases[i], "\\s*;\\s*")[[1]]; a <- a[nzchar(a)]; alias <- nl_ingest(alias)
  if (!nzchar(alias) || nl_key(alias) %in% nl_key(c(a, name))) return(invisible(FALSE))
  lib$Aliases[i] <- paste(c(a, alias), collapse = "; "); nl_write(lib, nl_lib_path()); invisible(TRUE)
}
nl_resolve_pending <- function(name, status) { p <- nl_pending(); k <- which(p$Status == "Pending" & nl_key(p$Name) == nl_key(name)); if (length(k)) { p$Status[k] <- status; nl_write(p, nl_pend_path()) }; invisible(length(k)) }

# ---- admin page (Settings > Name library) ------------------------------------------------------------------------
namelib_ui <- function(id) {
  ns <- NS(id)
  div(class = "nl-grid",
    div(class = "sysx-card", div(class = "sysx-sec",
      div(class = "sysx-h", span(class = "sysx-dot"), span(class = "sysx-t", "Name library"), span(class = "sysx-s", "approved spellings + aliases")),
      div(class = "sysx-body",
        div(class = "nl-bar", div(class = "asset-find-filter nl-search", textInput(ns("q"), NULL, placeholder = "Search names or aliases...", width = "100%")),
          actionButton(ns("add"), "Add name", class = "btn-primary-soft")),
        DTOutput(ns("lib"))))),
    div(class = "sysx-card", div(class = "sysx-sec",
      div(class = "sysx-h", span(class = "sysx-dot"), span(class = "sysx-t", "To review"), span(class = "sysx-s", "spellings people kept as typed")),
      div(class = "sysx-body", uiOutput(ns("pend_note")), DTOutput(ns("pend"))))))
}
namelib_server <- function(id, store) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns; tick <- reactiveVal(0L)
    can <- function() has_permission(store, "Manage Workspace")
    lib <- reactive({ tick(); nl_library() })
    pend <- reactive({ tick(); p <- nl_pending(); p[p$Status == "Pending", , drop = FALSE] })
    output$lib <- renderDT({
      d <- lib(); q <- tolower(trimws(input$q %||% "")); if (nzchar(q)) d <- d[grepl(q, tolower(paste(d$Name, d$Aliases, d$Type)), fixed = TRUE), , drop = FALSE]
      datatable(d[, c("Name", "Type", "Aliases")], rownames = FALSE, selection = "single", options = list(pageLength = 12, dom = "tip", scrollX = TRUE, ordering = TRUE))
    }, server = TRUE)
    output$pend_note <- renderUI(if (!nrow(pend())) div(class = "ln2-hint", "Nothing to review. New spellings typed in the tank dialogs appear here.") else div(class = "ln2-hint", "Select a row, then add it to the library or make it an alias of an existing name."))
    output$pend <- renderDT({
      d <- pend(); if (!nrow(d)) return(NULL)
      datatable(d[, c("Name", "Where", "Closest", "By", "Date")], rownames = FALSE, selection = "single", options = list(pageLength = 8, dom = "tip", scrollX = TRUE))
    }, server = TRUE)
    observeEvent(input$add, { req(can()); showModal(modalDialog(title = "Add a name", size = "m", easyClose = TRUE,
      textInput(ns("n_name"), "Name", width = "100%"), selectInput(ns("n_type"), "Type", c("Cell line", "Cell line derivative", "Reagent", "Consumable", "Other"), width = "100%"),
      textInput(ns("n_alias"), "Aliases (separate with ;)", width = "100%"),
      footer = tagList(modalButton("Cancel"), actionButton(ns("n_save"), "Add", class = "btn btn-primary")))) })
    observeEvent(input$n_save, tryCatch({ req(can()); nl_add_name(input$n_name, input$n_type, input$n_alias, by = tryCatch(stock_user(store), error = function(e) "")); removeModal(); tick(tick() + 1L); showNotification("Name added.", type = "message") }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    sel_pend <- function() { i <- input$pend_rows_selected; d <- pend(); if (length(i) == 1L && i <= nrow(d)) d[i, , drop = FALSE] else NULL }
    observeEvent(input$pend_rows_selected, { r <- sel_pend(); req(!is.null(r), can())
      sug <- strsplit(r$Closest, "\\s*;\\s*")[[1]]; sug <- sug[nzchar(sug)]
      showModal(modalDialog(title = paste0("Review: ", r$Name), size = "m", easyClose = TRUE,
        div(class = "ln2-hint", paste0("Seen in: ", r$Where, " - typed by ", r$By, " on ", r$Date)),
        selectizeInput(ns("p_alias_of"), "Make it an alias of", choices = c("", unique(c(sug, lib()$Name))), width = "100%", options = list(placeholder = "Pick a library name")),
        footer = tagList(modalButton("Close"), actionButton(ns("p_dismiss"), "Dismiss", class = "btn btn-secondary-soft"), actionButton(ns("p_alias"), "Make alias", class = "btn btn-primary-soft"), actionButton(ns("p_add"), "Add as new name", class = "btn btn-primary")))) })
    observeEvent(input$p_add, tryCatch({ r <- sel_pend(); req(!is.null(r), can()); nl_add_name(r$Name, "Cell line", "", by = r$By); nl_resolve_pending(r$Name, "Added"); removeModal(); tick(tick() + 1L) }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$p_alias, tryCatch({ r <- sel_pend(); req(!is.null(r), can()); if (!nzchar(input$p_alias_of %||% "")) stop("Pick the library name first."); nl_add_alias(input$p_alias_of, r$Name); nl_resolve_pending(r$Name, "Merged"); removeModal(); tick(tick() + 1L) }, error = function(e) showNotification(conditionMessage(e), type = "error")))
    observeEvent(input$p_dismiss, { r <- sel_pend(); req(!is.null(r), can()); nl_resolve_pending(r$Name, "Dismissed"); removeModal(); tick(tick() + 1L) })
  })
}
