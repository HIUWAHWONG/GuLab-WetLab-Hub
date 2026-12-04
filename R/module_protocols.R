# Protocols: controlled lab procedures. A Word protocol is converted to a clean page; every protocol has a document number,
# versions, and a review / approval record. Data lives in <data>/protocols/<Doc No>/ (protocol.json + one .html per version).
# The Word file on the NAS is only a reference (source path); it is never changed by the app.

PROTOCOL_SOURCE_ROOT <- "@@nas_unc@@\\Protocols"
# A path typed with the V: drive letter is stored as the full network path, which works from any PC.
protocol_unc <- function(path) {
  path <- trimws(path %pnull% ""); if (!nzchar(path)) return("")
  if (grepl("^[Vv]:[\\\\/]", path)) path <- paste0("@@nas_unc@@\\", substring(path, 4L))
  gsub("/", "\\", path, fixed = TRUE)
}
PROTOCOL_CATEGORIES <- c("CFU", "Leukemia cell culture", "Virus production and transduction", "OP9 co-culture", "Cell preservation",
  "Cell lines and culture", "ATAC-seq", "Flow cytometry", "SLAM-seq", "Genotyping", "Mice work", "Patient samples", "RNP electroporation",
  "Western blot", "Lin- cell culture", "Cord blood CD34 isolation and analysis", "Common reagents and stocks", "Kits")

protocols_root <- function() file.path(DATA_ROOT, "protocols")
protocols_seed_dir <- function() file.path(APP_ROOT, "docs", "protocol_seed")
`%pnull%` <- function(a, b) if (is.null(a) || !length(a) || (is.character(a) && !nzchar(a[1]))) b else a

protocol_read <- function(doc) jsonlite::fromJSON(file.path(protocols_root(), doc, "protocol.json"), simplifyVector = FALSE)
protocol_write <- function(x) {
  d <- file.path(protocols_root(), x$doc_no); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  txt <- jsonlite::toJSON(x, auto_unbox = TRUE, pretty = TRUE, null = "null")
  con <- file(file.path(d, "protocol.json"), "wb"); on.exit(close(con)); writeBin(charToRaw(enc2utf8(as.character(txt))), con); invisible(TRUE)
}
protocol_body_read <- function(doc, file) {
  p <- file.path(protocols_root(), doc, file)
  if (!file.exists(p)) return("")
  paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}
protocol_body_write <- function(doc, file, html) {
  d <- file.path(protocols_root(), doc); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  con <- file(file.path(d, file), "wb"); on.exit(close(con)); writeBin(charToRaw(enc2utf8(html)), con); invisible(TRUE)
}
protocol_versions <- function(x) if (length(x$versions)) x$versions else list()
protocol_shown <- function(x) {
  v <- protocol_versions(x); if (!length(v)) return(NULL)
  ok <- Filter(function(z) identical(z$status, "Approved"), v)
  if (length(ok)) ok[[length(ok)]] else v[[length(v)]]
}
protocol_status_label <- function(x, v) if (isTRUE(x$retired)) "Retired" else (v$status %pnull% "Draft")
protocol_next_version <- function(x, major = FALSE) {
  v <- protocol_versions(x); last <- if (length(v)) v[[length(v)]]$version else "0.0"
  p <- suppressWarnings(as.integer(strsplit(last, ".", fixed = TRUE)[[1]])); if (length(p) < 2L || anyNA(p)) p <- c(1L, 0L)
  if (!length(v)) return("1.0")
  if (major) paste0(p[1] + 1L, ".0") else paste0(p[1], ".", p[2] + 1L)
}
protocols_next_no <- function() {
  ids <- list.dirs(protocols_root(), recursive = FALSE, full.names = FALSE)
  n <- suppressWarnings(as.integer(sub("^GL-PRO-", "", ids[grepl("^GL-PRO-[0-9]+$", ids)])))
  sprintf("GL-PRO-%03d", if (length(n) && any(!is.na(n))) max(n, na.rm = TRUE) + 1L else 1L)
}

# Copies the protocols shipped with the app (docs/protocol_seed) into the data folder once; later edits are never overwritten.
protocols_docx_created <- function(path) {
  # Created date stored inside the Word file (docProps/core.xml); NA if not available
  tryCatch({
    tmp <- tempfile("core"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
    utils::unzip(path, files = "docProps/core.xml", exdir = tmp)
    x <- paste(readLines(file.path(tmp, "docProps", "core.xml"), warn = FALSE, encoding = "UTF-8"), collapse = "")
    m <- regmatches(x, regexpr("<dcterms:created[^>]*>[^<]+", x)); d <- sub("^.*>", "", m)
    if (!length(d) || !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", d)) NA_character_ else substr(d, 1, 10)
  }, error = function(e) NA_character_)
}

protocols_seed <- function() {
  src <- protocols_seed_dir(); if (!dir.exists(src)) return(invisible(0L))
  root <- protocols_root(); dir.create(root, recursive = TRUE, showWarnings = FALSE)
  done_f <- file.path(root, ".seeded"); done <- if (file.exists(done_f)) readLines(done_f, warn = FALSE) else character()
  n <- 0L
  for (d in list.dirs(src, recursive = FALSE, full.names = FALSE)) {
    if (d %in% done) {
      # one-time correction of untouched seed records (date from the Word file, author)
      pj <- file.path(root, d, "protocol.json"); sj <- file.path(src, d, "protocol.json")
      if (file.exists(pj) && file.exists(sj)) tryCatch({
        a <- jsonlite::fromJSON(pj, simplifyVector = FALSE); b <- jsonlite::fromJSON(sj, simplifyVector = FALSE)
        if (length(a$versions) == 1L && identical(a$versions[[1]]$status, "Draft") && !nzchar(a$versions[[1]]$reviewed_by %||% "") &&
            identical(a$versions[[1]]$author, "@@seed_author@@")) {
          a$versions[[1]][c("date", "author", "change_note")] <- b$versions[[1]][c("date", "author", "change_note")]; a$created <- b$created
          writeLines(jsonlite::toJSON(a, auto_unbox = TRUE, pretty = TRUE, null = "null"), pj, useBytes = TRUE)
        }
        # seed revision: an untouched Draft (no review yet) is refreshed when the shipped text is revised
        if (!is.null(b$seed_rev) && !identical(a$seed_rev, b$seed_rev) && length(a$versions) == 1L && identical(a$versions[[1]]$status, "Draft") && !nzchar(a$versions[[1]]$reviewed_by %||% "")) {
          file.copy(file.path(src, d, b$versions[[1]]$file), file.path(root, d, a$versions[[1]]$file), overwrite = TRUE)
          a$title <- b$title; a$seed_rev <- b$seed_rev; a$versions[[1]]$change_note <- b$versions[[1]]$change_note
          writeLines(jsonlite::toJSON(a, auto_unbox = TRUE, pretty = TRUE, null = "null"), pj, useBytes = TRUE)
        }
      }, error = function(e) NULL)
      next
    }
    if (!dir.exists(file.path(root, d))) { file.copy(file.path(src, d), root, recursive = TRUE); n <- n + 1L }
    done <- c(done, d)
  }
  if (n || !file.exists(done_f)) writeLines(unique(done), done_f)
  invisible(n)
}

protocols_list <- function() {
  root <- protocols_root()
  ids <- if (dir.exists(root)) list.dirs(root, recursive = FALSE, full.names = FALSE) else character()
  ids <- ids[file.exists(file.path(root, ids, "protocol.json"))]
  rows <- lapply(ids, function(id) {
    x <- tryCatch(protocol_read(id), error = function(e) NULL); if (is.null(x)) return(NULL)
    v <- protocol_shown(x); if (is.null(v)) return(NULL)
    data.frame(`Doc No` = x$doc_no, Title = x$title %pnull% "", Category = x$category %pnull% "", Version = v$version %pnull% "",
      Status = protocol_status_label(x, v),
      `To do` = { lv <- protocol_versions(x); lv <- lv[[length(lv)]]; if (!isTRUE(x$retired) && identical(lv$status, "Draft")) protocol_stage(x, lv) else "" },
      Updated = v$date %pnull% "", check.names = FALSE, stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(data.frame(`Doc No` = character(), Title = character(), Category = character(), Version = character(), Status = character(), `To do` = character(), Updated = character(), check.names = FALSE))
  d <- do.call(rbind, rows); d[order(d[["Doc No"]]), , drop = FALSE]
}

# ---- Word conversion (needs Pandoc; looked for on PATH, in tools\pandoc, and in common install folders) ----
protocols_pandoc <- function() {
  p <- Sys.which("pandoc"); if (nzchar(p)) return(unname(p))
  cands <- c(file.path(APP_ROOT, "tools", "pandoc", "pandoc.exe"), file.path(APP_ROOT, "tools", "pandoc", "pandoc"),
    "C:/Program Files/Pandoc/pandoc.exe", file.path(Sys.getenv("LOCALAPPDATA"), "Pandoc", "pandoc.exe"),
    "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools/pandoc.exe", "C:/Program Files/RStudio/resources/app/bin/pandoc/pandoc.exe")
  hit <- cands[file.exists(cands)]; if (length(hit)) hit[1] else ""
}
protocols_embed_images <- function(html, base) {
  m <- gregexpr("<img [^>]*src=\"[^\"]+\"", html); hits <- regmatches(html, m)[[1]]
  for (h in unique(hits)) {
    src <- sub(".*src=\"([^\"]+)\".*", "\\1", h)
    f <- c(src, file.path(base, src)); f <- f[file.exists(f)]
    if (!length(f)) next
    ext <- tolower(tools::file_ext(f[1]))
    mime <- switch(ext, png = "image/png", jpg = "image/jpeg", jpeg = "image/jpeg", gif = "image/gif", svg = "image/svg+xml", NULL)
    if (is.null(mime)) { html <- gsub(h, "<img alt=\"[picture not shown]\" class=\"proto-img-missing\" src=\"data:,\"", html, fixed = TRUE); next }
    uri <- paste0("data:", mime, ";base64,", jsonlite::base64_enc(readBin(f[1], "raw", file.info(f[1])$size)))
    html <- gsub(paste0("src=\"", src, "\""), paste0("src=\"", uri, "\""), html, fixed = TRUE)
  }
  html
}
protocols_clean_html <- function(html) {
  html <- gsub("<script[^>]*>.*?</script>", "", html, perl = TRUE, ignore.case = TRUE)
  html <- gsub("\\son[a-z]+\\s*=\\s*\"[^\"]*\"", "", html, perl = TRUE, ignore.case = TRUE)
  html <- gsub("<table>", "<table class=\"proto-table\">", html, fixed = TRUE)
  html <- gsub("<table ", "<table class=\"proto-table\" ", html, fixed = TRUE)
  gsub("class=\"proto-table\" class=\"proto-table\"", "class=\"proto-table\"", html, fixed = TRUE)
}
protocols_convert_docx <- function(path) {
  pd <- protocols_pandoc()
  if (!nzchar(pd)) stop("Pandoc was not found on this PC. Put pandoc.exe in the tools\\pandoc folder of the app (download from pandoc.org, the zip version works), then try again.")
  tmp <- tempfile("pdoc"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  out <- file.path(tmp, "out.html")
  r <- suppressWarnings(system2(pd, c(shQuote(normalizePath(path, winslash = "/")), "-f", "docx", "-t", "html5", "--wrap=none",
    paste0("--extract-media=", shQuote(normalizePath(tmp, winslash = "/"))), "-o", shQuote(normalizePath(out, winslash = "/", mustWork = FALSE))), stdout = TRUE, stderr = TRUE))
  if (!file.exists(out)) stop("The Word file could not be converted. ", paste(utils::tail(as.character(r), 2), collapse = " "))
  html <- paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  protocols_clean_html(protocols_embed_images(html, tmp))
}


# ---- v1.3.0: protocol folder files, viewer kinds, review stage ----
protocol_fs <- function(p) { p <- trimws(p %pnull% ""); if (.Platform$OS.type == "windows") p else gsub("\\\\", "/", p) }
protocol_folder <- function(x) {
  f <- trimws(x$folder %pnull% ""); if (nzchar(f)) return(protocol_unc(f))
  s <- protocol_unc(x$source_path); if (!nzchar(s)) return("")
  if (grepl("\\.[A-Za-z0-9]{2,5}$", s)) sub("\\\\[^\\\\]*$", "", s) else s
}
protocol_file_kind <- function(name) {
  e <- tolower(tools::file_ext(name))
  if (e %in% c("docx")) "word" else if (e == "pdf") "pdf" else if (e %in% c("png", "jpg", "jpeg", "gif", "bmp", "webp", "svg")) "image"
  else if (e %in% c("txt", "csv", "tsv", "md", "log")) "text" else if (e %in% c("xlsx", "xlsm")) "sheet" else "other"
}
protocol_file_list <- function(x) {
  empty <- data.frame(name = character(), size = numeric(), mtime = as.POSIXct(character()), stringsAsFactors = FALSE)
  folder <- protocol_fs(protocol_folder(x)); if (!nzchar(folder)) return(NULL)
  if (!dir.exists(folder)) return(empty)
  f <- list.files(folder, recursive = TRUE, full.names = FALSE)
  f <- f[!grepl("(^|/)~\\$", f) & !grepl("(^|/)\\.", f) & !grepl("(^|/)Thumbs\\.db$", f, ignore.case = TRUE)]
  if (!length(f)) return(empty)
  f <- utils::head(f, 200L); info <- file.info(file.path(folder, f))
  out <- data.frame(name = f, size = info$size, mtime = info$mtime, stringsAsFactors = FALSE)
  out[order(out$name), , drop = FALSE]
}
protocol_fmt_size <- function(b) ifelse(is.na(b), "", ifelse(b >= 1048576, sprintf("%.1f MB", b / 1048576), ifelse(b >= 1024, sprintf("%.0f KB", b / 1024), paste(b, "B"))))
protocol_stage <- function(x, v) {
  if (isTRUE(x$retired)) return("Retired")
  st <- v$status %pnull% "Draft"
  if (identical(st, "Approved")) "Approved" else if (identical(st, "Superseded")) "Older version"
  else if (nzchar(v$reviewed_by %pnull% "")) "Needs approval" else "Needs review"
}
protocol_html_table <- function(df, max_rows = 300L) {
  df <- utils::head(df, max_rows); df[] <- lapply(df, function(z) { z <- as.character(z); z[is.na(z)] <- ""; z })
  shiny::tags$table(class = "proto-table", shiny::tags$thead(shiny::tags$tr(lapply(names(df), shiny::tags$th))),
    shiny::tags$tbody(lapply(seq_len(nrow(df)), function(i) shiny::tags$tr(lapply(df[i, ], shiny::tags$td)))))
}

# ---- page ----
protocols_ui <- function(id, store) {
  ns <- shiny::NS(id)
  shiny::div(class = "gulab-protocols-page",
    shiny::tags$head(shiny::tags$link(rel = "stylesheet", href = "protocols.css")),
    page_header("Protocols", "Standard procedures for the wet lab", actions = shiny::uiOutput(ns("head_actions"), inline = TRUE)),
    shiny::uiOutput(ns("main")))
}

protocols_server <- function(id, store, active = function() TRUE) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    current <- shiny::reactiveVal(NULL); tick <- shiny::reactiveVal(0L)
    can_manage <- function() has_permission(store, "Manage Inventory")
    can_approve <- function() has_permission(store, "Manage Users")
    actor <- function() tryCatch(as.character(audit_actor(store)), error = function(e) "")
    audit <- function(action, doc, field = "", old = "", new = "", details = "") safe_append_audit_log(store, action, "Protocols", doc, field = field, old_value = old, new_value = new, details = details)
    today <- function() format(Sys.Date(), "%Y-%m-%d")
    bump <- function() tick(shiny::isolate(tick()) + 1L)

    listing <- shiny::reactive({
      shiny::req(isTRUE(active())); tick()
      tryCatch(protocols_seed(), error = function(e) NULL)
      protocols_list()
    })
    filtered <- shiny::reactive({
      d <- listing(); q <- trimws(input$search %||% ""); cat <- input$cat %||% "all"
      if (cat != "all") d <- d[d$Category == cat, , drop = FALSE]
      sf <- input$stage %||% "all"
      if (sf == "todo") d <- d[nzchar(d[["To do"]]), , drop = FALSE] else if (sf == "approved") d <- d[d$Status == "Approved", , drop = FALSE] else if (sf == "retired") d <- d[d$Status == "Retired", , drop = FALSE]
      if (nzchar(q)) { hay <- tolower(apply(d, 1, paste, collapse = " ")); d <- d[grepl(tolower(q), hay, fixed = TRUE), , drop = FALSE] }
      d
    })

    output$head_actions <- shiny::renderUI({
      if (!is.null(current())) return(NULL)
      if (can_manage()) shiny::actionButton(ns("import_open"), "Import Word file", class = "btn-primary")
    })

    output$main <- shiny::renderUI({
      doc <- current(); tick()
      if (is.null(doc)) {
        d <- shiny::isolate(listing()); cats <- sort(unique(d$Category[nzchar(d$Category)]))
        return(shiny::tagList(
          shiny::div(class = "proto-filter-row",
            shiny::textInput(ns("search"), NULL, placeholder = "Search protocols by number, title or category", width = "100%"),
            shiny::selectInput(ns("stage"), NULL, c("All protocols" = "all", "Needs review / approval" = "todo", "Approved" = "approved", "Retired" = "retired"), width = "210px"),
            shiny::selectInput(ns("cat"), NULL, c("All categories" = "all", stats::setNames(cats, cats)), width = "240px")),
          shiny::div(class = "proto-list-card", DT::DTOutput(ns("table"))),
          shiny::div(class = "proto-source-note", shiny::tags$b("Reference folder: "), shiny::tags$code(PROTOCOL_SOURCE_ROOT),
            " - the Word files stay there; this page shows the controlled, converted copy.")))
      }
      x <- tryCatch(protocol_read(doc), error = function(e) NULL)
      if (is.null(x)) { current(NULL); return(NULL) }
      vs <- protocol_versions(x); shown <- protocol_shown(x)
      choices <- stats::setNames(vapply(vs, function(z) z$version, ""), vapply(vs, function(z) paste0("v", z$version, " (", z$status, ")"), ""))
      latest <- vs[[length(vs)]]
      shiny::tagList(
        shiny::div(class = "proto-toolbar",
          shiny::actionButton(ns("back"), "\u2190 All protocols", class = "btn-light"),
          if (length(vs) > 1L) shiny::div(class = "proto-ver-pick", shiny::selectInput(ns("ver"), NULL, rev(choices), selected = shown$version, width = "190px")),
          shiny::tags$button(type = "button", class = "btn btn-light", onclick = "window.print()", "Print / PDF"),
          shiny::div(class = "proto-toolbar-spacer"),
          if (can_manage()) shiny::tags$details(class = "proto-more", shiny::tags$summary("More"),
            shiny::div(class = "proto-more-menu",
              shiny::actionButton(ns("edit_open"), "Edit details", class = "btn-light"),
              shiny::actionButton(ns("newver_open"), "New version (Word file)", class = "btn-light"),
              if (can_approve()) shiny::actionButton(ns("rec_open"), "Edit review / approval record", class = "btn-light"),
              shiny::actionButton(ns("retire"), if (isTRUE(x$retired)) "Restore protocol" else "Retire protocol", class = "btn-light")))),
        shiny::uiOutput(ns("doc_body")))
    })

    output$table <- DT::renderDT({
      d <- filtered()
      dt <- DT::datatable(d, rownames = FALSE, selection = "single", escape = TRUE, width = "100%",
        options = list(paging = FALSE, dom = "t", scrollY = "calc(100vh - 330px)", scrollCollapse = TRUE, order = list(), language = list(emptyTable = "No protocols yet.")))
      dt <- DT::formatStyle(dt, "Status", color = DT::styleEqual(c("Approved", "Draft", "Retired"), c("#0f7b4a", "#9a6200", "#7a8296")), fontWeight = "600")
      DT::formatStyle(dt, "To do", color = "#b4570a", fontWeight = "700")
    }, server = FALSE)
    shiny::observeEvent(input$table_rows_selected, {
      i <- input$table_rows_selected; d <- filtered()
      if (length(i) == 1L && i > 0L && i <= nrow(d)) current(d[["Doc No"]][i])
    })
    shiny::observeEvent(input$back, current(NULL))

    output$doc_body <- shiny::renderUI({
      doc <- current(); shiny::req(doc); tick()
      x <- tryCatch(protocol_read(doc), error = function(e) NULL); shiny::req(x)
      vs <- protocol_versions(x); ver <- input$ver %||% protocol_shown(x)$version
      v <- Filter(function(z) identical(z$version, ver), vs); v <- if (length(v)) v[[1]] else protocol_shown(x)
      status <- protocol_status_label(x, v); latest <- vs[[length(vs)]]
      is_latest <- identical(v$version, latest$version); stage <- protocol_stage(x, v)
      meta <- function(k, val) shiny::div(class = "proto-meta-item", shiny::span(class = "proto-meta-k", k), shiny::span(class = "proto-meta-v", val %pnull% "-"))
      src <- protocol_unc(x$source_path); folder <- protocol_folder(x)
      step <- function(done, title, who, when, note = "", action = NULL) shiny::div(class = paste("proto-step", if (done) "is-done" else "is-todo"),
        shiny::span(class = "proto-step-dot", if (done) "✓" else ""),
        shiny::div(class = "proto-step-main", shiny::div(class = "proto-step-title", title),
          shiny::div(class = "proto-step-sub", if (done) paste(c(who, when)[nzchar(c(who, when))], collapse = " · ") else "Waiting"),
          if (nzchar(note)) shiny::div(class = "proto-step-note", note), action))
      reviewed <- nzchar(v$reviewed_by %pnull% ""); approved <- identical(v$status, "Approved")
      rev_btn <- if (is_latest && identical(v$status, "Draft") && !reviewed && can_manage() && !isTRUE(x$retired)) shiny::actionButton(ns("review_open"), "Record review", class = "btn-primary-soft btn-sm")
      app_btn <- if (is_latest && identical(v$status, "Draft") && reviewed && can_approve() && !isTRUE(x$retired)) shiny::actionButton(ns("approve_open"), "Approve this version", class = "btn-primary btn-sm")
      side <- shiny::div(class = "proto-side",
        shiny::div(class = "proto-card",
          shiny::div(class = "proto-card-h", "Review and approval", shiny::span(class = paste("proto-status", paste0("st-", tolower(sub(" .*", "", stage)))), stage)),
          step(TRUE, "Written", v$author %pnull% "", v$date %pnull% "", v$change_note %pnull% ""),
          step(reviewed, "Reviewed", v$reviewed_by %pnull% "", v$reviewed_date %pnull% "", v$review_note %pnull% "", shiny::tagList(rev_btn, if (!reviewed) shiny::div(class = "proto-hint", "Who: Inventory Manager or above."))),
          step(approved, "Approved", v$approved_by %pnull% "", v$approved_date %pnull% "", "", shiny::tagList(app_btn, if (!approved) shiny::div(class = "proto-hint", "Who: Super Admin, after the review is recorded.")))),
        shiny::div(class = "proto-card",
          shiny::div(class = "proto-card-h", "Files in the protocol folder", shiny::span(class = "proto-count", shiny::textOutput(ns("file_count"), inline = TRUE))),
          shiny::uiOutput(ns("files")),
          if (nzchar(folder)) shiny::div(class = "proto-source", shiny::tags$code(folder),
            shiny::tags$button(type = "button", class = "btn btn-light btn-sm proto-copy", onclick = sprintf("navigator.clipboard&&navigator.clipboard.writeText(%s)", jsonlite::toJSON(folder, auto_unbox = TRUE)), "Copy"))
          else shiny::div(class = "proto-hint", "No folder set. Use More > Edit details to add the reference file or folder on the NAS.")),
        shiny::div(class = "proto-card proto-card-quiet", shiny::tags$details(
          shiny::tags$summary("Version history"),
          shiny::tags$table(class = "proto-table proto-rec",
            shiny::tags$thead(shiny::tags$tr(lapply(c("Ver", "Date", "Author", "Status"), shiny::tags$th))),
            shiny::tags$tbody(lapply(rev(vs), function(z) shiny::tags$tr(shiny::tags$td(z$version), shiny::tags$td(z$date %pnull% ""), shiny::tags$td(z$author %pnull% "-"), shiny::tags$td(z$status %pnull% "")))))))
      )
      shiny::div(class = "proto-layout",
        shiny::div(class = "proto-doc",
          shiny::div(class = "proto-head",
            shiny::div(class = "proto-head-top", shiny::span(class = "proto-docno", x$doc_no), shiny::span(class = paste("proto-status", paste0("st-", tolower(status))), status)),
            shiny::h2(class = "proto-title", x$title),
            shiny::div(class = "proto-meta",
              meta("Version", v$version), meta("Category", x$category), meta("Owner", x$owner),
              meta("Effective", if (identical(v$status, "Approved")) (v$effective_date %pnull% v$approved_date) else "Not yet approved"),
              meta("Last change", v$date))),
          if (identical(status, "Draft")) shiny::div(class = "proto-banner proto-banner-draft", shiny::tags$b("DRAFT"), " - not yet reviewed and approved. Check with the protocol owner before relying on it."),
          if (identical(status, "Retired")) shiny::div(class = "proto-banner proto-banner-retired", shiny::tags$b("RETIRED"), " - this protocol is no longer in use."),
          if (identical(v$status, "Superseded")) shiny::div(class = "proto-banner proto-banner-retired", shiny::tags$b("OLDER VERSION"), " - a newer approved version exists."),
          shiny::div(class = "proto-body", shiny::HTML(protocol_body_read(x$doc_no, v$file)))),
        side)
    })

    # ---- files in the protocol folder + pop-up viewer ----
    folder_files <- shiny::reactive({ doc <- current(); shiny::req(doc); tick(); x <- tryCatch(protocol_read(doc), error = function(e) NULL); shiny::req(x); list(x = x, files = tryCatch(protocol_file_list(x), error = function(e) NULL)) })
    output$file_count <- shiny::renderText({ ff <- folder_files()$files; if (is.null(ff)) "" else as.character(nrow(ff)) })
    output$files <- shiny::renderUI({
      ff <- folder_files()$files
      if (is.null(ff)) return(shiny::div(class = "proto-hint", "Files appear here once the protocol has a reference file or folder."))
      if (!nrow(ff)) return(shiny::div(class = "proto-hint", "Could not find files. Check the folder path and that the lab drive is reachable from the PC that runs the app."))
      shiny::div(class = "proto-files", lapply(seq_len(nrow(ff)), function(i) {
        kind <- protocol_file_kind(ff$name[i])
        shiny::div(class = "proto-file",
          shiny::span(class = paste("proto-file-ico", paste0("k-", kind)), toupper(substr(tools::file_ext(ff$name[i]), 1, 4))),
          shiny::div(class = "proto-file-main", shiny::div(class = "proto-file-name", title = ff$name[i], ff$name[i]),
            shiny::div(class = "proto-file-sub", paste(protocol_fmt_size(ff$size[i]), format(ff$mtime[i], "%Y-%m-%d"), sep = " · "))),
          shiny::tags$button(type = "button", class = "btn btn-primary-soft btn-sm", onclick = sprintf("Shiny.setInputValue('%s',%d,{priority:'event'})", ns("view_file"), i), if (kind == "other") "Open" else "View"))
      }))
    })
    view_i <- shiny::reactiveVal(0L); dl_n <- 0L
    serve_file <- function(full, name, inline = TRUE) {
      dl_n <<- dl_n + 1L; hr <- getFromNamespace("httpResponse", "shiny")
      session$registerDataObj(paste0("protofile", dl_n), list(path = full, name = basename(name), inline = inline), function(data, req) {
        if (!file.exists(data$path)) return(hr(404L, "text/plain", "File not found"))
        mt <- tryCatch(mime::guess_type(data$name), error = function(e) "application/octet-stream")
        hr(200L, mt, readBin(data$path, "raw", file.size(data$path)), list("Content-Disposition" = paste0(if (isTRUE(data$inline)) "inline" else "attachment", "; filename*=UTF-8''", utils::URLencode(data$name, reserved = TRUE))))
      })
    }
    view_content <- function(x, name) {
      full <- file.path(protocol_fs(protocol_folder(x)), name); kind <- protocol_file_kind(name)
      if (!file.exists(full)) return(shiny::div(class = "proto-hint", "This file is no longer in the folder."))
      if (kind == "word") return(tryCatch(shiny::div(class = "proto-body proto-view-doc", shiny::HTML(protocols_convert_docx(full))), error = function(e) shiny::div(class = "proto-hint", conditionMessage(e))))
      if (kind == "pdf") return(shiny::tags$iframe(class = "proto-view-frame", src = serve_file(full, name)))
      if (kind == "image") return(shiny::tags$img(class = "proto-view-img", src = serve_file(full, name)))
      if (kind == "text") { txt <- tryCatch(paste(utils::head(readLines(full, warn = FALSE, encoding = "UTF-8"), 400L), collapse = "\n"), error = function(e) "Could not read this file."); return(shiny::tags$pre(class = "proto-view-text", txt)) }
      if (kind == "sheet") return(tryCatch({ sh <- readxl::excel_sheets(full)
        shiny::tagList(lapply(utils::head(sh, 4L), function(n) shiny::tagList(shiny::h4(n), protocol_html_table(as.data.frame(readxl::read_excel(full, sheet = n, n_max = 300, col_types = "text"))))),
          if (length(sh) > 4L) shiny::div(class = "proto-hint", paste("Showing the first 4 of", length(sh), "sheets."))) }, error = function(e) shiny::div(class = "proto-hint", "This workbook cannot be shown here. Use Download.")))
      shiny::div(class = "proto-hint", "This file type cannot be shown in the page. Use Download to open it in its own program.")
    }
    show_file <- function(i) {
      ff <- folder_files(); x <- ff$x; fl <- ff$files; if (is.null(fl) || i < 1L || i > nrow(fl)) return()
      view_i(i); name <- fl$name[i]; full <- file.path(protocol_fs(protocol_folder(x)), name)
      dl <- serve_file(full, name, inline = FALSE)
      shiny::showModal(shiny::modalDialog(size = "xl", easyClose = TRUE, class = "proto-view-modal",
        title = shiny::div(class = "proto-view-title", shiny::span(class = "proto-view-name", name), shiny::span(class = "proto-view-pos", paste0(i, " / ", nrow(fl)))),
        shiny::div(class = "proto-view-body", view_content(x, name)),
        footer = shiny::tagList(
          shiny::actionButton(ns("view_prev"), "← Previous", class = "btn-light"), shiny::actionButton(ns("view_next"), "Next →", class = "btn-light"),
          shiny::tags$a(href = dl, class = "btn btn-light", download = basename(name), "Download"),
          shiny::tags$button(type = "button", class = "btn btn-light", onclick = sprintf("navigator.clipboard&&navigator.clipboard.writeText(%s)", jsonlite::toJSON(paste0(protocol_folder(x), "\\", gsub("/", "\\\\", name)), auto_unbox = TRUE)), "Copy path"),
          shiny::modalButton("Close"))))
    }
    shiny::observeEvent(input$view_file, show_file(as.integer(input$view_file)))
    shiny::observeEvent(input$view_next, { n <- nrow(folder_files()$files); show_file(if (view_i() >= n) 1L else view_i() + 1L) })
    shiny::observeEvent(input$view_prev, { n <- nrow(folder_files()$files); show_file(if (view_i() <= 1L) n else view_i() - 1L) })

    category_input <- function(selected = "") shiny::selectizeInput(ns("f_cat"), "Category", unique(c(selected[nzchar(selected)], PROTOCOL_CATEGORIES)), selected = selected, options = list(create = TRUE, placeholder = "Choose or type a category"), width = "100%")
    deny <- function() { shiny::showNotification("You do not have permission to change protocols.", type = "error"); FALSE }

    shiny::observeEvent(input$import_open, {
      if (!can_manage()) return(deny())
      shiny::showModal(shiny::modalDialog(title = "Import a Word protocol", easyClose = TRUE, size = "m",
        shiny::fileInput(ns("f_file"), "Word file (.docx)", accept = ".docx", width = "100%"),
        shiny::textInput(ns("f_title"), "Title", width = "100%"), category_input(),
        shiny::textInput(ns("f_owner"), "Owner", value = actor(), width = "100%"),
        shiny::textInput(ns("f_source"), "Reference path on the NAS (optional)", placeholder = paste0(PROTOCOL_SOURCE_ROOT, "\\...\\file.docx"), width = "100%"),
        shiny::textInput(ns("f_note"), "Change note", value = "Initial version", width = "100%"),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("import_ok"), "Import", class = "btn-primary"))))
    })
    shiny::observeEvent(input$import_ok, {
      if (!can_manage()) return(deny())
      f <- input$f_file; title <- trimws(input$f_title %||% "")
      if (is.null(f) || !grepl("[.]docx$", f$name, ignore.case = TRUE)) return(shiny::showNotification("Choose a Word file (.docx).", type = "error"))
      if (!nzchar(title)) return(shiny::showNotification("Enter a title.", type = "error"))
      res <- tryCatch({ html <- protocols_convert_docx(f$datapath); TRUE }, error = function(e) { shiny::showNotification(conditionMessage(e), type = "error", duration = 12); FALSE })
      if (!isTRUE(res)) return()
      doc <- protocols_next_no(); ver <- "1.0"
      fdate <- protocols_docx_created(f$datapath); if (is.na(fdate)) fdate <- today()
      protocol_body_write(doc, "v1.0.html", html)
      protocol_write(list(doc_no = doc, title = title, category = trimws(input$f_cat %||% ""), owner = trimws(input$f_owner %||% ""),
        source_path = protocol_unc(input$f_source %||% ""), retired = FALSE, created = fdate,
        versions = list(list(version = ver, status = "Draft", file = "v1.0.html", date = fdate, author = actor(), change_note = trimws(input$f_note %||% "Initial version"),
          reviewed_by = "", reviewed_date = "", review_note = "", approved_by = "", approved_date = "", effective_date = ""))))
      audit("Protocol imported", doc, "Version", "", ver, paste0(title, " (from ", f$name, ")"))
      shiny::removeModal(); bump(); current(doc); shiny::showNotification(paste0(doc, " imported as a draft. Record the review, then approve it."), type = "message")
    })

    shiny::observeEvent(input$edit_open, {
      if (!can_manage()) return(deny()); x <- protocol_read(current())
      shiny::showModal(shiny::modalDialog(title = paste("Edit details -", x$doc_no), easyClose = TRUE, size = "m",
        shiny::textInput(ns("f_title"), "Title", value = x$title, width = "100%"), category_input(x$category %pnull% ""),
        shiny::textInput(ns("f_owner"), "Owner", value = x$owner %pnull% "", width = "100%"),
        shiny::textInput(ns("f_source"), "Reference file on the NAS", value = protocol_unc(x$source_path), width = "100%"),
        shiny::textInput(ns("f_folder"), "Protocol folder on the NAS (all files are listed)", value = protocol_unc(x$folder %pnull% ""), placeholder = "Leave empty to use the folder of the reference file", width = "100%"),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("edit_ok"), "Save", class = "btn-primary"))))
    })
    shiny::observeEvent(input$edit_ok, {
      if (!can_manage()) return(deny()); x <- protocol_read(current()); t <- trimws(input$f_title %||% "")
      if (!nzchar(t)) return(shiny::showNotification("Enter a title.", type = "error"))
      for (f in c("title", "category", "owner", "source_path", "folder")) {
        new <- trimws(switch(f, title = t, category = input$f_cat %||% "", owner = input$f_owner %||% "", source_path = protocol_unc(input$f_source %||% ""), folder = protocol_unc(input$f_folder %||% "")))
        if (!identical(new, x[[f]] %pnull% "")) { audit("Protocol details changed", x$doc_no, f, x[[f]] %pnull% "", new); x[[f]] <- new }
      }
      protocol_write(x); shiny::removeModal(); bump()
    })

    shiny::observeEvent(input$newver_open, {
      if (!can_manage()) return(deny())
      shiny::showModal(shiny::modalDialog(title = "New version from a Word file", easyClose = TRUE, size = "m",
        shiny::fileInput(ns("f_file"), "Word file (.docx)", accept = ".docx", width = "100%"),
        shiny::radioButtons(ns("f_major"), NULL, c("Small change (1.0 to 1.1)" = "minor", "Major change (1.1 to 2.0)" = "major"), inline = TRUE),
        shiny::textInput(ns("f_note"), "What changed?", width = "100%"),
        shiny::div(class = "proto-hint", "The new version starts as a Draft. The current approved version stays in use until the new one is approved."),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("newver_ok"), "Create version", class = "btn-primary"))))
    })
    shiny::observeEvent(input$newver_ok, {
      if (!can_manage()) return(deny()); x <- protocol_read(current()); f <- input$f_file; note <- trimws(input$f_note %||% "")
      if (is.null(f) || !grepl("[.]docx$", f$name, ignore.case = TRUE)) return(shiny::showNotification("Choose a Word file (.docx).", type = "error"))
      if (!nzchar(note)) return(shiny::showNotification("Describe what changed.", type = "error"))
      latest <- protocol_versions(x); latest <- latest[[length(latest)]]
      if (identical(latest$status, "Draft")) return(shiny::showNotification("The latest version is still a draft. Approve it first, or retire the protocol.", type = "error"))
      res <- tryCatch({ html <- protocols_convert_docx(f$datapath); TRUE }, error = function(e) { shiny::showNotification(conditionMessage(e), type = "error", duration = 12); FALSE })
      if (!isTRUE(res)) return()
      fdate <- protocols_docx_created(f$datapath); if (is.na(fdate)) fdate <- today()
      ver <- protocol_next_version(x, identical(input$f_major, "major")); file <- paste0("v", ver, ".html")
      protocol_body_write(x$doc_no, file, html)
      x$versions[[length(x$versions) + 1L]] <- list(version = ver, status = "Draft", file = file, date = fdate, author = actor(), change_note = note,
        reviewed_by = "", reviewed_date = "", review_note = "", approved_by = "", approved_date = "", effective_date = "")
      protocol_write(x); audit("Protocol new version", x$doc_no, "Version", latest$version, ver, note)
      shiny::removeModal(); bump(); shiny::updateSelectInput(session, "ver", selected = ver)
    })

    set_latest <- function(fn, action, field, new) {
      x <- protocol_read(current()); i <- length(x$versions); x$versions[[i]] <- fn(x$versions[[i]]); protocol_write(x)
      audit(action, x$doc_no, field, "", new, paste0("Version ", x$versions[[i]]$version)); bump()
    }
    summary_box <- function(x, v, reviewed = FALSE) shiny::div(class = "proto-sum",
      shiny::div(class = "proto-sum-t", paste0(x$doc_no, "  v", v$version, " - ", x$title)),
      shiny::div(class = "proto-sum-r", shiny::span("Written by"), paste(c(v$author %pnull% "-", v$date %pnull% "")[1:2], collapse = " \u00b7 ")),
      if (nzchar(v$change_note %pnull% "")) shiny::div(class = "proto-sum-r", shiny::span("Change"), v$change_note),
      if (reviewed) shiny::div(class = "proto-sum-r", shiny::span("Reviewed by"), paste(c(v$reviewed_by, v$reviewed_date)[nzchar(c(v$reviewed_by, v$reviewed_date))], collapse = " \u00b7 ")),
      if (reviewed && nzchar(v$review_note %pnull% "")) shiny::div(class = "proto-sum-r", shiny::span("Comment"), v$review_note))
    shiny::observeEvent(input$review_open, {
      if (!can_manage()) return(deny()); x <- protocol_read(current()); v <- x$versions[[length(x$versions)]]
      shiny::showModal(shiny::modalDialog(title = "Record review", easyClose = TRUE, size = "m",
        summary_box(x, v),
        shiny::p(class = "proto-hint", "Confirms that you read this version and it matches the lab procedure."),
        shiny::textInput(ns("f_note"), "Comment (optional)", width = "100%"),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("review_ok"), "Record review", class = "btn-primary"))))
    })
    shiny::observeEvent(input$review_ok, {
      if (!can_manage()) return(deny()); who <- actor(); note <- trimws(input$f_note %||% "")
      set_latest(function(v) { v$reviewed_by <- who; v$reviewed_date <- today(); v$review_note <- note; v }, "Protocol reviewed", "Reviewed by", who)
      shiny::removeModal()
    })
    shiny::observeEvent(input$approve_open, {
      if (!can_approve()) return(deny()); x <- protocol_read(current()); v <- x$versions[[length(x$versions)]]
      if (!nzchar(v$reviewed_by %pnull% "")) return(shiny::showNotification("Record the review first.", type = "error"))
      shiny::showModal(shiny::modalDialog(title = paste("Approve", x$doc_no, "v", v$version), easyClose = TRUE, size = "m",
        summary_box(x, v, reviewed = TRUE),
        shiny::p(class = "proto-hint", "The version becomes the one everyone sees, effective today. Any earlier approved version is kept as an older version."),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("approve_ok"), "Approve", class = "btn-primary"))))
    })
    shiny::observeEvent(input$approve_ok, {
      if (!can_approve()) return(deny()); who <- actor(); x <- protocol_read(current())
      i <- length(x$versions); v <- x$versions[[i]]
      if (!nzchar(v$reviewed_by %pnull% "")) return(shiny::showNotification("Record the review first.", type = "error"))
      for (k in seq_along(x$versions)) if (identical(x$versions[[k]]$status, "Approved")) x$versions[[k]]$status <- "Superseded"
      v$status <- "Approved"; v$approved_by <- who; v$approved_date <- today(); v$effective_date <- today(); x$versions[[i]] <- v
      protocol_write(x); audit("Protocol approved", x$doc_no, "Version", "", v$version, who); shiny::removeModal(); bump()
      shiny::updateSelectInput(session, "ver", selected = v$version)
    })
    # Admin: correct any version's record (dates, people, status)
    shiny::observeEvent(input$rec_open, {
      if (!can_approve()) return(deny()); x <- protocol_read(current()); vs <- protocol_versions(x)
      shiny::showModal(shiny::modalDialog(title = paste("Edit record -", x$doc_no), easyClose = TRUE, size = "m",
        shiny::selectInput(ns("r_ver"), "Version", vapply(vs, function(z) z$version, ""), selected = vs[[length(vs)]]$version, width = "100%"),
        shiny::uiOutput(ns("r_fields")),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("rec_ok"), "Save record", class = "btn-primary"))))
    })
    people_choices <- function(cur = "") {
      d <- tryCatch(inventory_user_directory(get_sheet(store, "User_Access")), error = function(e) NULL)
      lab <- if (!is.null(d) && nrow(d)) paste0(d$name, " (", d$id, ")") else character()
      cur <- trimws(cur %||% "")
      if (nzchar(cur) && !is.null(d) && nrow(d) && tolower(cur) %in% d$id) cur <- lab[match(tolower(cur), d$id)]
      list(choices = c("", unique(c(cur[nzchar(cur)], lab))), selected = cur)
    }
    person_in <- function(id, label, cur) { pc <- people_choices(cur); shiny::selectInput(ns(id), label, pc$choices, selected = pc$selected, width = "100%") }
    date_in <- function(id, label, cur) {
      d <- suppressWarnings(as.Date(cur %||% "", format = "%Y-%m-%d"))
      suppressWarnings(shiny::dateInput(ns(id), label, value = if (is.na(d)) NA else d, format = "yyyy-mm-dd", autoclose = TRUE, width = "100%"))
    }
    output$r_fields <- shiny::renderUI({
      shiny::req(input$r_ver, current()); x <- protocol_read(current())
      v <- Filter(function(z) identical(z$version, input$r_ver), protocol_versions(x)); shiny::req(length(v)); v <- v[[1]]
      g <- function(k) v[[k]] %pnull% ""
      shiny::tagList(
        shiny::fluidRow(shiny::column(6, date_in("r_date", "Date", g("date"))), shiny::column(6, person_in("r_author", "Author", g("author")))),
        shiny::textInput(ns("r_note"), "Change", g("change_note"), width = "100%"),
        shiny::fluidRow(shiny::column(6, person_in("r_rby", "Reviewed by", g("reviewed_by"))), shiny::column(6, date_in("r_rdate", "Review date", g("reviewed_date")))),
        shiny::textInput(ns("r_rnote"), "Review comment", g("review_note"), width = "100%"),
        shiny::fluidRow(shiny::column(6, person_in("r_aby", "Approved by", g("approved_by"))), shiny::column(6, date_in("r_adate", "Approval / effective date", g("approved_date")))),
        shiny::selectInput(ns("r_status"), "Status", c("Draft", "Approved", "Superseded"), selected = g("status"), width = "100%"))
    })
    shiny::observeEvent(input$rec_ok, {
      if (!can_approve()) return(deny()); x <- protocol_read(current()); ver <- input$r_ver
      i <- which(vapply(x$versions, function(z) identical(z$version, ver), NA)); if (!length(i)) return()
      dts <- vapply(list(input$r_date, input$r_rdate, input$r_adate), function(z) if (length(z) && !is.na(z)) as.character(z) else "", "")
      if (any(nzchar(trimws(dts)) & !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", trimws(dts)))) return(shiny::showNotification("Dates must be written as YYYY-MM-DD.", type = "error"))
      v <- x$versions[[i]]; old <- paste(v$date, v$author, v$reviewed_by, v$approved_by, v$status, sep = " | ")
      dd <- function(z) if (length(z) && !is.na(z)) as.character(z) else ""; v$date <- dd(input$r_date); v$author <- trimws(input$r_author); v$change_note <- trimws(input$r_note)
      v$reviewed_by <- trimws(input$r_rby); v$reviewed_date <- dd(input$r_rdate); v$review_note <- trimws(input$r_rnote)
      v$approved_by <- trimws(input$r_aby); v$approved_date <- dd(input$r_adate); v$effective_date <- if (nzchar(v$approved_date)) v$approved_date else ""
      v$status <- input$r_status
      if (identical(v$status, "Approved")) for (k in seq_along(x$versions)) if (k != i && identical(x$versions[[k]]$status, "Approved")) x$versions[[k]]$status <- "Superseded"
      x$versions[[i]] <- v; protocol_write(x)
      audit("Protocol record edited", x$doc_no, "Version record", old, paste(v$date, v$author, v$reviewed_by, v$approved_by, v$status, sep = " | "), paste0("Version ", ver))
      shiny::removeModal(); bump()
    })

    shiny::observeEvent(input$retire, {
      if (!can_manage()) return(deny()); x <- protocol_read(current()); x$retired <- !isTRUE(x$retired); protocol_write(x)
      audit(if (isTRUE(x$retired)) "Protocol retired" else "Protocol restored", x$doc_no); bump()
    })
  })
}
