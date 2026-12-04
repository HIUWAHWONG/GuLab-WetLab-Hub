# Settings > Data > Upgrade: install an upgrade package (a zip with the new app files) without touching data.
# Before anything is replaced the current program files are copied to backups/app_versions/, so the previous version can be restored.

GULAB_UPGRADE_PROTECTED <- c("data", "logs", "backups", ".git", "_old_files")
gulab_upgrade_protected <- function(rel) {
  rel <- gsub("\\\\", "/", rel); top <- strsplit(rel, "/", fixed = TRUE)[[1]][1]
  top %in% GULAB_UPGRADE_PROTECTED || grepl("^tools/pandoc/", rel) || identical(rel, "upgrade_remove.txt")
}
gulab_version_parts <- function(v) { p <- suppressWarnings(as.integer(strsplit(trimws(v), ".", fixed = TRUE)[[1]])); p[is.na(p)] <- 0L; c(p, 0L, 0L, 0L)[1:3] }
gulab_version_newer <- function(new, cur) { a <- gulab_version_parts(new); b <- gulab_version_parts(cur); for (i in 1:3) if (a[i] != b[i]) return(a[i] > b[i]); FALSE }
gulab_current_version <- function() tryCatch(trimws(readLines(file.path(APP_ROOT, "VERSION"), n = 1L, warn = FALSE)), error = function(e) "?")
gulab_backup_dir <- function() file.path(APP_ROOT, "backups", "app_versions")

gulab_upgrade_inspect <- function(zip) {
  ent <- tryCatch(utils::unzip(zip, list = TRUE), error = function(e) NULL)
  if (is.null(ent) || !nrow(ent)) stop("This file is not a valid update package (zip).")
  nm <- gsub("\\\\", "/", ent$Name)
  if (any(grepl("(^|/)\\.\\.(/|$)|^/|^[A-Za-z]:", nm))) stop("The package contains unsafe file paths, so it was not opened.")
  app <- nm[grepl("(^|/)app\\.R$", nm)]
  if (!length(app)) stop("This is not a GuLab update package (app.R was not found).")
  app <- app[order(nchar(app))][1]; prefix <- sub("app\\.R$", "", app)
  if (length(strsplit(sub("/$", "", prefix), "/", fixed = TRUE)[[1]]) > 1L) stop("Unexpected folder layout in the package.")
  tmp <- tempfile("gulabupg"); dir.create(tmp)
  utils::unzip(zip, exdir = tmp)
  root <- if (nzchar(prefix)) file.path(tmp, sub("/$", "", prefix)) else tmp
  vf <- file.path(root, "VERSION")
  if (!file.exists(vf)) stop("This package has no VERSION file.")
  ver <- trimws(readLines(vf, n = 1L, warn = FALSE))
  if (!grepl("^[0-9]+([.][0-9]+){1,2}$", ver)) stop("The package version looks wrong: ", ver)
  files <- list.files(root, recursive = TRUE, all.files = TRUE, full.names = FALSE, no.. = TRUE)
  keep <- files[!vapply(files, gulab_upgrade_protected, TRUE)]
  for (f in keep[grepl("[.]R$", keep)]) tryCatch(parse(text = site_apply_tokens(paste(readLines(file.path(root, f), warn = FALSE, encoding = "UTF-8"), collapse = "\n")), keep.source = FALSE), error = function(e) stop("The package is damaged (", f, " does not load). Nothing was changed."))
  notes <- character()
  cl <- file.path(root, "CHANGELOG.md")
  if (file.exists(cl)) {
    x <- readLines(cl, warn = FALSE, encoding = "UTF-8"); h <- grep("^## ", x)
    if (length(h)) { end <- if (length(h) > 1L) h[2] - 1L else length(x); b <- x[(h[1] + 1L):end]; notes <- utils::head(sub("^[-*] +", "", b[grepl("^[-*] ", b)]), 8L) }
  }
  remove <- character(); rf <- file.path(root, "upgrade_remove.txt")
  if (file.exists(rf)) { remove <- trimws(readLines(rf, warn = FALSE)); remove <- remove[nzchar(remove) & !grepl("(^|/)\\.\\.(/|$)|^/|^[A-Za-z]:", remove)]; remove <- remove[!vapply(remove, gulab_upgrade_protected, TRUE)] }
  list(tmp = tmp, root = root, version = ver, files = keep, remove = remove, notes = notes,
       n_new = sum(!file.exists(file.path(APP_ROOT, keep))), n_replace = sum(file.exists(file.path(APP_ROOT, keep))))
}

gulab_copy_one <- function(from, to) {
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  if (!isTRUE(file.copy(from, to, overwrite = TRUE))) stop("Could not write ", to)
  invisible(TRUE)
}
gulab_upgrade_restore_from <- function(bk) {
  files <- list.files(bk, recursive = TRUE, all.files = TRUE, full.names = FALSE, no.. = TRUE)
  files <- files[!files %in% c("_added.txt", "_version.txt", "_removed.txt")]
  for (f in files) gulab_copy_one(file.path(bk, f), file.path(APP_ROOT, f))
  af <- file.path(bk, "_added.txt")
  if (file.exists(af)) for (f in trimws(readLines(af, warn = FALSE))) if (nzchar(f) && !gulab_upgrade_protected(f)) unlink(file.path(APP_ROOT, f))
  invisible(length(files))
}
gulab_upgrade_install <- function(insp) {
  cur <- gulab_current_version(); stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  bk <- file.path(gulab_backup_dir(), paste0("v", cur, "_", stamp)); dir.create(bk, recursive = TRUE, showWarnings = FALSE)
  added <- character()
  touched <- unique(c(insp$files, insp$remove))
  for (f in touched) { dest <- file.path(APP_ROOT, f); if (file.exists(dest)) gulab_copy_one(dest, file.path(bk, f)) else if (f %in% insp$files) added <- c(added, f) }
  writeLines(added, file.path(bk, "_added.txt")); writeLines(cur, file.path(bk, "_version.txt"))
  ok <- tryCatch({
    for (f in insp$files) gulab_copy_one(file.path(insp$root, f), file.path(APP_ROOT, f))
    for (f in insp$remove) unlink(file.path(APP_ROOT, f))
    TRUE
  }, error = function(e) { try(gulab_upgrade_restore_from(bk), silent = TRUE); conditionMessage(e) })
  if (!isTRUE(ok)) stop("The update failed and the previous files were put back. ", ok)
  old <- sort(list.dirs(gulab_backup_dir(), recursive = FALSE, full.names = TRUE), decreasing = TRUE)
  if (length(old) > 6L) unlink(old[-seq_len(6L)], recursive = TRUE)
  tryCatch({ dir.create(file.path(APP_ROOT, "logs"), showWarnings = FALSE); cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " upgraded ", cur, " -> ", insp$version, " (", length(insp$files), " files)\n", file = file.path(APP_ROOT, "logs", "upgrade.log"), append = TRUE) }, error = function(e) NULL)
  invisible(bk)
}
gulab_upgrade_backups <- function() {
  d <- list.dirs(gulab_backup_dir(), recursive = FALSE, full.names = TRUE); d <- d[file.exists(file.path(d, "_version.txt"))]
  if (!length(d)) return(NULL)
  d <- sort(d, decreasing = TRUE)[1]; nm <- basename(d)
  list(dir = d, version = trimws(readLines(file.path(d, "_version.txt"), n = 1L, warn = FALSE)), when = sub("^v[^_]+_([0-9]{4})([0-9]{2})([0-9]{2})_([0-9]{2})([0-9]{2}).*$", "\\1-\\2-\\3 \\4:\\5", nm))
}
# Starts the program again a few seconds after this copy has stopped (Windows). The watchdog also starts it if this does not work.
gulab_restart_app <- function() {
  logf <- file.path(APP_ROOT, "logs", "restart.log")
  note <- function(...) tryCatch({ dir.create(dirname(logf), showWarnings = FALSE); cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " ", ..., "\n", sep = "", file = logf, append = TRUE) }, error = function(e) NULL)
  vbs <- file.path(APP_ROOT, "tools", "Start_GuLab_Hidden.vbs")
  if (.Platform$OS.type == "windows" && file.exists(vbs)) {
    port <- suppressWarnings(as.integer(Sys.getenv("GULAB_PORT", "80"))); if (is.na(port)) port <- 80L
    bat <- file.path(APP_ROOT, "logs", "restart_gulab.bat")
    lines <- c("@echo off", "setlocal",
      sprintf('cd /d "%s"', normalizePath(APP_ROOT, winslash = "\\")),
      'echo %date% %time% restart helper started >> logs\\restart.log',
      "set N=0", ":wait",
      sprintf('netstat -ano | findstr /R /C:":%d .*LISTENING" >nul', port),
      "if errorlevel 1 goto go", "set /a N+=1", "if %N% GEQ 40 goto go", "ping -n 2 127.0.0.1 >nul", "goto wait", ":go",
      "ping -n 3 127.0.0.1 >nul",
      'echo %date% %time% port free (waited %N% s), starting GuLab >> logs\\restart.log',
      'wscript.exe "tools\\Start_GuLab_Hidden.vbs"')
    ok <- tryCatch({ writeLines(lines, bat, useBytes = TRUE); TRUE }, error = function(e) { note("could not write restart helper: ", conditionMessage(e)); FALSE })
    if (ok) {
      # Start the helper through WMI so it is NOT a child of this R process: a child would be
      # killed together with R when R exits (that is why v1.3.6/1.3.7 stopped after "helper started").
      launcher <- file.path(APP_ROOT, "logs", "restart_launch.vbs")
      bw <- normalizePath(bat, winslash = "\\"); aw <- normalizePath(APP_ROOT, winslash = "\\")
      vb <- c('On Error Resume Next',
        'Set w = GetObject("winmgmts:\\\\.\\root\\cimv2:Win32_Process")',
        sprintf('rc = w.Create("cmd.exe /c ""%s""", "%s", Null, pid)', bw, aw),
        sprintf('Set f = CreateObject("Scripting.FileSystemObject").OpenTextFile("%s", 8, True)', normalizePath(logf, winslash = "\\", mustWork = FALSE)),
        'f.WriteLine Now & " WMI launch code " & rc & " pid " & pid', 'f.Close')
      r <- tryCatch({ writeLines(vb, launcher, useBytes = TRUE)
        system(paste0('wscript.exe //B //Nologo "', normalizePath(launcher, winslash = "\\"), '"'), wait = TRUE, invisible = TRUE) },
        error = function(e) { note("could not start restart helper: ", conditionMessage(e)); NA })
      note("restart requested; helper started (", as.character(r), ")")
    }
  } else note("restart requested; no Windows launcher found, only stopping this process")
  shiny::stopApp()
}

# Update straight from the public GitHub repository (code only; lab data never leaves this PC). The published version is the VERSION file on the main branch.
GULAB_GITHUB_REPO <- "HIUWAHWONG/GuLab-WetLab-Hub"
gulab_github_repo <- function() as.character(site_cfg("github_repo", GULAB_GITHUB_REPO))
gulab_github_branch <- function() as.character(site_cfg("github_branch", "main"))
gulab_github_latest <- function() {   # version of the published code on GitHub (its VERSION file), or an error message
  f <- tempfile(fileext = ".txt"); on.exit(unlink(f), add = TRUE)
  ok <- tryCatch({ utils::download.file(paste0("https://raw.githubusercontent.com/", gulab_github_repo(), "/", gulab_github_branch(), "/VERSION"), f, mode = "wb", quiet = TRUE); TRUE }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok || !file.exists(f)) stop("GitHub could not be reached from this PC. Check the network, or use the update package instead.")
  v <- trimws(readLines(f, n = 1L, warn = FALSE))
  if (!grepl("^[0-9]+([.][0-9]+){1,2}$", v)) stop("GitHub returned an unexpected version: ", substr(v, 1, 30))
  list(version = v)
}
gulab_github_download <- function() {
  f <- tempfile(fileext = ".zip")
  ok <- tryCatch({ utils::download.file(paste0("https://github.com/", gulab_github_repo(), "/archive/refs/heads/", gulab_github_branch(), ".zip"), f, mode = "wb", quiet = TRUE); TRUE }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok || !file.exists(f) || file.size(f) < 1000) stop("The update could not be downloaded from GitHub.")
  f
}

# Startup check: is a newer version published on GitHub? Cached for 6 hours per program run; any network problem just means "no notice".
.gulab_update_cache <- new.env(parent = emptyenv())
gulab_update_available <- function() {
  now <- as.numeric(Sys.time())
  if (!is.null(.gulab_update_cache$when) && now - .gulab_update_cache$when < 6 * 3600) return(.gulab_update_cache$ver)
  old <- options(timeout = 5); on.exit(options(old), add = TRUE)
  v <- tryCatch({ lat <- gulab_github_latest()$version; if (gulab_version_newer(lat, gulab_current_version())) lat else NULL }, error = function(e) NULL)
  .gulab_update_cache$when <- now; .gulab_update_cache$ver <- v
  v
}

gulab_upgrade_ui <- function(ns) {
  shiny::tagList(
    shiny::tags$head(shiny::tags$link(rel = "stylesheet", href = "protocols.css"), shiny::tags$script(shiny::HTML("Shiny.addCustomMessageHandler('gulab_restart',function(m){var o=document.createElement('div');o.style.cssText='position:fixed;inset:0;background:rgba(15,23,42,.82);color:#fff;z-index:99999;display:flex;flex-direction:column;align-items:center;justify-content:center;font:16px sans-serif;text-align:center';o.innerHTML='<div style=\"font-size:20px;font-weight:700;margin-bottom:8px\">Updated to '+m.version+'</div><div>Restarting GuLab... this page reloads by itself.</div>';document.body.appendChild(o);var t=0;setTimeout(function poll(){fetch('./',{cache:'no-store'}).then(function(r){if(r.ok&&t>0)location.reload();else{t++;t++;if(t==16){o.lastChild.innerHTML='Still restarting... If this page does not come back in a minute, double-click <b>START_HERE_GuLab_Inventory.bat</b> on the server computer. (Details: logs\\\\restart.log)';}setTimeout(poll,2500);}}).catch(function(){t++;setTimeout(poll,2500);});},9000);});"))),
    shiny::div(class = "settings-info-note", "Pick the update package (.zip) from the lab software owner: it installs and restarts by itself. Your data, logs and backups are never changed. The current program files are saved first, so you can roll back."),
    shiny::uiOutput(ns("upgrade_panel")))
}
gulab_upgrade_server <- function(input, output, session, store) {
  ns <- session$ns
  insp <- shiny::reactiveVal(NULL); err <- shiny::reactiveVal(NULL); result <- shiny::reactiveVal(NULL); rev <- shiny::reactiveVal(0L)
  can <- function() has_permission(store, "Manage Users")
  actor <- function() tryCatch(as.character(audit_actor(store)), error = function(e) "")
  shiny::observeEvent(input$upg_file, {
    f <- input$upg_file; err(NULL); result(NULL); insp(NULL)
    if (!can()) return(err("Only a Super Admin can install updates."))
    r <- tryCatch(gulab_upgrade_inspect(f$datapath), error = function(e) { err(conditionMessage(e)); NULL })
    if (is.null(r)) return()
    if (!gulab_version_newer(r$version, gulab_current_version())) { err(paste0("This package is version ", r$version, ", which is not newer than the installed version ", gulab_current_version(), ".")); return() }
    cur <- gulab_current_version()
    out <- tryCatch({ gulab_upgrade_install(r); TRUE }, error = function(e) { err(conditionMessage(e)); FALSE })
    if (!isTRUE(out)) return()
    safe_append_audit_log(store, "Update installed", "Settings", r$version, field = "Version", old_value = cur, new_value = r$version, details = paste(length(r$files), "files"))
    result(list(version = r$version, from = cur, notes = r$notes, n = length(r$files)))
    session$sendCustomMessage("gulab_restart", list(version = r$version))
    later::later(function() gulab_restart_app(), 3)
  })
  shiny::observeEvent(input$upg_github, {
    err(NULL); result(NULL); insp(NULL)
    if (!can()) return(err("Only a Super Admin can install updates."))
    shiny::withProgress(message = "Checking GitHub...", value = 0.2, {
      cur <- gulab_current_version()
      lat <- tryCatch(gulab_github_latest(), error = function(e) { err(conditionMessage(e)); NULL }); if (is.null(lat)) return()
      if (!gulab_version_newer(lat$version, cur)) return(shiny::showNotification(paste0("Already up to date (version ", cur, ")."), type = "message"))
      shiny::setProgress(0.5, message = paste0("Downloading version ", lat$version, "..."))
      r <- tryCatch(gulab_upgrade_inspect(gulab_github_download()), error = function(e) { err(conditionMessage(e)); NULL }); if (is.null(r)) return()
      out <- tryCatch({ gulab_upgrade_install(r); TRUE }, error = function(e) { err(conditionMessage(e)); FALSE }); if (!isTRUE(out)) return()
      safe_append_audit_log(store, "Update installed", "Settings", r$version, field = "Version", old_value = cur, new_value = r$version, details = paste("GitHub,", length(r$files), "files"))
      result(list(version = r$version, from = cur, notes = r$notes, n = length(r$files)))
      session$sendCustomMessage("gulab_restart", list(version = r$version))
      later::later(function() gulab_restart_app(), 3)
    })
  })
  output$upgrade_panel <- shiny::renderUI({
    rev(); r <- insp(); e <- err(); res <- result(); bk <- gulab_upgrade_backups()
    shiny::tagList(
      section_card(paste0("Installed version: ", gulab_current_version()), NULL,
        if (!is.null(res)) shiny::div(class = "upg-done",
          shiny::tags$b(paste0("Updated ", res$from, " \u2192 ", res$version, " (", res$n, " files).")),
          shiny::p("GuLab is restarting. This page reloads by itself in about 20 seconds."),
          if (length(res$notes)) shiny::tagList(shiny::tags$div(class = "upg-notes-h", "What is new"), shiny::tags$ul(lapply(res$notes, shiny::tags$li))),
          shiny::actionButton(ns("upg_restart"), "Restart now", class = "btn-light"))
        else shiny::tagList(
          shiny::div(class = "upg-gh", shiny::actionButton(ns("upg_github"), "Update from GitHub", class = "btn-primary"), shiny::tags$small("Checks GitHub for a newer released version and installs it. No data is sent or changed.")),
          shiny::fileInput(ns("upg_file"), NULL, accept = ".zip", buttonLabel = "Choose update package and install", placeholder = "Pick the .zip - it installs and restarts by itself", width = "460px"),
          if (!is.null(e)) shiny::div(class = "upg-error", e))),
      if (!is.null(bk) && is.null(res)) section_card("Roll back", NULL,
        shiny::p(paste0("The files of version ", bk$version, " were saved on ", bk$when, ".")),
        shiny::actionButton(ns("upg_restore_open"), paste0("Roll back to version ", bk$version), class = "btn-light")))
  })
  shiny::observeEvent(input$upg_install, {
    r <- insp(); if (is.null(r)) return()
    if (!can()) return(shiny::showNotification("Only a Super Admin can install updates.", type = "error"))
    cur <- gulab_current_version()
    out <- tryCatch({ gulab_upgrade_install(r); TRUE }, error = function(e) { err(conditionMessage(e)); FALSE })
    if (!isTRUE(out)) return(insp(NULL))
    safe_append_audit_log(store, "Update installed", "Settings", r$version, field = "Version", old_value = cur, new_value = r$version, details = paste(length(r$files), "files"))
    result(list(version = r$version)); insp(NULL)
  })
  shiny::observeEvent(input$upg_restart, { if (can()) gulab_restart_app() })
  shiny::observeEvent(input$upg_restore_open, {
    bk <- gulab_upgrade_backups(); if (is.null(bk) || !can()) return()
    shiny::showModal(shiny::modalDialog(title = paste("Roll back to version", bk$version), easyClose = TRUE, size = "s",
      shiny::p("The program files return to the saved version. Data is not changed. GuLab restarts afterwards."),
      footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ns("upg_restore_ok"), "Roll back", class = "btn-primary"))))
  })
  shiny::observeEvent(input$upg_restore_ok, {
    bk <- gulab_upgrade_backups(); if (is.null(bk) || !can()) return(); shiny::removeModal()
    cur <- gulab_current_version()
    out <- tryCatch({ gulab_upgrade_restore_from(bk$dir); TRUE }, error = function(e) { err(conditionMessage(e)); FALSE })
    if (isTRUE(out)) { unlink(bk$dir, recursive = TRUE); safe_append_audit_log(store, "Update rolled back", "Settings", bk$version, field = "Version", old_value = cur, new_value = bk$version); result(list(version = bk$version)) }
    rev(rev() + 1L)
  })
}
