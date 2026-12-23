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
  files <- files[!files %in% c("_added.txt", "_version.txt", "_removed.txt", "_commit.txt")]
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
  old <- list.dirs(gulab_backup_dir(), recursive = FALSE, full.names = TRUE); old <- old[order(gulab_backup_key(old), decreasing = TRUE)]
  if (length(old) > 6L) unlink(old[-seq_len(6L)], recursive = TRUE)
  tryCatch({ dir.create(file.path(APP_ROOT, "logs"), showWarnings = FALSE); cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " upgraded ", cur, " -> ", insp$version, " (", length(insp$files), " files)\n", file = file.path(APP_ROOT, "logs", "upgrade.log"), append = TRUE) }, error = function(e) NULL)
  invisible(bk)
}
gulab_backup_key <- function(paths) sub("^.*_([0-9]{8}_[0-9]{6})$", "\\1", basename(paths))   # newest backup = latest timestamp, not highest version text
gulab_upgrade_backups <- function() {
  d <- list.dirs(gulab_backup_dir(), recursive = FALSE, full.names = TRUE); d <- d[file.exists(file.path(d, "_version.txt"))]
  if (!length(d)) return(NULL)
  d <- d[order(gulab_backup_key(d), decreasing = TRUE)][1]; nm <- basename(d)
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

# Is a newer version published on GitHub? Cached for 6 hours per program run (force = TRUE checks again). Any network problem is reported, never fatal.
.gulab_update_cache <- new.env(parent = emptyenv())
gulab_github_changelog_since <- function(cur, max_versions = 3L) {
  f <- tempfile(fileext = ".md"); on.exit(unlink(f), add = TRUE)
  ok <- tryCatch({ utils::download.file(paste0("https://raw.githubusercontent.com/", gulab_github_repo(), "/", gulab_github_branch(), "/CHANGELOG.md"), f, mode = "wb", quiet = TRUE); TRUE }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok || !file.exists(f)) return(list())
  L <- readLines(f, warn = FALSE, encoding = "UTF-8"); out <- list(); curv <- NULL
  for (ln in L) {
    m <- regmatches(ln, regexec("^##\\s+v([0-9]+(?:\\.[0-9]+){1,2})\\s*(?:\\(([^)]*)\\))?", ln, perl = TRUE))[[1]]
    if (length(m)) { curv <- m[2]; if (gulab_version_newer(curv, cur)) out[[curv]] <- list(version = curv, date = m[3], notes = character()) else curv <- NULL; next }
    if (!is.null(curv) && grepl("^- ", ln) && !grepl("^- Includes v", ln)) out[[curv]]$notes <- c(out[[curv]]$notes, sub("^- ", "", ln))
  }
  head(unname(out), max_versions)
}
gulab_update_check <- function(force = FALSE) {
  now <- as.numeric(Sys.time()); cur <- gulab_current_version()
  if (!force && !is.null(.gulab_update_cache$res) && identical(.gulab_update_cache$cur, cur) && now - .gulab_update_cache$when < 6 * 3600) return(.gulab_update_cache$res)
  old <- options(timeout = 6); on.exit(options(old), add = TRUE)
  res <- tryCatch({
    lat <- gulab_github_latest()$version
    if (gulab_version_newer(lat, cur)) list(status = "new", latest = lat, notes = tryCatch(gulab_github_changelog_since(cur), error = function(e) list()))
    else list(status = "ok", latest = lat)
  }, error = function(e) list(status = "error", msg = conditionMessage(e)))
  res$checked <- Sys.time()
  .gulab_update_cache$res <- res; .gulab_update_cache$when <- now; .gulab_update_cache$cur <- cur
  res
}
gulab_update_available <- function() { r <- tryCatch(gulab_update_check(), error = function(e) NULL); if (!is.null(r) && identical(r$status, "new")) r$latest else NULL }

gulab_upgrade_ui <- function(ns) {
  shiny::tagList(
    shiny::tags$head(shiny::tags$script(shiny::HTML("Shiny.addCustomMessageHandler('gulab_restart',function(m){var o=document.createElement('div');o.style.cssText='position:fixed;inset:0;background:rgba(15,23,42,.82);color:#fff;z-index:99999;display:flex;flex-direction:column;align-items:center;justify-content:center;font:16px sans-serif;text-align:center';o.innerHTML='<div style=\"font-size:20px;font-weight:700;margin-bottom:8px\">Updated to '+m.version+'</div><div>Restarting GuLab... this page reloads by itself.</div>';document.body.appendChild(o);var t=0;setTimeout(function poll(){fetch('./',{cache:'no-store'}).then(function(r){if(r.ok&&t>0)location.reload();else{t++;t++;if(t==16){o.lastChild.innerHTML='Still restarting... If this page does not come back in a minute, double-click <b>START_HERE_GuLab_Inventory.bat</b> on the server computer. (Details: logs\\\\restart.log)';}setTimeout(poll,2500);}}).catch(function(){t++;setTimeout(poll,2500);});},9000);});"))),
    shiny::uiOutput(ns("upgrade_panel")))
}
gulab_upgrade_server <- function(input, output, session, store) {
  ns <- session$ns
  insp <- shiny::reactiveVal(NULL); err <- shiny::reactiveVal(NULL); result <- shiny::reactiveVal(NULL); rev <- shiny::reactiveVal(0L)
  can <- function() policy_allows(store, "users.manage")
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
  upd <- shiny::reactiveVal(NULL)
  shiny::observe({ if (is.null(upd())) { r <- gulab_update_check(); upd(r); setv <- shiny::isolate(store$update_ver_set); if (is.function(setv)) setv(if (identical(r$status, "new")) r$latest else NULL) } })
  shiny::observeEvent(input$upg_check, {
    r <- shiny::withProgress(message = "Checking GitHub...", value = 0.4, gulab_update_check(force = TRUE)); upd(r); err(NULL)
    setv <- shiny::isolate(store$update_ver_set); if (is.function(setv)) setv(if (identical(r$status, "new")) r$latest else NULL)
  })
  output$upgrade_panel <- shiny::renderUI({
    rev(); r <- insp(); e <- err(); res <- result(); bk <- gulab_upgrade_backups(); u <- upd(); cur <- gulab_current_version()
    when <- if (!is.null(u$checked)) format(u$checked, "%I:%M %p") else ""
    hero <- if (!is.null(res)) shiny::div(class = "upg-hero is-ok",
        shiny::div(class = "upg-ico", "\u2713"),
        shiny::div(class = "upg-main", shiny::tags$h3(paste0("Updated ", res$from, " \u2192 ", res$version)),
          shiny::p(class = "upg-sub", paste0(res$n, " files installed. GuLab is restarting; this page reloads by itself in about 20 seconds.")),
          if (length(res$notes)) shiny::tags$ul(class = "upg-notes", lapply(res$notes, shiny::tags$li))),
        shiny::actionButton(ns("upg_restart"), "Restart now", class = "btn-light upg-btn"))
      else if (is.null(u)) shiny::div(class = "upg-hero", shiny::div(class = "upg-ico", "\u21BB"), shiny::div(class = "upg-main", shiny::tags$h3("Checking for updates...")))
      else if (identical(u$status, "new")) shiny::div(class = "upg-hero is-new",
        shiny::div(class = "upg-ico", "\u2191"),
        shiny::div(class = "upg-main", shiny::tags$h3(paste0("Version ", u$latest, " is available")),
          shiny::p(class = "upg-sub", paste0("Installed: ", cur, "  \u00B7  checked ", when, "  \u00B7  one click installs it and restarts GuLab. Your data is never changed; you can roll back."))),
        shiny::div(class = "upg-acts", shiny::actionButton(ns("upg_github"), paste0("Update to ", u$latest), class = "btn-primary upg-btn"), shiny::actionLink(ns("upg_check"), "Check again", class = "upg-link")))
      else if (identical(u$status, "ok")) shiny::div(class = "upg-hero is-ok",
        shiny::div(class = "upg-ico", "\u2713"),
        shiny::div(class = "upg-main", shiny::tags$h3("GuLab is up to date"), shiny::p(class = "upg-sub", paste0("Version ", cur, "  \u00B7  checked ", when, "  \u00B7  GuLab also checks by itself every time an administrator signs in."))),
        shiny::actionButton(ns("upg_check"), "Check again", class = "btn-light upg-btn"))
      else shiny::div(class = "upg-hero is-warn",
        shiny::div(class = "upg-ico", "!"),
        shiny::div(class = "upg-main", shiny::tags$h3("Could not check for updates"), shiny::p(class = "upg-sub", u$msg)),
        shiny::actionButton(ns("upg_check"), "Try again", class = "btn-light upg-btn"))
    notes <- if (is.null(res) && !is.null(u) && identical(u$status, "new") && length(u$notes)) shiny::div(class = "upg-whatsnew",
      shiny::tags$div(class = "upg-notes-h", "What is new"),
      lapply(head(u$notes, 2L), function(n) shiny::tagList(shiny::tags$div(class = "upg-ver", paste0("v", n$version, if (!is.null(n$date) && nzchar(n$date)) paste0("  \u00B7  ", n$date) else "")), shiny::tags$ul(class = "upg-notes", lapply(head(n$notes, 3L), shiny::tags$li)))))
    shiny::tagList(
      hero, notes,
      if (!is.null(e)) shiny::div(class = "upg-error", e),
      shiny::div(class = "upg-auto", shiny::checkboxInput(ns("auto_enabled"), "Update automatically when nobody is working", value = isTRUE(gulab_auto_cfg()$enabled), width = "100%"),
        shiny::div(class = "upg-sub", { c2 <- gulab_auto_cfg(); if (nzchar(c2$last_checked)) paste0("Last automatic check ", c2$last_checked, ": ", c2$last_result) else "It checks every few hours, only when no form is open and nobody else is signed in. Turn this off to update by hand only." })),
            if (is.null(res)) shiny::tags$details(class = "upg-pkg", shiny::tags$summary("Install from a package file instead"),
        shiny::fileInput(ns("upg_file"), NULL, accept = ".zip", buttonLabel = "Choose package (.zip) and install", placeholder = "It installs and restarts by itself", width = "100%")),
      if (!is.null(bk) && is.null(res)) shiny::div(class = "upg-rb",
        shiny::div(class = "upg-rb-t", shiny::tags$b("Roll back"), shiny::span(paste0("  Version ", bk$version, " was saved on ", bk$when, ". Program files only; data is not changed."))),
        shiny::actionButton(ns("upg_restore_open"), paste0("Roll back to ", bk$version), class = "btn-light upg-btn-sm")))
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
  shiny::observeEvent(input$auto_enabled, {
    if (!can()) return(shiny::showNotification("Only a Super Admin can change automatic updates.", type = "error"))
    c2 <- gulab_auto_cfg(); if (identical(isTRUE(input$auto_enabled), isTRUE(c2$enabled))) return(); c2$enabled <- isTRUE(input$auto_enabled); if (c2$enabled) c2$skip_version <- ""
    gulab_auto_cfg_save(c2); safe_append_audit_log(store, "Automatic update setting", "Settings", "auto_update", field = "Enabled", old_value = as.character(!c2$enabled), new_value = as.character(c2$enabled))
  }, ignoreInit = TRUE)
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
    if (isTRUE(out)) { try({ c2 <- gulab_auto_cfg(); c2$skip_version <- cur; gulab_auto_cfg_save(c2) }, silent = TRUE); unlink(bk$dir, recursive = TRUE); safe_append_audit_log(store, "Update rolled back", "Settings", bk$version, field = "Version", old_value = cur, new_value = bk$version); result(list(version = bk$version)) }
    rev(rev() + 1L)
  })
}

# ======================================================================================================================
# Silent automatic update (v1.4.48). Safe by construction:
#  * only when no form is open or unsaved in this session AND this is the only browser session on the program (nobody else loses work);
#  * only a fast-forward of the configured remote's main branch (git), or - on a PC that is not a git clone - the same verified GitHub
#    download the Update button uses; never a merge, never a force, never when tracked files were changed locally;
#  * every R file of the new version must parse before anything is replaced; the files that change are saved to backups/app_versions/
#    (the Roll back button restores them);
#  * a boot guard (R/boot_guard.R) restores them and switches the feature off if the new version cannot start;
#  * a Super Admin can switch it off (Settings > Data > Upgrade), and a rolled-back version is never installed again by itself.
# ======================================================================================================================
gulab_auto_cfg_path <- function() file.path(DATA_ROOT, "system", "auto_update.json")
gulab_auto_cfg <- function() {
  d <- list(enabled = TRUE, check_minutes = 360, skip_version = "", git_remote = "origin", last_checked = "", last_result = "")
  f <- gulab_auto_cfg_path()
  if (file.exists(f)) { o <- tryCatch(jsonlite::fromJSON(f, simplifyVector = TRUE), error = function(e) list()); for (k in intersect(names(o), names(d))) d[[k]] <- o[[k]] }
  d$enabled <- isTRUE(as.logical(d$enabled)); d$check_minutes <- max(5, suppressWarnings(as.numeric(d$check_minutes))); if (!is.finite(d$check_minutes)) d$check_minutes <- 360
  d
}
gulab_auto_cfg_save <- function(cfg) { f <- gulab_auto_cfg_path(); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); writeLines(jsonlite::toJSON(cfg, auto_unbox = TRUE, pretty = TRUE), f, useBytes = TRUE); invisible(TRUE) }
gulab_auto_log <- function(...) tryCatch({ dir.create(file.path(APP_ROOT, "logs"), showWarnings = FALSE); cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " ", ..., "\n", sep = "", file = file.path(APP_ROOT, "logs", "upgrade.log"), append = TRUE) }, error = function(e) NULL)
gulab_git <- function(args, root = APP_ROOT, timeout = 90) {
  git <- Sys.which("git"); if (!nzchar(git)) return(list(status = 127L, out = "git is not installed"))
  out <- tryCatch(suppressWarnings(system2(git, c("-C", shQuote(root), args), stdout = TRUE, stderr = TRUE, timeout = timeout)), error = function(e) structure(conditionMessage(e), status = 1L))
  list(status = as.integer(attr(out, "status") %||% 0L), out = as.character(out))
}
gulab_is_git_checkout <- function(root = APP_ROOT) {
  if (!dir.exists(file.path(root, ".git"))) return(FALSE)
  r <- gulab_git(c("rev-parse", "--show-toplevel"), root, 20); if (!(r$status == 0L && identical(normalizePath(r$out[1], winslash = "/", mustWork = FALSE), normalizePath(root, winslash = "/", mustWork = FALSE)))) return(FALSE)
  # v1.11.3: a usable checkout needs a valid HEAD (not unborn/broken) that is on a branch (not detached); otherwise the updater uses the GitHub download path.
  h <- gulab_git(c("rev-parse", "--verify", "--quiet", "HEAD"), root, 20); if (h$status != 0L || !nzchar(h$out[1] %||% "")) return(FALSE)
  b <- gulab_git(c("symbolic-ref", "--quiet", "--short", "HEAD"), root, 20); b$status == 0L && nzchar(b$out[1] %||% "")
}
# Parse every R file in a folder; returns "" when all parse, else the first problem.
gulab_parse_check <- function(root) {
  for (f in list.files(file.path(root, "R"), pattern = "[.]R$", full.names = TRUE)) { r <- tryCatch({ parse(text = site_apply_tokens(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")), keep.source = FALSE); "" }, error = function(e) paste0(basename(f), ": ", conditionMessage(e))); if (nzchar(r)) return(r) }
  if (file.exists(file.path(root, "app.R"))) { r <- tryCatch({ parse(file.path(root, "app.R"), keep.source = FALSE); "" }, error = function(e) paste0("app.R: ", conditionMessage(e))); if (nzchar(r)) return(r) }
  ""
}
# Fast-forward the checkout to the remote branch. apply = FALSE only reports. Returns list(status = uptodate|available|updated|skipped|error, version, message, backup).
gulab_git_fast_forward <- function(root = APP_ROOT, remote = "origin", branch = gulab_github_branch(), apply = TRUE, skip_version = "") {
  res <- function(status, message = "", ...) c(list(status = status, message = message), list(...))
  if (!gulab_is_git_checkout(root)) return(res("skipped", "This program folder is not a git checkout."))
  cb <- gulab_git(c("symbolic-ref", "--quiet", "--short", "HEAD"), root, 20); if (cb$status != 0L) return(res("skipped", "Git HEAD is not on a branch."))
  cur_branch <- cb$out[1]
  if (!identical(cur_branch, branch)) return(res("skipped", paste0("Checked-out branch is '", cur_branch, "', not '", branch, "'.")))
  dirty <- gulab_git(c("status", "--porcelain", "--untracked-files=no"), root, 30)
  if (dirty$status != 0L) return(res("error", "git status failed.")); if (length(dirty$out[nzchar(dirty$out)])) return(res("skipped", "Tracked program files were changed on this PC; not touching them."))
  f <- gulab_git(c("fetch", "--quiet", remote, branch), root, 90); if (f$status != 0L) return(res("error", paste("git fetch failed:", paste(utils::head(f$out, 2L), collapse = " "))))
  head <- gulab_git(c("rev-parse", "HEAD"), root, 20)$out[1]; new <- gulab_git(c("rev-parse", "FETCH_HEAD"), root, 20)$out[1]
  if (identical(head, new)) return(res("uptodate", "Already at the latest commit."))
  if (gulab_git(c("merge-base", "--is-ancestor", "HEAD", "FETCH_HEAD"), root, 30)$status != 0L) return(res("skipped", "This PC has commits that are not on the remote (not a fast-forward); not updating."))
  ver <- trimws(gulab_git(c("show", "FETCH_HEAD:VERSION"), root, 20)$out[1] %||% ""); cur <- gulab_current_version()
  if (!grepl("^[0-9]+([.][0-9]+){1,2}$", ver)) return(res("error", "The new commit has no valid VERSION file."))
  if (!gulab_version_newer(ver, cur)) return(res("uptodate", paste0("Remote version ", ver, " is not newer than ", cur, ".")))
  if (nzchar(skip_version) && identical(ver, skip_version)) return(res("skipped", paste0("Version ", ver, " was rolled back or failed before; not installing it again by itself.")))
  if (!isTRUE(apply)) return(res("available", paste0("Version ", ver, " is available."), version = ver))
  tmp <- tempfile("gulabff"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  tarf <- file.path(tmp, "new.tar"); ar <- gulab_git(c("archive", "--format=tar", "-o", shQuote(tarf), "FETCH_HEAD"), root, 120)
  if (ar$status != 0L || !file.exists(tarf)) return(res("error", "Could not read the new version from git."))
  ex <- file.path(tmp, "x"); dir.create(ex); utils::untar(tarf, exdir = ex); bad <- gulab_parse_check(ex)
  if (nzchar(bad)) return(res("error", paste0("The new version is damaged (", bad, "); not installing it.")))
  changed <- gulab_git(c("diff", "--name-status", "HEAD", "FETCH_HEAD"), root, 60)$out; changed <- changed[nzchar(changed)]
  nm <- sub("^[A-Z]+[0-9]*\\s+", "", changed); st <- substr(changed, 1, 1); nm <- gsub('"', "", nm)
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S"); bk <- file.path(gulab_backup_dir(), paste0("v", cur, "_", stamp)); dir.create(bk, recursive = TRUE, showWarnings = FALSE)
  for (x in nm[file.exists(file.path(root, nm))]) gulab_copy_one(file.path(root, x), file.path(bk, x))
  writeLines(nm[st == "A"], file.path(bk, "_added.txt")); writeLines(cur, file.path(bk, "_version.txt")); writeLines(head, file.path(bk, "_commit.txt"))
  mg <- gulab_git(c("merge", "--ff-only", "--quiet", "FETCH_HEAD"), root, 120)
  if (mg$status != 0L) { gulab_git(c("reset", "--hard", head), root, 60); return(res("error", paste("Fast-forward failed and was undone:", paste(utils::head(mg$out, 2L), collapse = " ")))) }
  list(status = "updated", message = paste0("Updated ", cur, " -> ", ver, " (", length(nm), " files, fast-forward)."), version = ver, from = cur, backup = bk, n = length(nm), via = "git")
}
# One automatic update attempt. Returns list(status, message, ...) and writes the boot-guard marker after an install.
gulab_auto_update_once <- function(apply = TRUE) {
  cfg <- gulab_auto_cfg(); cur <- gulab_current_version()
  r <- tryCatch({
    if (gulab_is_git_checkout()) gulab_git_fast_forward(remote = cfg$git_remote, apply = apply, skip_version = cfg$skip_version)
    else {
      lat <- gulab_github_latest()$version
      if (!gulab_version_newer(lat, cur)) list(status = "uptodate", message = paste0("Version ", cur, " is the latest."))
      else if (nzchar(cfg$skip_version) && identical(lat, cfg$skip_version)) list(status = "skipped", message = paste0("Version ", lat, " was rolled back or failed before; not installing it again by itself."))
      else if (!isTRUE(apply)) list(status = "available", message = paste0("Version ", lat, " is available."), version = lat)
      else { insp <- gulab_upgrade_inspect(gulab_github_download()); bk <- gulab_upgrade_install(insp); list(status = "updated", message = paste0("Updated ", cur, " -> ", insp$version, " (", length(insp$files), " files, GitHub download)."), version = insp$version, from = cur, backup = bk, n = length(insp$files), via = "download") }
    }
  }, error = function(e) list(status = "error", message = conditionMessage(e)))
  cfg$last_checked <- format(Sys.time(), "%Y-%m-%d %H:%M"); cfg$last_result <- r$message; try(gulab_auto_cfg_save(cfg), silent = TRUE)
  gulab_auto_log("auto-update ", r$status, ": ", r$message)
  if (identical(r$status, "updated")) try(writeLines(jsonlite::toJSON(list(from = r$from, to = r$version, backup = r$backup, attempts = 0L, time = format(Sys.time())), auto_unbox = TRUE), gulab_boot_marker(APP_ROOT)), silent = TRUE)
  r
}
.gulab_sessions <- new.env(parent = emptyenv()); .gulab_sessions$n <- 0L; .gulab_sessions$last <- 0
# Called once per browser session. Checks every cfg$check_minutes while the program is idle and applies the update silently.
gulab_auto_update_server <- function(input, session, store) {
  .gulab_sessions$n <- .gulab_sessions$n + 1L; shiny::onSessionEnded(function() .gulab_sessions$n <- max(0L, .gulab_sessions$n - 1L), session)
  try(gulab_boot_confirm(APP_ROOT), silent = TRUE)
  started <- Sys.time()
  shiny::observe({
    shiny::invalidateLater(5 * 60 * 1000, session)
    cfg <- gulab_auto_cfg(); if (!isTRUE(cfg$enabled)) return()
    if (as.numeric(difftime(Sys.time(), started, units = "secs")) < 90) return()                      # let the page settle first
    if (as.numeric(difftime(Sys.time(), .gulab_sessions$last, units = "mins")) < cfg$check_minutes && .gulab_sessions$last > 0) return()
    busy <- isTRUE(shiny::isolate(store$dirty)) || isTRUE(shiny::isolate(input$gulab_form_open)) || .gulab_sessions$n > 1L
    if (busy) return()                                                                                    # unsaved form, open dialog, or another person is working: try again later
    .gulab_sessions$last <- as.numeric(Sys.time())
    r <- gulab_auto_update_once(apply = TRUE)
    if (identical(r$status, "updated")) {
      safe_append_audit_log(store, "Automatic update installed", "Settings", r$version, field = "Version", old_value = r$from, new_value = r$version, details = paste(r$via, r$n, "files"))
      session$sendCustomMessage("gulab_restart", list(version = r$version)); later::later(function() gulab_restart_app(), 3)
    }
  })
}
