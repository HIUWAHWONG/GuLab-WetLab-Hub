# Remote Sync-with-ERP command queue (v1.5.0).
# A Super_Admin / Inventory_Manager clicks "Sync via host" in ANY browser. The browser only writes a small job into
# <data>/system/erp_sync_queue.json (status PENDING). A timer inside the host's Shiny process picks the job up and runs the existing,
# unchanged ERP reader (module_erp_flow.R + gulab_erp_sync_read / _projects / gulab_erp_read_pos) in the host's own context, with the
# credentials stored encrypted on the host (R/erp_credentials.R). Status moves PENDING -> RUNNING -> DONE (or ERROR + reason); the
# remote browser polls the file, then shows the normal claim-pairing review. No password is ever sent over the network.
ERP_Q_STATES <- c("PENDING", "RUNNING", "DONE", "ERROR")
erp_q_state <- new.env()
erp_q_path <- function() file.path(DATA_ROOT, "system", "erp_sync_queue.json")
erp_q_result_path <- function(id) file.path(DATA_ROOT, "system", paste0("erp_sync_result_", id, ".rds"))
erp_q_now <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
erp_q_locked <- function(fn) {
  dir.create(dirname(erp_q_path()), recursive = TRUE, showWarnings = FALSE)
  lock <- paste0(erp_q_path(), ".lock"); gulab_acquire_lock(lock, wait = 15, stale = 60); on.exit(unlink(lock, recursive = TRUE), add = TRUE); fn()
}
erp_q_read <- function() {
  f <- erp_q_path(); if (!file.exists(f)) return(list())
  x <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list())
  if (is.null(x$jobs)) list() else x$jobs
}
erp_q_write <- function(jobs) {
  jobs <- utils::tail(jobs, 30L); tmp <- paste0(erp_q_path(), ".tmp")
  jsonlite::write_json(list(version = 1L, jobs = jobs), tmp, auto_unbox = TRUE, pretty = TRUE, null = "null")
  file.copy(tmp, erp_q_path(), overwrite = TRUE); unlink(tmp)
}
erp_q_job_new <- function(actor, role) list(id = paste0("erp-", format(Sys.time(), "%Y%m%d%H%M%S"), "-", sample.int(9999L, 1L)), status = "PENDING", step = "Queued",
  requested_by = actor, requested_role = role, requested_at = erp_q_now(), started_at = "", finished_at = "", progress = 0, detail = "Waiting for the host PC", error = "")
# Remote side: add a job. Only users allowed by policy "erp.remote_trigger" can; an unfinished job is reused instead of stacking a second one.
erp_queue_enqueue <- function(store, actor) {
  policy_require(store, "erp.remote_trigger", "Only Super_Admin or Inventory_Manager can start an ERP sync from a remote browser.")
  prof <- tryCatch(store$access_profile(), error = function(e) list())
  erp_q_locked(function() {
    jobs <- erp_q_read(); erp_queue_expire_stale(jobs) -> jobs
    open <- Filter(function(j) j$status %in% c("PENDING", "RUNNING"), jobs)
    if (length(open)) return(open[[1]]$id)
    j <- erp_q_job_new(actor, as.character(prof$role %||% "")); erp_q_write(c(jobs, list(j))); j$id
  })
}
erp_queue_expire_stale <- function(jobs, running_max_min = 40, pending_max_min = 60) {
  for (i in seq_along(jobs)) { j <- jobs[[i]]
    t0 <- tryCatch(as.POSIXct(if (nzchar(j$started_at)) j$started_at else j$requested_at, format = "%Y-%m-%dT%H:%M:%S%z"), error = function(e) NA)
    age <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
    if (!is.na(age) && ((j$status == "RUNNING" && age > running_max_min) || (j$status == "PENDING" && age > pending_max_min))) {
      jobs[[i]]$status <- "ERROR"; jobs[[i]]$step <- "Timed out"; jobs[[i]]$error <- if (j$status == "PENDING") "The host PC did not pick the job up. Is GuLab running on the host?" else "The host stopped answering while reading ERP."; jobs[[i]]$finished_at <- erp_q_now() } }
  jobs
}
erp_queue_job <- function(id) { for (j in erp_q_read()) if (identical(j$id, id)) return(j); NULL }
erp_queue_label <- function(j) {
  if (is.null(j)) return("")
  switch(j$status, PENDING = "Queued - waiting for the host PC", RUNNING = paste0("Host PC is reading ERP", if (nzchar(j$detail)) paste0(" - ", j$detail) else ""),
    DONE = "Finished - review the orders below", ERROR = paste0("Failed: ", j$error), "")
}
erp_queue_update <- function(id, fields) erp_q_locked(function() {
  jobs <- erp_q_read(); for (i in seq_along(jobs)) if (identical(jobs[[i]]$id, id)) for (k in names(fields)) jobs[[i]][[k]] <- fields[[k]]; erp_q_write(jobs) })
erp_queue_load_result <- function(id) { f <- erp_q_result_path(id); if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL) else NULL }
# Host side: claim the oldest PENDING job (atomically) and run it. `runner(job, progress)` returns list(records = <batch>).
erp_queue_process_one <- function(runner = getOption("gulab.erp_queue_runner", erp_queue_default_runner)) {
  job <- erp_q_locked(function() {
    jobs <- erp_queue_expire_stale(erp_q_read()); p <- which(vapply(jobs, function(j) j$status == "PENDING", TRUE))
    if (!length(p) || any(vapply(jobs, function(j) j$status == "RUNNING", TRUE))) { erp_q_write(jobs); return(NULL) }
    i <- p[1]; jobs[[i]]$status <- "RUNNING"; jobs[[i]]$step <- "Host reading ERP"; jobs[[i]]$started_at <- erp_q_now(); jobs[[i]]$detail <- "starting"; jobs[[i]]$progress <- 0.02
    erp_q_write(jobs); jobs[[i]] })
  if (is.null(job)) return(invisible(NULL))
  progress <- function(v, d = "") try(erp_queue_update(job$id, list(progress = round(as.numeric(v), 3), detail = as.character(d))), silent = TRUE)
  res <- tryCatch(list(ok = TRUE, value = runner(job, progress)), error = function(e) list(ok = FALSE, msg = conditionMessage(e)))
  if (isTRUE(res$ok)) {
    saveRDS(res$value, erp_q_result_path(job$id))
    erp_queue_update(job$id, list(status = "DONE", step = "Finished", finished_at = erp_q_now(), progress = 1, detail = paste0(length(res$value$records), " ERP records")))
  } else erp_queue_update(job$id, list(status = "ERROR", step = "Failed", finished_at = erp_q_now(), error = substr(res$msg, 1, 300)))
  # keep only the newest 5 result files
  rs <- list.files(dirname(erp_q_path()), "^erp_sync_result_.*[.]rds$", full.names = TRUE); if (length(rs) > 5L) unlink(rs[order(file.mtime(rs))][seq_len(length(rs) - 5L)])
  invisible(job$id)
}
# The production runner: calls the EXISTING ERP functions unchanged, in the host context (no Shiny session, no browser user).
erp_queue_default_runner <- function(job, progress) {
  if (!erp_cred_exists() && is.null(gulab_erp_cred())) stop("No ERP credentials are stored on the host. A Super_Admin can set them with the Credentials button in Sync with ERP (or run tools/Set_ERP_Credentials.R on the host PC).")
  base <- ensure_requisition_columns(tryCatch(read_first_sheet(file.path(DATA_ROOT, "workflow", "Requisitions.xlsx")), error = function(e) data.frame()))
  progress(0.05, "opening ERP")
  browser <- gulab_erp_sync_open(); on.exit(try(browser$owner$close(), silent = TRUE), add = TRUE)
  t0 <- proc.time()[["elapsed"]]; ready <- FALSE
  repeat {
    r <- gulab_erp_login_check(browser, force = FALSE)
    if (isTRUE(r$ready)) { ready <- TRUE; break }
    if (proc.time()[["elapsed"]] - t0 > 180) break
    progress(0.08, "signing in"); Sys.sleep(2)
  }
  if (!ready) stop("ERP did not finish signing in (a one-time code / MFA may be needed). Sign in once on the host PC, then retry.")
  progress(0.15, "reading orders")
  result <- gulab_erp_sync_read(browser, df = base, scope = "all", recheck = FALSE, progress = function(v, d) progress(0.15 + 0.5 * v, d))
  browser <- result$browser; batch <- gulab_erp_sync_merge(list(), result$records)
  has_proj <- function(r) grepl("^[0-9]{7}$", requisition_text(r$project))
  missing_proj <- function() sum(!vapply(batch, has_proj, logical(1)) & !vapply(batch, function(r) isTRUE(r$project_conflict), logical(1)))
  for (round in 1:6) {
    todo <- missing_proj(); if (!todo) break
    r2 <- tryCatch(gulab_erp_sync_projects(browser, gulab_erp_flow_projects(batch, base, FALSE), progress = function(v, d) progress(0.65 + 0.2 * v, paste0("project numbers (", todo, " left)"))), error = function(e) NULL)
    if (is.null(r2)) break
    browser <- r2$browser; batch <- r2$records; if (missing_proj() >= todo) break
  }
  progress(0.9, "purchase order numbers")
  list(records = batch, orders = length(result$records), base_rows = nrow(base), finished = erp_q_now(), job = job$id)
}
# Start the host timer once per host process. GULAB_ERP_QUEUE_HOST=0 turns it off on a machine that must not run the reader.
# The ERP read itself runs in a SEPARATE R process (tools/ERP_Queue_Worker.R), so the lab app stays responsive for everyone while ERP is read
# (a read can take minutes). GULAB_ERP_QUEUE_MODE=inline runs it inside this process instead (used by tests / when processx is missing).
erp_queue_has_pending <- function() any(vapply(erp_queue_expire_stale(erp_q_read()), function(j) j$status == "PENDING", TRUE))
erp_queue_spawn_worker <- function() {
  rs <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  app <- Sys.getenv("GULAB_APP_ROOT", getwd())
  erp_q_state$child <- processx::process$new(rs, c(file.path(app, "tools", "ERP_Queue_Worker.R"), app), wd = app, stdout = file.path(app, "logs", "erp_queue_worker.log"), stderr = "2>&1", cleanup = TRUE,
    env = c("current", GULAB_DATA_ROOT = DATA_ROOT, GULAB_ERP_QUEUE_HOST = "0"))
  invisible(TRUE)
}
erp_queue_host_start <- function(interval = 4) {
  if (identical(Sys.getenv("GULAB_ERP_QUEUE_HOST", "1"), "0") || isTRUE(erp_q_state$started) || !requireNamespace("later", quietly = TRUE)) return(invisible(FALSE))
  erp_q_state$started <- TRUE
  inline <- identical(Sys.getenv("GULAB_ERP_QUEUE_MODE", "worker"), "inline") || !requireNamespace("processx", quietly = TRUE)
  tick <- function() {
    tryCatch({
      if (inline) erp_queue_process_one()
      else if ((is.null(erp_q_state$child) || !erp_q_state$child$is_alive()) && erp_queue_has_pending()) { dir.create(file.path(Sys.getenv("GULAB_APP_ROOT", getwd()), "logs"), showWarnings = FALSE); erp_queue_spawn_worker() }
    }, error = function(e) NULL)
    later::later(tick, interval)
  }
  later::later(tick, interval); invisible(TRUE)
}

# Credentials for the existing auto-login: wrap (do not edit) the original reader in module_erp_flow.R. The Windows Credential Manager entry
# is tried first, so labs that already ran Set_ERP_Credentials keep working; otherwise the encrypted host file is used.
if (!exists(".gulab_erp_cred_keyring", inherits = FALSE) && exists("gulab_erp_cred", mode = "function")) {
  .gulab_erp_cred_keyring <- gulab_erp_cred
  gulab_erp_cred <- function() {
    if (file.exists("erp_autologin_off.txt")) return(NULL)
    x <- tryCatch(.gulab_erp_cred_keyring(), error = function(e) NULL)
    if (!is.null(x)) x else erp_cred_load()
  }
}

# v1.6.1 compliance guardrails. (1) Rate limit: an automatic ERP sign-in is attempted at most once per ERP account every 5 minutes, so a
# double click or a retry can never create bursts of login events in the institution's SSO log. (2) The sync never loops over several
# accounts: it only ever uses the single credential stored on the host. (3) A still-valid browser session is read first (persistent host
# browser profile in gulab_erp_sync_open); the sign-in form is only filled when ERP actually shows a sign-in page.
ERP_AUTOLOGIN_COOLDOWN_SEC <- 300
erp_autologin_file <- function() file.path(DATA_ROOT, "system", "erp_autologin_last.json")
erp_autologin_key <- function(user) tolower(trimws(as.character(user)))
erp_autologin_wait <- function(user, now = Sys.time()) {
  f <- erp_autologin_file(); if (!file.exists(f)) return(0)
  x <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list())
  t <- x[[erp_autologin_key(user)]]; if (is.null(t)) return(0)
  t0 <- tryCatch(as.POSIXct(t, format = "%Y-%m-%dT%H:%M:%S%z"), error = function(e) NA)
  if (is.na(t0)) return(0)
  max(0, ERP_AUTOLOGIN_COOLDOWN_SEC - as.numeric(difftime(now, t0, units = "secs")))
}
erp_autologin_stamp <- function(user) {
  f <- erp_autologin_file(); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  x <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list()); if (!is.list(x)) x <- list()
  x[[erp_autologin_key(user)]] <- erp_q_now()
  jsonlite::write_json(x, f, auto_unbox = TRUE)
}
if (!exists(".gulab_erp_autologin_try_orig", inherits = FALSE) && exists("gulab_erp_autologin_try", mode = "function")) {
  .gulab_erp_autologin_try_orig <- gulab_erp_autologin_try
  gulab_erp_autologin_try <- function(browser) {
    cred <- tryCatch(gulab_erp_cred(), error = function(e) NULL); if (is.null(cred)) return(FALSE)
    user <- cred$user; cred <- NULL
    if (erp_autologin_wait(user) > 0) return(FALSE)   # cooling down: do not sign in again; the user can sign in by hand in the open window
    ok <- .gulab_erp_autologin_try_orig(browser)
    if (!identical(attr(browser$owner, "gulab_erp_autologin_stamped"), TRUE)) {
      tries <- attr(browser$owner, "gulab_erp_autologin_tries"); if (!is.null(tries) && tries > 0L) { try(erp_autologin_stamp(user), silent = TRUE); attr(browser$owner, "gulab_erp_autologin_stamped") <- TRUE }
    }
    ok
  }
}
