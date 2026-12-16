# Web setup of the host's ERP credentials (v1.5.2).
# A Super_Admin in a REMOTE browser cannot touch the host's files, so the password travels as a one-time SET_CREDENTIALS command:
#   - the host owns an X25519 key pair; the PRIVATE key (<app>/.gulab_erp_cmd.key, owner-only) never leaves the host and is never in the shared
#     data folder; the public key (<app>/.gulab_erp_cmd.pub) is also kept next to the app, not in the shared folder.
#   - the Shiny session encrypts {user, pass} with a libsodium sealed box to the public key and writes ONLY the ciphertext to
#     <data>/system/erp_cred_cmd/cmd_<id>.json. No plaintext password is ever on disk, in a reactive value or in a log.
#   - a 2 s timer in the host process decrypts it, stores it with erp_cred_save() (DPAPI / sodium vault), overwrites and deletes the command
#     file, and leaves a tiny secret-free status_<id>.json (DONE / ERROR) that the browser reads and removes.
erp_cmd_dir <- function() file.path(DATA_ROOT, "system", "erp_cred_cmd")
erp_cmd_keyfile <- function() file.path(erp_cred_dir(), ".gulab_erp_cmd.key")
erp_cmd_pubfile <- function() file.path(erp_cred_dir(), ".gulab_erp_cmd.pub")
erp_cmd_id_ok <- function(id) is.character(id) && length(id) == 1L && grepl("^[A-Za-z0-9-]{6,60}$", id)
# Host side: create the key pair once (the private key file is written owner-only before anything else is stored in it).
erp_cmd_ensure_keys <- function() {
  if (file.exists(erp_cmd_keyfile()) && file.exists(erp_cmd_pubfile())) return(invisible(TRUE))
  k <- sodium::keygen(); kf <- erp_cmd_keyfile()
  file.create(kf); try(Sys.chmod(kf, "0600"), silent = TRUE); writeBin(k, kf)
  writeLines(sodium::bin2hex(sodium::pubkey(k)), erp_cmd_pubfile()); invisible(TRUE)
}
erp_cmd_pubkey <- function() { erp_cmd_ensure_keys(); sodium::hex2bin(readLines(erp_cmd_pubfile(), n = 1L, warn = FALSE)) }
# What the credentials dialog shows. Never reads or returns a secret.
erp_cred_status <- function() {
  f <- erp_cred_file(); kr <- tryCatch(!is.null(.gulab_erp_cred_keyring()), error = function(e) FALSE)
  list(set = file.exists(f) || isTRUE(kr), updated = if (file.exists(f)) format(file.mtime(f), "%Y-%m-%d %H:%M") else "", where = if (file.exists(f)) "host vault" else if (isTRUE(kr)) "Windows Credential Manager" else "")
}
# Browser side. Policy is re-checked here (server side), whatever the UI showed.
erp_cmd_submit <- function(store, actor, user, pass) {
  policy_require(store, "erp.credentials", "Only Super_Admin can set the ERP credentials.")
  user <- trimws(as.character(user)); pass <- as.character(pass)
  if (!nzchar(user) || !nzchar(pass)) stop("ERP username and password are both required.", call. = FALSE)
  dir.create(erp_cmd_dir(), recursive = TRUE, showWarnings = FALSE)
  id <- paste0("cred-", format(Sys.time(), "%Y%m%d%H%M%S"), "-", sample.int(99999L, 1L))
  box <- sodium::simple_encrypt(charToRaw(as.character(jsonlite::toJSON(list(user = user, pass = pass), auto_unbox = TRUE))), erp_cmd_pubkey())
  tmp <- file.path(erp_cmd_dir(), paste0("cmd_", id, ".tmp")); final <- file.path(erp_cmd_dir(), paste0("cmd_", id, ".json"))
  jsonlite::write_json(list(id = id, op = "SET_CREDENTIALS", requested_by = as.character(actor), requested_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), box = sodium::bin2hex(box)), tmp, auto_unbox = TRUE)
  file.rename(tmp, final); id
}
erp_cmd_wipe <- function(f) { if (file.exists(f)) { try(writeBin(raw(max(64L, file.size(f))), f), silent = TRUE); unlink(f) } }
erp_cmd_status_path <- function(id) file.path(erp_cmd_dir(), paste0("status_", id, ".json"))
erp_cmd_status <- function(id) { if (!erp_cmd_id_ok(id)) return(NULL); f <- erp_cmd_status_path(id); if (file.exists(f)) tryCatch(jsonlite::fromJSON(f), error = function(e) NULL) else NULL }
erp_cmd_ack <- function(id) { if (erp_cmd_id_ok(id)) unlink(erp_cmd_status_path(id)); invisible(TRUE) }
# Browser gave up (host not answering): make sure no ciphertext is left waiting on disk.
erp_cmd_cancel <- function(id) { if (erp_cmd_id_ok(id)) { erp_cmd_wipe(file.path(erp_cmd_dir(), paste0("cmd_", id, ".json"))); unlink(erp_cmd_status_path(id)) }; invisible(TRUE) }
# Host side: handle every waiting command. Returns the number processed.
erp_cmd_process <- function(max_age_min = 10) {
  fs <- list.files(erp_cmd_dir(), "^cmd_[A-Za-z0-9-]+[.]json$", full.names = TRUE); n <- 0L
  for (f in fs) {
    cmd <- tryCatch(jsonlite::fromJSON(f), error = function(e) NULL)
    id <- if (is.null(cmd)) sub("^cmd_(.*)[.]json$", "\\1", basename(f)) else cmd$id
    msg <- "";
    ok <- tryCatch({
      if (is.null(cmd) || !identical(cmd$op, "SET_CREDENTIALS") || !erp_cmd_id_ok(cmd$id)) stop("Unreadable command.")
      t0 <- as.POSIXct(cmd$requested_at, format = "%Y-%m-%dT%H:%M:%S%z"); if (is.na(t0) || as.numeric(difftime(Sys.time(), t0, units = "mins")) > max_age_min) stop("The request expired. Please try again.")
      pl <- jsonlite::fromJSON(rawToChar(sodium::simple_decrypt(sodium::hex2bin(cmd$box), readBin(erp_cmd_keyfile(), "raw", 32L))))
      TRUE }, error = function(e) { msg <<- conditionMessage(e); FALSE })
    if (ok) ok <- tryCatch({ erp_cred_save(pl$user, pl$pass); TRUE }, error = function(e) { msg <<- conditionMessage(e); FALSE })
    if (exists("pl", inherits = FALSE)) rm(pl)
    erp_cmd_wipe(f)
    if (erp_cmd_id_ok(id)) jsonlite::write_json(list(id = id, status = if (ok) "DONE" else "ERROR", message = if (ok) "" else substr(msg, 1, 200), finished_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")), erp_cmd_status_path(id), auto_unbox = TRUE)
    n <- n + 1L
  }
  old <- list.files(erp_cmd_dir(), "^status_.*[.]json$", full.names = TRUE); unlink(old[difftime(Sys.time(), file.mtime(old), units = "mins") > 10])
  invisible(n)
}
erp_cmd_state <- new.env()
erp_cmd_host_start <- function(interval = 2) {
  if (identical(Sys.getenv("GULAB_ERP_QUEUE_HOST", "1"), "0") || isTRUE(erp_cmd_state$started) || !requireNamespace("later", quietly = TRUE) || !requireNamespace("sodium", quietly = TRUE)) return(invisible(FALSE))
  erp_cmd_state$started <- TRUE; try(erp_cmd_ensure_keys(), silent = TRUE)
  tick <- function() { tryCatch(erp_cmd_process(), error = function(e) NULL); later::later(tick, interval) }
  later::later(tick, interval); invisible(TRUE)
}
