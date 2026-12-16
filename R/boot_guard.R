# Boot guard for silent updates. After an automatic update a marker file records the version we came from. If the program then
# starts three times without a single browser session ever reaching the server (a bad push that crashes on start), the files saved
# before the update are put back and automatic updates are switched off, so one bad commit cannot brick the lab app.
gulab_boot_marker <- function(app_root) file.path(app_root, "logs", "auto_update_pending.json")
gulab_boot_guard <- function(app_root, data_root) {
  f <- gulab_boot_marker(app_root); if (!file.exists(f)) return(invisible("none"))
  m <- tryCatch(jsonlite::fromJSON(f, simplifyVector = TRUE), error = function(e) NULL); if (is.null(m)) { unlink(f); return(invisible("none")) }
  m$attempts <- as.integer(m$attempts %||% 0L) + 1L
  if (m$attempts < 3L) { writeLines(jsonlite::toJSON(m, auto_unbox = TRUE), f); return(invisible("waiting")) }
  bk <- as.character(m$backup %||% ""); restored <- FALSE
  if (nzchar(bk) && dir.exists(bk)) {
    files <- list.files(bk, recursive = TRUE, all.files = TRUE, no.. = TRUE); files <- files[!files %in% c("_added.txt", "_version.txt", "_removed.txt", "_commit.txt")]
    restored <- all(vapply(files, function(x) { dir.create(dirname(file.path(app_root, x)), recursive = TRUE, showWarnings = FALSE); isTRUE(file.copy(file.path(bk, x), file.path(app_root, x), overwrite = TRUE)) }, TRUE))
    af <- file.path(bk, "_added.txt"); if (file.exists(af)) for (x in trimws(readLines(af, warn = FALSE))) if (nzchar(x) && !grepl("^(data|backups|logs|\\.git)(/|$)", x)) unlink(file.path(app_root, x))
  }
  cfgf <- file.path(data_root, "system", "auto_update.json"); cfg <- if (file.exists(cfgf)) tryCatch(jsonlite::fromJSON(cfgf, simplifyVector = TRUE), error = function(e) list()) else list()
  cfg$enabled <- FALSE; cfg$skip_version <- as.character(m$to %||% ""); cfg$last_result <- paste0("Automatic update to ", m$to, " failed to start; ", if (restored) "previous files restored" else "restore failed", " and automatic updates switched off.")
  try({ dir.create(dirname(cfgf), recursive = TRUE, showWarnings = FALSE); writeLines(jsonlite::toJSON(cfg, auto_unbox = TRUE, pretty = TRUE), cfgf) }, silent = TRUE)
  try(cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " boot guard: ", cfg$last_result, "\n", file = file.path(app_root, "logs", "upgrade.log"), append = TRUE), silent = TRUE)
  unlink(f); invisible(if (restored) "restored" else "failed")
}
gulab_boot_confirm <- function(app_root) { f <- gulab_boot_marker(app_root); if (file.exists(f)) unlink(f); invisible(TRUE) }
