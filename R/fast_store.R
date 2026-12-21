# Fast primary store with background .xlsx export (v1.7.6).
#
# Why: every save used to rebuild and verify a whole .xlsx on the click path (0.1 s for a small sheet, 1.5-5 s for a few
# thousand rows) and every read parsed XML. Now a save writes one small binary file (.rds) and returns; a background
# process then writes the .xlsx. The .xlsx files keep their names, folders and layout, so people can still open them.
#
# Layout (all under <data>/.fast/, safe to delete: the app rebuilds it from the .xlsx files):
#   <name>.meta               tiny list: token, sheet, rel path, base_sig, next_sig, pending
#   <name>.<token>.rds        the data frame exactly as read_first_sheet() would return it
#   _exporter.lock/           only one background exporter at a time
#   MIGRATED.json             written after the one-time timestamped backup of every .xlsx
#
# Trust rules (the .xlsx wins whenever it may have been touched by someone else):
#   * the fast copy is used only while the .xlsx fingerprint (size + mtime) equals base_sig (the file we last saw) or
#     next_sig (the file an export was just renaming into place). Anything else = somebody edited / replaced the .xlsx,
#     so it is read and the fast copy is rebuilt from it. Unexported changes that lose this way are kept in
#     <backups>/fast_conflicts/ as .rds.
#   * the exporter writes to a temp file next to the target and renames it over the target under the same <file>.lock
#     that saves use; a crash leaves the old .xlsx intact and the entry still "pending", so the next pass redoes it.
# Switch off: GULAB_FAST_STORE=false (pending exports are flushed first). GULAB_FAST_EXPORT=sync exports inside the
# app process instead of a background process.

.gulab_fast <- new.env(parent = emptyenv())
.gulab_fast$on <- FALSE
.gulab_fast$tracked <- new.env(parent = emptyenv())
.gulab_fast$mem <- new.env(parent = emptyenv())

gulab_fast_env_on <- function() !tolower(trimws(Sys.getenv("GULAB_FAST_STORE", "true"))) %in% c("false", "0", "no", "off")
gulab_fast_key <- function(path) tolower(normalizePath(path, winslash = "/", mustWork = FALSE))
gulab_fast_tracked <- function(path) {
  if (!isTRUE(.gulab_fast$on) || !is.character(path) || length(path) != 1L || is.na(path)) return(FALSE)
  !is.null(.gulab_fast$tracked[[gulab_fast_key(path)]])
}
gulab_fast_fp <- function(path) {
  i <- suppressWarnings(file.info(path, extra_cols = FALSE))
  if (is.na(i$size)) return(NA_character_)
  paste(i$size, format(round(as.numeric(i$mtime) * 1000), scientific = FALSE))
}
gulab_fast_dir <- function() file.path(.gulab_fast$root, ".fast")
gulab_fast_name <- function(rel) gsub("[/\\\\]+", "__", rel)
gulab_fast_meta_path <- function(rel) file.path(gulab_fast_dir(), paste0(gulab_fast_name(rel), ".meta"))
gulab_fast_data_path <- function(rel, token) file.path(gulab_fast_dir(), paste0(gulab_fast_name(rel), ".", token, ".rds"))
gulab_fast_log <- function(...) {
  try(cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), paste0(..., collapse = ""), "\n", file = file.path(gulab_fast_dir(), "fast_store.log"), append = TRUE), silent = TRUE)
}
gulab_fast_atomic_rds <- function(obj, dest) {
  tmp <- paste0(dest, ".tmp", Sys.getpid())
  saveRDS(obj, tmp, compress = FALSE)
  if (!file.rename(tmp, dest)) { unlink(tmp); stop("Could not write ", basename(dest)) }
  invisible(dest)
}
gulab_fast_new_token <- function() paste(format(Sys.time(), "%Y%m%d%H%M%S"), Sys.getpid(), sprintf("%06x", sample.int(16^6, 1L)), sep = "-")
gulab_fast_read_meta <- function(rel) {
  p <- gulab_fast_meta_path(rel)
  if (!file.exists(p)) return(NULL)
  m <- tryCatch(readRDS(p), error = function(e) NULL)
  if (is.null(m) || !is.list(m) || is.null(m$token)) return(NULL)
  m
}
gulab_fast_meta_valid <- function(m, path) {
  fp <- gulab_fast_fp(path)
  identical(fp, m$base_sig) || (!is.na(m$next_sig) && identical(fp, m$next_sig))
}
gulab_fast_data <- function(rel, m) {
  hit <- .gulab_fast$mem[[m$rel]]
  if (!is.null(hit) && identical(hit$token, m$token)) return(hit$df)
  df <- tryCatch(readRDS(gulab_fast_data_path(rel, m$token)), error = function(e) NULL)
  if (!is.null(df)) assign(m$rel, list(token = m$token, df = df), envir = .gulab_fast$mem)
  df
}
gulab_fast_put <- function(rel, sheet, df, base_sig, pending) {
  token <- gulab_fast_new_token()
  gulab_fast_atomic_rds(df, gulab_fast_data_path(rel, token))
  m <- list(v = 1L, sheet = sheet, rel = rel, token = token, base_sig = base_sig, next_sig = NA_character_,
            pending = isTRUE(pending), saved = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  gulab_fast_atomic_rds(m, gulab_fast_meta_path(rel))
  assign(rel, list(token = token, df = df), envir = .gulab_fast$mem)
  old <- list.files(gulab_fast_dir(), pattern = paste0("^", gsub("([.])", "\\\\\\1", gulab_fast_name(rel)), "\\.[0-9]{14}-.*\\.rds$"), full.names = TRUE)
  unlink(setdiff(old, gulab_fast_data_path(rel, token)))
  m
}

# What read_first_sheet() would have returned after a save + reload of the .xlsx (text cells, "" = blank = NA, empty rows dropped).
gulab_fast_canon <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  df[[".row_id"]] <- NULL
  df[] <- lapply(df, function(x) {
    if (is.factor(x)) x <- as.character(x)
    v <- if (is.numeric(x)) {
      s <- as.character(x); sci <- !is.na(s) & grepl("e", s, fixed = TRUE)
      if (any(sci)) s[sci] <- vapply(x[sci], function(z) format(z, scientific = FALSE, trim = TRUE, digits = 15), "")
      s
    } else as.character(x)
    if (any(grepl("\r", v, fixed = TRUE), na.rm = TRUE)) { v <- gsub("\r\n", "\n", v, fixed = TRUE); v <- gsub("\r", "\n", v, fixed = TRUE) }
    v[!is.na(v) & v == ""] <- NA_character_
    unname(enc2utf8(v))
  })
  names(df) <- clean_headers(names(df))
  if (nrow(df) && ncol(df)) {            # same as normalize_sheet(), without building a character matrix
    blank <- Reduce(`&`, lapply(df, function(v) is.na(v) | !grepl("[^[:space:]]", v)))
    if (any(blank)) df <- df[!blank, , drop = FALSE]
  }
  rownames(df) <- NULL
  df$.row_id <- seq_len(nrow(df))
  df
}

gulab_fast_try_lock <- function(lock) {
  if (dir.create(lock, showWarnings = FALSE)) return(TRUE)
  age <- tryCatch(as.numeric(difftime(Sys.time(), file.info(lock)$mtime, units = "secs")), error = function(e) 0)
  if (!is.na(age) && age > 120) { unlink(lock, recursive = TRUE); return(dir.create(lock, showWarnings = FALSE)) }
  FALSE
}

gulab_fast_conflict_copy <- function(rel, m) {
  df <- tryCatch(readRDS(gulab_fast_data_path(rel, m$token)), error = function(e) NULL)
  if (is.null(df)) return(invisible(NULL))
  dir <- file.path(.gulab_fast$backup_root, "fast_conflicts"); dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  out <- file.path(dir, paste0(tools::file_path_sans_ext(basename(rel)), "_unexported_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds"))
  try(saveRDS(df, out), silent = TRUE)
  gulab_fast_log("The .xlsx for ", rel, " was changed outside the app before the last save was exported; the .xlsx was kept and the unexported version saved to ", out)
  invisible(out)
}
gulab_fast_drop <- function(rel) {
  unlink(gulab_fast_meta_path(rel))
  unlink(list.files(gulab_fast_dir(), pattern = paste0("^", gsub("([.])", "\\\\\\1", gulab_fast_name(rel)), "\\.[0-9]{14}-.*\\.rds$"), full.names = TRUE))
  if (exists(rel, envir = .gulab_fast$mem, inherits = FALSE)) rm(list = rel, envir = .gulab_fast$mem)
}

# ---- read / signature -----------------------------------------------------------------------------------------------
gulab_fast_read <- function(path) {
  info <- .gulab_fast$tracked[[gulab_fast_key(path)]]
  rel <- info$rel
  m <- gulab_fast_read_meta(rel)
  if (!is.null(m) && gulab_fast_meta_valid(m, path)) {
    df <- gulab_fast_data(rel, m)
    if (!is.null(df)) return(df)
  }
  fp <- gulab_fast_fp(path)
  df <- read_first_sheet_xlsx(path)
  # fill the cache only when nobody is saving right now; a failure here never matters
  tryCatch({
    lock <- paste0(path, ".lock")
    if (!is.na(fp) && gulab_fast_try_lock(lock)) {
      on.exit(unlink(lock, recursive = TRUE), add = TRUE)
      m2 <- gulab_fast_read_meta(rel)
      if (is.null(m2) || !gulab_fast_meta_valid(m2, path)) {
        if (!is.null(m2) && isTRUE(m2$pending)) gulab_fast_conflict_copy(rel, m2)
        if (identical(gulab_fast_fp(path), fp)) gulab_fast_put(rel, info$sheet, df, fp, FALSE)
      }
    }
  }, error = function(e) gulab_fast_log("cache fill failed for ", rel, ": ", conditionMessage(e)))
  df
}
gulab_fast_signature <- function(path) {
  rel <- .gulab_fast$tracked[[gulab_fast_key(path)]]$rel
  m <- gulab_fast_read_meta(rel)
  if (!is.null(m) && gulab_fast_meta_valid(m, path)) return(paste0("fast:", m$token))
  if (!file.exists(path)) return(NA_character_)
  # the .xlsx changed outside the app (or was never cached): load it so every session sees the same signature from now on
  tryCatch(gulab_fast_read(path), error = function(e) NULL)
  m <- gulab_fast_read_meta(rel)
  if (!is.null(m) && gulab_fast_meta_valid(m, path)) return(paste0("fast:", m$token))
  unname(tools::md5sum(path))
}

# ---- save ---------------------------------------------------------------------------------------------------------
# Called by persist_sheet() while it holds <file>.lock. Replaces "write .xlsx, verify, copy over".
gulab_fast_commit <- function(path, df) {
  info <- .gulab_fast$tracked[[gulab_fast_key(path)]]
  m <- gulab_fast_read_meta(info$rel)
  if (!is.null(m) && !gulab_fast_meta_valid(m, path) && isTRUE(m$pending)) gulab_fast_conflict_copy(info$rel, m)
  canon <- gulab_fast_canon(df)
  gulab_fast_put(info$rel, info$sheet, canon, gulab_fast_fp(path), TRUE)
  invisible(TRUE)
}

# ---- background export --------------------------------------------------------------------------------------------
gulab_fast_pending <- function() {
  if (!dir.exists(gulab_fast_dir())) return(character())
  ms <- list.files(gulab_fast_dir(), pattern = "\\.meta$", full.names = TRUE)
  ms[vapply(ms, function(p) { m <- tryCatch(readRDS(p), error = function(e) NULL); is.list(m) && isTRUE(m$pending) }, logical(1))]
}

gulab_fast_export_one <- function(meta_path) {
  m <- tryCatch(readRDS(meta_path), error = function(e) NULL)
  if (is.null(m) || !isTRUE(m$pending)) return("clean")
  rel <- m$rel; target <- file.path(.gulab_fast$root, rel)
  df <- tryCatch(readRDS(gulab_fast_data_path(rel, m$token)), error = function(e) NULL)
  if (is.null(df)) return("superseded")
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  tmp <- file.path(dirname(target), paste0(".~", basename(target), ".", m$token, ".tmp.xlsx"))
  ok <- tryCatch({ write_module_file(df, tmp, m$sheet); file.exists(tmp) }, error = function(e) { gulab_fast_log("export of ", rel, " failed: ", conditionMessage(e)); FALSE })
  if (!ok) { unlink(tmp); return("error") }
  pause <- suppressWarnings(as.numeric(Sys.getenv("GULAB_FAST_TEST_PAUSE", "0"))); if (!is.na(pause) && pause > 0) Sys.sleep(pause)   # test hook: lets a test kill the exporter mid-export
  lock <- paste0(target, ".lock"); t0 <- Sys.time(); got <- FALSE
  repeat {
    if (gulab_fast_try_lock(lock)) { got <- TRUE; break }
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > 20) break
    Sys.sleep(0.25)
  }
  if (!got) { unlink(tmp); return("busy") }
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  m2 <- tryCatch(readRDS(meta_path), error = function(e) NULL)
  if (is.null(m2) || !identical(m2$token, m$token)) { unlink(tmp); return("superseded") }
  fp <- gulab_fast_fp(target)
  if (!identical(fp, m2$base_sig) && !identical(fp, m2$next_sig)) {      # somebody replaced the .xlsx: it wins
    gulab_fast_conflict_copy(rel, m2); unlink(tmp); gulab_fast_drop(rel); return("conflict")
  }
  m2$next_sig <- gulab_fast_fp(tmp); gulab_fast_atomic_rds(m2, meta_path)
  if (!isTRUE(file.rename(tmp, target))) {                               # e.g. open in Excel: try again on the next pass
    m2$next_sig <- NA_character_; gulab_fast_atomic_rds(m2, meta_path); unlink(tmp)
    gulab_fast_log("could not replace ", rel, " (open in another program?); will retry"); return("locked")
  }
  m2$base_sig <- gulab_fast_fp(target); m2$next_sig <- NA_character_; m2$pending <- FALSE
  gulab_fast_atomic_rds(m2, meta_path)
  "done"
}

# Exports every pending file. Returns the number still pending. Only one exporter runs at a time.
gulab_fast_export_all <- function(passes = 6L) {
  if (!dir.exists(gulab_fast_dir())) return(0L)
  lock <- file.path(gulab_fast_dir(), "_exporter.lock")
  if (!gulab_fast_try_lock(lock)) return(length(gulab_fast_pending()))
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  for (h in list.files(dirname(file.path(.gulab_fast$root, "x")), pattern = "^\\.~.*\\.tmp\\.xlsx$", recursive = TRUE, all.files = TRUE, full.names = TRUE)) {
    if (difftime(Sys.time(), file.info(h)$mtime, units = "mins") > 60) unlink(h)
  }
  for (i in seq_len(passes)) {
    todo <- gulab_fast_pending(); if (!length(todo)) break
    res <- vapply(todo, function(p) tryCatch(gulab_fast_export_one(p), error = function(e) { gulab_fast_log("export error: ", conditionMessage(e)); "error" }), "")
    if (!any(res %in% c("done", "superseded", "conflict"))) break         # nothing moved: leave the rest for the next kick
  }
  length(gulab_fast_pending())
}

gulab_fast_proc_alive <- function() { p <- .gulab_fast$proc; !is.null(p) && tryCatch(p$is_alive(), error = function(e) FALSE) }
gulab_fast_spawn <- function() {
  if (gulab_fast_proc_alive()) return(TRUE)
  script <- file.path(.gulab_fast$app_root, "tools", "fast_export.R")
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  if (!file.exists(script) || !file.exists(rscript) || !requireNamespace("processx", quietly = TRUE)) return(FALSE)
  .gulab_fast$proc <- tryCatch(
    processx::process$new(rscript, c(script, .gulab_fast$root, .gulab_fast$backup_root, .gulab_fast$app_root),
                          stdout = file.path(gulab_fast_dir(), "export_last.log"), stderr = "2>&1", cleanup = FALSE, supervise = FALSE, windows_hide_window = TRUE),
    error = function(e) { gulab_fast_log("could not start the background export: ", conditionMessage(e)); NULL })
  !is.null(.gulab_fast$proc)
}
# Ask for pending files to be exported without making the caller wait.
gulab_fast_kick <- function() {
  if (!isTRUE(.gulab_fast$on)) return(invisible(FALSE))
  sync <- identical(tolower(Sys.getenv("GULAB_FAST_EXPORT", "async")), "sync")
  if (!sync && gulab_fast_spawn()) return(invisible(TRUE))
  tryCatch(gulab_fast_export_all(), error = function(e) gulab_fast_log("export failed: ", conditionMessage(e)))
  invisible(TRUE)
}
# Blocks until every pending file is in the .xlsx (snapshots, shutdown, switching the fast store off).
gulab_fast_flush <- function(timeout = 60) {
  if (is.null(.gulab_fast$root)) return(invisible(0L))
  t0 <- Sys.time(); n <- length(gulab_fast_pending())
  while (n > 0L && as.numeric(difftime(Sys.time(), t0, units = "secs")) < timeout) {
    n <- tryCatch(gulab_fast_export_all(), error = function(e) n)
    if (n > 0L) Sys.sleep(0.5)
  }
  invisible(n)
}
gulab_fast_watch <- function(every = 60) {
  if (isTRUE(.gulab_fast$watching) || !requireNamespace("later", quietly = TRUE)) return(invisible(FALSE))
  .gulab_fast$watching <- TRUE
  tick <- function() {
    tryCatch(if (length(gulab_fast_pending()) && !gulab_fast_proc_alive()) gulab_fast_kick(), error = function(e) NULL)
    later::later(tick, every)
  }
  later::later(tick, every); invisible(TRUE)
}

# ---- start-up -------------------------------------------------------------------------------------------------------
# Registers the .xlsx files that get a fast copy, takes the one-time backup, and recovers pending exports (e.g. after a crash).
gulab_fast_init <- function(data_root, file_map, backup_root, app_root = getwd(), watch = FALSE) {
  root <- normalizePath(data_root, winslash = "/", mustWork = FALSE)
  .gulab_fast$root <- root
  .gulab_fast$backup_root <- normalizePath(backup_root, winslash = "/", mustWork = FALSE)
  .gulab_fast$app_root <- normalizePath(app_root, winslash = "/", mustWork = FALSE)
  if (!gulab_fast_env_on()) {
    if (dir.exists(gulab_fast_dir()) && length(gulab_fast_pending())) {
      .gulab_fast$on <- TRUE; try(gulab_fast_flush(), silent = TRUE)   # nothing may be left only in the fast copy
    }
    .gulab_fast$on <- FALSE; return(invisible(FALSE))
  }
  ok <- tryCatch({ dir.create(gulab_fast_dir(), recursive = TRUE, showWarnings = FALSE); dir.exists(gulab_fast_dir()) && file.access(gulab_fast_dir(), 2) == 0 }, error = function(e) FALSE)
  if (!ok) { .gulab_fast$on <- FALSE; return(invisible(FALSE)) }
  rm(list = ls(.gulab_fast$tracked, all.names = TRUE), envir = .gulab_fast$tracked)
  for (sheet in names(file_map)) {
    rel <- gsub("\\\\", "/", unname(file_map[[sheet]]))
    assign(gulab_fast_key(file.path(root, rel)), list(sheet = sheet, rel = rel), envir = .gulab_fast$tracked)
  }
  .gulab_fast$on <- TRUE
  marker <- file.path(gulab_fast_dir(), "MIGRATED.json")
  if (!file.exists(marker)) {
    stamp <- format(Sys.time(), "%Y%m%d_%H%M%S"); dest <- file.path(.gulab_fast$backup_root, paste0("fast_store_migration_", stamp))
    copied <- 0L; failed <- FALSE
    for (k in ls(.gulab_fast$tracked)) {
      info <- .gulab_fast$tracked[[k]]; src <- file.path(root, info$rel)
      if (!file.exists(src)) next
      dir.create(dirname(file.path(dest, info$rel)), recursive = TRUE, showWarnings = FALSE)
      if (file.copy(src, file.path(dest, info$rel), copy.date = TRUE)) copied <- copied + 1L else failed <- TRUE
    }
    if (failed) { gulab_fast_log("migration backup incomplete; fast store stays off for this run"); .gulab_fast$on <- FALSE; return(invisible(FALSE)) }
    writeLines(sprintf('{"migrated":"%s","backup":"%s","files":%d}', format(Sys.time(), "%Y-%m-%d %H:%M:%S"), dest, copied), marker)
  }
  if (length(gulab_fast_pending())) gulab_fast_kick()
  if (isTRUE(watch)) { gulab_fast_watch(); reg.finalizer(.gulab_fast, function(e) try(gulab_fast_flush(15), silent = TRUE), onexit = TRUE) }
  invisible(TRUE)
}
