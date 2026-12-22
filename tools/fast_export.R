# Background .xlsx exporter for the fast data store (v1.7.6). Started by the app after a save; safe to run by hand any time.
# Usage: Rscript tools/fast_export.R <data_root> <backup_root> <app_root>
# Writes every pending <data>/.fast copy into its .xlsx (same names and folders as always), then exits.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3) stop("Usage: Rscript tools/fast_export.R <data_root> <backup_root> <app_root>")
suppressMessages({ library(readxl); library(openxlsx) })
app_root <- normalizePath(args[[3]], winslash = "/")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x
env <- globalenv()
for (f in c("R/data_store.R", "R/fast_store.R")) sys.source(file.path(app_root, f), envir = env, keep.source = FALSE)
.gulab_fast$root <- normalizePath(args[[1]], winslash = "/")
.gulab_fast$backup_root <- normalizePath(args[[2]], winslash = "/", mustWork = FALSE)
.gulab_fast$app_root <- app_root
.gulab_fast$on <- TRUE
wait <- suppressWarnings(as.numeric(Sys.getenv("GULAB_FAST_DEBOUNCE", "2")))   # v1.10.0: saves made within 2 s of each other are written once
if (!is.na(wait) && wait > 0) Sys.sleep(wait)
left <- gulab_fast_export_all()
if (left > 0L) { Sys.sleep(5); left <- gulab_fast_export_all() }
cat(format(Sys.time(), "%H:%M:%S"), "export finished;", left, "file(s) still pending\n")
quit(status = if (left > 0L) 1L else 0L)
