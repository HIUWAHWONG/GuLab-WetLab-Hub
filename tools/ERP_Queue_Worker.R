# Host-side worker for the remote "Sync via host" queue (R/erp_queue.R). Started by the app's timer, never by hand needed:
#   Rscript tools/ERP_Queue_Worker.R <app_folder>
# It loads the app's R code (no UI is started), takes ONE PENDING job from <data>/system/erp_sync_queue.json, runs the unchanged ERP reader in
# this separate process, writes the result and exits. Optional test hook: GULAB_ERP_QUEUE_RUNNER_FILE = an R file that sets
# options(gulab.erp_queue_runner = function(job, progress) ...) (used by the sandbox tests with a mock host; leave unset in production).
args <- commandArgs(TRUE); app <- if (length(args)) args[1] else getwd(); setwd(app)
Sys.setenv(GULAB_APP_ROOT = normalizePath(app, winslash = "/"), GULAB_ERP_QUEUE_HOST = "0")
suppressMessages({library(shiny); library(bslib); library(DT); library(readxl); library(openxlsx); library(dplyr); library(stringr); library(lubridate)})
env_or <- function(n, d) { v <- trimws(Sys.getenv(n, "")); if (nzchar(v)) v else d }
APP_ROOT <- normalizePath(env_or("GULAB_APP_ROOT", getwd()), winslash = "/", mustWork = FALSE)
DATA_ROOT <- normalizePath(env_or("GULAB_DATA_ROOT", file.path(APP_ROOT, "data")), winslash = "/", mustWork = FALSE)
BACKUP_ROOT <- normalizePath(env_or("GULAB_BACKUP_ROOT", file.path(APP_ROOT, "backups")), winslash = "/", mustWork = FALSE)
source("R/site_config.R", local = FALSE, encoding = "UTF-8"); source("R/data_store.R", local = FALSE)
app_lines <- readLines("app.R", warn = FALSE, encoding = "UTF-8")
for (f in unique(sub('.*"(R/[^"]+)".*', "\\1", grep('^source_site\\("R/', app_lines, value = TRUE)))) tryCatch(source_site(f), error = function(e) message("worker: could not load ", f, ": ", conditionMessage(e)))
rf <- Sys.getenv("GULAB_ERP_QUEUE_RUNNER_FILE", ""); if (nzchar(rf) && file.exists(rf)) source(rf)
cat(format(Sys.time()), "worker started\n")
id <- erp_queue_process_one()
cat(format(Sys.time()), "worker finished", if (is.null(id)) "(nothing to do)" else id, "\n")
