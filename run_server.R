# Gu Lab Wet Lab Hub v1.0 - portable launcher for Windows/Linux/server use
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
script_path <- if (length(file_arg)) sub("^--file=", "", file_arg[[1]]) else "run_server.R"
app_dir <- dirname(normalizePath(script_path, winslash = "/", mustWork = FALSE))
setwd(app_dir)

if (!nzchar(Sys.getenv("GULAB_AUTH_MODE", ""))) Sys.setenv(GULAB_AUTH_MODE = "app_login")
host <- Sys.getenv("GULAB_HOST", "0.0.0.0")
port <- suppressWarnings(as.integer(Sys.getenv("GULAB_PORT", "80")))
if (is.na(port) || port < 1 || port > 65535) stop("GULAB_PORT must be a valid TCP port.")
launch_browser <- tolower(Sys.getenv("GULAB_LAUNCH_BROWSER", "false")) %in% c("1", "true", "yes", "y")

version_file <- file.path(app_dir, "VERSION")
app_version <- if (file.exists(version_file)) trimws(readLines(version_file, n = 1L, warn = FALSE)) else "1.0"
message("Gu Lab Wet Lab Hub v", app_version)
message("App directory: ", app_dir)
message("Data root: ", Sys.getenv("GULAB_DATA_ROOT", file.path(app_dir, "data")))
message("Backup root: ", Sys.getenv("GULAB_BACKUP_ROOT", file.path(app_dir, "backups")))
message("Listening host: ", host, "  port: ", port)

# Open the browser only after this copy has successfully started. An older
# process on the same port must never silently appear to be this release.
probe_host <- if (host %in% c("0.0.0.0", "::")) "127.0.0.1" else host
port_in_use <- tryCatch({
  con <- suppressWarnings(socketConnection(host = probe_host, port = port, open = "r+", blocking = TRUE, timeout = 1))
  close(con)
  TRUE
}, error = function(e) FALSE)
if (port_in_use) stop(
  "Port ", port, " is already in use. An older Gu Lab Wet Lab Hub process may still be running. ",
  "Stop that process, then start Version ", app_version, " from: ", app_dir,
  ". The browser was not opened. No data files were changed.", call. = FALSE
)
# Optional: keep a network route to the lab's internal network awake. Set keepalive_host in data/system/site_config.R; nothing happens when it is empty.
keepalive_host <- tryCatch({
  if (!exists("%||%", mode = "function")) `%||%` <- function(a, b) if (is.null(a)) b else a
  source(file.path(app_dir, "R", "site_config.R"), local = TRUE, encoding = "UTF-8")
  as.character(site_cfg("keepalive_host", ""))[1]
}, error = function(e) "")
if (is.na(keepalive_host)) keepalive_host <- ""
keep_net_alive <- function() {
  if (nzchar(keepalive_host)) tryCatch({
    con <- suppressWarnings(socketConnection(host = keepalive_host, port = 80, open = "r+", blocking = FALSE, timeout = 1))
    close(con)
  }, error = function(e) NULL)
  later::later(keep_net_alive, 30)
}
if (nzchar(keepalive_host) && requireNamespace("later", quietly = TRUE)) later::later(keep_net_alive, 30)

open_browser <- if (launch_browser) function(url) utils::browseURL(paste0("http://127.0.0.1:", port)) else FALSE
shiny::runApp(appDir = app_dir, host = host, port = port, launch.browser = open_browser)
