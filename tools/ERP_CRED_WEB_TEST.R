# v1.5.2 test: web setup of host ERP credentials (policy, local save, encrypted remote command, cleanup, no plaintext on disk).
# Usage (app folder):  Rscript tools/ERP_CRED_WEB_TEST.R
suppressMessages({library(shiny); library(jsonlite)})
owd <- getwd(); work <- file.path(tempdir(), "erpcw"); unlink(work, recursive = TRUE); dir.create(file.path(work, "system"), recursive = TRUE)
Sys.setenv(GULAB_DATA_ROOT = work, GULAB_APP_ROOT = work, GULAB_ERP_QUEUE_HOST = "1"); DATA_ROOT <- work
e <- globalenv(); for (n in c("site_config.R", "data_store.R", "auth.R", "auth_policy.R", "erp_credentials.R")) sys.source(file.path("R", n), e)
sys.source("R/erp_cred_command.R", e); setwd(work)
passed <- 0L; check <- function(name, expr) { ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE }); if (!ok) stop("FAILED: ", name, call. = FALSE); passed <<- passed + 1L; cat("PASS:", name, "\n") }
prof <- function(role, perms = list()) list(authorized = TRUE, role = role, permissions = perms)
st <- function(p) list(access_profile = function() p)
SA <- st(prof("Super_Admin", list(`Manage Requisitions` = TRUE))); IM <- st(prof("Inventory Manager", list(`Manage Requisitions` = TRUE))); LU <- st(prof("Lab_User", list(`View Inventory` = TRUE)))
PW <- "Zz-Pa55w0rd-ONLY!"
check("policy: only Super_Admin may set credentials", policy_allows(SA, "erp.credentials") && !policy_allows(IM, "erp.credentials") && !policy_allows(LU, "erp.credentials"))
check("status before: not set, no secret", { s <- erp_cred_status(); !s$set && !nzchar(s$updated) })
check("server-side rejection for Lab_User and Inventory_Manager", all(vapply(list(LU, IM), function(x) tryCatch({ erp_cmd_submit(x, "bob", "u", PW); FALSE }, error = function(e) grepl("Super_Admin", conditionMessage(e))), TRUE)) && !length(list.files(erp_cmd_dir(), "^cmd_")))
check("empty fields rejected", tryCatch({ erp_cmd_submit(SA, "admin", "", PW); FALSE }, error = function(e) TRUE))
# ---- remote path: encrypted command -> host timer logic -> vault ----
id <- erp_cmd_submit(SA, "admin", "lab.robot", PW)
cf <- file.path(erp_cmd_dir(), paste0("cmd_", id, ".json"))
check("command file exists and holds only ciphertext", file.exists(cf) && !grepl(PW, paste(readLines(cf, warn = FALSE), collapse = ""), fixed = TRUE) && !grepl("lab.robot", paste(readLines(cf, warn = FALSE), collapse = ""), fixed = TRUE))
check("private key is owner-only", { kf <- erp_cmd_keyfile(); .Platform$OS.type == "windows" || bitwAnd(as.integer(file.info(kf)$mode), 63L) == 0L })
check("nothing saved yet while the command waits", is.null(erp_cred_load()) && is.null(erp_cmd_status(id)))
check("host processes the command", erp_cmd_process() == 1L)
check("command file physically deleted immediately", !file.exists(cf) && !length(list.files(erp_cmd_dir(), "^cmd_")))
check("status DONE with no secret in it", { s <- erp_cmd_status(id); identical(s$status, "DONE") && !grepl(PW, paste(readLines(erp_cmd_status_path(id), warn = FALSE), collapse = ""), fixed = TRUE) })
x <- erp_cred_load(); check("host vault now holds the credentials", identical(x$user, "lab.robot") && identical(x$pass, PW))
erp_cmd_ack(id); check("browser ack removes the status file", is.null(erp_cmd_status(id)))
check("status line shows set + time", { s <- erp_cred_status(); s$set && nzchar(s$updated) })
files <- list.files(work, all.files = TRUE, recursive = TRUE, full.names = TRUE); files <- files[!dir.exists(files)]
check("no plaintext password anywhere on disk", !any(vapply(files, function(f) any(grepl(PW, readLines(f, warn = FALSE, encoding = "latin1"), fixed = TRUE)), TRUE)))
# ---- local path ----
erp_cred_remove(); erp_cred_save("local.user", "Another-Pw-1"); check("local direct save works", identical(erp_cred_load()$user, "local.user"))
# ---- failure / expiry / cancel ----
id2 <- erp_cmd_submit(SA, "admin", "u", PW); f2 <- file.path(erp_cmd_dir(), paste0("cmd_", id2, ".json")); j <- fromJSON(f2); j$requested_at <- format(Sys.time() - 3600, "%Y-%m-%dT%H:%M:%S%z"); write_json(j, f2, auto_unbox = TRUE)
erp_cmd_process(); check("an expired command is refused and deleted", !file.exists(f2) && identical(erp_cmd_status(id2)$status, "ERROR") && identical(erp_cred_load()$user, "local.user"))
id3 <- erp_cmd_submit(SA, "admin", "u", PW); erp_cmd_cancel(id3); check("browser cancel deletes a waiting command", !length(list.files(erp_cmd_dir(), "^cmd_")))
writeLines("garbage", file.path(erp_cmd_dir(), "cmd_bad-0001.json")); erp_cmd_process(); check("garbage command is removed with an ERROR status", !file.exists(file.path(erp_cmd_dir(), "cmd_bad-0001.json")) && identical(erp_cmd_status("bad-0001")$status, "ERROR"))
check("unsafe ids are never used as paths", is.null(erp_cmd_status("../../x")))
check(".gitignore covers the key files", { g <- readLines(file.path(owd, ".gitignore"), warn = FALSE); all(c(".gulab_erp_cmd.key", ".gulab_erp_cmd.pub") %in% g) })
setwd(owd); cat("\nAll", passed, "web credential checks passed.\n")
