# v1.5.0 test: remote ERP command queue, encrypted host credentials, permission matrix. No real ERP is contacted (a mock host runner is used).
# Usage (app folder):  Rscript tools/ERP_QUEUE_TEST.R
suppressMessages({library(shiny); library(jsonlite)})
work <- file.path(tempdir(), "erpq"); unlink(work, recursive = TRUE); dir.create(file.path(work, "system"), recursive = TRUE)
Sys.setenv(GULAB_DATA_ROOT = work, GULAB_APP_ROOT = work); DATA_ROOT <- work
e <- globalenv(); for (n in c("site_config.R", "data_store.R", "auth.R", "auth_policy.R", "erp_credentials.R")) sys.source(file.path("R", n), e)
sys.source("R/erp_queue.R", e)
passed <- 0L; check <- function(name, expr) { ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE }); if (!ok) stop("FAILED: ", name, call. = FALSE); passed <<- passed + 1L; cat("PASS:", name, "\n") }
prof <- function(role, perms = list()) list(authorized = TRUE, role = role, permissions = perms)
P <- list(Super_Admin = prof("Super_Admin", list(`Manage Inventory` = TRUE, `Manage Requisitions` = TRUE, `Manage Users` = TRUE)),
          Inventory_Manager = prof("Inventory Manager", list(`Manage Inventory` = TRUE, `Manage Requisitions` = TRUE)),
          Purchasing = prof("Purchasing", list(`Manage Requisitions` = TRUE)),
          Lab_User = prof("Lab_User", list(`View Inventory` = TRUE, `View Requisitions` = TRUE, `Manage Inventory` = TRUE)),
          Viewer = prof("Viewer", list(`View Inventory` = TRUE)),
          Unknown = list(authorized = FALSE, role = "", permissions = list()))
st <- function(role) list(access_profile = function() P[[role]])
# ---- permission matrix ----
m <- policy_matrix(P)
check("remote ERP trigger: only Super_Admin and Inventory_Manager", identical(names(which(m["erp.remote_trigger", ])), c("Super_Admin", "Inventory_Manager")))
check("adding inventory items: admins only", identical(names(which(m["inventory.add", ])), c("Super_Admin", "Inventory_Manager")))
check("take-out / space store: anyone with Manage Inventory", identical(names(which(m["inventory.take_out", ])), c("Super_Admin", "Inventory_Manager", "Lab_User")) && identical(m["space.store", ], m["inventory.take_out", ]))
check("purchase manage / approve / in-host ERP sync: Manage Requisitions", all(m["purchase.manage", c("Super_Admin", "Inventory_Manager", "Purchasing")]) && !m["purchase.manage", "Lab_User"] && identical(m["erp.sync", ], m["purchase.manage", ]))
check("purchase delete: Manage Requisitions + Manage Users", identical(names(which(m["purchase.delete", ])), "Super_Admin"))
check("an unauthorised profile gets nothing", !any(m[, "Unknown"]))
check("explicit 'Add Inventory Items' column overrides the role rule", policy_allows_profile(prof("Lab_User", list(`Manage Inventory` = TRUE, `Add Inventory Items` = TRUE)), "inventory.add") && !policy_allows_profile(prof("Super_Admin", list(`Manage Inventory` = TRUE, `Add Inventory Items` = FALSE)), "inventory.add"))
check("unknown policy action is an error, not a silent allow", tryCatch({ policy_allows_profile(P$Super_Admin, "nope"); FALSE }, error = function(e) TRUE))
check("legacy helpers agree with the policy", { sys.source("R/phase3.R", e); sys.source("R/phase4.R", e); all(vapply(names(P), function(r) identical(inventory_can_add(st(r)), unname(m["inventory.add", r])) && identical(p4_is_admin(st(r)), unname(m["dashboard.admin_view", r])), TRUE)) })
# ---- queue ----
check("a Lab_User cannot queue an ERP sync", tryCatch({ erp_queue_enqueue(st("Lab_User"), "alice"); FALSE }, error = function(e) grepl("Super_Admin or Inventory_Manager", conditionMessage(e))) && !file.exists(erp_q_path()))
id <- erp_queue_enqueue(st("Super_Admin"), "admin")
j <- erp_queue_job(id)
check("job written as PENDING with requester and timestamp", j$status == "PENDING" && j$requested_by == "admin" && nzchar(j$requested_at) && file.exists(erp_q_path()))
check("a second click reuses the open job", identical(erp_queue_enqueue(st("Inventory_Manager"), "mgr"), id))
seen <- character()
mock <- function(job, progress) { for (v in c(.2, .6)) { progress(v, "mock page"); seen <<- c(seen, erp_queue_job(job$id)$status) }
  list(records = list(a = list(erp = "X/1", status = "Approved", description = "Mock order", key = "a", kind = "order")), orders = 1L) }
erp_queue_process_one(mock)
j <- erp_queue_job(id)
check("host ran the job: RUNNING while reading, DONE afterwards", all(seen == "RUNNING") && j$status == "DONE" && nzchar(j$finished_at))
res <- erp_queue_load_result(id)
check("remote side can load the records the host read", length(res$records) == 1 && res$records$a$description == "Mock order")
check("progress label for each state", grepl("Finished", erp_queue_label(j)) && grepl("Queued", erp_queue_label(list(status = "PENDING", detail = ""))) && grepl("reading ERP", erp_queue_label(list(status = "RUNNING", detail = "x"))))
id2 <- erp_queue_enqueue(st("Super_Admin"), "admin"); erp_queue_process_one(function(job, progress) stop("ERP login needs MFA"))
j2 <- erp_queue_job(id2)
check("a failing host run ends as ERROR with the reason", id2 != id && j2$status == "ERROR" && grepl("MFA", j2$error))
id3 <- erp_queue_enqueue(st("Super_Admin"), "admin")
jobs <- erp_q_read(); jobs[[length(jobs)]]$requested_at <- format(Sys.time() - 4000, "%Y-%m-%dT%H:%M:%S%z"); erp_q_write(jobs)
erp_queue_process_one(mock)   # expires the stale PENDING job instead of running it
check("a job the host never picked up times out as ERROR", erp_queue_job(id3)$status == "ERROR" && grepl("did not pick", erp_queue_job(id3)$error))
raw <- paste(readLines(erp_q_path(), warn = FALSE), collapse = "")
check("queue file holds no credentials", !grepl("pass|secret", raw, ignore.case = TRUE) && fromJSON(erp_q_path())$version == 1)
# ---- credentials ----
owd <- getwd(); setwd(work); Sys.setenv(GULAB_APP_ROOT = work)
check("no credentials stored at first", is.null(erp_cred_load()) && !erp_cred_exists())
erp_cred_save("lab.robot", "S3cret-Passw0rd!")
x <- erp_cred_load()
check("credentials round-trip on the host", identical(x$user, "lab.robot") && identical(x$pass, "S3cret-Passw0rd!"))
files <- list.files(work, all.files = TRUE, recursive = TRUE, full.names = TRUE)
check("the password never appears in plain text in any file", !any(vapply(files[!dir.exists(files)], function(f) any(grepl("S3cret-Passw0rd", readLines(f, warn = FALSE, encoding = "latin1"), fixed = TRUE)), TRUE)))
check("credential files are owner-only", { if (.Platform$OS.type == "windows") TRUE else all(bitwAnd(as.integer(file.info(c(erp_cred_file(), erp_cred_keyfile()))$mode), 63L) == 0L) })
check(".gitignore keeps the credential files and queue out of git", { g <- readLines(file.path(owd, ".gitignore"), warn = FALSE); all(c(".gulab_erp_cred.enc", ".gulab_erp_cred.key", "erp_sync_queue.json") %in% g) })
sys.source(file.path(owd, "R", "erp_queue.R"), e)  # re-source: wrapper must not double wrap
erp_cred_remove(); check("remove deletes the credentials", is.null(erp_cred_load()))
# v1.6.1 sign-in cooldown
check("no cooldown before any auto sign-in", erp_autologin_wait("lab.user") == 0)
erp_autologin_stamp("Lab.User")
check("5-minute cooldown applies to the same account (case-insensitive)", { w <- erp_autologin_wait("lab.user"); w > 290 && w <= 300 })
check("another account is not blocked by the first", erp_autologin_wait("other") == 0)
check("cooldown ends after 5 minutes", erp_autologin_wait("lab.user", now = Sys.time() + 301) == 0)
check("no multi-account / sequential option exists", !any(grepl("Sequential sync|All accounts", unlist(lapply(file.path(owd, c("R/module_requisitions.R", "R/erp_queue.R")), readLines, warn = FALSE)))))
check("credentials dialog shows the compliance notice", any(grepl("Only store credentials you are authorized to use on this workstation.", readLines(file.path(owd, "R/module_requisitions.R"), warn = FALSE), fixed = TRUE)))
cat("\nAll", passed, "ERP queue / permission checks passed.\n")
