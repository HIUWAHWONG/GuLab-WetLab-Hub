# v1.5.5 test: shared dependency check (R/deps.R). Usage (app folder): Rscript tools/DEPS_TEST.R
source("R/deps.R", encoding = "UTF-8"); n <- 0L; bad <- 0L
check <- function(m, ok) { n <<- n + 1L; if (isTRUE(ok)) cat("PASS:", m, "\n") else { bad <<- bad + 1L; cat("FAIL:", m, "\n") } }
msgs <- character(); lg <- function(...) msgs <<- c(msgs, paste0(...))
r <- gulab_ensure_dependencies(c("stats", "utils"), log = lg); check("nothing missing: silent, no install", !length(r$missing) && !length(msgs))
r <- gulab_ensure_dependencies(c("stats", "zzNoSuchPkg1"), install = FALSE, log = lg); check("missing package reported, not installed when auto-install is off", identical(r$missing, "zzNoSuchPkg1") && any(grepl("auto-install is off", msgs)))
msgs <- character(); r <- gulab_ensure_dependencies("zzNoSuchPkg1", repos = "http://127.0.0.1:9", install = TRUE, log = lg)
check("offline / unavailable: fails soft with one clear log line", identical(r$failed, "zzNoSuchPkg1") && any(grepl("Could not install", msgs)))
check("optional packages are never auto-installed", !any(names(gulab_deps_optional) %in% gulab_deps_required))
src <- paste(readLines("app.R", warn = FALSE), collapse = "\n"); used <- unique(c(regmatches(src, gregexpr("(?<=library\\()[A-Za-z0-9.]+", src, perl = TRUE))[[1]]))
check("every library() in app.R is in the required list", all(used %in% gulab_deps_required))
files <- c("app.R", list.files("R", "[.]R$", full.names = TRUE), "run_server.R"); txt <- paste(unlist(lapply(files, readLines, warn = FALSE)), collapse = "\n")
ns <- unique(regmatches(txt, gregexpr("\\b[A-Za-z][A-Za-z0-9.]+(?=::)", txt, perl = TRUE))[[1]]); ns <- ns[ns %in% rownames(utils::available.packages(contriburl = character()))  | TRUE]
known <- c(gulab_deps_required, names(gulab_deps_optional), "stats", "utils", "tools", "graphics", "grDevices", "methods", "compiler")
cand <- setdiff(ns, known); cand <- cand[vapply(cand, function(p) nzchar(system.file(package = p)), TRUE)]
check(paste0("every installed package used via pkg:: is declared (undeclared: ", paste(cand, collapse = ","), ")"), !length(cand))
cat(if (bad) paste(bad, "of", n, "checks FAILED\n") else paste("All", n, "dependency checks passed.\n")); if (bad) quit(status = 1L)
