# Site configuration: everything that belongs to one particular lab / institution (hosts, network paths, people, phone numbers)
# lives in <data folder>/system/site_config.R on the lab's own PC - never in this code. The file returns a list, e.g.
#   list(erp_host = "erp.example.org", nas_unc = "\\\\nas\\share", ship_to = "Jane Doe", ...)
# Code files contain @@key@@ (text) or @@@key@@@ (R value) markers that are filled in from that list when the app starts.
site_config_file <- function() {
  root <- Sys.getenv("GULAB_DATA_ROOT", "")
  if (!nzchar(root)) root <- file.path(Sys.getenv("GULAB_APP_ROOT", getwd()), "data")
  file.path(root, "system", "site_config.R")
}
site_cfg_all <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      f <- site_config_file()
      seed <- file.path(Sys.getenv("GULAB_APP_ROOT", getwd()), "site_seed", "site_config.R")   # delivered privately with an update package, never via GitHub
      if (!file.exists(f) && file.exists(seed)) { dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); try(file.copy(seed, f), silent = TRUE) }
      cache <<- if (file.exists(f)) tryCatch(source(f, local = TRUE, encoding = "UTF-8")$value, error = function(e) { warning("site_config.R could not be read: ", conditionMessage(e)); list() }) else list()
      if (!is.list(cache)) cache <<- list()
      # keys present only in the privately delivered seed (added in newer packages) are picked up without overwriting local values
      if (file.exists(seed)) { sd <- tryCatch(source(seed, local = TRUE, encoding = "UTF-8")$value, error = function(e) list()); if (is.list(sd)) for (k in setdiff(names(sd), names(cache))) cache[[k]] <<- sd[[k]] }
    }
    cache
  }
})
site_cfg <- function(key, default = "") { v <- site_cfg_all()[[key]]; if (is.null(v)) default else v }
site_defaults <- list(erp_host = "erp.invalid", erp_site = "ERPSITE", nas_unc = "\\\\nas.invalid\\share", ship_to = "", default_operator = "", seed_author = "admin",
  facilities_note = "", known_users = "", example_person = "Jane Doe")
# Text marker: the value, escaped so it can sit inside a double-quoted R string. Value marker: R code for the value.
site_apply_tokens <- function(txt) {
  esc <- function(x) gsub("\"", "\\\\\"", gsub("\\", "\\\\", as.character(x)[1], fixed = TRUE), fixed = FALSE)
  m <- unique(unlist(regmatches(txt, gregexpr("@@@[A-Za-z0-9_]+@@@", txt))))
  for (t in m) { k <- gsub("@", "", t, fixed = TRUE); v <- site_cfg(k, list()); txt <- gsub(t, paste(deparse(v, control = c("keepNA", "keepInteger", "niceNames")), collapse = " "), txt, fixed = TRUE) }
  m <- unique(unlist(regmatches(txt, gregexpr("@@[A-Za-z0-9_]+@@", txt))))
  for (t in m) {
    k <- gsub("@", "", t, fixed = TRUE)
    if (identical(k, "erp_host_rx")) { h <- as.character(site_cfg("erp_host", site_defaults$erp_host)); val <- gsub(".", "\\\\.", h, fixed = TRUE) }
    else if (identical(k, "nas_unc")) val <- esc(site_cfg("nas_unc", site_defaults$nas_unc))
    else val <- esc(site_cfg(k, site_defaults[[k]] %||% ""))
    txt <- gsub(t, val, txt, fixed = TRUE)
  }
  txt
}
`%||%` <- function(a, b) if (is.null(a)) b else a
source_site <- function(file, encoding = "UTF-8") {
  t_start <- proc.time()[["elapsed"]]
  on.exit(if (exists("gulab_prof_detail")) gulab_prof_detail(paste("source", basename(file)), (proc.time()[["elapsed"]] - t_start) * 1000), add = TRUE)
  txt <- paste(readLines(file, encoding = encoding, warn = FALSE), collapse = "\n")
  eval(parse(text = site_apply_tokens(txt), keep.source = FALSE), envir = parent.frame())
  invisible(NULL)
}
