# Shared R package check / silent install (v1.5.5). Used at app start (app.R) and by tools/Install_Dependencies.R.
# Pure base R so it can run before any library() call. Fails soft: offline or read-only library = one clear log line, the app still starts.
# Set GULAB_AUTO_INSTALL=0 to turn the automatic install off (the check and the log line stay).
gulab_deps_required <- c("shiny", "bslib", "DT", "readxl", "openxlsx", "dplyr", "stringr", "lubridate", "htmltools", "htmlwidgets", "jsonlite", "zip", "digest", "mime", "commonmark",
                         "later", "processx", "httpuv", "sodium")
# Genuinely optional: each feature checks requireNamespace() itself and offers its own setup, so these are reported but never auto-installed
# (chromote needs a local Chrome and is installed on demand by "Enable browser"; pdftools / tesseract need system libraries; keyring is only for ERP auto-login).
gulab_deps_optional <- c(chromote = "ERP browser reading (Sync with ERP > Enable browser)", pdftools = "PDF text in Paste / PDF", tesseract = "OCR for scanned PDFs", keyring = "optional ERP auto-login")

# v1.13.0: checks the installed library on disk instead of loading every package (loading 18 namespaces cost ~0.5 s at each start).
gulab_pkg_installed <- function(p) nzchar(system.file(package = p))
gulab_deps_missing <- function(pkgs = gulab_deps_required) pkgs[!vapply(pkgs, gulab_pkg_installed, logical(1))]

gulab_ensure_dependencies <- function(pkgs = gulab_deps_required, repos = Sys.getenv("GULAB_CRAN_REPO", "https://cloud.r-project.org"),
                                      install = !identical(Sys.getenv("GULAB_AUTO_INSTALL", "1"), "0"), log = function(...) message("[deps] ", ...)) {
  miss <- gulab_deps_missing(pkgs); failed <- character(); installed <- character()
  if (length(miss)) {
    if (!install) { log("Missing R packages: ", paste(miss, collapse = ", "), " (auto-install is off; run: Rscript tools/Install_Dependencies.R)") }
    else {
      log("Installing missing R packages: ", paste(miss, collapse = ", "), " ...")
      tryCatch(suppressWarnings(utils::install.packages(miss, repos = repos, quiet = TRUE, dependencies = NA)), error = function(e) log("Install did not finish: ", conditionMessage(e)))
      left <- gulab_deps_missing(miss); installed <- setdiff(miss, left); failed <- left
      if (length(installed)) log("Installed: ", paste(installed, collapse = ", "))
      if (length(failed)) log("Could not install: ", paste(failed, collapse = ", "), ". Check the internet connection and write access to the R library, then run: Rscript tools/Install_Dependencies.R")
    }
  }
  opt <- names(gulab_deps_optional)[!vapply(names(gulab_deps_optional), gulab_pkg_installed, logical(1))]
  invisible(list(missing = miss, installed = installed, failed = failed, optional_missing = opt))
}
