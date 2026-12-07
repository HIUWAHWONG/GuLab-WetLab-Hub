# Locate the app folder (tests run from tests/testthat or from the app root).
app_root <- local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "app.R")) && dirname(d) != d) d <- dirname(d)
  d
})
# Load the site configuration and data-store helpers without starting Shiny.
withr_env <- new.env()
Sys.setenv(GULAB_DATA_ROOT = tempfile("gulab-test-data"))
sys.source(file.path(app_root, "R", "site_config.R"), envir = globalenv())
sys.source(file.path(app_root, "R", "data_store.R"), envir = globalenv())
