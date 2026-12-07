test_that("every R file parses after site markers are filled in", {
  files <- c(file.path(app_root, "app.R"), list.files(file.path(app_root, "R"), "\\.R$", full.names = TRUE))
  for (f in files) {
    txt <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    expect_silent(parse(text = site_apply_tokens(txt), keep.source = FALSE))
  }
})
