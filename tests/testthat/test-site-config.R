test_that("site markers fall back to neutral defaults", {
  out <- site_apply_tokens('x <- "@@account_label@@ at @@inst_name@@"')
  expect_equal(out, 'x <- "account name at your institution"')
  expect_equal(site_cfg("no_such_key", "fallback"), "fallback")
})

test_that("site values are escaped so they stay valid R strings", {
  old <- site_cfg_all
  assign("site_cfg_all", function() list(nas_unc = "\\\\nas\\share", ship_to = 'Jane "JD" Doe'), envir = globalenv())
  on.exit(assign("site_cfg_all", old, envir = globalenv()))
  code <- site_apply_tokens('a <- "@@nas_unc@@"; b <- "@@ship_to@@"')
  env <- new.env(); eval(parse(text = code), envir = env)
  expect_equal(env$a, "\\\\nas\\share")
  expect_equal(env$b, 'Jane "JD" Doe')
})

test_that("no institution-specific names are written into the code", {
  files <- c(file.path(app_root, "app.R"), list.files(file.path(app_root, "R"), "\\.R$", full.names = TRUE))
  txt <- unlist(lapply(files, readLines, warn = FALSE, encoding = "UTF-8"))
  for (p in c("City of Hope", "COH account", "irwrsrchnas", "zgu_grp")) {
    expect_false(any(grepl(p, txt, fixed = TRUE)), info = p)
  }
})
