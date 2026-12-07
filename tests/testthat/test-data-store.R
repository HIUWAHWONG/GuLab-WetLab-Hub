test_that("headers are cleaned, blank and duplicate names made unique", {
  expect_equal(clean_headers(c(" Item Name ", "", "Vendor\nSupplier", "Item Name", NA)),
               c("Item Name", "Unnamed_1", "Vendor Supplier", "Item Name_1", "Unnamed_2"))
})

test_that("blank rows are dropped and a row id is added", {
  df <- data.frame(a = c("x", "", NA), b = c("1", " ", NA), stringsAsFactors = FALSE)
  out <- normalize_sheet(df)
  expect_equal(nrow(out), 1L)
  expect_equal(out$.row_id, 1L)
})

test_that("a sheet written to disk reads back as text", {
  f <- tempfile(fileext = ".xlsx")
  openxlsx::write.xlsx(data.frame(`Item ID` = c("GULAB-RG-00000001", "GULAB-RG-00000002"), Qty = c(2, 10), check.names = FALSE), f)
  out <- read_first_sheet(f)
  expect_equal(out[["Item ID"]], c("GULAB-RG-00000001", "GULAB-RG-00000002"))
  expect_type(out$Qty, "character")
})

test_that("missing module files are reported by name", {
  expect_error(load_split_data(tempfile(), c(Requisitions = "workflow/Requisitions.xlsx")), "Requisitions")
})

test_that("a file changed on disk after loading blocks the save", {
  root <- tempfile(); dir.create(file.path(root, "system"), recursive = TRUE)
  f <- file.path(root, "system", "Locations.xlsx")
  openxlsx::write.xlsx(data.frame(`Location Code` = "F-80-1", check.names = FALSE), f)
  store <- list(data_root = root, file_map = c(Locations = "system/Locations.xlsx"),
                signatures = list(Locations = module_file_signature(f)))
  skip_if_not(exists("module_disk_path"))
  expect_true(gulab_assert_module_current_strict(store, "Locations"))
  Sys.sleep(1.1)
  openxlsx::write.xlsx(data.frame(`Location Code` = c("F-80-1", "F-80-2"), check.names = FALSE), f)
  expect_error(gulab_assert_module_current_strict(store, "Locations"), "changed on disk")
})
