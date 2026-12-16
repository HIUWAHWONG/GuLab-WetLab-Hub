# Phase 4 logic test (v1.4.49): role split, Find columns / Key Specs / merged Location, page titles, design-token files.
# Works on a COPY of a data folder, never on the original. Usage (from the app folder): Rscript tools/PHASE4_TEST.R <data_folder>
suppressMessages({library(shiny); library(bslib); library(DT); library(readxl); library(openxlsx); library(dplyr); library(stringr); library(lubridate)})
args <- commandArgs(trailingOnly = TRUE); src <- if (length(args)) args[[1]] else "data"
work <- file.path(tempdir(), "phase4_data"); unlink(work, recursive = TRUE); dir.create(work); file.copy(list.files(src, full.names = TRUE), work, recursive = TRUE)
Sys.setenv(GULAB_DATA_ROOT = work, GULAB_APP_ROOT = getwd()); APP_ROOT <- getwd(); DATA_ROOT <- work
passed <- 0L
check <- function(name, expr) { ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE }); if (!ok) stop("FAILED: ", name, call. = FALSE); passed <<- passed + 1L; message("PASS: ", name) }
e <- globalenv(); for (n in c("site_config.R", "data_store.R", "ui_helpers.R", "auth_policy.R","spatial_service.R","comp_grid.R","phase3.R", "phase4.R")) sys.source(file.path("R", n), e)

# ---- role split ---------------------------------------------------------------------------------------------------------
mk <- function(role, perms = list()) list(authorized = TRUE, role = role, permissions = perms)
st <- function(p) list(access_profile = function() p)
check("Super_Admin and Inventory_Manager are admins (spelling tolerant)", p4_is_admin(st(mk("Super Admin"))) && p4_is_admin(st(mk("Inventory_Manager"))))
check("Lab_User and Inventory_Editor are members", !p4_is_admin(st(mk("Lab_User"))) && !p4_is_admin(st(mk("Inventory_Editor", list(`Manage Inventory` = TRUE)))))
check("anybody who manages requisitions gets the purchasing view", p4_is_admin(st(mk("Purchaser", list(`Manage Requisitions` = TRUE)))))
check("an unauthorised profile is never admin", !p4_is_admin(st(list(authorized = FALSE, role = "Super_Admin"))))

# ---- page titles ----------------------------------------------------------------------------------------------------------
check("page_header draws no second title or subtitle", is.null(page_header("Find", "sub")))
check("page_header keeps only the actions row", { h <- as.character(page_header("Find", "sub", shiny::actionButton("x", "Go"))); grepl("p4-page-actions", h) && !grepl("<h1", h) && grepl("Go", h) })

# ---- Find: Key Specs / Location / Last Updated -------------------------------------------------------------------------------
cl <- data.frame(`Item Name` = c("A", "B"), `Freeze Passage` = c("P5", "7"), `Reported Subtype or Cell Type` = c("B-ALL", ""), `Stock Quantity` = c("3", "0"), `Location Code` = "LN2-TANK-1", `Location Detail` = c("A-1 (3)", ""), `Last Verified Date` = c("2026-12-01", ""), `Latest Inventory Date` = c("", "2026-11-30"), check.names = FALSE, stringsAsFactors = FALSE)
check("cell line Key Specs = passage + subtype", identical(p4_key_specs(cl, "cell_lines"), c("P 5 · B-ALL", "P 7")) || identical(p4_key_specs(cl, "cell_lines"), c("P5 · B-ALL", "P7")))
pdx <- data.frame(`PDX Passage` = "3", `In Vitro Culture / OP9 Requirement` = "Required", check.names = FALSE, stringsAsFactors = FALSE)
check("PDX Key Specs = passage + OP9", grepl("OP9: Required", p4_key_specs(pdx, "pdx")) && grepl("3", p4_key_specs(pdx, "pdx")))
ab <- data.frame(`Working Dilution` = "1:200", `Catalog Number` = "ab123", check.names = FALSE, stringsAsFactors = FALSE)
check("antibody Key Specs = dilution + catalog #", identical(p4_key_specs(ab, "antibodies"), "Dilution 1:200 · Cat# ab123"))
rg <- data.frame(`Catalog Number` = "C1", `Expiration Date` = "2027-01-01", check.names = FALSE, stringsAsFactors = FALSE)
check("reagent Key Specs = catalog # + expiration", identical(p4_key_specs(rg, "reagents"), "Cat# C1 · Exp 2027-01-01"))
check("Location merges code and detail; tank codes read 'Tank 1'", identical(p4_location_text(cl[["Location Code"]], cl[["Location Detail"]]), c("Tank 1 · A-1 (3)", "Tank 1")))
check("Last Updated falls back across date columns", identical(p4_last_updated(cl), c("2026-12-01", "2026-11-30")))
rgs <- data.frame(`Item Name` = "x", `Stock Quantity` = "2", Unit = "EA", check.names = FALSE, stringsAsFactors = FALSE)
check("-1 rule: stock-counted reagent yes, cell line sheet no", all(p4_can_take(rgs, "INV_Reagents")) && !any(p4_can_take(rgs, "INV_Cell_Lines")))

# ---- inventory_all_records carries the new columns and keeps the old ones ----------------------------------------------------------------
defs <- list(cell_lines = list(title = "Cell Lines", sheet = "INV_Cell_Lines"), antibodies = list(title = "Antibodies", sheet = "INV_Antibodies"))
sheets <- list(INV_Cell_Lines = cl, INV_Antibodies = data.frame(`Item ID` = "GULAB-AB-1", `Item Name` = "Anti-CD3", `Stock Quantity` = "2", Unit = "EA", `Location Code` = "FRZ-1", `Location Detail` = "Box C7", `Working Dilution` = "1:100", check.names = FALSE, stringsAsFactors = FALSE))
r <- inventory_all_records(sheets, defs, "")
check("records expose Location / Key Specs / Last Updated / .can_take plus the old columns", all(c("Location", "Key Specs", "Last Updated", ".can_take", "Location Code", "Item ID", ".asset_key", ".item_id") %in% names(r)))
check("antibody row: merged location + key specs + -1 allowed", { a <- r[r$Category == "Antibodies", ]; a$Location == "FRZ-1 · Box C7" && grepl("Dilution 1:100", a$`Key Specs`) && a$.can_take })
check("cell line rows are never -1-able", !any(r$.can_take[r$Category == "Cell Lines"]))

# ---- design tokens / wiring -------------------------------------------------------------------------------------------------------------
tok <- readLines("www/gulab-core.css", warn = FALSE, encoding = "UTF-8"); tt <- paste(tok, collapse = "\n")
check("design tokens define the agreed palette, 34px/6px/13px controls and 38px rows", all(vapply(c("#F8FAFC", "#FFFFFF", "#E2E8F0", "#0F172A", "#64748B", "#2563EB", "#1D4ED8", "--gl-ctl-h: 34px", "--gl-radius: 6px", "--gl-font: 13px", "--gl-row-h: 38px"), grepl, TRUE, x = tt, fixed = TRUE)))
check("soft status colours: red / amber / green", all(vapply(c("--gl-red-bg", "--gl-amber-bg", "--gl-green-bg"), grepl, TRUE, x = tt, fixed = TRUE)))
app <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
core_txt <- tt
check("one stylesheet (gulab-core.css): tokens first, phase4 section after phase3, v1.5.0 minimalist layer last; no old css files left", { p <- function(x) regexpr(x, core_txt, fixed = TRUE)[1]
  p("00-design-tokens.css (merged)") < p("computers-ui.css (merged)") && p("phase4.css (merged)") > p("phase3.css (merged)") && p("===== v1.5.0 minimalist layer") > p("phase4.css (merged)") && !length(setdiff(list.files("www", pattern = "[.]css$"), "gulab-core.css")) && grepl("gulab-core.css", app, fixed = TRUE) })
check("single reactive bus: overview is recalculated on every write while the Dashboard is open, and LN2 bumps slots_rev", grepl("observeEvent(overview_dirty()", app, fixed = TRUE) && grepl("slots_rev", paste(readLines("R/module_ln2.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n"), fixed = TRUE))
check("no module draws its own big page title any more", !grepl("page_header\\(\"Dashboard\"", app))
message("\nAll ", passed, " Phase 4 checks passed.")
