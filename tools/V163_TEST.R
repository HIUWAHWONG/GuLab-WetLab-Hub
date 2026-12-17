# v1.6.3 logic test: bulk Rack / Box owner assignment (tank_boxes.csv Owner column). Usage: Rscript tools/V163_TEST.R   (uses a temp data folder, no app data touched)
suppressMessages(library(shiny)); passed <- 0L
check <- function(name, expr) { ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE }); if (!ok) stop("FAILED: ", name, call. = FALSE); passed <<- passed + 1L; cat("PASS", name, "\n") }
DATA_ROOT <- file.path(tempdir(), "v163"); dir.create(file.path(DATA_ROOT, "tanks"), recursive = TRUE); APP_ROOT <- getwd(); `%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
source("R/site_config.R"); source("R/ln2_slots.R"); source("R/spatial_service.R", local = FALSE)
T1 <- "LN2-TANK-1"; T2 <- "LN2-TANK-2"
check("Owner column exists on empty file", "Owner" %in% names(ln2_boxes_read()))
check("legacy 5-column csv gains Owner", { utils::write.csv(data.frame(Tank = T1, Rack = "A", Box = "1", Note = "n", Updated = "2026-01-01"), ln2_boxes_path(), row.names = FALSE); d <- ln2_boxes_read(); "Owner" %in% names(d) && d$Note == "n" })
check("bulk racks A,B (13 boxes each)", { spatial_assign_owner(T1, rep(c("A", "B"), each = 13), rep(as.character(1:13), 2), "Alice Researcher") == 26L })
b <- ln2_boxes_read(T1)
check("rack owner = Alice for A and B", identical(spatial_rack_owner(b, "A", 13L), "Alice Researcher") && identical(spatial_rack_owner(b, "B", 13L), "Alice Researcher"))
check("untouched rack C has no owner", identical(spatial_rack_owner(b, "C", 13L), ""))
check("existing note kept", b$Note[b$Rack == "A" & b$Box == "1"] == "n")
check("multi-box assign B3,B5 -> Bob", { spatial_assign_owner(T1, c("A", "A"), c("3", "5"), "Bob Lee"); b <- ln2_boxes_read(T1); b$Owner[b$Rack == "A" & b$Box == "3"] == "Bob Lee" && b$Owner[b$Rack == "A" & b$Box == "5"] == "Bob Lee" && b$Owner[b$Rack == "A" & b$Box == "4"] == "Alice Researcher" })
check("rack shows Mixed after partial change", identical(spatial_rack_owner(ln2_boxes_read(T1), "A", 13L), "Mixed"))
check("tanks independent", { spatial_assign_owner(T2, "1", "1", "Bob Lee"); nrow(ln2_boxes_read(T2)) == 1L && sum(ln2_boxes_read(T1)$Owner == "Bob Lee") == 2L })
slots <- ln2_fill_cols(data.frame(Tank = T1, Rack = "C", Box = "1", Slot = "1", Person = "Zed", stringsAsFactors = FALSE))
bo <- ln2_box_owners(slots, ln2_boxes_read(T1))
check("explicit owner beats vial-person fallback", bo[["A|3"]] == "Bob Lee" && bo[["C|1"]] == "Zed")
check("My boxes matching (name, first name)", ln2_is_mine("Bob Lee", c("bob", "bob lee")) && !ln2_is_mine("Alice Researcher", c("bob", "bob lee")))
check("Unassigned clears owner; empty rows dropped", { spatial_assign_owner(T1, rep("B", 13), as.character(1:13), "Unassigned"); b <- ln2_boxes_read(T1); !any(b$Rack == "B") && spatial_rack_owner(b, "B", 13L) == "" })
check("persists after re-read (restart)", { rm(list = intersect("x", ls())); identical(ln2_boxes_read(T1)$Owner[ln2_boxes_read(T1)$Rack == "A" & ln2_boxes_read(T1)$Box == "3"], "Bob Lee") })
check("freezer id works the same", { spatial_assign_owner("EQ-FZ-1", rep("2", 3), c("1", "2", "3"), "Alice Researcher"); spatial_rack_owner(ln2_boxes_read("EQ-FZ-1"), "2", 3L) == "Alice Researcher" })
cat(passed, "checks passed\n")
