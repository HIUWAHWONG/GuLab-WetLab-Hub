# v1.6.14 logic test: Recent activity Undo (slot restore from tanks/tank_undo.csv, conflict refusal). Usage: Rscript tools/V1614_TEST.R  (temp data folder)
suppressMessages(library(shiny)); passed <- 0L
check <- function(name, expr) { ok <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE }); if (!ok) stop("FAILED: ", name, call. = FALSE); passed <<- passed + 1L; cat("PASS", name, "\n") }
refuses <- function(expr, pat) tryCatch({ expr; FALSE }, error = function(e) grepl(pat, conditionMessage(e)))
DATA_ROOT <- file.path(tempdir(), "v1614"); dir.create(file.path(DATA_ROOT, "tanks"), recursive = TRUE); APP_ROOT <- getwd(); `%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
source("R/site_config.R"); source("R/ln2_slots.R"); source("R/spatial_service.R", local = FALSE)
T1 <- "LN2-TANK-1"
mk <- function(slot, id = "GULAB-CL-0001", m = "HCT116") ln2_fill_cols(data.frame(Tank = T1, Rack = "A", Box = "1", Slot = as.character(slot), Material = m, `Item ID` = id, Person = "bob", stringsAsFactors = FALSE, check.names = FALSE))
ln2_slots_edit(function(d) rbind(d, mk(1:3)))
# take-out of slots 1,2 recorded, then undone
rem <- ln2_slots_read(T1)[1:2, ]; ln2_slots_edit(function(d) d[3, , drop = FALSE]); ln2_undo_save("U1", T1, NULL, rem)
check("sidecar flags recorded id only", identical(ln2_undo_has(c("U1", "U9")), c(TRUE, FALSE)))
check("unrecorded entry -> NULL (stock-only undo)", is.null(ln2_undo_slots("U9", file.path(DATA_ROOT, "backups"))))
check("undo take-out restores slots 1,2", { it <- ln2_undo_slots("U1", file.path(DATA_ROOT, "backups")); d <- ln2_slots_read(T1); identical(sort(d$Slot), c("1", "2", "3")) && identical(it, "GULAB-CL-0001") && d$Material[d$Slot == "1"] == "HCT116" && ncol(d) == length(ln2_slot_cols) })
check("backup of tank_slots.csv taken", length(list.files(file.path(DATA_ROOT, "backups", "ln2_undo"))) == 1L)
# conflict: removed slot refilled by someone else
ln2_slots_edit(function(d) d[d$Slot == "3", , drop = FALSE]); ln2_undo_save("U2", T1, NULL, rem); ln2_slots_edit(function(d) rbind(d, mk(2, "GULAB-CL-0002", "Other")))
before <- ln2_slots_read(T1)
check("take-out undo refused when slot refilled; file untouched", refuses(ln2_undo_slots("U2", file.path(DATA_ROOT, "backups")), "filled again") && identical(before, ln2_slots_read(T1)))
# put-in undone, and conflicts when vial since removed / changed
ln2_slots_edit(function(d) d[0, ]); added <- mk(5:6); ln2_slots_edit(function(d) rbind(d, added)); ln2_undo_save("U3", T1, added, NULL)
check("undo put-in removes the added slots", { ln2_undo_slots("U3", file.path(DATA_ROOT, "backups")); nrow(ln2_slots_read(T1)) == 0L })
ln2_slots_edit(function(d) rbind(d, added)); ln2_slots_edit(function(d) d[d$Slot != "6", , drop = FALSE])
check("put-in undo refused when a slot was emptied since", refuses(ln2_undo_slots("U3", file.path(DATA_ROOT, "backups")), "emptied or moved") && nrow(ln2_slots_read(T1)) == 1L)
ln2_slots_edit(function(d) { d$Material[1] <- "Edited"; d })
check("put-in undo refused when a slot was edited since", refuses(ln2_undo_slots("U3", file.path(DATA_ROOT, "backups")), "emptied or moved|has been changed"))
# v1.6.16: single-slot move and box swap undo (added/removed keys overlap)
ln2_slots_edit(function(d) d[0, ]); ln2_slots_edit(function(d) rbind(d, mk(1:2)))
b4 <- ln2_slots_read(T1)[1, , drop = FALSE]; ln2_slots_edit(function(d) { d$Slot[1] <- "9"; d }); af <- ln2_slots_read(T1)[ln2_slots_read(T1)$Slot == "9", , drop = FALSE]; ln2_undo_save("U4", T1, af, b4)
check("undo single-slot move puts the vial back", { ln2_undo_slots("U4", file.path(DATA_ROOT, "backups")); identical(sort(ln2_slots_read(T1)$Slot), c("1", "2")) })
ln2_slots_edit(function(d) d[0, ]); ln2_slots_edit(function(d) rbind(d, mk(1:2), { x <- mk(1:2, "GULAB-CL-0002", "Other"); x$Box <- "2"; x }))
bef <- ln2_slots_read(T1); ln2_slots_edit(function(d) { a <- d$Box == "1"; b <- d$Box == "2"; d$Box[a] <- "2"; d$Box[b] <- "1"; d }); aft <- ln2_slots_read(T1); ln2_undo_save("U5", T1, aft, bef)
check("undo box swap (overlapping keys) restores both boxes", { ln2_undo_slots("U5", file.path(DATA_ROOT, "backups")); d <- ln2_slots_read(T1); all(d$Material[d$Box == "1"] == "HCT116") && all(d$Material[d$Box == "2"] == "Other") && nrow(d) == 4L })
cat(passed, "checks passed\n")
