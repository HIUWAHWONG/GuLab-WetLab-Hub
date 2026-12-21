# v1.7.6 fast data store tests. Run from the app folder:  Rscript tools/V175_TEST.R
# Builds a throw-away data folder (never touches real data), exercises the fast store + background .xlsx export,
# including a hard kill of the exporter in the middle of a write.
suppressMessages({ library(shiny); library(readxl); library(openxlsx); library(processx) })
app <- normalizePath(getwd(), winslash = "/")
source(file.path(app, "R/data_store.R")); source(file.path(app, "R/fast_store.R"))
pass <- 0L; fails <- character()
check <- function(name, ok) { if (isTRUE(ok)) { pass <<- pass + 1L; cat("PASS:", name, "\n") } else { fails <<- c(fails, name); cat("FAIL:", name, "\n") } }
work <- tempfile("v175_"); dir.create(work)
system2("Rscript", c(file.path(app, "tools/make_test_data.R"), file.path(work, "data")), stdout = FALSE, stderr = FALSE)
data <- file.path(work, "data"); bk <- file.path(work, "backups")
FM <- c(INV_Reagents = "inventory/INV_Reagents.xlsx", Requisitions = "workflow/Requisitions.xlsx", ID_Counters = "system/ID_Counters.xlsx")
# a Requisitions workbook (verified writer path) and a big inventory sheet
req <- data.frame(`Request ID` = sprintf("REQ-%05d", 1:5), `Item Description` = c("a", "b", "line1\nline2", " pad ", "=1+1"), Notes = c("", NA, "x", "y", "z"), check.names = FALSE, stringsAsFactors = FALSE)
write_module_file(normalize_sheet(req), file.path(data, FM[["Requisitions"]]), "Requisitions")
set.seed(2); n <- 3000
big <- as.data.frame(matrix(sprintf("v %s %d", sample(letters, n * 25, TRUE), sample(1e5, n * 25, TRUE)), n, 25), stringsAsFactors = FALSE); names(big) <- c("Item ID", paste0("Col ", 2:25)); big[["Item ID"]] <- sprintf("GULAB-RG-%08d", 1:n)
write_module_file(normalize_sheet(big), file.path(data, FM[["INV_Reagents"]]), "INV_Reagents")
Sys.setenv(GULAB_FAST_EXPORT = "sync")      # deterministic; the async path is covered by the kill test below
gs <- function(...) shiny::isolate(get_sheet(...)); ps <- function(...) shiny::isolate(persist_sheet(...))
xp <- function(s) file.path(data, FM[[s]])

# 1 migration backup, idempotent
check("init turns the store on", isTRUE(gulab_fast_init(data, FM, bk, app)))
mig <- list.files(bk, pattern = "^fast_store_migration_", full.names = TRUE)
check("one timestamped migration backup holds every xlsx", length(mig) == 1 && all(file.exists(file.path(mig, FM))))
check("backup copies are byte-identical", all(unname(tools::md5sum(file.path(mig, FM))) == unname(tools::md5sum(file.path(data, FM)))))
gulab_fast_init(data, FM, bk, app); check("second init makes no second backup", length(list.files(bk, pattern = "^fast_store_migration_")) == 1)

# 2 reads come from the fast copy and equal the xlsx read
x1 <- read_first_sheet_xlsx(xp("INV_Reagents")); f1 <- read_first_sheet(xp("INV_Reagents"))
check("first read fills the fast copy", file.exists(gulab_fast_meta_path(FM[["INV_Reagents"]])))
check("fast read == xlsx read", identical(x1, f1))
t_x <- system.time(for (i in 1:5) read_first_sheet_xlsx(xp("INV_Reagents")))[["elapsed"]] / 5
t_f <- system.time({ for (i in 1:5) { rm(list = ls(.gulab_fast$mem), envir = .gulab_fast$mem); read_first_sheet(xp("INV_Reagents")) } })[["elapsed"]] / 5
cat(sprintf("  read 3000x25: xlsx %.0f ms, fast (cold memory) %.0f ms\n", t_x * 1000, t_f * 1000))
check("fast read is at least 3x faster", t_f * 3 < t_x)
check("signature is cheap and stable", identical(module_file_signature(xp("INV_Reagents")), module_file_signature(xp("INV_Reagents"))) && grepl("^fast:", module_file_signature(xp("INV_Reagents"))))

# 3 save: fast copy now, xlsx later; parity after export for both writer paths
mkstore <- function() create_data_store(data, FM, bk, initial_modules = names(FM))
store <- isolate(mkstore())
Sys.setenv(GULAB_FAST_EXPORT = "none")      # keep exports pending until we ask
kick_off <- function() {}                    # (kick is skipped below by overriding)
real_kick <- gulab_fast_kick; gulab_fast_kick <- function() invisible(FALSE)
d <- gs(store, "INV_Reagents"); d[["Col 2"]][5] <- "EDITED"; d[["Col 3"]][6] <- ""; d[["Col 4"]][7] <- NA
xlsx_before <- unname(tools::md5sum(xp("INV_Reagents")))
ps(store, "INV_Reagents", d)    # warm-up save (the first save of a day also copies the daily backup)
t_save <- system.time(ps(store, "INV_Reagents", d))[["elapsed"]]
check("save leaves the xlsx untouched for now", identical(unname(tools::md5sum(xp("INV_Reagents"))), xlsx_before))
check("one entry is pending", length(gulab_fast_pending()) == 1)
check("a second session sees the saved data at once", read_first_sheet(xp("INV_Reagents"))[["Col 2"]][5] == "EDITED")
sig_pending <- module_file_signature(xp("INV_Reagents"))
r <- gs(store, "Requisitions"); r[["Notes"]][1] <- "saved fast"; ps(store, "Requisitions", r)
check("two entries pending", length(gulab_fast_pending()) == 2)
gulab_fast_kick <- real_kick; Sys.setenv(GULAB_FAST_EXPORT = "sync")
check("export clears the queue", gulab_fast_export_all() == 0L)
check("xlsx now holds the edit", read_first_sheet_xlsx(xp("INV_Reagents"))[["Col 2"]][5] == "EDITED")
check("fast copy == xlsx for the plain writer", identical(read_first_sheet(xp("INV_Reagents")), read_first_sheet_xlsx(xp("INV_Reagents"))))
check("fast copy == xlsx for the verified writer (Requisitions)", identical(read_first_sheet(xp("Requisitions")), read_first_sheet_xlsx(xp("Requisitions"))))
check("signature does not change when the export finishes", identical(sig_pending, module_file_signature(xp("INV_Reagents"))))
check("xlsx keeps its table layout (header row, same file name)", identical(names(read_first_sheet_xlsx(xp("INV_Reagents"))), names(d)[names(d) != ".row_id"] |> c(".row_id")))
cat(sprintf("  save 3000x25: %.0f ms on the click path (the xlsx used to be written here)\n", t_save * 1000))
t_old <- system.time(write_module_file(d, tempfile(fileext = ".xlsx"), "INV_Reagents"))[["elapsed"]]
check("save is at least 5x faster than the xlsx write alone", t_save * 5 < t_old)

# 4 the xlsx is newer: edited outside the app
ext <- read_first_sheet_xlsx(xp("INV_Reagents")); ext[["Col 2"]][9] <- "BY EXCEL"; Sys.sleep(1.1)
write_module_file(ext, xp("INV_Reagents"), "INV_Reagents")
check("outside xlsx edit is read, not the fast copy", read_first_sheet(xp("INV_Reagents"))[["Col 2"]][9] == "BY EXCEL")
check("signature changed so open sessions notice", !identical(sig_pending, module_file_signature(xp("INV_Reagents"))))
# external edit while a save is still pending: xlsx wins, the unexported save is kept
d <- gs(store, "INV_Reagents"); d[["Col 2"]][1] <- "PENDING SAVE"
gulab_fast_kick <- function() invisible(FALSE); ps(store, "INV_Reagents", d); gulab_fast_kick <- real_kick
ext <- read_first_sheet_xlsx(xp("INV_Reagents")); ext[["Col 2"]][2] <- "EXCEL WON"; Sys.sleep(1.1); write_module_file(ext, xp("INV_Reagents"), "INV_Reagents")
gulab_fast_export_all()
cur <- read_first_sheet(xp("INV_Reagents"))
check("xlsx edit wins over an unexported save", cur[["Col 2"]][2] == "EXCEL WON" && cur[["Col 2"]][1] != "PENDING SAVE")
check("the unexported save is kept in backups/fast_conflicts", length(list.files(file.path(bk, "fast_conflicts"))) >= 1)
check("nothing left pending", length(gulab_fast_pending()) == 0)

# 5 crash during export (real hard kill of the background exporter)
store <- isolate(mkstore()); d <- gs(store, "INV_Reagents"); d[["Col 2"]][3] <- "SURVIVES CRASH"
gulab_fast_kick <- function() invisible(FALSE); ps(store, "INV_Reagents", d); gulab_fast_kick <- real_kick
before <- unname(tools::md5sum(xp("INV_Reagents")))
Sys.setenv(GULAB_FAST_EXPORT = "async", GULAB_FAST_TEST_PAUSE = "30")
p <- process$new(file.path(R.home("bin"), "Rscript"), c(file.path(app, "tools/fast_export.R"), data, bk, app), stdout = "|", stderr = "2>&1", cleanup = FALSE)
for (i in 1:400) { if (length(list.files(file.path(data, "inventory"), pattern = "^\\.~.*tmp\\.xlsx$", all.files = TRUE)) || !p$is_alive()) break; Sys.sleep(0.05) }
killed_mid <- p$is_alive() && length(list.files(file.path(data, "inventory"), pattern = "^\\.~.*tmp\\.xlsx$", all.files = TRUE)) > 0
cat("  exporter output: ", paste(p$read_output(), collapse=" "), "\n"); p$kill(); p$wait()
check("(exporter was killed while writing its temp file)", killed_mid)
check("real xlsx is intact after the crash", identical(unname(tools::md5sum(xp("INV_Reagents"))), before) && !inherits(try(read_first_sheet_xlsx(xp("INV_Reagents")), silent = TRUE), "try-error"))
check("save is still served from the fast copy and still pending", read_first_sheet(xp("INV_Reagents"))[["Col 2"]][3] == "SURVIVES CRASH" && length(gulab_fast_pending()) == 1)
unlink(file.path(data, "_exporter.lock"), recursive = TRUE); unlink(file.path(gulab_fast_dir(), "_exporter.lock"), recursive = TRUE)  # the killed exporter's lock (also expires by itself after 2 min)
Sys.setenv(GULAB_FAST_EXPORT = "sync", GULAB_FAST_TEST_PAUSE = "0")
check("next pass finishes the export", gulab_fast_export_all() == 0L && read_first_sheet_xlsx(xp("INV_Reagents"))[["Col 2"]][3] == "SURVIVES CRASH")
check("running it again changes nothing (idempotent)", { h <- unname(tools::md5sum(xp("INV_Reagents"))); gulab_fast_export_all(); identical(h, unname(tools::md5sum(xp("INV_Reagents")))) })
# crash after the rename but before the meta was finalised
store <- isolate(mkstore()); d <- gs(store, "INV_Reagents"); d[["Col 2"]][4] <- "RENAMED THEN CRASH"
gulab_fast_kick <- function() invisible(FALSE); ps(store, "INV_Reagents", d); gulab_fast_kick <- real_kick
mp <- gulab_fast_meta_path(FM[["INV_Reagents"]]); m <- readRDS(mp)
tmp <- file.path(data, "inventory", ".~x.xlsx"); write_module_file(readRDS(gulab_fast_data_path(FM[["INV_Reagents"]], m$token)), tmp, "INV_Reagents")
m$next_sig <- gulab_fast_fp(tmp); saveRDS(m, mp); file.rename(tmp, xp("INV_Reagents"))
check("xlsx renamed in but meta not finalised: fast copy still valid", read_first_sheet(xp("INV_Reagents"))[["Col 2"]][4] == "RENAMED THEN CRASH")
check("recovery finalises without losing anything", gulab_fast_export_all() == 0L && identical(read_first_sheet(xp("INV_Reagents")), read_first_sheet_xlsx(xp("INV_Reagents"))))
# damaged fast files fall back to the xlsx
writeBin(as.raw(1:20), gulab_fast_data_path(FM[["INV_Reagents"]], readRDS(mp)$token)); rm(list = ls(.gulab_fast$mem), envir = .gulab_fast$mem)
check("damaged fast copy falls back to the xlsx", nrow(read_first_sheet(xp("INV_Reagents"))) == n)
unlink(gulab_fast_dir(), recursive = TRUE); dir.create(gulab_fast_dir())
check("deleting .fast loses nothing", nrow(read_first_sheet(xp("INV_Reagents"))) == n)

# 6 a newer save replaces one that is still exporting (token superseded)
store <- isolate(mkstore()); d <- gs(store, "INV_Reagents"); gulab_fast_kick <- function() invisible(FALSE)
d[["Col 2"]][1] <- "one"; ps(store, "INV_Reagents", d); m1 <- readRDS(mp)
d[["Col 2"]][1] <- "two"; ps(store, "INV_Reagents", d); gulab_fast_kick <- real_kick
check("old export skips a superseded save", identical(gulab_fast_export_one(mp), "done") && read_first_sheet_xlsx(xp("INV_Reagents"))[["Col 2"]][1] == "two")
# lock: export waits for a save in progress
lk <- paste0(xp("INV_Reagents"), ".lock"); gulab_fast_kick <- function() invisible(FALSE)
d[["Col 2"]][1] <- "three"; ps(store, "INV_Reagents", d); gulab_fast_kick <- real_kick; dir.create(lk)
bg <- process$new("Rscript", c("-e", sprintf("Sys.sleep(1.5); unlink('%s', recursive=TRUE)", lk)), cleanup = FALSE)
t0 <- Sys.time(); gulab_fast_export_all(); waited <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
check("exporter honours the existing file lock", waited > 1 && read_first_sheet_xlsx(xp("INV_Reagents"))[["Col 2"]][1] == "three")

# 7 switch off: pending is flushed first, then plain xlsx mode
gulab_fast_kick <- function() invisible(FALSE); d[["Col 2"]][1] <- "four"; ps(store, "INV_Reagents", d); gulab_fast_kick <- real_kick
Sys.setenv(GULAB_FAST_STORE = "false"); gulab_fast_init(data, FM, bk, app)
check("GULAB_FAST_STORE=false flushes pending exports", read_first_sheet_xlsx(xp("INV_Reagents"))[["Col 2"]][1] == "four")
check("and then reads/writes the xlsx directly", !gulab_fast_tracked(xp("INV_Reagents")) && identical(module_file_signature(xp("INV_Reagents")), unname(tools::md5sum(xp("INV_Reagents")))))
ps(store <- isolate(mkstore()), "INV_Reagents", within(gs(store, "INV_Reagents"), `Col 2`[1] <- "five"))
check("save in off mode writes the xlsx synchronously", read_first_sheet_xlsx(xp("INV_Reagents"))[["Col 2"]][1] == "five")
Sys.setenv(GULAB_FAST_STORE = "true"); gulab_fast_init(data, FM, bk, app)
check("switching back on picks up the xlsx", read_first_sheet(xp("INV_Reagents"))[["Col 2"]][1] == "five")

cat(sprintf("\n%d passed, %d failed\n", pass, length(fails))); if (length(fails)) { cat(paste("FAILED:", fails), sep = "\n"); quit(status = 1L) }
