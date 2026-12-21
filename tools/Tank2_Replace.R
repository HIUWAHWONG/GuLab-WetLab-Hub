# One-off: replace LN2-TANK-2 contents from tank2_inv*.json (v1.7.1).
# Usage: Rscript tools/Tank2_Replace.R --data C:/GuLab/data --json <folder with tank2_inv*.json> [--apply]
# Without --apply nothing is written (dry run: prints before/after counts).
# Rules: LN2-TANK-1 untouched; in LN2-TANK-2 boxes whose slot rows or box row mention "qing" (any case, any column) are kept whole;
# every other TANK-2 slot is removed; JSON rows (slot ranges expanded) are written as-is (no renaming, no Item ID); tank_boxes.csv gets the new boxes.
args <- commandArgs(TRUE)
arg <- function(k, d = "") { i <- match(k, args); if (is.na(i) || i == length(args)) d else args[i + 1L] }
data_dir <- arg("--data", "C:/GuLab/data"); json_dir <- arg("--json", "."); apply_it <- "--apply" %in% args
TANK <- "LN2-TANK-2"
if (!requireNamespace("jsonlite", quietly = TRUE)) stop("Package jsonlite is missing (install.packages('jsonlite')).")
find_csv <- function(nm) { for (p in c(file.path(data_dir, "tanks", nm), file.path(data_dir, nm))) if (file.exists(p)) return(p); stop("Cannot find ", nm, " under ", data_dir) }
f_slots <- find_csv("tank_slots.csv"); f_boxes <- find_csv("tank_boxes.csv")
rd <- function(f) utils::read.csv(f, colClasses = "character", check.names = FALSE, fileEncoding = "UTF-8", na.strings = character())
slots <- rd(f_slots); boxes <- rd(f_boxes)
files <- sort(list.files(json_dir, pattern = "^tank2_inv.*\\.json$", full.names = TRUE)); if (!length(files)) stop("No tank2_inv*.json in ", json_dir)
s_chr <- function(x) if (is.null(x) || length(x) == 0 || is.na(x)) "" else as.character(x)
new <- list()
for (f in files) { js <- jsonlite::fromJSON(f, simplifyDataFrame = FALSE)
  for (r in js) { s <- trimws(s_chr(r$s)); ab <- suppressWarnings(as.integer(strsplit(s, "-", fixed = TRUE)[[1]]))
    if (!length(ab) || anyNA(ab)) stop("Bad slot '", s, "' in ", basename(f)); rng <- if (length(ab) == 1L) ab else ab[1]:ab[2]
    for (k in rng) new[[length(new) + 1L]] <- c(Tank = TANK, Rack = s_chr(r$r), Box = s_chr(r$b), Slot = as.character(k), Material = s_chr(r$m), Passage = s_chr(r$p),
      Source = s_chr(r$src), Person = s_chr(r$per), Date = s_chr(r$d), Note = s_chr(r$n), Original = s_chr(r$o)) } }
new <- as.data.frame(do.call(rbind, new), stringsAsFactors = FALSE, check.names = FALSE)
cat("JSON files:", length(files), " expanded slots:", nrow(new), "\n")
if (anyDuplicated(paste(new$Rack, new$Box, new$Slot))) stop("Duplicate slot positions inside the JSON; nothing written.")
is_t2 <- slots$Tank == TANK
has_qing <- function(d) apply(d, 1, function(x) any(grepl("qing", x, ignore.case = TRUE)))
qs <- slots[is_t2, , drop = FALSE]; qb <- boxes[boxes$Tank == TANK, , drop = FALSE]
keep_pos <- unique(c(paste(qs$Rack, qs$Box)[has_qing(qs)], paste(qb$Rack, qb$Box)[has_qing(qb)]))
cat("Qing boxes kept in", TANK, "(", length(keep_pos), "):", paste(sub(" ", "-", keep_pos), collapse = ", "), "\n")
keep_row <- is_t2 & paste(slots$Rack, slots$Box) %in% keep_pos
clash <- paste(new$Rack, new$Box) %in% keep_pos
if (any(clash)) cat("NOTE:", sum(clash), "JSON slots fall in Qing boxes and are SKIPPED (the Qing box is kept as is).\n")
new <- new[!clash, , drop = FALSE]
for (k in setdiff(names(slots), names(new))) new[[k]] <- ""
new[["Updated"]] <- format(Sys.time(), "%Y-%m-%d %H:%M"); new[["Updated By"]] <- "Tank2_Replace"
out <- rbind(slots[!is_t2 | keep_row, , drop = FALSE], new[, names(slots), drop = FALSE])
nb <- unique(new[, c("Rack", "Box")]); have <- paste(boxes$Tank, boxes$Rack, boxes$Box)
add <- nb[!paste(TANK, nb$Rack, nb$Box) %in% have, , drop = FALSE]
box_add <- if (nrow(add)) { b <- as.data.frame(matrix("", nrow(add), length(names(boxes))), stringsAsFactors = FALSE); names(b) <- names(boxes); b$Tank <- TANK; b$Rack <- add$Rack; b$Box <- add$Box; b } else boxes[0, ]
cnt <- function(d, t) sum(d$Tank == t)
cat(sprintf("TANK-1 slots: %d -> %d (must be equal)\n", cnt(slots, "LN2-TANK-1"), cnt(out, "LN2-TANK-1")))
cat(sprintf("TANK-2 slots: %d -> %d  (kept Qing: %d, new: %d)\n", cnt(slots, TANK), cnt(out, TANK), sum(keep_row), nrow(new)))
cat(sprintf("tank_boxes rows: %d -> %d (+%d new TANK-2 boxes)\n", nrow(boxes), nrow(boxes) + nrow(box_add), nrow(box_add)))
cat("New TANK-2 slots per rack:", paste(names(table(as.integer(new$Rack))), table(as.integer(new$Rack)), sep = "=", collapse = "  "), "\n")
cat("Max box per rack:", paste(tapply(as.integer(nb$Box), as.integer(nb$Rack), max)[order(as.integer(names(tapply(as.integer(nb$Box), as.integer(nb$Rack), max))))], collapse = " "), "(racks 1..12)\n")
if (!apply_it) { cat("\nDRY RUN - nothing written. Add --apply to write.\n"); quit(status = 0) }
bdir <- file.path(dirname(normalizePath(data_dir, winslash = "/", mustWork = FALSE)), "backups"); dir.create(bdir, recursive = TRUE, showWarnings = FALSE)
st <- format(Sys.time(), "%Y%m%d_%H%M%S")
for (f in c(f_slots, f_boxes)) { dst <- file.path(bdir, paste0(sub("\\.csv$", "", basename(f)), "_before_tank2_", st, ".csv")); if (!file.copy(f, dst)) stop("Backup failed; nothing written."); cat("Backup:", dst, "\n") }
wr <- function(d, f) { tmp <- paste0(f, ".tmp"); utils::write.csv(d, tmp, row.names = FALSE, fileEncoding = "UTF-8"); file.copy(tmp, f, overwrite = TRUE); unlink(tmp) }
wr(out, f_slots); wr(rbind(boxes, box_add), f_boxes); cat("Written. Restart GuLab to refresh.\n")
