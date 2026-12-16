# Save a full snapshot of the program files (not data) to backups/app_versions/v<VERSION>_<timestamp>/, in the same layout the
# in-app updater and GuLab_Rollback.bat use (_version.txt + _added.txt). Run from the app folder:  Rscript tools/Snapshot_Version.R [label]
# Idempotent: every run creates a new timestamped folder; nothing existing is touched. Data folders (data, logs, backups, .git) are never copied.
if (!file.exists("app.R")) stop("Run this from the GuLab app folder.")
ver <- trimws(readLines("VERSION", n = 1L, warn = FALSE))
stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
bk <- file.path("backups", "app_versions", paste0("v", ver, "_", stamp)); dir.create(bk, recursive = TRUE, showWarnings = FALSE)
prot <- c("data", "logs", "backups", ".git", "_old_files")
files <- list.files(".", recursive = TRUE, all.files = TRUE, full.names = FALSE, no.. = TRUE)
files <- files[!vapply(strsplit(files, "/", fixed = TRUE), function(p) p[1] %in% prot, TRUE)]
for (f in files) { to <- file.path(bk, f); dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE); file.copy(f, to, overwrite = TRUE) }
writeLines(character(), file.path(bk, "_added.txt")); writeLines(ver, file.path(bk, "_version.txt"))
git <- Sys.which("git"); if (nzchar(git) && dir.exists(".git")) try(writeLines(system2(git, c("rev-parse", "HEAD"), stdout = TRUE), file.path(bk, "_commit.txt")), silent = TRUE)
cat("Snapshot of version ", ver, " (", length(files), " files) saved to ", bk, "\n", sep = "")
