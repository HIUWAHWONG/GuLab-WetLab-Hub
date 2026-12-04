# Release a new version. Run from the app folder by GuLab_Admin.bat, option 6.
args <- commandArgs(TRUE); kind <- if (length(args)) args[1] else "patch"
note <- trimws(Sys.getenv("GULAB_REL_NOTE", "")); if (!nzchar(note)) stop("No update note was entered.")
if (!file.exists("app.R")) stop("Run this from the GuLab app folder.")
cur <- if (file.exists("VERSION")) trimws(readLines("VERSION", n = 1L, warn = FALSE)) else "1.0.0"
p <- suppressWarnings(as.integer(strsplit(cur, ".", fixed = TRUE)[[1]])); if (!length(p) || anyNA(p)) stop("VERSION must look like 1.2.3, found: ", cur)
p <- c(p, rep(0L, 3L))[1:3]
nv <- switch(kind, patch = c(p[1], p[2], p[3] + 1L), minor = c(p[1], p[2] + 1L, 0L), major = c(p[1] + 1L, 0L, 0L), stop("Unknown release type: ", kind))
ver <- paste(nv, collapse = ".")
writeLines(ver, "VERSION")
cl <- if (file.exists("CHANGELOG.md")) readLines("CHANGELOG.md", warn = FALSE, encoding = "UTF-8") else "# Gu Lab Wet Lab Hub changelog"
entry <- c(paste0("## v", ver, " (", format(Sys.Date()), ")"), "", paste0("- ", note), "")
at <- if (length(cl) >= 2L && !nzchar(cl[2L])) 2L else 1L
cl <- c(cl[seq_len(at)], if (at == 1L) "", entry, cl[-seq_len(at)])
con <- file("CHANGELOG.md", "wb"); writeBin(charToRaw(enc2utf8(paste0(paste(cl, collapse = "\n"), "\n"))), con); close(con)
cat("Version ", cur, " -> ", ver, "\nUpdate history updated.\n", sep = "")
git <- Sys.which("git")
if (!nzchar(git)) {
  cat("Git is not installed, so the version was not committed. Install Git (winget install --id Git.Git -e), then use GuLab_Admin.bat, option 7 (Save a checkpoint).\n")
} else if (!dir.exists(".git")) {
  cat("Git is not set up yet. Git is set up automatically the next time you choose option 6 or 7 in GuLab_Admin.bat.\n")
} else {
  system2(git, c("add", "-A"))
  system2(git, c("commit", "-m", shQuote(paste0("v", ver, ": ", note))))
  system2(git, c("tag", "-a", paste0("v", ver), "-m", shQuote(note)))
  rem <- system2(git, "remote", stdout = TRUE)
  if ("nas" %in% rem) system2(git, c("push", "nas", "main", "--tags"))
  if ("origin" %in% rem) system2(git, c("push", "origin", "HEAD", "--tags"))
  cat("Saved to Git as v", ver, ".\n", sep = "")
}
cat("Restart GuLab so the new version number is shown (close the GuLab window and start it again).\n")
