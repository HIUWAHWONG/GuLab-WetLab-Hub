# Kept for old shortcuts: forwards to tools/Install_Dependencies.R
a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)][1]); here <- if (is.na(f)) "tools" else dirname(f)
source(file.path(here, "Install_Dependencies.R"), encoding = "UTF-8")
