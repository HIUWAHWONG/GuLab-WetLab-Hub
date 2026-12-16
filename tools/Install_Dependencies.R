# Installs / checks every R package the app needs (silent when nothing is missing). Usage (app folder): Rscript tools/Install_Dependencies.R
a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)][1]); root <- if (is.na(f)) getwd() else normalizePath(file.path(dirname(f), ".."), mustWork = FALSE)
source(file.path(root, "R", "deps.R"), encoding = "UTF-8")
r <- gulab_ensure_dependencies(install = TRUE)
if (length(r$optional_missing)) message("[deps] Optional (not installed, features degrade gracefully): ", paste0(r$optional_missing, " - ", unname(gulab_deps_optional[r$optional_missing]), collapse = "; "))
if (length(r$failed)) quit(status = 1L) else message("[deps] All required R packages are installed.")
