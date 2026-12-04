packages <- c("shiny", "bslib", "DT", "readxl", "openxlsx", "dplyr", "stringr", "lubridate", "zip", "digest", "jsonlite", "processx")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
message("Shiny inventory dependencies are installed.")
