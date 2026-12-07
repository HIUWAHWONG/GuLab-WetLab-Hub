# Export the STRUCTURE of a Wet Lab Hub data folder - never its records.
#
# Used to build the public demo data set: it writes column names and row counts for every
# Excel file, plus the full content of a few configuration tables (lookup lists, role
# permissions, field definitions). Inventory, requisitions, users, funding and every other
# table contribute only their column names.
#
# Usage (on the lab PC, from the app folder):
#   Rscript tools/export_schema.R "C:/GuLab/data" schema_export.json
#
# Open schema_export.json and check it before you share it: remove anything in the
# configuration tables that should stay private (for example people's names in a lookup list).

args <- commandArgs(trailingOnly = TRUE)
data_root <- if (length(args) >= 1) args[[1]] else Sys.getenv("GULAB_DATA_ROOT", "data")
out_file <- if (length(args) >= 2) args[[2]] else "schema_export.json"
if (!dir.exists(data_root)) stop("Data folder not found: ", data_root)

# Configuration tables whose values are exported (they define the app, not the lab's records).
keep_values <- c("ControlTable.xlsx", "Role_Permissions.xlsx", "Inventory_Field_Definitions.xlsx", "ID_Counters.xlsx")

files <- list.files(data_root, recursive = TRUE, all.files = FALSE)
files <- files[!grepl("(^|/)(photos|backups?|logs?)/", files, ignore.case = TRUE)]
xlsx <- files[grepl("\\.xlsx$", files, ignore.case = TRUE) & !grepl("(^|/)~\\$", files)]

sheet_info <- function(path, with_values) {
  lapply(readxl::excel_sheets(path), function(sh) {
    df <- readxl::read_excel(path, sheet = sh, col_types = "text", .name_repair = "minimal")
    out <- list(sheet = sh, columns = names(df), n_rows = nrow(df))
    if (with_values) out$values <- as.data.frame(df, stringsAsFactors = FALSE)
    out
  })
}

schema <- list(
  exported = format(Sys.time(), "%Y-%m-%d %H:%M"),
  app_version = tryCatch(trimws(readLines("VERSION", n = 1L, warn = FALSE)), error = function(e) ""),
  other_files = setdiff(files, xlsx),   # names only, e.g. system/*.json
  workbooks = setNames(lapply(xlsx, function(f) {
    tryCatch(sheet_info(file.path(data_root, f), basename(f) %in% keep_values),
             error = function(e) list(error = conditionMessage(e)))
  }), xlsx)
)
jsonlite::write_json(schema, out_file, auto_unbox = TRUE, pretty = TRUE, na = "string")
message("Wrote ", out_file, " (", length(xlsx), " workbooks). Check it before sharing.")
