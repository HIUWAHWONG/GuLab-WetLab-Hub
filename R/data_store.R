`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

clean_headers <- function(x) {
  x <- trimws(gsub("[\r\n]+", " ", as.character(x)))
  blank <- which(is.na(x) | x == "")
  if (length(blank)) x[blank] <- paste0("Unnamed_", seq_along(blank))
  make.unique(x, sep = "_")
}

normalize_sheet <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  names(df) <- clean_headers(names(df))
  if (nrow(df)) {
    mat <- as.matrix(df)
    nonempty <- !is.na(mat) & trimws(mat) != ""
    df <- df[rowSums(nonempty) > 0, , drop = FALSE]
  }
  rownames(df) <- NULL
  df$.row_id <- seq_len(nrow(df))
  df
}

# Fast store hooks (R/fast_store.R replaces these when loaded; without it everything reads the .xlsx directly).
gulab_fast_tracked <- function(path) FALSE
gulab_fast_flush <- function(timeout = 60) invisible(0L)

read_first_sheet <- function(path) {
  if (gulab_fast_tracked(path)) return(gulab_fast_read(path))
  read_first_sheet_xlsx(path)
}

read_first_sheet_xlsx <- function(path) {
  sheets <- readxl::excel_sheets(path)
  if (!length(sheets)) return(data.frame(.row_id = integer()))
  normalize_sheet(readxl::read_excel(path, sheet = sheets[[1]], col_types = "text", trim_ws=FALSE))
}

load_split_data <- function(data_root, file_map) {
  missing <- names(file_map)[!file.exists(file.path(data_root, unname(file_map)))]
  if (length(missing)) {
    stop("Missing module data file(s): ", paste(missing, collapse = ", "))
  }
  out <- lapply(file_map, function(rel_path) read_first_sheet(file.path(data_root, rel_path)))
  names(out) <- names(file_map)
  out
}


module_file_signature <- function(path) {
  if (gulab_fast_tracked(path)) return(gulab_fast_signature(path))
  if (!file.exists(path)) return(NA_character_)
  unname(tools::md5sum(path))
}

module_signatures <- function(data_root, file_map) {
  out <- vapply(file_map, function(rel_path) {
    module_file_signature(file.path(data_root, rel_path))
  }, character(1))
  as.list(out)
}

update_module_signature <- function(store, sheet_name) {
  sigs <- store$signatures %||% list()
  sigs[[sheet_name]] <- module_file_signature(module_disk_path(store, sheet_name))
  store$signatures <- sigs
  invisible(sigs[[sheet_name]])
}

gulab_assert_module_current_strict <- function(store, sheet_name) {
  expected <- (store$signatures %||% list())[[sheet_name]] %||% NA_character_
  current <- module_file_signature(module_disk_path(store, sheet_name))
  if (!is.na(expected) && !is.na(current) && !identical(expected, current)) {
    stop(
      "This module changed on disk after your session loaded it. Click Refresh before saving so another user's changes are not overwritten."
    )
  }
  invisible(TRUE)
}

reload_sheet_from_disk <- function(store, sheet_name) {
  path <- module_disk_path(store, sheet_name)
  store$sheets[[sheet_name]] <- read_first_sheet(path)
  update_module_signature(store, sheet_name)
  if (grepl("^INV_", sheet_name) || sheet_name %in% c("Locations", "Requisitions", "Workspace_Config")) {
    dirty_fn <- shiny::isolate(store$overview_dirty)
    if (is.function(dirty_fn)) dirty_fn(TRUE)
  }
  invisible(store$sheets[[sheet_name]])
}

reload_all_sheets_from_disk <- function(store) {
  store$sheets <- load_split_data(store$data_root, store$file_map)
  store$signatures <- module_signatures(store$data_root, store$file_map)
  invisible(store$sheets)
}

audit_log_path <- function(store) {
  file.path(store$backup_root, "audit", "Audit_Log.csv")
}

audit_actor <- function(store) {
  profile_fn <- store$access_profile
  if (is.function(profile_fn)) {
    profile <- tryCatch(profile_fn(), error = function(e) NULL)
    if (!is.null(profile)) {
      display <- trimws(as.character(profile$display_name %||% ""))
      username <- trimws(as.character(profile$username %||% ""))
      if (nzchar(display) && nzchar(username) && tolower(display) != tolower(username)) {
        return(paste0(display, " (", username, ")"))
      }
      if (nzchar(display)) return(display)
      if (nzchar(username)) return(username)
    }
  }
  "Unknown user"
}

append_audit_log <- function(store, action, module, record_id = "", field = "", old_value = "", new_value = "", details = "") {
  path <- audit_log_path(store)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  row <- data.frame(
    Time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    User = audit_actor(store),
    Action = as.character(action %||% ""),
    Module = as.character(module %||% ""),
    `Item ID` = as.character(record_id %||% ""),
    Field = as.character(field %||% ""),
    `Old Value` = as.character(old_value %||% ""),
    `New Value` = as.character(new_value %||% ""),
    Details = as.character(details %||% ""),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  exists <- file.exists(path) && file.info(path)$size > 0
  utils::write.table(
    row, path, sep = ",", row.names = FALSE, col.names = !exists,
    append = exists, quote = TRUE, qmethod = "double", fileEncoding = "UTF-8"
  )
  invisible(path)
}

safe_append_audit_log <- function(...) {
  tryCatch(
    { append_audit_log(...); TRUE },
    error = function(e) FALSE
  )
}

read_audit_log <- function(store, limit = 1000) {
  path <- audit_log_path(store)
  empty <- data.frame(
    Time = character(), User = character(), Action = character(), Module = character(),
    `Item ID` = character(), Field = character(), `Old Value` = character(),
    `New Value` = character(), Details = character(), check.names = FALSE,
    stringsAsFactors = FALSE
  )
  if (!file.exists(path) || file.info(path)$size == 0) return(empty)
  out <- tryCatch(
    utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE),
    error = function(e) empty
  )
  if (!nrow(out)) return(out)
  out <- out[rev(seq_len(nrow(out))), , drop = FALSE]
  head(out, limit)
}

load_workbook_data <- function(path) {
  if (!file.exists(path)) stop("Workbook not found: ", path)
  sheet_names <- readxl::excel_sheets(path)
  out <- lapply(sheet_names, function(sheet) {
    normalize_sheet(readxl::read_excel(path, sheet = sheet, col_types = "text"))
  })
  names(out) <- sheet_names
  aliases <- c(
    "INV_Cell lines and PDXs" = "INV_Cell_Lines_and_PDXs",
    "INV_Meterials" = "INV_Consumables",
    "Location" = "Locations"
  )
  for (old in names(aliases)) {
    if (old %in% names(out) && !aliases[[old]] %in% names(out)) {
      names(out)[names(out) == old] <- aliases[[old]]
    }
  }
  split_legacy_cell_pdx(out)
}

# Old workbooks / bundles hold one shared Cell Lines + PDX sheet; the app now keeps two (INV_Cell_Lines, INV_PDX_Models).
split_legacy_cell_pdx <- function(out) {
  if ("INV_Cell_Lines_and_PDXs" %in% names(out) && !all(c("INV_Cell_Lines", "INV_PDX_Models") %in% names(out))) {
    old <- out[["INV_Cell_Lines_and_PDXs"]]
    if (!"INV_Cell_Lines" %in% names(out)) out[["INV_Cell_Lines"]] <- filter_cell_pdx(old, "cell")
    if (!"INV_PDX_Models" %in% names(out)) out[["INV_PDX_Models"]] <- filter_cell_pdx(old, "pdx")
  }
  out[setdiff(names(out), "INV_Cell_Lines_and_PDXs")]
}

create_data_store <- function(data_root, file_map, backup_root = NULL,
                              initial_modules = c("User_Access", "Role_Permissions")) {
  normalized_data_root <- normalizePath(data_root, winslash = "/", mustWork = FALSE)
  if (is.null(backup_root) || !nzchar(trimws(as.character(backup_root)))) backup_root <- "backups"
  normalized_backup_root <- normalizePath(backup_root, winslash = "/", mustWork = FALSE)
  dir.create(normalized_backup_root, recursive = TRUE, showWarnings = FALSE)

  store <- reactiveValues(
    data_root = normalized_data_root,
    backup_root = normalized_backup_root,
    retention_days = 30,
    file_map = file_map,
    sheets = load_split_data(normalized_data_root, file_map[intersect(initial_modules, names(file_map))]),
    signatures = module_signatures(normalized_data_root, file_map[intersect(initial_modules, names(file_map))]),
    dirty = FALSE,
    last_saved = NULL,
    last_backup = NULL,
    import_message = NULL
  )
  store
}

get_sheet <- function(store, sheet_name) {
  df <- store$sheets[[sheet_name]]
  if (is.null(df) && sheet_name %in% names(store$file_map)) {
    cache <- shiny::isolate(store$shared_cache)
    cached <- if (is.environment(cache)) cache$sheets[[sheet_name]] else NULL
    cached_signature <- if (is.environment(cache)) cache$signatures[[sheet_name]] else NULL
    current_signature <- if (!is.null(cached) && !is.null(cached_signature))
      module_file_signature(module_disk_path(store, sheet_name)) else NULL
    if (!is.null(current_signature) && identical(current_signature, cached_signature)) {
      df <- cached
    } else {
      df <- read_first_sheet(module_disk_path(store, sheet_name))
    }
    store$sheets[[sheet_name]] <- df
    update_module_signature(store, sheet_name)
  }
  if(!is.null(df) && grepl("^INV_",sheet_name) && exists("inventory_archive_legacy_ids",mode="function")) {
    aligned <- inventory_archive_legacy_ids(df)
    if(!identical(aligned,df)) {df<-aligned;store$sheets[[sheet_name]]<-df}
  }
  if(!is.null(df) && grepl("^INV_",sheet_name) && !gulab_inv_date_col %in% names(df)) {
    withdate <- tryCatch(gulab_inv_date_ensure(sheet_name, df), error = function(e) df)
    if(!identical(names(withdate), names(df))) {df <- withdate; store$sheets[[sheet_name]] <- df}
  }
  if (is.null(df)) data.frame(.row_id = integer()) else df
}

ensure_all_data_loaded <- function(store) {
  for (sheet_name in names(store$file_map)) get_sheet(store, sheet_name)
  invisible(store$sheets)
}

strip_internal_columns <- function(df) {
  df[, setdiff(names(df), ".row_id"), drop = FALSE]
}

write_module_file <- function(df, path, sheet_name) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  if(sheet_name %in% c("Requisitions","Funding_Projects","Role_Permissions","ControlTable","Inventory_Field_Definitions")) return(write_verified_workflow_file(df,path,sheet_name))
  wb <- openxlsx::createWorkbook()
  safe_name <- substr(sheet_name, 1, 31)
  openxlsx::addWorksheet(wb, safe_name)
  clean_df <- strip_internal_columns(df)
  openxlsx::writeDataTable(
    wb, safe_name, clean_df,
    tableStyle = "TableStyleMedium2", withFilter = TRUE
  )
  if (ncol(clean_df) > 0) {
    openxlsx::setColWidths(wb, safe_name, cols = seq_len(ncol(clean_df)), widths = "auto")
  }
  openxlsx::freezePane(wb, safe_name, firstRow = TRUE)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
}

module_disk_path <- function(store, sheet_name) {
  rel <- store$file_map[[sheet_name]]
  if (is.null(rel)) stop("Unknown data module: ", sheet_name)
  file.path(store$data_root, rel)
}

backup_timestamp <- function() format(Sys.time(), "%Y%m%d_%H%M%S")

backup_module_file <- function(store, sheet_name) {
  source <- module_disk_path(store, sheet_name)
  if (!file.exists(source)) return(NULL)

  day_folder <- file.path(store$backup_root, "changes", format(Sys.Date(), "%Y-%m-%d"))
  dir.create(day_folder, recursive = TRUE, showWarnings = FALSE)
  ext <- tools::file_ext(source)
  stem <- tools::file_path_sans_ext(basename(source))
  day_stamp <- format(Sys.Date(), "%Y%m%d")
  target <- file.path(day_folder, paste0(stem, "_", day_stamp, "_before_first_change.", ext))

  if (file.exists(target)) {
    return(target)
  }

  if (!file.copy(source, target, overwrite = FALSE, copy.date = FALSE)) {
    stop("Could not create backup before saving ", sheet_name, ".")
  }
  store$last_backup <- Sys.time()
  cleanup_backups(store$backup_root, store$retention_days)
  target
}

persist_sheet <- function(store, sheet_name, df) {
    target <- module_disk_path(store, sheet_name)
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    gulab_acquire_lock(paste0(target, ".lock"))
    on.exit(unlink(paste0(target, ".lock"), recursive = TRUE), add = TRUE)
    if (identical(sheet_name, "INV_PC")) {
        pc_bulk_save_lock <- paste0(target, ".saving")
        if (!dir.create(pc_bulk_save_lock, showWarnings = FALSE)) 
            stop("Computers are being saved by another session. Refresh and retry.")
        on.exit(unlink(pc_bulk_save_lock, recursive = TRUE), add = TRUE)
    }
    if (identical(sheet_name, "ID_Counters")) {
        gulab_assert_module_current_strict(store, sheet_name)
    }
    if (sheet_name %in% c("Role_Permissions", "ControlTable", "Inventory_Field_Definitions")) {
        settings_lock <- paste0(target, ".saving")
        if (!dir.create(settings_lock, showWarnings = FALSE)) 
            stop("Settings are being saved by another session. Refresh and retry.")
        on.exit(unlink(settings_lock, recursive = TRUE), add = TRUE)
    }
    merged <- NULL
    if (!identical(sheet_name, "ID_Counters")) {
        merged <- gulab_merge_if_stale(store, sheet_name, df)
        if (!is.null(merged)) df <- merged
    }
    backup_module_file(store, sheet_name)
    if (gulab_fast_tracked(target)) {
        # v1.7.6: save the fast copy now; the .xlsx is written by a background process right after the lock is released
        gulab_fast_commit(target, df)
        on.exit(gulab_fast_kick(), add = TRUE)
    } else {
    temp_path <- tempfile(pattern = paste0(tools::file_path_sans_ext(basename(target)), "_"), tmpdir = dirname(target), fileext = ".xlsx")
    on.exit(unlink(temp_path, force = TRUE), add = TRUE)
    write_module_file(df, temp_path, sheet_name)
    if (!file.copy(temp_path, target, overwrite = TRUE, copy.date = TRUE)) {
        stop("Could not replace data file: ", basename(target))
    }
    }
    update_module_signature(store, sheet_name)
    attr(target, "merged") <- merged
    invisible(target)
}

# ---- Latest inventory date -------------------------------------------------------------
# Material sheets (anything with a stock quantity, except computers / equipment) carry "Latest Inventory Date".
# It is set to today whenever a row's quantity changes (or a row is added); a date typed by the user is kept.
gulab_inv_date_col <- "Latest Inventory Date"
gulab_inv_qty_patterns <- c("^Stock Quantity$", "^Packages in Stock$", "^Remaining$", "^Available Vials$")
gulab_inv_date_applies <- function(sheet_name, df) {
  grepl("^INV_", sheet_name) && !sheet_name %in% c("INV_PC", "INV_Equipment") && is.data.frame(df) && !is.null(find_col(df, gulab_inv_qty_patterns))
}
gulab_inv_date_ensure <- function(sheet_name, df) {
  if (!gulab_inv_date_applies(sheet_name, df) || gulab_inv_date_col %in% names(df)) return(df)
  qty <- find_col(df, gulab_inv_qty_patterns)
  after <- if ("Unit" %in% names(df)) match("Unit", names(df)) else match(qty, names(df))
  df[[gulab_inv_date_col]] <- rep(NA_character_, nrow(df))
  ord <- c(seq_len(after), ncol(df), setdiff(seq_len(ncol(df) - 1L), seq_len(after)))
  df[, ord, drop = FALSE]
}
gulab_inv_date_stamp <- function(store, sheet_name, df) {
  df <- gulab_inv_date_ensure(sheet_name, df)
  if (!gulab_inv_date_applies(sheet_name, df)) return(df)
  qty <- find_col(df, gulab_inv_qty_patterns)
  old <- tryCatch(shiny::isolate(store$sheets[[sheet_name]]), error = function(e) NULL)
  today <- format(Sys.Date(), "%Y-%m-%d")
  norm <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; trimws(x) }
  new_q <- norm(df[[qty]]); new_d <- norm(df[[gulab_inv_date_col]])
  if (!"Item ID" %in% names(df) || is.null(old) || !is.data.frame(old) || !"Item ID" %in% names(old) || !qty %in% names(old)) return(df)
  id_new <- norm(df[["Item ID"]]); id_old <- norm(old[["Item ID"]])
  m <- match(id_new, id_old)
  old_q <- ifelse(is.na(m), NA_character_, norm(old[[qty]])[m])
  old_d <- if (gulab_inv_date_col %in% names(old)) ifelse(is.na(m), NA_character_, norm(old[[gulab_inv_date_col]])[m]) else rep("", length(m))
  old_d[is.na(old_d)] <- ""
  changed <- nzchar(id_new) & (is.na(m) | (!is.na(old_q) & old_q != new_q))
  typed <- !is.na(m) & new_d != old_d          # the user edited the date itself
  hit <- changed & !typed
  if (any(hit)) df[[gulab_inv_date_col]][hit] <- today
  df
}

set_sheet <- function(store, sheet_name, df) {
  old_req <- if (identical(sheet_name, "Requisitions")) tryCatch(shiny::isolate(store$sheets[["Requisitions"]]), error = function(e) NULL) else NULL
  if (!".row_id" %in% names(df)) df$.row_id <- seq_len(nrow(df))
  if (grepl("^INV_", sheet_name)) df <- tryCatch(gulab_inv_date_stamp(store, sheet_name, df), error = function(e) df)
  if (grepl("^INV_", sheet_name) && exists("asset_definitions", inherits = TRUE)) df <- tryCatch(inventory_fill_category(df, sheet_name, get("asset_definitions", inherits = TRUE)), error = function(e) df)
  res <- persist_sheet(store, sheet_name, df)
  mg <- attr(res, "merged")
  if (is.data.frame(mg)) { mg$.row_id <- seq_len(nrow(mg)); df <- mg }
  store$sheets[[sheet_name]] <- df
  if (identical(sheet_name, "Requisitions")) tryCatch(gulab_auto_req_folders(store, old_req, df), error = function(e) NULL)
  if (grepl("^INV_", sheet_name) || sheet_name %in% c("Locations", "Requisitions", "Workspace_Config")) {
    dirty_fn <- shiny::isolate(store$overview_dirty)
    if (is.function(dirty_fn)) dirty_fn(TRUE)
  }
  store$dirty <- FALSE
  store$last_saved <- Sys.time()
  invisible(df)
}

sync_storage_location_vocabulary <- function(store, locations_df = NULL) {
  control <- get_sheet(store, "ControlTable")
  if (is.null(control) || !nrow(control)) return(invisible(FALSE))
  storage_col <- find_col(control, c("^Location Code$", "^Storage Location$"))
  if (is.null(storage_col)) return(invisible(FALSE))

  locations <- locations_df %||% get_sheet(store, "Locations")
  code_col <- find_col(locations, c("^Location Code$", "^Storage Location Code$", "^COH Location Code$"))
  name_col <- find_col(locations, c("^Location Name$", "^Storage Location$"))
  if (is.null(code_col) && is.null(name_col)) return(invisible(FALSE))

  values <- character(nrow(locations))
  if (!is.null(name_col)) values <- trimws(as.character(locations[[name_col]]))
  if (!is.null(code_col)) {
    codes <- trimws(as.character(locations[[code_col]]))
    values[nzchar(codes) & !is.na(codes)] <- codes[nzchar(codes) & !is.na(codes)]
  }
  values <- unique(trimws(values))
  values <- values[nzchar(values) & !is.na(values)]
  values <- sort(values)

  needed <- max(nrow(control), length(values))
  if (nrow(control) < needed) {
    new_rows <- as.data.frame(
      matrix("", nrow = needed - nrow(control), ncol = ncol(control) - 1),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    names(new_rows) <- setdiff(names(control), ".row_id")
    new_rows$.row_id <- seq(
      if (nrow(control)) max(control$.row_id, na.rm = TRUE) + 1 else 1,
      length.out = nrow(new_rows)
    )
    control <- dplyr::bind_rows(control, new_rows)
  }

  control[[storage_col]] <- ""
  if (length(values)) control[[storage_col]][seq_along(values)] <- values
  set_sheet(store, "ControlTable", control)
  invisible(TRUE)
}

save_split_data <- function(store, output_root) {
  dir.create(output_root, recursive = TRUE, showWarnings = FALSE)
  for (sheet_name in names(store$file_map)) {
    rel_path <- store$file_map[[sheet_name]]
    write_module_file(get_sheet(store, sheet_name), file.path(output_root, rel_path), sheet_name)
  }
  invisible(output_root)
}

export_split_zip <- function(store, zip_path) {
  gulab_fast_flush()   # v1.10.0: every pending save is in the .xlsx before the export
  temp_root <- tempfile("GuLab_Inventory_Data_")
  dir.create(temp_root, recursive = TRUE)
  on.exit(unlink(temp_root, recursive = TRUE, force = TRUE), add = TRUE)
  save_split_data(store, temp_root)
  old <- setwd(temp_root)
  on.exit(setwd(old), add = TRUE)
  files <- list.files(".", recursive = TRUE, full.names = FALSE)
  zip::zipr(zip_path, files = files)
  invisible(zip_path)
}

create_full_snapshot <- function(store, prefix = "snapshot") {
  gulab_fast_flush()   # the .xlsx files must be current before they are copied
  stamp <- paste0(prefix, "_", backup_timestamp())
  target_root <- file.path(store$backup_root, "snapshots", stamp)
  dir.create(target_root, recursive = TRUE, showWarnings = FALSE)

  for (sheet_name in names(store$file_map)) {
    source <- module_disk_path(store, sheet_name)
    target <- file.path(target_root, store$file_map[[sheet_name]])
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(source, target, overwrite = TRUE, copy.date = TRUE)) {
      stop("Could not add ", basename(source), " to the snapshot.")
    }
  }

  store$last_backup <- Sys.time()
  cleanup_backups(store$backup_root, store$retention_days)
  stamp
}

list_snapshots <- function(store) {
  root <- file.path(store$backup_root, "snapshots")
  if (!dir.exists(root)) {
    return(data.frame(
      Snapshot = character(), Created = character(), Files = integer(),
      stringsAsFactors = FALSE
    ))
  }

  folders <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  if (!length(folders)) {
    return(data.frame(
      Snapshot = character(), Created = character(), Files = integer(),
      stringsAsFactors = FALSE
    ))
  }

  info <- file.info(folders)
  out <- data.frame(
    Snapshot = basename(folders),
    Created = format(info$mtime, "%Y-%m-%d %H:%M:%S"),
    Files = vapply(folders, function(x) length(list.files(x, recursive = TRUE)), integer(1)),
    stringsAsFactors = FALSE
  )
  out[order(out$Created, decreasing = TRUE), , drop = FALSE]
}

restore_snapshot <- function(store,snapshot_name) restore_workflow_snapshot(store,snapshot_name)

replace_all_data <- function(store, imported, snapshot_reason="pre_import") {
  required <- names(store$file_map)
  optional_v3_modules <- c("Inventory_Field_Definitions", "Role_Permissions", "ID_Counters", "Workspace_Config", "Funding_Projects", "INV_PC", "REF_Shared_Equipment")
  for (module_name in optional_v3_modules) {
    if (!module_name %in% names(imported) && module_name %in% names(store$file_map)) {
      imported[[module_name]] <- get_sheet(store, module_name)
    }
  }
  missing <- setdiff(required, names(imported))
  if (length(missing)) {
    stop("Imported data is missing module(s): ", paste(missing, collapse = ", "))
  }

  imported <- requisition_prepare_data_bundle(imported)
  create_full_snapshot(store, snapshot_reason)

  for (sheet_name in required) {
    target <- module_disk_path(store, sheet_name)
    temp_path <- tempfile(
      pattern = paste0(sheet_name, "_"),
      tmpdir = dirname(target),
      fileext = ".xlsx"
    )
    on.exit(unlink(temp_path, force = TRUE), add = TRUE)
    write_module_file(imported[[sheet_name]], temp_path, sheet_name)
    if (!file.copy(temp_path, target, overwrite = TRUE, copy.date = TRUE)) {
      stop("Could not import module: ", sheet_name)
    }
  }

  store$sheets <- imported[required]
  dirty <- shiny::isolate(store$overview_dirty);if(is.function(dirty))dirty(TRUE)
  store$signatures <- module_signatures(store$data_root, store$file_map)
  store$dirty <- FALSE
  store$last_saved <- Sys.time()
  invisible(TRUE)
}

cleanup_backups <- function(backup_root, retention_days = 30) {
  now <- Sys.time()

  change_root <- file.path(backup_root, "changes")
  if (dir.exists(change_root)) {
    files <- list.files(change_root, pattern = "\\.xlsx$", recursive = TRUE, full.names = TRUE)
    if (length(files)) {
      info <- file.info(files)
      age_days <- as.numeric(difftime(now, info$mtime, units = "days"))

      old <- files[!is.na(age_days) & age_days > retention_days]
      if (length(old)) unlink(old, force = TRUE)

      # v3.3 creates one change backup per module per day, before the first edit.
      # Older timestamp-style backups from previous versions are still cleaned by age.
    }

    empty_dirs <- list.dirs(change_root, recursive = TRUE, full.names = TRUE)
    for (folder in rev(empty_dirs)) {
      if (!length(list.files(folder, all.files = FALSE))) unlink(folder, recursive = TRUE)
    }
  }

  snapshot_root <- file.path(backup_root, "snapshots")
  if (dir.exists(snapshot_root)) {
    folders <- list.dirs(snapshot_root, recursive = FALSE, full.names = TRUE)
    if (length(folders)) {
      age_days <- as.numeric(difftime(now, file.info(folders)$mtime, units = "days"))
      expired <- folders[!is.na(age_days) & age_days > retention_days]
      if (length(expired)) unlink(expired, recursive = TRUE, force = TRUE)
    }
  }

  invisible(TRUE)
}

import_data_bundle <- function(path, file_map, installed_data_root = "data") {
  ext <- tolower(tools::file_ext(path))
  if (ext == "xlsx") return(load_workbook_data(path))
  if (ext != "zip") stop("Import must be a .zip data bundle or legacy .xlsx workbook.")

  temp_root <- tempfile("GuLab_Inventory_Import_")
  dir.create(temp_root, recursive = TRUE)
  on.exit(unlink(temp_root, recursive = TRUE, force = TRUE), add = TRUE)
  utils::unzip(path, exdir = temp_root)

  out <- list()
  candidates <- list.files(temp_root, recursive = TRUE, full.names = TRUE)
  for (sheet_name in names(file_map)) {
    target_name <- basename(file_map[[sheet_name]])
    matches <- candidates[tolower(basename(candidates)) == tolower(target_name)]
    if (!length(matches) && sheet_name %in% c("INV_Cell_Lines", "INV_PDX_Models"))   # bundles made under the earlier GULAB_* names
      matches <- candidates[tolower(basename(candidates)) == tolower(c(INV_Cell_Lines = "GULAB_Cell_Lines.xlsx", INV_PDX_Models = "GULAB_PDX_Models.xlsx")[[sheet_name]])]
    if (!length(matches) && sheet_name %in% c("INV_Cell_Lines", "INV_PDX_Models")) {
      old_match <- candidates[tolower(basename(candidates)) == "inv_cell_lines_and_pdxs.xlsx"]
      if (length(old_match)) {
        out[[sheet_name]] <- filter_cell_pdx(read_first_sheet(old_match[[1]]), if (sheet_name == "INV_PDX_Models") "pdx" else "cell")
        next
      }
    }
    if (!length(matches)) {
      if (sheet_name %in% c("Inventory_Field_Definitions", "Role_Permissions", "ID_Counters", "Workspace_Config", "Funding_Projects", "INV_PC", "REF_Shared_Equipment")) {
        installed <- file.path(installed_data_root, file_map[[sheet_name]])
        if (file.exists(installed)) {
          out[[sheet_name]] <- read_first_sheet(installed)
          next
        }
      }
      stop("Missing file in imported bundle: ", target_name)
    }
    out[[sheet_name]] <- read_first_sheet(matches[[1]])
  }
  out
}

find_col <- function(df, patterns) {
  if (ncol(df) == 0) return(NULL)
  nm <- names(df)
  idx <- which(Reduce(`|`, lapply(patterns, function(p) grepl(p, nm, ignore.case = TRUE))))
  if (length(idx)) nm[idx[1]] else NULL
}

parse_number <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(x))))

next_stable_id <- function(store, sheet_name) {
  counters <- get_sheet(store, "ID_Counters")
  module_col <- find_col(counters, c("^Data Module$"))
  prefix_col <- find_col(counters, c("^Prefix$"))
  number_col <- find_col(counters, c("^Last Number$"))
  preview_col <- find_col(counters, c("^Next ID Preview$"))
  if (any(vapply(list(module_col, prefix_col, number_col), is.null, logical(1)))) {
    stop("ID counter configuration is incomplete.")
  }
  idx <- which(trimws(as.character(counters[[module_col]])) == sheet_name)
  if (length(idx) != 1) stop("No unique ID counter is configured for ", sheet_name, ".")
  last_number <- parse_number(counters[[number_col]][idx])
  if (is.na(last_number)) last_number <- 0
  next_number <- last_number + 1
  if (next_number > 99999999) stop("ID capacity reached for ", sheet_name, ".")
  prefix <- toupper(trimws(as.character(counters[[prefix_col]][idx])))
  new_id <- sprintf("GULAB-%s-%08d", prefix, next_number)
  counters[[number_col]][idx] <- as.character(next_number)
  if (!is.null(preview_col)) {
    preview_number <- next_number + 1
    counters[[preview_col]][idx] <- if (preview_number <= 99999999) {
      sprintf("GULAB-%s-%08d", prefix, preview_number)
    } else "Capacity reached"
  }
  set_sheet(store, "ID_Counters", counters)
  new_id
}

yes_flag <- function(x) {
  toupper(trimws(as.character(x))) %in% c("YES", "Y", "TRUE", "1")
}

active_asset_definitions <- function(store, definitions, physical_count_only = FALSE) {
  config <- get_sheet(store, "Workspace_Config")
  if (!nrow(config)) return(definitions)
  key_col <- find_col(config, c("^Category Key$"))
  name_col <- find_col(config, c("^Display Name$"))
  order_col <- find_col(config, c("^Display Order$"))
  enabled_col <- find_col(config, c("^Enabled$"))
  count_col <- find_col(config, c("^Physical Count$"))
  if (is.null(key_col) || is.null(enabled_col)) return(definitions)
  keep <- yes_flag(config[[enabled_col]])
  if (physical_count_only && !is.null(count_col)) keep <- keep & yes_flag(config[[count_col]])
  config <- config[keep, , drop = FALSE]
  if (!nrow(config)) return(definitions[0])
  if (!is.null(order_col)) config <- config[order(parse_number(config[[order_col]]), na.last = TRUE), , drop = FALSE]
  keys <- trimws(as.character(config[[key_col]]))
  keys <- keys[keys %in% names(definitions)]
  out <- definitions[keys]
  if (!is.null(name_col)) {
    display <- setNames(as.character(config[[name_col]]), trimws(as.character(config[[key_col]])))
    for (key in names(out)) {
      label <- trimws(display[[key]] %||% "")
      if (nzchar(label)) out[[key]]$title <- label
    }
  }
  out
}

default_asset_key <- function(store, definitions, physical_count_only = FALSE) {
  active <- active_asset_definitions(store, definitions, physical_count_only)
  if (!length(active)) return(NULL)
  config <- get_sheet(store, "Workspace_Config")
  key_col <- find_col(config, c("^Category Key$"))
  default_col <- find_col(config, c("^Default Category$"))
  if (!is.null(key_col) && !is.null(default_col)) {
    candidates <- trimws(as.character(config[[key_col]][yes_flag(config[[default_col]])]))
    candidates <- candidates[candidates %in% names(active)]
    if (length(candidates)) return(candidates[[1]])
  }
  names(active)[[1]]
}

parse_flexible_date <- function(x) {
  x <- as.character(x)
  n <- suppressWarnings(as.numeric(x))
  result <- rep(as.Date(NA), length(x))
  excel_idx <- !is.na(n) & n > 20000 & n < 80000
  result[excel_idx] <- as.Date(n[excel_idx], origin = "1899-12-30")
  text_idx <- !excel_idx & nzchar(trimws(x))
  if (any(text_idx)) {
    parsed <- suppressWarnings(lubridate::parse_date_time(
      x[text_idx], orders = c("ymd", "mdy", "m/d/Y", "Ymd", "Y-m-d")
    ))
    result[text_idx] <- as.Date(parsed)
  }
  result
}

filter_cell_pdx <- function(df, type = c("cell", "pdx")) {
  type <- match.arg(type)
  if (nrow(df) == 0) return(df)
  xen_col <- find_col(df, c("Xenograft"))
  if (is.null(xen_col)) return(if (type == "cell") df else df[0, , drop = FALSE])
  flag <- toupper(trimws(as.character(df[[xen_col]])))
  pdx_flag <- flag %in% c("Y", "YES", "TRUE", "1") |
    grepl("PDX|XENOGRAFT|^[0-9]+W$", flag, ignore.case = TRUE)
  if (type == "pdx") df[pdx_flag, , drop = FALSE]
  else df[!pdx_flag, , drop = FALSE]
}

attention_mask <- function(df, title = "") {
  if (!nrow(df)) return(logical())
  explicit <- toupper(trimws(task_values(df,c("^Needs Attention$")))) %in% c("YES","Y","TRUE","1")
  status_columns <- names(df)[grepl("^Status$|^Condition$|^Mycoplasma$",names(df),ignore.case=TRUE)]
  abnormal <- rep(FALSE,nrow(df))
  for(column in status_columns) {
    value<-trimws(as.character(df[[column]]));bad<-grepl("out of stock|^out$|low stock|expired|due|poor|broken|fail|^positive$|high co2",value,ignore.case=TRUE)
    bad[is.na(bad)]<-FALSE;abnormal<-abnormal|bad
  }
  explicit | inventory_restock_mask(df) | abnormal | inventory_due_mask(df,90L)
}

record_label <- function(df) {
  candidates <- c("Item Name", "Equipment Name", "Name", "Cell line", "Target Name", "Requisition Name", "Item Description", "DisposalID")
  col <- find_col(df, candidates)
  if (is.null(col)) return(if (nrow(df)) paste("Record", df$.row_id) else character())
  as.character(df[[col]])
}

open_requisitions <- function(df) {
  if (nrow(df) == 0) return(strip_internal_columns(df))
  status_col <- find_col(df, c("^Status$"))
  if (is.null(status_col)) return(strip_internal_columns(df))
  status <- tolower(trimws(as.character(df[[status_col]])))
  closed <- status %in% c("received", "completed", "service completed", "closed", "po(s) completed", "cancelled", "canceled", "declined", "denied")
  out <- df[!closed | is.na(closed), , drop = FALSE]
  strip_internal_columns(out)
}

need_to_purchase <- function(sheets, definitions) {
  rows <- list()
  for (key in names(definitions)) {
    def <- definitions[[key]]
    df <- sheets[[def$sheet]]
    if (is.null(df)) next
    if (!is.null(def$row_filter)) df <- def$row_filter(df)
    if (nrow(df) == 0) next
    mask <- inventory_restock_mask(df)
    if (!any(mask)) next
    stock_col <- find_col(df, c("Stock Quantity", "Packages in Stock", "Remaining", "Available Vials", "Back-Up", "Condition"))
    min_col <- find_col(df, c("Minimum Stock", "Min Stock"))
    loc_col <- find_col(df, c("Location Code", "Storage Location", "Location", "Freezer", "Box"))
    id_col <- find_col(df, c("Item ID", "Equipment ID", "Number", "Position"))
    name_col <- find_col(df, c("Item Name", "Equipment Name", "Name", "Cell line"))
    part <- data.frame(
      Category = def$title,
      ID = if (!is.null(id_col)) df[[id_col]][mask] else "",
      Item = if (!is.null(name_col)) df[[name_col]][mask] else record_label(df)[mask],
      Current = if (!is.null(stock_col)) df[[stock_col]][mask] else "Review",
      Minimum = if (!is.null(min_col)) df[[min_col]][mask] else "",
      Location = if (!is.null(loc_col)) df[[loc_col]][mask] else "",
      stringsAsFactors = FALSE
    )
    rows[[length(rows) + 1]] <- part
  }
  if (!length(rows)) return(data.frame(Category=character(), ID=character(), Item=character(), Current=character(), Minimum=character(), Location=character()))
  dplyr::bind_rows(rows)
}

inventory_summary <- function(sheets, definitions) {
  dplyr::bind_rows(lapply(names(definitions), function(key) {
    def <- definitions[[key]]
    df <- sheets[[def$sheet]]
    if (is.null(df)) df <- data.frame()
    if (!is.null(def$row_filter) && nrow(df)) df <- def$row_filter(df)
    data.frame(
      Category = def$title,
      Records = nrow(df),
      Attention = if (nrow(df)) sum(attention_mask(df, def$title)) else 0,
      `Missing location` = if (nrow(df)) {
        loc <- find_col(df, c("Location Code", "Storage Location", "Location", "Freezer", "Box"))
        if (is.null(loc)) 0 else sum(is.na(df[[loc]]) | trimws(as.character(df[[loc]])) == "")
      } else 0,
      check.names = FALSE
    )
  }))
}



currency_text <- function(x) {
  if(!length(x))return(character())
  value <- suppressWarnings(as.numeric(x))
  value[is.na(value)] <- 0
  paste0("$", format(round(value, 2), big.mark = ",", nsmall = 2, trim = TRUE))
}

# One amount for the tracker, every report, exports and project-limit checks.
# Total Price is authoritative. Legacy rows without it keep their former
# quantity x Price Per UOM result until a total is explicitly entered.
requisition_amounts <- function(df) {
  if (is.null(df) || !nrow(df)) return(numeric())
  price_col <- find_col(df, c("^Price Per UOM$", "^Price$", "^Amount$"))
  qty_col <- find_col(df, c("^Quantity$"))
  price <- if (!is.null(price_col)) parse_number(df[[price_col]]) else rep(0, nrow(df))
  qty <- if (!is.null(qty_col)) parse_number(df[[qty_col]]) else rep(1, nrow(df))
  qty[is.na(qty) | qty == 0] <- 1
  amount <- price * qty
  amount[is.na(amount)] <- 0
  if ("Total Price" %in% names(df)) {
    raw <- trimws(as.character(df[["Total Price"]])); use <- !is.na(raw) & nzchar(raw)
    total <- parse_number(raw)
    if (any(use & !is.finite(total))) stop("A Total Price is not a valid number. Correct that request before calculating costs.")
    amount[use] <- total[use]
  }
  if (any(!is.finite(amount))) stop("A request amount is not finite.")
  round(amount, 2)
}
requisition_cost_ledger <- function(df) {
  n <- if (is.data.frame(df)) nrow(df) else 0L
  status_col <- if (n) find_col(df, c("^Status$")) else NULL
  status <- if (is.null(status_col)) rep("", n) else tolower(trimws(as.character(df[[status_col]])))
  status[is.na(status)] <- ""
  cancelled <- grepl("cancel|declin|denied|merged", status, ignore.case = TRUE)
  fulfilled <- !cancelled & status %in% c("received", "completed", "service completed", "closed", "po(s) completed")
  data.frame(Project = if (n) requisition_project_info(df)$Project else character(),
    Amount = requisition_amounts(df), Cancelled = cancelled, Fulfilled = fulfilled,
    Pending = !cancelled & !fulfilled, stringsAsFactors = FALSE)
}

# Preserve the existing Funding Summary grouping for legacy FundingSource.
# New Project values are used when the legacy field is empty. Conflicts are
# flagged for review while continuing to use the legacy field, never double-counted.
# Canonical allocation shared by the table, reports and budget validation.
requisition_normalize_project_id <- function(values) {
  value <- trimws(as.character(values)); value[is.na(value)] <- ""
  map <- c(`593` = "2012593", `233` = "2014233", `364` = "2014364")
  index <- match(value, names(map)); known <- !is.na(index)
  value[known] <- unname(map[index[known]])
  value[tolower(value) %in% c("unassigned", "not assigned", "na", "n/a")] <- ""
  value
}
requisition_project_info <- function(df) {
  n <- if (is.data.frame(df)) nrow(df) else 0L
  get <- function(candidates) {
    out <- rep("", n)
    for (candidate in candidates) {
      idx <- which(tolower(trimws(names(df))) == tolower(candidate))
      for (j in idx) {
        value <- requisition_normalize_project_id(df[[j]])
        use <- !nzchar(out) & nzchar(value); out[use] <- value[use]
      }
    }
    out
  }
  project <- get(c("Project", "Project Number"))
  legacy <- get(c("Funding Source", "FundingSource"))
  has_legacy <- nzchar(legacy); has_project <- nzchar(project)
  result <- ifelse(has_legacy, legacy, ifelse(has_project, project, "Unassigned"))
  issue <- rep("", n)
  issue[!has_legacy & !has_project] <- "Project number missing"
  invalid <- (has_project & !grepl("^[0-9]{7}$", project)) | (has_legacy & !grepl("^[0-9]{7}$", legacy))
  issue[invalid] <- "Project is not a registered 7-digit number; review its allocation"
  conflict <- has_legacy & has_project & project != legacy
  issue[conflict] <- paste0("Project ", project[conflict], " differs from legacy Funding Source ", legacy[conflict], "; legacy allocation is retained until corrected")
  data.frame(Project = result, `Project Issue` = issue, check.names = FALSE, stringsAsFactors = FALSE)
}

funding_source_summary <- function(df) {
  empty <- data.frame(`Funding Source` = character(), `Fulfilled Amount` = numeric(), `Pending Amount` = numeric(),
    `Total Requested` = numeric(), `Requisition Lines` = integer(), check.names = FALSE)
  if (is.null(df) || !nrow(df)) return(empty)
  ledger <- requisition_cost_ledger(df)
  info <- ledger
  amount <- ledger$Amount
  cancelled <- ledger$Cancelled; fulfilled <- ledger$Fulfilled; pending <- ledger$Pending
  projects <- sort(unique(info$Project))
  out <- lapply(projects, function(project) {
    idx <- info$Project == project
    data.frame(`Funding Source` = project, `Fulfilled Amount` = sum(amount[idx & fulfilled], na.rm = TRUE),
      `Pending Amount` = sum(amount[idx & pending], na.rm = TRUE),
      `Total Requested` = sum(amount[idx & !cancelled], na.rm = TRUE),
      `Requisition Lines` = sum(idx),
      check.names = FALSE, stringsAsFactors = FALSE)
  })
  out <- dplyr::bind_rows(out)
  out <- out[order(-out[["Total Requested"]], out[["Funding Source"]]), , drop = FALSE]
  rownames(out) <- NULL
  out
}

funding_source_display <- function(df) {
  out <- df
  for (nm in intersect(c("Fulfilled Amount", "Pending Amount", "Total Requested"), names(out))) {
    out[[nm]] <- currency_text(out[[nm]])
  }
  out
}

funding_source_details <- function(df, funding_source = NULL) {
  if (is.null(df) || !nrow(df)) return(data.frame())
  source_col <- find_col(df, c("^FundingSource$", "^Funding Source$"))
  if (is.null(source_col)) return(data.frame())

  source <- trimws(as.character(df[[source_col]]))
  source[is.na(source) | source == ""] <- "Unassigned"
  if (!is.null(funding_source) && nzchar(funding_source) && funding_source != "All funding sources") {
    df <- df[source == funding_source, , drop = FALSE]
  }
  if (nrow(df)) df$`Calculated Amount` <- requisition_amounts(df)
  strip_internal_columns(df)
}

# Resolve inventory people against the authoritative user directory. Unknown or
# ambiguous historical names remain intact; a first name must identify one user.
inventory_user_directory <- function(users) {
  empty <- data.frame(id=character(),name=character(),stringsAsFactors=FALSE)
  if(is.null(users) || !all(c("User ID","User Name") %in% names(users))) return(empty)
  id <- trimws(as.character(users[["User ID"]]));name <- trimws(as.character(users[["User Name"]]))
  id[is.na(id)] <- "";name[is.na(name)] <- ""
  keep <- nzchar(id) & nzchar(name)
  unique(data.frame(id=tolower(id[keep]),name=name[keep],stringsAsFactors=FALSE))
}
inventory_user_names <- function(values,users) {
  values <- as.character(values);values[is.na(values)] <- ""
  people <- inventory_user_directory(users)
  if(!nrow(people)) return(values)
  key <- function(x) tolower(gsub("[[:space:]]+"," ",trimws(x)))
  full <- key(people$name);login <- key(people$id)
  first <- sub(" .*","",full)
  vapply(values,function(value) {
    raw <- key(value)
    if(!nzchar(raw)) return("")
    hit <- which(raw==full | raw==login | raw==paste0(full," (",login,")"))
    if(!length(hit)) hit <- which(raw==first)
    names <- unique(people$name[hit])
    if(length(names)==1L) names else value
  },character(1),USE.NAMES=FALSE)
}

module_text_values <- function(df) {
  df <- strip_internal_columns(df)
  df[] <- lapply(df,function(x){x<-as.character(x);x[is.na(x)]<-"";x<-gsub("\r\n","\n",x,fixed=TRUE);unname(enc2utf8(gsub("\r","\n",x,fixed=TRUE)))})
  rownames(df)<-NULL;df
}
write_verified_workflow_file <- function(df,path,sheet_name) {
  expected <- module_text_values(df)
  escape <- function(value) {
    value <- gsub("_(?=x[0-9A-Fa-f]{4}_)","_x005F_",value,perl=TRUE)
    for(code in c(1:8,11:12,14:31)) value <- gsub(intToUtf8(code),sprintf("_x%04X_",code),value,fixed=TRUE)
    value
  }
  for(name in names(expected)) {
    units <- vapply(expected[[name]],function(x)length(iconv(x,from="UTF-8",to="UTF-16LE",toRaw=TRUE)[[1L]])/2,numeric(1))
    if(any(units>32767L)) stop("Excel cell length exceeded in ",sheet_name," field ",name,". The original file is unchanged.")
  }
  written<-expected;written[]<-lapply(written,escape);names(written)<-escape(names(written))
  wb<-openxlsx::createWorkbook();sheet<-substr(sheet_name,1L,31L);openxlsx::addWorksheet(wb,sheet)
  openxlsx::writeDataTable(wb,sheet,written,tableStyle="TableStyleMedium2",withFilter=TRUE)
  openxlsx::setColWidths(wb,sheet,cols=seq_len(ncol(written)),widths="auto");openxlsx::freezePane(wb,sheet,firstRow=TRUE)
  wb$worksheets[[1L]]$drawing <- character()
  wb$worksheets[[1L]]$pageSetup <- gsub(' r:id="[^"]+"',"",wb$worksheets[[1L]]$pageSetup)
  wb$worksheets[[1L]]$dimension <- paste0('<dimension ref="A1:',openxlsx::int2col(ncol(written)),nrow(written)+1L,'"/>')
  wb$worksheets_rels[[1L]] <- wb$worksheets_rels[[1L]][!grepl("relationships/(drawing|vmlDrawing|printerSettings)",wb$worksheets_rels[[1L]])]
  openxlsx::saveWorkbook(wb,path,overwrite=TRUE)
  actual <- as.data.frame(readxl::read_excel(path,col_types="text",trim_ws=FALSE,.name_repair="minimal"),check.names=FALSE,stringsAsFactors=FALSE)
  actual <- module_text_values(actual)
  if(!identical(names(expected),names(actual))||!identical(dim(expected),dim(actual))||any(as.matrix(expected)!=as.matrix(actual))) stop("Saved workbook verification failed: ",sheet_name,". The original file is unchanged.")
  invisible(path)
}
restore_workflow_snapshot <- function(store,snapshot_name) {
  source_root <- file.path(store$backup_root,"snapshots",basename(snapshot_name))
  if(!dir.exists(source_root)) stop("Snapshot not found.")
  imported <- list();sources <- character()
  for(name in names(store$file_map)) {
    path <- file.path(source_root,store$file_map[[name]])
    if(!file.exists(path)) {
      if(name=="Funding_Projects") path <- module_disk_path(store,name)
      else stop("Snapshot is missing ",basename(path),".")
    }
    imported[[name]] <- read_first_sheet(path);sources[name] <- path
  }
  normalized <- requisition_prepare_data_bundle(imported)
  staging <- tempfile("restore_staging_");dir.create(staging);on.exit(unlink(staging,recursive=TRUE),add=TRUE)
  staged <- stats::setNames(file.path(staging,paste0(seq_along(sources),".xlsx")),names(sources))
  for(name in names(sources)) {
    if(identical(module_text_values(imported[[name]]),module_text_values(normalized[[name]]))) {
      if(!file.copy(sources[[name]],staged[[name]],overwrite=TRUE)) stop("Could not stage ",name)
    } else write_module_file(normalized[[name]],staged[[name]],name)
  }
  before <- create_full_snapshot(store,"pre_restore");changed <- character()
  tryCatch({
    for(name in names(staged)) {
      changed <- c(changed,name)
      if(!file.copy(staged[[name]],module_disk_path(store,name),overwrite=TRUE)) stop("Could not restore ",name)
    }
  },error=function(e){
    for(name in rev(changed)) file.copy(file.path(store$backup_root,"snapshots",before,store$file_map[[name]]),module_disk_path(store,name),overwrite=TRUE)
    stop(conditionMessage(e)," Previous files were restored.")
  })
  store$sheets <- load_split_data(store$data_root,store$file_map)
  store$signatures <- module_signatures(store$data_root,store$file_map)
  store$dirty <- FALSE;store$last_saved <- Sys.time()
  dirty <- shiny::isolate(store$overview_dirty);if(is.function(dirty))dirty(TRUE)
  invisible(TRUE)
}
# GuLab UI toolkit 1.8.1 installed
# GuLab task views 1.9.0 installed

# Serialize legacy/manual ID allocations with the batch ERP importer.
gulab_next_stable_id_before_196 <- next_stable_id
next_stable_id <- function(store,sheet_name) {
  funding_with_file_lock(module_disk_path(store,"ID_Counters"),function() {
    assert_module_current(store,"ID_Counters")
    gulab_next_stable_id_before_196(store,sheet_name)
  })
}

# ---- Several users at once (added by gulab_multiuser) ----
# Saves take a short lock, and when the file on disk changed since this session loaded it, the edits are merged row by row
# (different rows or different cells never overwrite each other) instead of asking the user to refresh.
gulab_acquire_lock <- function(lock, wait = 20, stale = 120) {
  t0 <- Sys.time()
  repeat {
    if (dir.create(lock, showWarnings = FALSE)) return(invisible(TRUE))
    age <- tryCatch(as.numeric(difftime(Sys.time(), file.info(lock)$mtime, units = "secs")), error = function(e) 0)
    if (!is.na(age) && age > stale) { unlink(lock, recursive = TRUE); next }
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > wait) stop("Another user is saving this data right now. Please try again in a few seconds.", call. = FALSE)
    Sys.sleep(0.25)
  }
}
gulab_norm_df <- function(d) {
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  d[[".row_id"]] <- NULL
  for (n in names(d)) { v <- as.character(d[[n]]); v[is.na(v)] <- ""; d[[n]] <- v }
  if (nrow(d) && ncol(d)) { keep <- Reduce(`|`, lapply(d, nzchar)); d <- d[keep, , drop = FALSE] }
  rownames(d) <- NULL
  d
}
gulab_key_values <- function(d, cs) if (!nrow(d)) character() else do.call(paste, c(unname(as.list(d[cs])), sep = "\u001f"))
gulab_merge_key <- function(base, mine, theirs) {
  cols <- Reduce(intersect, list(names(base), names(mine), names(theirs)))
  if (!length(cols)) return(NULL)
  ok <- function(cs) all(vapply(list(base, mine, theirs), function(d) {
    if (!nrow(d)) return(TRUE)
    k <- gulab_key_values(d, cs); all(nzchar(d[[cs[1L]]])) && !anyDuplicated(k)
  }, logical(1)))
  pri <- unique(c(grep("(^|[^A-Za-z])(ID|Key)$", cols, value = TRUE), grep("Code$", cols, value = TRUE), cols))
  for (c1 in pri) if (ok(c1)) return(c1)
  if (length(cols) >= 2L) for (i in seq_len(min(3L, length(cols) - 1L))) { cs <- cols[c(i, i + 1L)]; if (ok(cs)) return(cs) }
  NULL
}
gulab_merge_strict <- function(sheet_name) grepl("^INV_", sheet_name) || sheet_name %in% c("Requisitions", "Funding_Projects", "Role_Permissions", "ControlTable", "Inventory_Field_Definitions")
gulab_merge_if_stale <- function(store, sheet_name, mine) {
  path <- module_disk_path(store, sheet_name)
  expected <- (store$signatures %||% list())[[sheet_name]] %||% NA_character_
  current <- module_file_signature(path)
  if (is.na(expected) || is.na(current) || identical(expected, current)) return(NULL)
  fail <- function() if (gulab_merge_strict(sheet_name)) stop("This module changed on disk after your session loaded it and could not be merged automatically. Click Refresh and try again.", call. = FALSE) else NULL
  base <- tryCatch(gulab_norm_df(store$sheets[[sheet_name]]), error = function(e) NULL)
  if (is.null(base)) return(fail())
  theirs <- gulab_norm_df(read_first_sheet(path)); m <- gulab_norm_df(mine)
  cols <- unique(c(names(m), names(theirs), names(base)))
  pad <- function(d) { for (n in setdiff(cols, names(d))) d[[n]] <- rep("", nrow(d)); d[, cols, drop = FALSE] }
  base <- pad(base); theirs <- pad(theirs); m <- pad(m)
  key <- gulab_merge_key(base, m, theirs); if (is.null(key)) return(fail())
  kb <- gulab_key_values(base, key); km <- gulab_key_values(m, key); rk <- gulab_key_values(theirs, key)
  res <- theirs; conflicts <- 0L; added <- 0L; changed <- 0L; removed <- 0L
  for (i in seq_len(nrow(m))) {
    k <- km[i]; bi <- match(k, kb); ri <- match(k, rk)
    if (is.na(bi)) {
      if (is.na(ri)) { res <- rbind(res, m[i, , drop = FALSE]); rk <- c(rk, k); added <- added + 1L } else conflicts <- conflicts + 1L
    } else {
      chg <- cols[vapply(cols, function(cn) !identical(m[[cn]][i], base[[cn]][bi]), logical(1))]
      if (!length(chg)) next
      if (is.na(ri)) { res <- rbind(res, m[i, , drop = FALSE]); rk <- c(rk, k); conflicts <- conflicts + 1L; changed <- changed + 1L }
      else { for (cn in chg) { if (!identical(res[[cn]][ri], base[[cn]][bi]) && !identical(res[[cn]][ri], m[[cn]][i])) conflicts <- conflicts + 1L; res[[cn]][ri] <- m[[cn]][i] }; changed <- changed + 1L }
    }
  }
  gone <- setdiff(kb, km)
  for (k in gone) {
    ri <- match(k, rk); bi <- match(k, kb); if (is.na(ri)) next
    same <- all(vapply(cols, function(cn) identical(res[[cn]][ri], base[[cn]][bi]), logical(1)))
    if (same) { res <- res[-ri, , drop = FALSE]; rk <- rk[-ri]; removed <- removed + 1L } else conflicts <- conflicts + 1L
  }
  for (cn in cols) { v <- res[[cn]]; v[!is.na(v) & v == ""] <- NA_character_; res[[cn]] <- v }
  rownames(res) <- NULL
  tryCatch(safe_append_audit_log(store, "Merged concurrent edits", sheet_name, details = sprintf("Another user saved first. Merged: %d changed, %d added, %d removed row(s); %d overlapping edit(s) resolved in favour of the latest save.", changed, added, removed, conflicts)), error = function(e) NULL)
  res
}

# Edits are merged on save, so the pre-save 'changed on disk' stop is only kept for the ID counters.
assert_module_current <- function(store, sheet_name) {
  if (identical(sheet_name, "ID_Counters")) return(gulab_assert_module_current_strict(store, sheet_name))
  invisible(TRUE)
}

# Creates <root>\<ERP Business Unit><ERP Requisition ID> on the lab drive the first time a requisition gets its ERP number.
# Only newly appearing numbers are handled (no scan of old records); failures are silent and never block saving.
# Set GULAB_AUTO_FOLDERS=false to turn it off.
gulab_auto_req_folders <- function(store, old, new) {
  if (identical(tolower(Sys.getenv("GULAB_AUTO_FOLDERS", "true")), "false")) return(invisible(0L))
  if (is.null(old) || !is.data.frame(new) || !nrow(new)) return(invisible(0L))
  clean <- function(x) gsub("[^A-Za-z0-9]", "", as.character(x))
  names_of <- function(d) {
    if (!is.data.frame(d) || !nrow(d) || !all(c("ERP Business Unit", "ERP Requisition ID") %in% names(d))) return(character())
    bu <- clean(d[["ERP Business Unit"]]); id <- clean(d[["ERP Requisition ID"]])
    n <- paste0(bu, id); n[!nzchar(bu) | !nzchar(id)] <- ""; n
  }
  todo <- setdiff(unique(names_of(new)), c("", names_of(old)))
  if (!length(todo)) return(invisible(0L))
  root <- req_folder_root()
  if (!dir.exists(root)) return(invisible(0L))
  made <- character()
  for (n in todo) {
    p <- paste0(root, "\\", n)
    if (!dir.exists(p) && isTRUE(dir.create(p, showWarnings = FALSE))) made <- c(made, n)
  }
  if (length(made)) try(safe_append_audit_log(store, "Auto Create Folder", "Requisitions", record_id = paste(made, collapse = ", "), details = paste("Created under", root)), silent = TRUE)
  invisible(length(made))
}
