# Link between tank slots and the Cell Line sheet. The link key is the existing "Item ID" (GULAB-CL-...), which every slot row already carries;
# the slot's Material column keeps the readable name. Also builds the hover card of a filled slot and the in-stock tube count.

ln2_tip_clean <- function(x) {
  x <- trimws(as.character(x)); x[is.na(x)] <- ""
  x[tolower(x) %in% c("na", "n/a", "nan", "null", "undefined", "unknown", "none", "-")] <- ""
  x
}

# Cell line records (Item ID, Name, Species ...) for the dropdown and the hover card. Empty data frame when the sheet is missing.
ln2_cell_lines <- function(store) {
  df <- tryCatch(get_sheet(store, cell_line_sheet), error = function(e) NULL)
  if (is.null(df) || !"Item ID" %in% names(df)) return(data.frame(`Item ID` = character(), Name = character(), check.names = FALSE, stringsAsFactors = FALSE))
  nm <- intersect(c("Item Name", "Cell line"), names(df))[1]
  df <- strip_internal_columns(df)
  df[["Item ID"]] <- trimws(as.character(df[["Item ID"]])); df[is.na(df[["Item ID"]]), "Item ID"] <- ""
  df$Name <- if (is.na(nm)) df[["Item ID"]] else trimws(as.character(df[[nm]])); df$Name[is.na(df$Name)] <- ""
  df[nzchar(df[["Item ID"]]), , drop = FALSE]
}

# Grouped choices for the Material dropdown: cell lines (value = Item ID, label searchable by name, alias, species, ID), then other items (value = name).
ln2_material_choices <- function(cl, other_names = character(), cur_name = "") {
  out <- list()
  if (nrow(cl)) {
    al <- if ("Aliases" %in% names(cl)) ln2_tip_clean(cl$Aliases) else rep("", nrow(cl))
    sp <- if ("Species" %in% names(cl)) ln2_tip_clean(cl$Species) else rep("", nrow(cl))
    lab <- paste0(ifelse(nzchar(cl$Name), cl$Name, cl[["Item ID"]]), ifelse(nzchar(al), paste0(" (", substr(al, 1, 40), ")"), ""), ifelse(nzchar(sp), paste0(" - ", sp), ""), "  [", cl[["Item ID"]], "]")
    o <- order(tolower(cl$Name)); out[["Cell lines"]] <- stats::setNames(cl[["Item ID"]][o], lab[o])
  }
  oth <- unique(c(other_names, cur_name)); oth <- oth[nzchar(oth) & !oth %in% cl$Name]
  if (length(oth)) out[["Other items / typed names"]] <- stats::setNames(oth, oth)
  out
}

# Total tubes of one cell line in the tanks (all tanks), with a short breakdown by tank / rack / box.
cell_line_tube_summary <- function(item_id) {
  item_id <- trimws(as.character(item_id %||% "")); if (!nzchar(item_id)) return(list(n = 0L, where = ""))
  sl <- tryCatch(ln2_slots_read(), error = function(e) NULL)
  if (is.null(sl) || !nrow(sl)) return(list(n = 0L, where = ""))
  s <- sl[trimws(sl[["Item ID"]]) == item_id, , drop = FALSE]; if (!nrow(s)) return(list(n = 0L, where = ""))
  t <- table(paste0(s$Tank, " R", s$Rack, "-B", s$Box))
  list(n = nrow(s), where = paste0(names(t), " (", as.integer(t), ")", collapse = ", "))
}

ln2_tip_badge <- function(txt, kind) sprintf('<span class="lt-b lt-%s">%s</span>', kind, htmltools::htmlEscape(txt))
ln2_tip_row <- function(label, value) if (nzchar(value)) sprintf('<div class="lt-r"><span class="lt-k">%s</span><span class="lt-v">%s</span></div>', htmltools::htmlEscape(label), htmltools::htmlEscape(value)) else ""
ln2_tip_section <- function(title, rows) { rows <- rows[nzchar(rows)]; if (!length(rows)) "" else paste0('<div class="lt-s">', htmltools::htmlEscape(title), '</div>', paste(rows, collapse = "")) }

# HTML of the hover card for one filled slot. s = one row of the slot table, cl = the matching cell line row (or NULL for a legacy tube),
# batch_n = tubes of the same batch. Empty values are left out, nothing prints NA / undefined.
ln2_slot_tip_html <- function(s, cl = NULL, batch_n = 1L, today = Sys.Date()) {
  sv <- function(n) if (n %in% names(s)) ln2_tip_clean(s[[n]][1]) else ""
  cv <- function(cols) { if (is.null(cl)) return(""); v <- unlist(lapply(cols, function(n) if (n %in% names(cl)) ln2_tip_clean(cl[[n]][1]) else "")); paste(unique(v[nzchar(v)]), collapse = " / ") }
  jn <- function(v, sep) paste(v[nzchar(v)], collapse = sep)
  linked <- !is.null(cl)
  name <- if (linked && nzchar(cl$Name[1])) cl$Name[1] else sv("Material"); if (!nzchar(name)) name <- "Vial"
  bsl <- cv("Biosafety (BSL)")
  head <- paste0('<div class="lt-h"><span class="lt-t">', htmltools::htmlEscape(name), '</span>',
    if (nzchar(sv("Passage"))) paste0('<span class="lt-p">P', htmltools::htmlEscape(sv("Passage")), '</span>') else "",
    if (nzchar(bsl)) ln2_tip_badge(bsl, "bsl") else "", '</div>')
  d <- suppressWarnings(as.Date(sv("Date")))
  batch <- ln2_tip_section("Batch", c(
    ln2_tip_row("Frozen", if (!is.na(d)) format(d, "%Y-%m-%d") else sv("Date")),
    ln2_tip_row("Amount / volume", sv("Amount")), ln2_tip_row("Cells per vial", sv("Cell Number")),
    ln2_tip_row("Freezing medium", sv("Freeze Medium")), ln2_tip_row("Owner", sv("Person")),
    ln2_tip_row("Batch", sv("Batch")),
    ln2_tip_row("Tubes in this batch", if (!is.na(batch_n) && batch_n > 0L) as.character(batch_n) else "")))
  props <- if (!linked) "" else ln2_tip_section("Cell line", c(
    ln2_tip_row("Species / tissue", jn(c(cv("Species"), cv(c("Cell Type / Tissue", "Reported Subtype or Cell Type", "Disease"))), " - ")),
    ln2_tip_row("Growth", jn(c(cv("Growth Mode"), cv("Morphology")), ", ")),
    ln2_tip_row("Genetic / resistance", cv(c("Mutation", "Reported Fusion", "Engineered Traits"))),
    ln2_tip_row("Medium", jn(c(cv("Culture Medium"), cv("Serum / Additives")), ", "))))
  due <- function(col, months) { dd <- suppressWarnings(as.Date(cv(col))); !is.na(dd) && isTRUE(cell_line_due(dd, months, today) < today) }
  qc <- character()
  if (linked) {
    my <- toupper(cv("Mycoplasma Result (P/N)")); od <- due("Mycoplasma Test Date", cell_line_myco_months)
    qc <- c(qc, if (my %in% c("P", "POS", "POSITIVE")) ln2_tip_badge("Mycoplasma POSITIVE", "bad") else if (my %in% c("N", "NEG", "NEGATIVE")) { if (od) ln2_tip_badge("Mycoplasma negative - retest due", "warn") else ln2_tip_badge("Mycoplasma negative", "ok") } else if (nzchar(my)) ln2_tip_badge(paste0("Mycoplasma: ", cv("Mycoplasma Result (P/N)")), "warn") else ln2_tip_badge("Mycoplasma not recorded", "na"))
    sr <- toupper(cv("STR Result")); sa <- toupper(cv("STR Analysis (Y/N)")); so <- due("STR Test Date", cell_line_str_months)
    qc <- c(qc, if (identical(sr, "MISMATCH")) ln2_tip_badge("STR MISMATCH", "bad") else if (identical(sr, "MATCH")) { if (so) ln2_tip_badge("STR match - retest due", "warn") else ln2_tip_badge("STR match", "ok") } else if (identical(sr, "NOT TESTED")) ln2_tip_badge("STR not tested", "warn") else if (identical(sa, "Y")) ln2_tip_badge("STR done", "ok") else if (identical(sa, "N")) ln2_tip_badge("STR not done", "warn") else ln2_tip_badge("STR not recorded", "na"))
  }
  lg <- sv("Legacy Status")
  if (!linked) qc <- c(qc, ln2_tip_badge("Legacy tube - not linked to a cell line record", "warn"))
  else if (nzchar(lg)) qc <- c(qc, ln2_tip_badge(paste("Legacy:", lg), "warn"))
  if (!linked && nzchar(lg)) qc <- c(qc, ln2_tip_badge(lg, "na"))
  qcs <- paste0('<div class="lt-s">Quality control</div><div class="lt-q">', paste(qc, collapse = ""), '</div>')
  note <- ln2_tip_section("Notes", c(ln2_tip_row("Note", sv("Note")), if (!linked) ln2_tip_row("As written", sv("Original")) else ""))
  paste0(head, batch, props, qcs, note)
}

# Line in the Cell Line / PDX detail drawer: total tubes of this record on the tank maps (counted by Item ID).
cell_line_stock_ui <- function(rec) {
  id <- if (!is.null(rec) && nrow(rec) && "Item ID" %in% names(rec)) as.character(rec[["Item ID"]][1]) else ""
  t <- tryCatch(cell_line_tube_summary(id), error = function(e) list(n = 0L, where = ""))
  shiny::div(class = "af-drawer-line", shiny::span(class = "af-k", "In stock (tank maps)"),
    shiny::span(class = if (t$n > 0L) "af-v" else "af-v is-none", if (t$n > 0L) paste0(t$n, " tube", if (t$n != 1L) "s", " - ", t$where) else "No tubes on the tank maps"))
}
