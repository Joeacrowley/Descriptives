# =============================================================================
# Draft: formatting and export for the crosstab from crosstab_long_to_wide.R.
#
#   format_crosstab_hux()       reshape_calc_stats()'s result -> a styled huxtable,
#                               with a title, footnotes and column widths.
#                               Prints as a flextable, but is a huxtable
#                               underneath.
#   format_summary_hux()        reshape_calc_stats_summary()'s result -> the
#                               same, for a Total-only table.
#   export_crosstab_to_excel()  a styled huxtable -> an .xlsx file: its
#                               column widths, row heights, frozen panes.
#   dtab_flextable()            a styled huxtable -> a flextable, for Word.
#
# Every style is set by row kind. The huxtable's row names are the row
# kinds ("title", "header", "estimate", "base", "note"...), so a row keeps
# its kind through insert_row(), whatever is added above it.
#
# Numbers stay as text in Excel for now (see the note in the export).
# =============================================================================

invisible(capture.output(source(here::here("dtab", "dev", "crosstab_long_to_wide.R"))))


# ---- helper: find rows by kind --------------------------------------------------------
# make.unique() gives repeated row names a ".1", ".2"... ("estimate.3"), so
# take that off before matching.

rows_of <- function(ht, kinds) {
  which(sub("[.][0-9]+$", "", rownames(ht)) %in% kinds)
}


# ---- helpers: measuring text ------------------------------------------------------------
# Widths are kept in Excel's units, "characters": multiples of the width of
# "0" in Excel's default font (Calibri 11), which is 7 pixels at 96 dpi.
# Fixed rather than measured, as Calibri may not be installed (it isn't on
# a Mac without Office fonts).
EXCEL_CHAR_PX <- 7

# A text's width in Excel characters, in its own font, size, bold and italic.
excel_text_width <- function(text, size, bold, italic) {
  px <- systemfonts::string_width(text, family = "Arial", size = size, res = 96,
                                  bold = bold, italic = italic)
  px / EXCEL_CHAR_PX
}

# Each cell's text, size, bold and italic, as matrices the shape of ht.
# Cells covered by a merge are blanked: their text is the merged cell's.
cell_info <- function(ht) {
  text <- as.matrix(as.data.frame(ht))
  text[is.na(text)] <- ""

  cs <- huxtable::colspan(ht)
  for (i in seq_len(nrow(ht))) {
    for (j in seq_len(ncol(ht))) {
      if (cs[i, j] > 1) text[i, j + seq_len(cs[i, j] - 1)] <- ""
    }
  }

  bold   <- huxtable::bold(ht);   bold[is.na(bold)]     <- FALSE
  italic <- huxtable::italic(ht); italic[is.na(italic)] <- FALSE

  list(text = text, size = huxtable::font_size(ht), bold = bold, italic = italic, colspan = cs)
}


# =============================================================================
# The styled huxtable
# =============================================================================

format_crosstab_hux <- function(result, title = NULL, notes = NULL,
                                first_col_min = 20, first_col_max = 45,
                                stat_width = 12, result_width = 11) {

  table   <- result$table
  columns <- result$columns

  # Columns 1-2 are Variable and Statistics; the results start at 3.
  first_result_col <- 3
  result_cols      <- first_result_col + seq_along(columns$column) - 1

  # ---- F1. into a huxtable, the row kinds as row names ----------------------------------
  # Empty cells as "", not NA, so nothing prints "NA" in Excel or Word.
  ht <- table %>%
    select(-row_kind, -multicode_group) %>%
    mutate(across(everything(), ~ replace_na(.x, ""))) %>%
    huxtable::as_hux(add_colnames = FALSE)

  rownames(ht) <- make.unique(table$row_kind)
  n_cols <- ncol(ht)

  # ---- F2. merge the header cells ----------------------------------------------------------
  # Neighbouring header cells with the same text merge, e.g. "Sex of
  # respondent" over all its columns - but only within one predictor set,
  # so two sets with the same label never merge. Below the first header
  # row, only within one outer level too, so "Age group" under Male stays
  # apart from "Age group" under Female.
  header_rows <- rows_of(ht, "header")
  spanner_cells <- list()             # for the underline in F5

  for (r in header_rows) {
    text <- unlist(ht[r, result_cols], use.names = FALSE)
    key  <- if (r == header_rows[1]) {
      paste(columns$cross_break, text)
    } else {
      paste(columns$cross_break, columns$p_cat1, text)
    }

    runs   <- rle(key)
    ends   <- cumsum(runs$lengths)
    starts <- ends - runs$lengths + 1

    for (k in seq_along(runs$lengths)) {
      run_text <- text[starts[k]]
      if (runs$lengths[k] > 1 && run_text != "") {
        cols <- result_cols[starts[k]:ends[k]]
        ht <- huxtable::merge_cells(ht, r, cols)
        spanner_cells[[length(spanner_cells) + 1]] <- list(row = r, cols = cols)
      }
    }
  }

  # ---- F3. title, at the top ----------------------------------------------------------------
  # Merged across the table, so Word doesn't wrap it into the first column.
  # (The Excel export unmerges it, so it doesn't cross the frozen columns.)
  # A blank row under it. "table_title", as "title" is already the
  # variables' title rows.
  if (!is.null(title)) {
    ht <- huxtable::insert_row(ht, rep("", n_cols), after = 0, copy_cell_props = FALSE)
    rownames(ht)[1] <- "table_title_spacer"
    ht <- huxtable::insert_row(ht, c(title, rep("", n_cols - 1)), after = 0, copy_cell_props = FALSE)
    rownames(ht)[1] <- "table_title"
    ht <- huxtable::merge_cells(ht, 1, 1:n_cols)
  }

  # ---- F4. footnotes, at the bottom ---------------------------------------------------------
  # The automatic ones (from reshape_calc_stats()) first, then any given here.
  # One note: "Note: ...". Several: "Notes:", then "1) ...", "2) ...".
  # Each merged across the table, so it can wrap.
  all_notes <- c(result$notes, notes)
  all_notes <- all_notes[!is.na(all_notes) & all_notes != ""]

  if (length(all_notes) == 1) {
    note_text <- paste0("Note: ", all_notes)
    note_kind <- "note"
  } else if (length(all_notes) > 1) {
    note_text <- c("Notes:", paste0(seq_along(all_notes), ") ", all_notes))
    note_kind <- c("note_header", rep("note", length(all_notes)))
  } else {
    note_text <- character(0)
  }

  for (i in seq_along(note_text)) {
    ht <- huxtable::insert_row(ht, c(note_text[i], rep("", n_cols - 1)),
                               after = nrow(ht), copy_cell_props = FALSE)
    rownames(ht)[nrow(ht)] <- paste0(note_kind[i], ".", i)   # row names must be unique
    ht <- huxtable::merge_cells(ht, nrow(ht), 1:n_cols)
  }

  # The title and notes moved the rows, so find them again by kind.
  header_rows <- rows_of(ht, "header")
  title_row   <- rows_of(ht, "table_title")
  note_rows   <- rows_of(ht, c("note_header", "note"))
  # se change: "se" too.
  table_rows  <- rows_of(ht, c("header", "title", "estimate", "ci", "se", "sig", "n",
                               "bases_title", "base"))
  shift       <- length(rows_of(ht, c("table_title", "table_title_spacer")))   # rows added on top

  # ---- F5. the look -------------------------------------------------------------------------
  ht <- ht %>%
    huxtable::set_font("Arial") %>%
    huxtable::set_font_size(10) %>%
    huxtable::set_wrap(TRUE) %>%
    huxtable::set_valign("top") %>%
    huxtable::set_top_padding(1) %>%
    huxtable::set_bottom_padding(1) %>%
    huxtable::set_left_padding(4) %>%
    huxtable::set_right_padding(4) %>%
    huxtable::set_all_borders(0)

  # Alignment: the text columns left, the results right, headers centred.
  huxtable::align(ht)[, 1:2] <- "left"
  huxtable::align(ht)[, result_cols] <- "right"
  huxtable::align(ht)[header_rows, result_cols] <- "center"
  huxtable::valign(ht)[header_rows, ] <- "bottom"

  # Title.
  huxtable::bold(ht)[title_row, ]      <- TRUE
  huxtable::font_size(ht)[title_row, ] <- 12
  huxtable::wrap(ht)[title_row, ]      <- FALSE

  # Headers bold; the variables' titles and the bases subheader bold.
  huxtable::bold(ht)[header_rows, ] <- TRUE
  huxtable::bold(ht)[rows_of(ht, c("title", "bases_title")), 1] <- TRUE

  # CI, SE, Sig. diff and n rows a little lighter than the estimates.
  # se change: "se" added.
  huxtable::text_color(ht)[rows_of(ht, c("ci", "se", "sig", "n")), ] <- "grey35"

  # Bases in italics.
  huxtable::italic(ht)[rows_of(ht, "base"), ] <- TRUE

  # Notes smaller.
  huxtable::font_size(ht)[note_rows, ] <- 9

  # Horizontal lines: under the headers, under each spanning header (only
  # over its own columns), above the bases section, above the notes.
  rule <- huxtable::brdr(0.5, "solid", "black")
  ht <- huxtable::set_bottom_border(ht, max(header_rows), huxtable::everywhere, rule)
  for (cell in spanner_cells) {
    if (cell$row + shift != max(header_rows)) {
      ht <- huxtable::set_bottom_border(ht, cell$row + shift, cell$cols, rule)
    }
  }
  ht <- huxtable::set_top_border(ht, rows_of(ht, "bases_title"), huxtable::everywhere, rule)
  if (length(note_rows) > 0) {
    ht <- huxtable::set_top_border(ht, min(note_rows), huxtable::everywhere, rule)
  }

  # Vertical lines: after Statistics (the labels | the results), and after
  # each predictor set but the last (Total | sex | age group). From the
  # headers down to the last base - not through the title or notes.
  set_ends <- result_cols[c(diff(match(columns$cross_break, unique(columns$cross_break))) != 0, FALSE)]
  line_cols <- c(2, set_ends)
  line_rows <- min(header_rows):max(table_rows)
  ht <- huxtable::set_right_border(ht, line_rows, line_cols, huxtable::brdr(0.5, "solid", "grey50"))

  # ---- F6. header rows, and the print method ------------------------------------------------
  # Title and headers marked as huxtable header rows: Word repeats them on
  # each page.
  huxtable::header_rows(ht)[c(title_row, rows_of(ht, "table_title_spacer"), header_rows)] <- TRUE

  # ---- F7. column widths --------------------------------------------------------------------
  # In Excel's units (see the helpers at the top). The first column fits
  # its longest label, between first_col_min and first_col_max; longer
  # labels wrap. Statistics and the results are fixed. The title and notes
  # don't count: they're merged across the whole table.
  # Kept in the huxtable, so Excel and Word both use the same widths.
  info <- cell_info(ht)
  label_rows   <- setdiff(seq_len(nrow(ht)), c(title_row, note_rows))
  label_widths <- excel_text_width(info$text[label_rows, 1], info$size[label_rows, 1],
                                   info$bold[label_rows, 1], info$italic[label_rows, 1])
  first_width  <- min(max(max(label_widths) + 2, first_col_min), first_col_max)

  huxtable::col_width(ht) <- c(first_width, stat_width, rep(result_width, n_cols - 2))

  # Still a huxtable, but prints as a flextable (methods below).
  class(ht) <- c("dtab_hux", class(ht))
  ht
}


# =============================================================================
# The styled huxtable: Total-only summaries
# =============================================================================
# reshape_calc_stats_summary()'s result, in the crosstab's style: one header
# row (Estimate, 95% CI or SE, Base), the variables down the left, and the
# same title, footnotes, rules and widths as format_crosstab_hux().

format_summary_hux <- function(result, title = NULL, notes = NULL,
                               first_col_min = 20, first_col_max = 45,
                               stat_width = 12, result_width = 11) {

  table <- result$table

  # ---- M1. into a huxtable, with a header row on top ------------------------------------
  # The header row is the result columns' names; nothing over Variable and
  # Statistics. Empty cells as "", not NA. The row kinds as row names, as
  # in the crosstab.
  body <- table %>%
    select(-row_kind, -is_variable_name) %>%
    mutate(across(everything(), ~ replace_na(.x, "")))

  header <- names(body)
  header[1:2] <- ""

  ht <- huxtable::as_hux(body, add_colnames = FALSE)
  ht <- huxtable::insert_row(ht, header, after = 0, copy_cell_props = FALSE)
  rownames(ht) <- make.unique(c("header", table$row_kind))

  n_cols      <- ncol(ht)
  result_cols <- 3:n_cols          # Columns 1-2 are Variable and Statistics.

  # ---- M2. title, at the top ------------------------------------------------------------
  # As F3 in format_crosstab_hux().
  if (!is.null(title)) {
    ht <- huxtable::insert_row(ht, rep("", n_cols), after = 0, copy_cell_props = FALSE)
    rownames(ht)[1] <- "table_title_spacer"
    ht <- huxtable::insert_row(ht, c(title, rep("", n_cols - 1)), after = 0, copy_cell_props = FALSE)
    rownames(ht)[1] <- "table_title"
    ht <- huxtable::merge_cells(ht, 1, 1:n_cols)
  }

  # ---- M3. footnotes, at the bottom -----------------------------------------------------
  # As F4 in format_crosstab_hux(): the base descriptions first, then any
  # given here.
  all_notes <- c(result$bases, notes)
  all_notes <- all_notes[!is.na(all_notes) & all_notes != ""]

  if (length(all_notes) == 1) {
    note_text <- paste0("Note: ", all_notes)
    note_kind <- "note"
  } else if (length(all_notes) > 1) {
    note_text <- c("Notes:", paste0(seq_along(all_notes), ") ", all_notes))
    note_kind <- c("note_header", rep("note", length(all_notes)))
  } else {
    note_text <- character(0)
  }

  for (i in seq_along(note_text)) {
    ht <- huxtable::insert_row(ht, c(note_text[i], rep("", n_cols - 1)),
                               after = nrow(ht), copy_cell_props = FALSE)
    rownames(ht)[nrow(ht)] <- paste0(note_kind[i], ".", i)
    ht <- huxtable::merge_cells(ht, nrow(ht), 1:n_cols)
  }

  # The title and notes moved the rows, so find them again by kind.
  header_row <- rows_of(ht, "header")
  title_row  <- rows_of(ht, "table_title")
  note_rows  <- rows_of(ht, c("note_header", "note"))
  table_rows <- rows_of(ht, c("header", "title", "estimate"))
  shift      <- length(rows_of(ht, c("table_title", "table_title_spacer")))   # rows added on top

  # The rows holding a variable's name: the title rows, and a numeric
  # variable's first row. One below where they were in the table (the
  # header row), and below the title if there is one.
  name_rows <- which(table$is_variable_name) + 1 + shift

  # ---- M4. the look ---------------------------------------------------------------------
  # As F5 in format_crosstab_hux().
  ht <- ht %>%
    huxtable::set_font("Arial") %>%
    huxtable::set_font_size(10) %>%
    huxtable::set_wrap(TRUE) %>%
    huxtable::set_valign("top") %>%
    huxtable::set_top_padding(1) %>%
    huxtable::set_bottom_padding(1) %>%
    huxtable::set_left_padding(4) %>%
    huxtable::set_right_padding(4) %>%
    huxtable::set_all_borders(0)

  # Alignment: the text columns left, the results right, headers centred.
  huxtable::align(ht)[, 1:2] <- "left"
  huxtable::align(ht)[, result_cols] <- "right"
  huxtable::align(ht)[header_row, result_cols] <- "center"
  huxtable::valign(ht)[header_row, ] <- "bottom"

  # Title.
  huxtable::bold(ht)[title_row, ]      <- TRUE
  huxtable::font_size(ht)[title_row, ] <- 12
  huxtable::wrap(ht)[title_row, ]      <- FALSE

  # Header bold; the variables' names bold.
  huxtable::bold(ht)[header_row, ] <- TRUE
  huxtable::bold(ht)[name_rows, 1] <- TRUE

  # The CI or SE a little lighter than the estimates, as in the crosstab.
  # The bases in italics, as in the crosstab's bases section.
  body_rows <- setdiff(table_rows, header_row)
  huxtable::text_color(ht)[body_rows, which(header %in% c("95% CI", "SE"))] <- "grey35"
  huxtable::italic(ht)[body_rows, which(header == "Base")] <- TRUE

  # Notes smaller.
  huxtable::font_size(ht)[note_rows, ] <- 9

  # Horizontal lines: under the header, above the notes.
  rule <- huxtable::brdr(0.5, "solid", "black")
  ht <- huxtable::set_bottom_border(ht, header_row, huxtable::everywhere, rule)
  if (length(note_rows) > 0) {
    ht <- huxtable::set_top_border(ht, min(note_rows), huxtable::everywhere, rule)
  }

  # A vertical line after Statistics (the labels | the results), from the
  # header down to the last row of the table.
  ht <- huxtable::set_right_border(ht, min(header_row):max(table_rows), 2,
                                   huxtable::brdr(0.5, "solid", "grey50"))

  # ---- M5. header row, for Word to repeat on each page ----------------------------------
  huxtable::header_rows(ht)[c(title_row, rows_of(ht, "table_title_spacer"), header_row)] <- TRUE

  # ---- M6. column widths ----------------------------------------------------------------
  # In Excel's units. The first column fits its longest label, as in the
  # crosstab. Statistics is fixed. Each result column fits its longest
  # entry (a CI like "2,098 - 2,203" is wider than the crosstab's
  # figures), but no narrower than result_width.
  info <- cell_info(ht)
  label_rows <- setdiff(seq_len(nrow(ht)), c(title_row, note_rows))

  widths <- map_dbl(seq_len(n_cols), function(j) {
    max(excel_text_width(info$text[label_rows, j], info$size[label_rows, j],
                         info$bold[label_rows, j], info$italic[label_rows, j])) + 2
  })
  first_width   <- min(max(widths[1], first_col_min), first_col_max)
  result_widths <- pmax(widths[result_cols], result_width)

  huxtable::col_width(ht) <- c(first_width, stat_width, result_widths)

  # Still a huxtable, but prints as a flextable (methods below).
  class(ht) <- c("dtab_hux", class(ht))
  ht
}


# ---- printing: shown as a flextable, but stays a huxtable -------------------------------
# As huxy() in explo. In the package these would be @export / @exportS3Method.
#
# as_flextable() ignores the huxtable's column widths, so they're set on the
# flextable: Excel characters -> inches (7 pixels each, 96 pixels an inch).
# A fixed layout stops flextable resizing columns to fit their text.
# dtab_flextable() is also what to use for Word:
#   flextable::save_as_docx(dtab_flextable(ht), path = "table.docx")

dtab_flextable <- function(x) {
  ft <- huxtable::as_flextable(x)
  ft <- flextable::width(ft, width = huxtable::col_width(x) * EXCEL_CHAR_PX / 96)
  flextable::set_table_properties(ft, layout = "fixed")
}

print.dtab_hux <- function(x, ...) {
  print(dtab_flextable(x), ...)
  invisible(x)
}

knit_print.dtab_hux <- function(x, ...) {
  knitr::knit_print(dtab_flextable(x), ...)
}


# =============================================================================
# The Excel export
# =============================================================================
# Takes the finished huxtable; changes nothing in it. Column widths come
# from the huxtable (F7). Long text wraps, and the row heights make room
# for it.
#
# KNOWN LIMITATION: numbers arrive in Excel as text ("29", "3,224").

# Row heights in points: the most lines any cell in the row needs, given
# the width it has (a merged cell has its columns' widths added up).
excel_row_heights <- function(ht, widths, no_wrap_rows = integer(0)) {
  info <- cell_info(ht)
  heights <- numeric(nrow(ht))

  for (i in seq_len(nrow(ht))) {
    lines <- 1
    for (j in seq_len(ncol(ht))) {
      text <- info$text[i, j]
      if (text == "" || i %in% no_wrap_rows) next
      width_needed <- excel_text_width(text, info$size[i, j], info$bold[i, j], info$italic[i, j])
      width_there  <- sum(widths[j:(j + info$colspan[i, j] - 1)]) - 1   # less the cell's padding
      lines <- max(lines, ceiling(width_needed * 1.05 / width_there))
    }
    # A line of text is about 1.3 times its font size, in points.
    heights[i] <- lines * 1.3 * max(info$size[i, ]) + 2
  }

  heights
}

export_crosstab_to_excel <- function(ht, file, sheet = "Table 1") {

  # The table starts at B2: a narrow empty column A and row 1 as a margin.
  start_row <- 2
  start_col <- 2

  # ---- E1. write the huxtable ---------------------------------------------------------------
  wb <- openxlsx::createWorkbook()
  wb <- huxtable::as_Workbook(ht, Workbook = wb, sheet = sheet, write_caption = FALSE,
                              start_row = start_row, start_col = start_col)
  openxlsx::showGridLines(wb, sheet, showGridLines = FALSE)

  # ---- E2. column widths, from the huxtable ---------------------------------------------------
  widths <- huxtable::col_width(ht)
  openxlsx::setColWidths(wb, sheet, cols = 1, widths = 2)
  openxlsx::setColWidths(wb, sheet, cols = start_col + seq_along(widths) - 1, widths = widths)

  # ---- E3. row heights ----------------------------------------------------------------------
  title_row <- rows_of(ht, "table_title")
  heights <- excel_row_heights(ht, widths, no_wrap_rows = title_row)
  openxlsx::setRowHeights(wb, sheet, rows = start_row + seq_along(heights) - 1, heights = heights)

  # ---- E4. the title: unmerged, not wrapped, so it spills to the right ----------------------
  # Merged, it would cross the frozen columns, which Excel shows badly.
  if (length(title_row) > 0) {
    excel_title_row <- start_row + title_row - 1
    openxlsx::removeCellMerge(wb, sheet, cols = start_col + seq_len(ncol(ht)) - 1,
                              rows = excel_title_row)
    openxlsx::addStyle(wb, sheet, openxlsx::createStyle(wrapText = FALSE),
                       rows = excel_title_row, cols = start_col, stack = TRUE)
  }

  # ---- E5. freeze the headers and the two label columns -------------------------------------
  last_header <- max(rows_of(ht, "header"))
  openxlsx::freezePane(wb, sheet,
                       firstActiveRow = start_row + last_header,
                       firstActiveCol = start_col + 2)

  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(wb)
}


# =============================================================================
# Run it
# =============================================================================
# Writes to R's temporary folder; the paths are printed.

# Two flat predictors, with pairwise tests and a base description.
flat <- calc_stats(data,
                   outcomes   = c("skipmeal2", "libauth"),
                   predictors = list("RSex", "RAgeCat"),
                   statistics = c("perc", "mean"),
                   pairwise   = TRUE,
                   base       = "All adults")

flat_hux <- format_crosstab_hux(reshape_calc_stats(flat),
                                title = "Table 1: Skipping meals, and libertarian-authoritarian scale, by sex and age",
                                notes = "Source: synthetic BSA data.")
flat_hux                                         # shown as a flextable

flat_file <- file.path(tempdir(), "crosstab_flat.xlsx")
export_crosstab_to_excel(flat_hux, flat_file)
flat_file

# The mixed call: sex x age group (nested) and age group (flat), with CIs.
data$age_group <- case_when(
  data$RAgeCat %in% c("18-24", "25-34")          ~ "18-34",
  data$RAgeCat %in% c("35-44", "45-54", "55-59") ~ "35-59",
  data$RAgeCat %in% c("60-64", "65+")            ~ "60+")
data$age_group <- factor(data$age_group, levels = c("18-34", "35-59", "60+"))
attr(data$age_group, "label") <- "Age group"

mixed <- calc_stats(data,
                    outcomes   = c("MuchPov2", "leftrigh"),
                    predictors = list(c("RSex", "age_group"), "age_group"),
                    statistics = c("perc", "mean"),
                    conf       = "ci",
                    pairwise   = TRUE)

mixed_hux <- format_crosstab_hux(reshape_calc_stats(mixed),
                                 title = "Table 2: Views on poverty, and left-right scale, by sex and age group")
mixed_hux

mixed_file <- file.path(tempdir(), "crosstab_mixed.xlsx")
export_crosstab_to_excel(mixed_hux, mixed_file)
mixed_file

# And to Word, landscape as the table is wide.
mixed_docx <- file.path(tempdir(), "crosstab_mixed.docx")
flextable::save_as_docx(dtab_flextable(mixed_hux), path = mixed_docx,
                        pr_section = officer::prop_section(page_size = officer::page_size(orient = "landscape")))
mixed_docx
