# =============================================================================
# One-off: one-way crosstabs with %, 95% CI, Sig. diff and count grouped
# under each outcome level, exported to Excel - one sheet per set of
# outcomes, every sheet crosstabbed by the same predictors.
#
#                          Statistics  Total    RSex: Male  RSex: Female  RAgeCat: 18-24 ...
#   Column reference                            a           b             a
#   <outcome label>
#   Level 1                %           29       32          27            ...
#                          95% CI      27 - 31  29 - 35     25 - 30
#                          Sig. diff            b           a
#                          Count       932      476         456
#   Level 2                ...
#   Base                               3,224    1,492       1,732
#
# Uses calc_stats() for the numbers, then reshapes them here rather than
# through the pivot functions (which group rows by statistic, not by level).
# =============================================================================

suppressMessages(devtools::load_all(here::here("dtab"), quiet = TRUE))
library(tidyverse)


# ---- settings ----------------------------------------------------------------

data <- readRDS(here::here("data", "synthetic_bsa_clean.rds"))

# One sheet per set of questions. The names become the sheet names
# (Excel allows 31 characters).
# multicode change: a sheet is either
#   single-coded questions:  a vector of variables, or
#   multicoded questions:    a list, one vector per question, holding that
#                            question's yes/no variables (as in calc_stats()'s
#                            multicode argument).
# A multicoded question shows as one question, a row per option.
tables <- list(
  "Poverty"  = c("MuchPov2", "skipmeal2"),
  "Politics" = c("leftrigh2", "libauth2", "welfare3")
  # "Benefits" = list(c("ben_a", "ben_b", "ben_c"), c("help_a", "help_b"))
)

# Every sheet is crosstabbed by these.
predictors <- c("RSex", "RAgeCat")

# Base suppression: when TRUE, columns with a base below min_base show "*"
# instead of their statistics. FALSE shows every estimate.
suppress_low_bases <- TRUE
min_base           <- 20

out_file <- here::here("oneway_crosstabs.xlsx")


# ---- 1. build one table ---------------------------------------------------------

# multicode change: a sheet's questions go to calc_stats()'s outcomes
# (single-coded) or multicode argument (multicoded). From here on, rows are
# grouped by question - multicode_group - not by variable (outcome): a
# multicode's options are each their own variable, but one question. A single
# question's multicode_group is just its variable name.
make_crosstab <- function(questions) {

  # multicode change: a list is a sheet of multicodes; a vector, a sheet of
  # single questions.
  is_multicode <- is.list(questions)

  stats <- calc_stats(data,
                      outcomes   = if (is_multicode) NULL else questions,       # multicode change
                      multicode  = if (is_multicode) questions else NULL,       # multicode change
                      predictors = as.list(predictors),
                      statistics = c("perc", "count"),
                      conf       = "ci",
                      pairwise   = TRUE)

  # Each column's name: "Total", or the predictor's variable name and the
  # level, e.g. "RSex: Male". Predictors sharing level names stay apart.
  stats <- stats %>%
    mutate(column = if_else(cross_break == "Total", "Total", paste0(cross_break, ": ", p_cat1)),
           suppressed = suppress_low_bases & base < min_base)

  # Columns in the order calc_stats() gives them: Total, then each predictor.
  column_order <- unique(stats$column)

  # One row per statistic to show, as text. Percentages and their CIs as
  # whole numbers; counts with a thousands comma.
  pct <- function(x) formatC(x * 100, digits = 0, format = "f")

  # multicode change: multicode_group, not outcome, in both transmute()s.
  perc_rows <- stats %>%
    filter(stat == "perc") %>%
    transmute(multicode_group, o_cat, cat_order, column, suppressed,
              `%`         = pct(estimate),
              `95% CI`    = paste(pct(estimate_low), "-", pct(estimate_upp)),
              `Sig. diff` = sig_diff) %>%
    pivot_longer(c(`%`, `95% CI`, `Sig. diff`), names_to = "Statistics", values_to = "value")

  count_rows <- stats %>%
    filter(stat == "count") %>%
    transmute(multicode_group, o_cat, cat_order, column, suppressed,
              Statistics = "Count",
              value      = formatC(unweighted_n, big.mark = ",", format = "d"))

  # Wide: one column per predictor level, the statistics grouped by level.
  # Base suppression: "*" in place of every statistic in a low-base column
  # (Total's Sig. diff cell stays blank, as it's never tested).
  wide <- bind_rows(perc_rows, count_rows) %>%
    mutate(value = if_else(suppressed & !(column == "Total" & Statistics == "Sig. diff"),
                           "*", value)) %>%
    select(-suppressed) %>%
    mutate(Statistics = factor(Statistics, levels = c("%", "95% CI", "Sig. diff", "Count"))) %>%
    # multicode change: questions in calc_stats()'s order (the outcomes,
    # then the multicodes), not match(outcome, outcomes) - a multicode's
    # variables aren't in `outcomes`.
    arrange(match(multicode_group, unique(stats$multicode_group)), cat_order, Statistics) %>%
    pivot_wider(names_from = column, values_from = value) %>%
    select(multicode_group, o_cat, Statistics, all_of(column_order))   # multicode change

  # The letter each column is referred to by in the Sig. diff rows.
  letters_row <- stats %>%
    filter(cross_break != "Total") %>%
    distinct(column, sig_letter) %>%
    pivot_wider(names_from = column, values_from = sig_letter) %>%
    mutate(Variable = "Column reference")

  # Per question: a title row, its levels, and its base row.
  # multicode change: one per question (multicode_group), in calc_stats()'s
  # order, not one per variable in `outcomes`. A multicode's title is the
  # question's label, its levels the options.
  outcome_rows <- map_df(unique(stats$multicode_group), function(question) {
    rows <- wide %>% filter(multicode_group == question)

    title_row <- tibble(Variable = stats$o_lab[stats$multicode_group == question][1])

    # Each level's name on its first row only.
    body_rows <- rows %>%
      mutate(Variable   = if_else(Statistics == "%", o_cat, NA_character_),
             Statistics = as.character(Statistics)) %>%
      select(Variable, Statistics, all_of(column_order))

    # multicode change: the question's base. A multicode's options share
    # one base, so distinct() leaves one per column (checked below).
    base_row <- stats %>%
      filter(multicode_group == question, stat == "count") %>%
      distinct(column, base)

    if (any(duplicated(base_row$column))) {
      stop("The options of ", question, " have different bases, so one Base row can't show them.")
    }

    base_row <- base_row %>%
      mutate(base = formatC(base, big.mark = ",", format = "d")) %>%
      pivot_wider(names_from = column, values_from = base) %>%
      mutate(Variable = "Base")

    bind_rows(title_row, body_rows, base_row, tibble(Variable = NA_character_))
  })

  # Notes under the table, after the last outcome's blank row. The "*" note
  # only appears if something on this sheet was suppressed.
  notes <- c(
    "Notes",
    "Sig. diff: the letters of the columns, within the same predictor, whose percentage is significantly different from this column's (p < 0.05). Each column's letter is in the Column reference row, and letters restart for each predictor.",
    "-  No significant difference found: either the column was tested against the other columns in its predictor and none differed significantly, or it had too few cases to be tested.",
    "Too few cases: a column needs at least 10 people, and at least 3 who did and 3 who didn't give that answer, to be tested. Comparisons with a column that has too few cases aren't run, so the other columns' letters cover only the comparisons that could be tested.",
    "Predictors with more than 26 columns carry on with aa, ab, ac and so on.",
    "Comparisons use t-tests, with p-values adjusted for multiple comparisons (Benjamini-Hochberg).",
    if (any(stats$suppressed)) paste0("*  Base below ", min_base, ": estimates not shown.")
  )

  outcome_rows <- bind_rows(outcome_rows, tibble(Variable = notes))

  bind_rows(letters_row, outcome_rows) %>%
    select(Variable, Statistics, all_of(column_order)) %>%
    mutate(row_kind = case_when(
      Variable %in% "Column reference"   ~ "letters",
      Variable %in% stats$o_lab          ~ "title",
      Variable %in% "Base"               ~ "base",
      Variable %in% "Notes"              ~ "notes_title",
      Variable %in% notes                ~ "note",
      Statistics %in% "Count"            ~ "count",
      is.na(Variable) & is.na(Statistics) ~ "blank",
      TRUE                               ~ "other"
    ))
}


# ---- 2. write one table to its own sheet ----------------------------------------

write_crosstab_sheet <- function(wb, sheet, table) {

  row_kind <- table$row_kind
  table    <- table %>% select(-row_kind)

  openxlsx::addWorksheet(wb, sheet, gridLines = FALSE)

  # contents change: a link back to the contents page at the top, a blank
  # row, then the table. header_row is the table's header row on the sheet.
  header_row <- 3
  openxlsx::writeFormula(wb, sheet, startRow = 1, startCol = 1,
                         x = openxlsx::makeHyperlinkString(sheet = "Contents", row = 1, col = 1,
                                                          text = "Back to contents"))
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fontColour = "#0563C1", textDecoration = "underline"),
                     rows = 1, cols = 1)
  openxlsx::writeData(wb, sheet, table, startRow = header_row, na.string = "")

  n_cols         <- ncol(table)
  table_rows_all <- header_row:(header_row + nrow(table))   # contents change: header + every row
  num_cols       <- 3:n_cols

  # Sheet row numbers of each kind of row (counted from the header row).
  rows_of <- function(kind) which(row_kind == kind) + header_row   # contents change

  style <- function(..., rows, cols) {
    openxlsx::addStyle(wb, sheet, openxlsx::createStyle(...),
                       rows = rows, cols = cols, gridExpand = TRUE, stack = TRUE)
  }

  # The notes at the bottom aren't wrapped: each runs along one line, across
  # the empty cells to its right.
  note_rows <- c(rows_of("notes_title"), rows_of("note"))

  # Every other cell: text at the top, wrapped if it doesn't fit.
  style(valign = "top", wrapText = TRUE, rows = setdiff(table_rows_all, note_rows), cols = 1:n_cols)   # contents change

  # Numbers right-aligned, header included.
  style(halign = "right", rows = table_rows_all, cols = num_cols)   # contents change

  # Thin light lines around every cell of the table (not the blank rows
  # between outcomes, or the notes), so rows and columns are easy to follow.
  table_rows <- setdiff(table_rows_all, c(rows_of("blank"), note_rows))   # contents change
  style(border = "TopBottomLeftRight", borderColour = "#BFBFBF", borderStyle = "thin",
        rows = table_rows, cols = 1:n_cols)

  # Pale blue shading in bands: Variable, Statistics and Total shaded, then
  # the first predictor's columns plain, the second's shaded, and so on.
  # A column's predictor is the variable name before ": " in its header.
  predictor_of  <- str_extract(names(table)[-(1:3)], "^[^:]+")
  block_number  <- match(predictor_of, unique(predictor_of))
  shaded_cols   <- c(1:3, (4:n_cols)[block_number %% 2 == 0])
  style(fgFill = "#EEF4FB", rows = table_rows, cols = shaded_cols)

  # A thicker dark line between two rows. Set on both sides of the line
  # (the bottom of one row and the top of the next) so it shows either way.
  thick_line_below <- function(rows) {
    rows <- rows[rows >= 1]
    style(border = "bottom", borderColour = "#404040", borderStyle = "medium",
          rows = rows, cols = 1:n_cols)
    below <- intersect(rows + 1, table_rows)
    if (length(below) > 0) {
      style(border = "top", borderColour = "#404040", borderStyle = "medium",
            rows = below, cols = 1:n_cols)
    }
  }

  # Header: bold, with thick lines above and below.
  style(textDecoration = "bold", valign = "bottom", border = "top",
        borderColour = "#404040", borderStyle = "medium", rows = header_row, cols = 1:n_cols)   # contents change
  thick_line_below(header_row)   # contents change

  # Column letters in grey italics.
  style(textDecoration = "italic", fontColour = "#595959", rows = rows_of("letters"), cols = 1:n_cols)

  # Outcome titles in bold.
  style(textDecoration = "bold", rows = rows_of("title"), cols = 1)

  # A thick line under each level's group of rows, and above each Base row.
  thick_line_below(rows_of("count"))
  thick_line_below(rows_of("base") - 1)

  # Base rows in italics.
  style(textDecoration = "italic", rows = rows_of("base"), cols = 1:n_cols)

  # Notes: the "Notes" heading in bold, the notes in italics.
  style(textDecoration = "bold", rows = rows_of("notes_title"), cols = 1)
  style(textDecoration = "italic", rows = rows_of("note"), cols = 1)

  # Column widths: enough for the longest entry, up to a limit (longer text
  # wraps). Never narrower than the longest single word, so words don't split.
  # The notes are left out, as they run across the columns.
  max_widths <- c(45, 12, rep(20, n_cols - 2))
  cells      <- rbind(names(table), as.matrix(table))
  cells[note_rows - header_row + 1, ] <- NA   # contents change: sheet rows to cells' rows (header = 1)

  col_widths <- map_dbl(seq_len(n_cols), function(col) {
    text <- na.omit(cells[, col])
    longest_word <- max(nchar(unlist(str_split(text, " "))))
    max(min(max_widths[col], max(nchar(text)) + 2), longest_word + 2)
  })
  openxlsx::setColWidths(wb, sheet, cols = seq_len(n_cols), widths = col_widths)

  # Row heights: enough lines for the row's most-wrapped cell.
  lines_needed <- function(text, width) {
    if (is.na(text) || text == "") return(1L)
    length(strwrap(text, width = width - 1))
  }
  row_lines <- map_int(seq_len(nrow(cells)), function(r) {
    max(map2_int(cells[r, ], col_widths, lines_needed))
  })
  openxlsx::setRowHeights(wb, sheet, rows = table_rows_all, heights = 13 * row_lines + 2)   # contents change

  # Keep the header row and the Variable and Statistics columns in view
  # when scrolling.
  openxlsx::freezePane(wb, sheet, firstActiveRow = header_row + 1, firstActiveCol = 3)   # contents change
}


# contents change: the contents page - one row per table, its sheet name a
# link to the sheet, then the questions on it.
write_contents_sheet <- function(wb, contents) {

  openxlsx::writeData(wb, "Contents", "Contents", startRow = 1)
  openxlsx::writeData(wb, "Contents",
                      tibble(Table = contents$sheet, Questions = contents$questions),
                      startRow = 3)

  # Each sheet name as a link to the top of its sheet, written over the plain
  # names (header in row 3, so the names start in row 4).
  link_rows <- 3 + seq_len(nrow(contents))
  openxlsx::writeFormula(wb, "Contents", startRow = 4, startCol = 1,
                         x = openxlsx::makeHyperlinkString(sheet = contents$sheet, row = 1, col = 1,
                                                          text = contents$sheet))

  style <- function(..., rows, cols) {
    openxlsx::addStyle(wb, "Contents", openxlsx::createStyle(...),
                       rows = rows, cols = cols, gridExpand = TRUE, stack = TRUE)
  }
  style(textDecoration = "bold", fontSize = 12, rows = 1, cols = 1)
  style(textDecoration = "bold", border = "bottom", borderColour = "#404040",
        borderStyle = "medium", rows = 3, cols = 1:2)
  style(fontColour = "#0563C1", textDecoration = "underline", rows = link_rows, cols = 1)
  style(valign = "top", wrapText = TRUE, rows = link_rows, cols = 1:2)

  openxlsx::setColWidths(wb, "Contents", cols = 1:2,
                         widths = c(max(nchar(contents$sheet), 5) + 4, 80))
}


# ---- 3. build every table and save ----------------------------------------------

wb <- openxlsx::createWorkbook()
openxlsx::modifyBaseFont(wb, fontSize = 10, fontName = "Arial")

# contents change: the contents page goes first, filled in once every table
# is built. No table can share its name.
if ("Contents" %in% substr(names(tables), 1, 31)) stop("A table can't be called \"Contents\".")
openxlsx::addWorksheet(wb, "Contents", gridLines = FALSE)
contents <- tibble()

for (table_name in names(tables)) {
  sheet    <- substr(table_name, 1, 31)
  crosstab <- make_crosstab(tables[[table_name]])
  write_crosstab_sheet(wb, sheet, crosstab)

  # contents change: the sheet, and the questions on it (its title rows).
  contents <- bind_rows(contents, tibble(
    sheet     = sheet,
    questions = paste(crosstab$Variable[crosstab$row_kind == "title"], collapse = "; ")))
}

write_contents_sheet(wb, contents)   # contents change
openxlsx::saveWorkbook(wb, out_file, overwrite = TRUE)
