# =============================================================================
# Draft: calc_stats() output (long) -> a crosstab (wide).
# Flat predictors (one or more side by side); step 1 also handles nested.
#
# The idea: first list every cell of the finished table, one row per cell,
# saying which table row it's in, which column, and what it shows. Check
# that list. Then spread it out, once.
#
# Five steps:
#   1. columns  - the column key, and one row per table column with its
#                 header text and letter
#   2. cells    - one row per cell of the finished table, with a check
#   3. table    - spread the cells into columns, add a title row per
#                 variable, put the rows in order, add the text down the left
#   4. headers  - the header rows above the table, from the columns table
#   5. stack    - the header rows on top of the table: one data frame, ready
#                 for the formatting stage
#
# And a separate, simpler one for a call with no predictors (Total only):
#   reshape_calc_stats_summary() - one row per category and statistic, with the
#                    estimate, CI and base side by side
#
# Run on the examples at the bottom (from crosstab_examples.R).
# =============================================================================

source(here::here("dtab", "dev", "crosstab_examples.R"))


# ---- helper: formatting an SE ------------------------------------------------------
# se change: an SE to one more decimal place than its estimate, so a small
# SE doesn't round to 0 - e.g. a %'s SE as 1.2, a mean's as 0.02.
# (format_statistic() rounds the estimates themselves.)

format_se <- function(x, stat_code) {
  case_when(
    is.na(x) ~ NA_character_,
    stat_code %in% c("perc", "w_perc")   ~ sprintf("%.1f", 100 * x),
    stat_code %in% c("count", "w_count") ~ formatC(x, digits = 1, big.mark = ",", format = "f"),
    # Everything else is in the outcome's own units: estimates to 1 decimal
    # place, so SEs to 2.
    TRUE                                 ~ formatC(x, digits = 2, big.mark = ",", format = "f")
  )
}


# ---- step 1: the column key, and the columns table ------------------------------

create_column_header_ids <- function(stats) {

  # 1a. The column key: "Total", or the predictor's variable name and level.
  #     Variable names are unique, so two predictors' "Male" stay apart.
  #     A nested table adds the inner level too, as each outer level has
  #     several inner ones. "__:__" can't turn up in a level, so two
  #     different columns can't end up with the same key. The key is only
  #     ever matched, never shown or split.
  if ("p_cat2" %in% names(stats)) {
    stats <- stats %>% mutate(column = paste0(cross_break, "__:__", p_cat1, "__:__", p_cat2))
  } else {
    stats <- stats %>% mutate(column = paste0(cross_break, "__:__", p_cat1))
  }
  stats <- stats %>% mutate(column = if_else(cross_break == "Total", "Total", column))

  # 1b. One row per column, with what its header needs. The *2 columns only
  #     exist when a nested set was asked for.
  columns <- stats %>%
    select(column, cross_break,
           any_of(c("predictor1", "p_lab1", "p_cat1", "p_order1",
                    "predictor2", "p_lab2", "p_cat2", "p_order2"))) %>%
    distinct()

  # A column has an inner level only if its set has a second predictor.
  # Flat sets (and Total) have "Total" in predictor2.
  if ("predictor2" %in% names(columns)) {
    columns <- columns %>% mutate(has_inner = predictor2 != "Total")
  }

  # p-value change: a p-value column for each predictor set, if p-values
  # were run - one more column at the end of the set, sorting last
  # (p_order Inf). A nested set's test is within each outer level (age
  # within Male, age within Female), so it gets one per outer level.
  # The key starts "p_value__:__": no real column's can, as calc_stats()
  # won't take a predictor called p_value.
  if (any(!is.na(stats$p_method))) {

    # Flat sets: one p-value column per set. Without a nested set there's
    # no has_inner column, and every set is flat.
    flat_columns <- columns %>% filter(cross_break != "Total")
    if ("has_inner" %in% names(columns)) {
      flat_columns <- flat_columns %>% filter(!has_inner)
    }
    flat_p <- flat_columns %>%
      distinct(cross_break, predictor1, p_lab1,
               across(any_of(c("predictor2", "p_lab2", "p_cat2", "p_order2", "has_inner")))) %>%
      mutate(column = paste0("p_value__:__", cross_break), p_cat1 = "p-value", p_order1 = Inf)

    # Nested sets: one p-value column per outer level. Only if there's a
    # nested set, as only then are there *2 columns to keep.
    nested_p <- NULL
    if ("has_inner" %in% names(columns)) {
      nested_p <- columns %>%
        filter(has_inner) %>%
        distinct(cross_break, predictor1, p_lab1, p_cat1, p_order1, predictor2, p_lab2, has_inner) %>%
        mutate(column = paste0("p_value__:__", cross_break, "__:__", p_cat1),
               p_cat2 = "p-value", p_order2 = Inf)
    }

    columns <- bind_rows(columns, flat_p, nested_p)
  }
  columns <- columns %>% mutate(is_p_value = str_starts(column, fixed("p_value__:__")))

  # Each column's letter, if pairwise tests were run. Taken from the rows
  # that have one: the Total column has none.
  if ("sig_letter" %in% names(stats)) {
    column_letters <- stats %>%
      filter(!is.na(sig_letter)) %>%
      distinct(column, sig_letter)
    columns <- columns %>% left_join(column_letters, by = "column")
  }

  # 1c. Check: one row per column. More would mean a column has two labels,
  #     levels, orders or letters, so its header can't be trusted.
  repeated <- columns$column[duplicated(columns$column)]
  if (length(repeated) > 0) {
    stop("These columns have more than one label, level or letter: ",
         paste(unique(repeated), collapse = ", "))
  }

  # 1d. Display order: Total first, then each predictor in the order given
  #     to calc_stats(), its levels in their own order (outer, then inner).
  columns <- columns %>%
    mutate(predictor_order = match(cross_break, unique(c("Total", cross_break)))) %>%
    arrange(predictor_order, across(any_of(c("p_order1", "p_order2")))) %>%
    select(-predictor_order)

  list(stats = stats, columns = columns)
}


# ---- step 2: the cells - one row per cell of the finished table -----------------
# Which table row a cell is in: multicode_group (the variable - a multicode's
# options share one), o_cat, stat, and row_kind. Which column: column, from
# step 1.

pivot_calc_stats_to_long <- function(stats, show_n = FALSE) {

  # 2a. Each kind of row on its own.

  # Estimates, e.g. "29" (%), "932" (count), "2.6" (mean).
  estimates <- stats %>%
    transmute(multicode_group, o_cat, stat, row_kind = "estimate", column,
              value = format_statistic(estimate, stat))

  # 95% CIs, from the numbers rather than the estimate_ci text.
  cis <- NULL
  if ("estimate_low" %in% names(stats)) {
    cis <- stats %>%
      filter(!is.na(estimate_low)) %>%
      transmute(multicode_group, o_cat, stat, row_kind = "ci", column,
                value = paste(format_statistic(estimate_low, stat), "-",
                              format_statistic(estimate_upp, stat)))
  }

  # se change: standard errors, if asked for (conf = "se" - calc_stats()
  # gives an SE or a CI, never both).
  ses <- NULL
  if ("estimate_se" %in% names(stats)) {
    ses <- stats %>%
      filter(!is.na(estimate_se)) %>%
      transmute(multicode_group, o_cat, stat, row_kind = "se", column,
                value = format_se(estimate_se, stat))
  }

  # Sig. diff letters. Total has none, so its cells stay empty.
  sig_diffs <- NULL
  if ("sig_diff" %in% names(stats)) {
    sig_diffs <- stats %>%
      filter(!is.na(sig_diff)) %>%
      transmute(multicode_group, o_cat, stat, row_kind = "sig", column, value = sig_diff)
  }

  # Unweighted cell counts, if asked for: one per category, from
  # unweighted_n, whatever statistics were asked for - e.g. under a weighted
  # percentage, its unweighted count. Categorical variables only: for a
  # numeric one it's just the base.
  ns <- NULL
  if (show_n) {
    # n change: the statistic each variable's n rows go with: its first one
    # that isn't an unweighted count. A variable with only a count gets
    # none - it would show the same numbers twice.
    n_stats <- stats %>%
      filter(outcome_type != "numeric", stat != "count") %>%
      distinct(multicode_group, stat) %>%
      # arranges the data by the order they appear in the stat column of calc_stats' output.
      arrange(match(stat, unique(stats$stat))) %>%
      # distinct retains the first group within multicode group
      distinct(multicode_group, .keep_all = TRUE) %>%
      rename(n_stat = stat)

    ns <- stats %>%
      filter(outcome_type != "numeric") %>%
      distinct(multicode_group, o_cat, column, unweighted_n) %>%
      inner_join(n_stats, by = "multicode_group") %>%
      transmute(multicode_group, o_cat, stat = n_stat, row_kind = "n", column,
                value = formatC(unweighted_n, big.mark = ",", format = "d"))
  }

  # p-value change: the p-values, if they were run, each in its set's
  # p-value column (step 1). There's one test per variable and predictor
  # set - per outer level in a nested set - repeated across the statistics.
  # A multicode has a test for each option.
  p_values <- NULL
  if (any(!is.na(stats$p_method))) {

    # Which p-value column each row's test goes in: the same keys as step 1.
    # A nested set's has "Total" in predictor2 only if it isn't nested.
    tests <- stats %>% filter(cross_break != "Total")
    if ("predictor2" %in% names(tests)) {
      tests <- tests %>%
        mutate(column = if_else(predictor2 != "Total",
                                paste0("p_value__:__", cross_break, "__:__", p_cat1),
                                paste0("p_value__:__", cross_break)))
    } else {
      tests <- tests %>% mutate(column = paste0("p_value__:__", cross_break))
    }

    # Which row it goes on. Categorical and numeric: the variable's title
    # row. Multicode: each option's first row, the estimate of the first
    # statistic (the order step 3 puts them in).
    first_stats <- stats %>%
      distinct(multicode_group, stat) %>%
      # arranges the data by the order they appear in the stat column of calc_stats' output.
      arrange(match(stat, unique(stats$stat))) %>%
      # distinct retains the first group within multicode group
      distinct(multicode_group, .keep_all = TRUE) %>%
      rename(first_stat = stat)

    p_values <- tests %>%
      mutate(multicode = outcome_type == "multicoded",
             o_cat     = if_else(multicode, o_cat, NA_character_)) %>%
      distinct(multicode_group, multicode, o_cat, column, p_value) %>%
      left_join(first_stats, by = "multicode_group") %>%
      transmute(multicode_group, o_cat,
                stat     = if_else(multicode, first_stat, NA_character_),
                row_kind = if_else(multicode, "estimate", "title"),
                column,
                # A test that couldn't be run has no p-value: "n/t".
                value    = if_else(is.na(p_value), "n/t", format_pvalue(p_value)))
  }

  # Bases: one per variable and column, whatever the category or statistic.
  bases <- stats %>%
    distinct(multicode_group, column, base) %>%
    transmute(multicode_group, o_cat = NA_character_, stat = NA_character_,
              row_kind = "base", column,
              value = formatC(base, big.mark = ",", format = "d"))

  # 2b. Stacked into one list of cells.
  # p-value change: p_values added.
  # se change: ses added.
  cells <- bind_rows(estimates, cis, ses, sig_diffs, ns, p_values, bases)

  # 2c. Check: one value per cell. More would mean two calc_stats() rows
  #     landed in the same place, e.g. two different bases for one variable
  #     and column.
  repeated <- cells %>%
    count(multicode_group, o_cat, stat, row_kind, column) %>%
    filter(n > 1)
  if (nrow(repeated) > 0) {
    print(repeated)
    stop("More than one value for the same cell (printed above).")
  }

  cells
}


# ---- step 3: the table - spread, titles, order, text down the left ----------------

pivot_calc_stats_to_wide <- function(stats, cells, columns) {

  # 3a. Spread: each cell into its column. The first four columns say which
  #     table row a cell is in, so they stay as rows; column's values become
  #     the column names; value fills the cells.
  table <- cells %>%
    pivot_wider(id_cols     = c(multicode_group, o_cat, stat, row_kind),
                names_from  = column,
                values_from = value)

  # 3b. A title row for each variable, with its label (o_lab).
  # p-value change: a variable's title row may already be there - the
  #     spread made it, if the variable has p-values to show on it. A join
  #     gives those rows their label, and adds the title rows that aren't
  #     there yet: those of variables with no p-values on their title row.
  titles <- stats %>%
    distinct(multicode_group, o_lab) %>%
    mutate(row_kind = "title")

  table <- table %>% full_join(titles, by = c("multicode_group", "row_kind"))

  # base change: a subheader row for the bases section at the bottom.
  bases_title <- tibble(row_kind = "bases_title")

  table <- bind_rows(table, bases_title)

  # 3c. Put the rows in order. Two sections: everything but the bases, then
  #     the bases. Within each: by variable (the order the outcomes were
  #     given), then category (in the factor's level order - cat_order - with
  #     the title first), then statistic, then estimate / 95% CI /
  #     Sig. diff / Unweighted n.
  categories <- stats %>% distinct(multicode_group, o_cat, cat_order)

  table <- table %>%
    left_join(categories, by = c("multicode_group", "o_cat")) %>%
    mutate(
      # base change: the bases (and their subheader) go in a second section,
      # at the bottom. The subheader comes first in it: its variable key is 0.
      key_section  = if_else(row_kind %in% c("bases_title", "base"), 2, 1),
      key_variable = if_else(row_kind == "bases_title", 0L,
                             match(multicode_group, unique(stats$multicode_group))),
      key_category = case_when(row_kind == "title" ~ -Inf,
                               row_kind == "base"  ~ Inf,
                               TRUE                ~ cat_order),
      # se change: "se" after "ci" (a table has one or the other).
      key_kind     = factor(row_kind, levels = c("title", "estimate", "ci", "se", "sig", "n",
                                                 "bases_title", "base"))) %>%
    arrange(key_section,
            key_variable,
            key_category,
            match(stat, unique(stats$stat)),
            key_kind)

  # 3d. The text down the left.
  #     Variable:   the title, each category's name on its first row, the
  #                 bases subheader, and each base's variable label. A
  #                 numeric variable has no categories, so its rows show none.
  #     Statistics: what each row shows.
  table <- table %>%
    # base change: variable_label too - each variable's label, for its base
    # row (the title rows already have it, in o_lab).
    left_join(stats %>% distinct(multicode_group, outcome_type, variable_label = o_lab),
              by = "multicode_group") %>%
    # Each category's first row, which shows its name. The rows are already
    # in order (3c), so that's its first estimate row.
    group_by(multicode_group, o_cat) %>%
    mutate(first_of_category = row_number() == 1) %>%
    ungroup() %>%
    mutate(
      Variable = case_when(
        row_kind == "title"       ~ o_lab,
        # base change: the subheader, and the variable's label on its base.
        row_kind == "bases_title" ~ "Unweighted bases",
        row_kind == "base"        ~ variable_label,
        row_kind == "estimate" & outcome_type != "numeric" & first_of_category ~ o_cat),
      Statistics = case_when(
        row_kind == "estimate" ~ tidy_statistic_description(tibble(stat = stat))$Statistics,
        row_kind == "ci"       ~ "95% CI",
        row_kind == "se"       ~ "SE",          # se change
        row_kind == "sig"      ~ "Sig. diff",
        # n change: "n", explained in a note (reshape_calc_stats()).
        row_kind == "n"        ~ "n"))

  # 3e. The text columns, then the cells in step 1's column order. row_kind
  #     is kept for the formatting stage.
  # base change: multicode_group kept too, at the far right, so each row
  # can be told apart by variable (empty on the bases subheader).
  table %>% select(Variable, Statistics, all_of(columns$column), row_kind, multicode_group)
}


# ---- step 4: the header rows ---------------------------------------------------------
# One row per header row, one column per table column - the same columns,
# in the same order, as the table from step 3, so the two stack.
#
#   label        the set's label: "Sex of respondent", "Age group", "Total"
#   outer_level  nested columns only: the outer level, e.g. "Male"
#   inner_label  nested columns only: the inner label, e.g. "Age group"
#   level        the column's own level, e.g. "18-34" - always on this row,
#                nested or flat, so every level lines up
#   letter       the column's letter, e.g. "(a)", if pairwise tests were run
#
# Spanning (one "Sex of respondent" over all its columns) is left to the
# formatting stage.

make_headers <- function(columns) {

  # 4a. Fill in what a flat-only call, or one without pairwise tests,
  #     doesn't have, so the code below works the same for every call.
  if (!"has_inner" %in% names(columns)) {
    columns <- columns %>% mutate(has_inner = FALSE, p_lab2 = NA_character_, p_cat2 = NA_character_)
  }
  if (!"sig_letter" %in% names(columns)) {
    columns <- columns %>% mutate(sig_letter = NA_character_)
  }

  # 4b. Each header row's text, for every column.
  headers <- columns %>%
    transmute(
      column,
      label       = if_else(cross_break == "Total", "Total", p_lab1),
      outer_level = if_else(has_inner, p_cat1, NA_character_),
      inner_label = if_else(has_inner, p_lab2, NA_character_),
      level       = case_when(cross_break == "Total" ~ NA_character_,
                              has_inner             ~ p_cat2,
                              TRUE                  ~ p_cat1),
      letter      = if_else(is.na(sig_letter), NA_character_, paste0("(", sig_letter, ")")))

  # 4c. Turn it round: header rows down the side, table columns across.
  #     The columns stay in step 1's order.
  headers <- headers %>%
    pivot_longer(-column, names_to = "header_row", values_to = "text") %>%
    pivot_wider(names_from = column, values_from = text)

  # 4d. Only the header rows this table needs: the nested rows if there's a
  #     nested set, the letters if there are any.
  keep <- c("label",
            if (any(columns$has_inner)) c("outer_level", "inner_label"),
            "level",
            if (any(!is.na(columns$sig_letter))) "letter")

  headers %>% filter(header_row %in% keep)
}


# ---- step 5: the header rows on top of the table -----------------------------------------
# Still a data frame, every cell text. The formatting stage turns it into a
# huxtable, styling each row by its row_kind ("header", "title",
# "estimate", ...).

attach_headers <- function(headers, table, columns) {

  # 5a. Give the header rows the table's columns: its two text columns
  #     (blank) and a row_kind. The header_row names aren't needed here -
  #     the rows are already in order.
  # base change: multicode_group too (empty), as the table now has it.
  headers <- headers %>%
    transmute(Variable = NA_character_, Statistics = NA_character_,
              across(all_of(columns$column)), row_kind = "header",
              multicode_group = NA_character_)

  # 5b. Check: the same columns, in the same order, so each header sits over
  #     its own column.
  if (!identical(names(headers), names(table))) {
    stop("The header rows and the table don't have the same columns.")
  }

  # 5c. Header rows on top.
  bind_rows(headers, table)
}


# ---- all five steps -------------------------------------------------------------------

reshape_calc_stats <- function(stats, show_n = FALSE) {

  step_1  <- create_column_header_ids(stats)
  cells   <- pivot_calc_stats_to_long(step_1$stats, show_n = show_n)
  table   <- pivot_calc_stats_to_wide(step_1$stats, cells, step_1$columns)
  headers <- make_headers(step_1$columns)
  whole   <- attach_headers(headers, table, step_1$columns)

  # notes change: the automatic footnotes - the base descriptions (if
  # calc_stats() was given a `base`), and what the letters mean (if pairwise
  # tests were run). calc_stats() doesn't record the significance level or
  # p-value adjustment it used, so the letters note can't say them.
  notes <- summarise_bases(stats)
  if ("sig_method" %in% names(stats)) {
    tests <- unique(na.omit(stats$sig_method))
    notes <- c(notes,
               paste0("Letters show the columns a figure is significantly different from (",
                      paste(tests, collapse = "; "), ")."))
  }

  # p-value change: which tests gave the p-values, and what "n/t" means.
  if (any(!is.na(stats$p_method))) {
    tests <- stats %>%
      filter(!is.na(p_value)) %>%
      distinct(p_method) %>%
      pull(p_method)
    within <- if ("has_inner" %in% names(step_1$columns)) ", or within each outer level of a nested set" else ""
    if (length(tests) > 0) {
      notes <- c(notes,
                 paste0("p-values test whether the figures differ across a set's columns", within,
                        " (", paste(tests, collapse = "; "), ")."))
    }
    if (any(is.na(stats$p_value) & stats$cross_break != "Total")) {
      notes <- c(notes, "n/t: not tested - too few cases.")
    }
  }

  # n change: say the n rows are unweighted, if there are any.
  if (show_n && any(cells$row_kind == "n")) {
    notes <- c(notes, "n: unweighted number of respondents.")
  }

  # The finished table, the columns table the formatting stage needs to
  # merge the header cells, and the automatic footnotes.
  list(table = whole, columns = step_1$columns, notes = notes)
}


# =============================================================================
# The Total-only summary: a call with no predictors.
#
# Nothing to spread: calc_stats() is already one row per category and
# statistic, which is what the summary shows. So this only formats, adds a
# title row per categorical variable, puts the rows in order and adds the
# text down the left. The layout is dtab's existing summary's: estimate,
# CI (or SE) and base side by side, one row per category and statistic.
# =============================================================================

reshape_calc_stats_summary <- function(stats) {

  # S1. The Total rows - all of them, if no predictors were asked for.
  stats <- stats %>% filter(cross_break == "Total")

  # S2. Base footnotes, e.g. "Base: All adults", from the base descriptions
  #     calc_stats() adds when its `base` argument is used. NULL otherwise.
  bases <- summarise_bases(stats)

  # S3. One row per category and statistic, with its numbers as text.
  rows <- stats %>%
    mutate(row_kind = "estimate",
           Estimate = format_statistic(estimate, stat),
           Base     = formatC(base, big.mark = ",", format = "d"))

  # The 95% CI, from the numbers. Empty if either end is missing.
  if ("estimate_low" %in% names(stats)) {
    rows <- rows %>%
      mutate(`95% CI` = if_else(is.na(estimate_low) | is.na(estimate_upp), NA_character_,
                                paste(format_statistic(estimate_low, stat), "-",
                                      format_statistic(estimate_upp, stat))))
  }

  # Or the SE, if that's what was asked for.
  if ("estimate_se" %in% names(stats)) {
    # se change: format_se(), not format_statistic().
    rows <- rows %>% mutate(SE = format_se(estimate_se, stat))
  }

  # S4. A title row for each categorical variable (multicodes included),
  #     holding its label. A numeric variable has none: its label goes on
  #     its first row instead (S6).
  titles <- stats %>%
    filter(outcome_type != "numeric") %>%
    distinct(multicode_group, o_lab, outcome_type) %>%
    mutate(row_kind = "title")

  table <- bind_rows(titles, rows)

  # S5. Put the rows in order: by variable (the order the outcomes were
  #     given), then category (the factor's level order - cat_order - with
  #     the title first), then statistic. So each category's % and count
  #     sit together, as in the crosstab.
  table <- table %>%
    mutate(key_category = if_else(row_kind == "title", -Inf, cat_order)) %>%
    arrange(match(multicode_group, unique(stats$multicode_group)),
            key_category,
            match(stat, unique(stats$stat)))

  # S6. The text down the left.
  #     Variable:   the title; each category's name on its first row; a
  #                 numeric variable's label on its first row.
  #     Statistics: "%", "Count", "Mean"...
  #     The rows are already in order (S5), so a "first row" is the first
  #     one in its group.
  table <- table %>%
    group_by(multicode_group) %>%
    mutate(first_of_variable = row_number() == 1) %>%
    group_by(multicode_group, o_cat) %>%
    mutate(first_of_category = row_number() == 1) %>%
    ungroup() %>%
    mutate(
      Variable = case_when(
        row_kind == "title"                             ~ o_lab,
        outcome_type == "numeric" & first_of_variable   ~ o_lab,
        outcome_type != "numeric" & first_of_category   ~ o_cat),
      Statistics = if_else(row_kind == "title", NA_character_,
                           tidy_statistic_description(tibble(stat = stat))$Statistics),
      # Which rows hold a variable's name, for the formatting stage to bold.
      is_variable_name = row_kind == "title" | (outcome_type == "numeric" & first_of_variable))

  # S7. The columns shown, then what the formatting stage needs.
  table <- table %>%
    select(Variable, Statistics, Estimate, any_of(c("SE", "95% CI")), Base,
           row_kind, is_variable_name)

  list(table = table, bases = bases)
}


# ---- run it on the examples -------------------------------------------------------------

show <- function(example, show_n = FALSE) {
  result <- reshape_calc_stats(example, show_n = show_n)
  print(result$columns)
  print(as.data.frame(result$table), na.print = "", right = FALSE)
}

show(simple)
show(with_ci)
show(with_pw, show_n = TRUE)
show(same_levels)
show(empty_level)

# The Total-only summary: a %, a count, a mean, a median and a multicode.
totals_only <- calc_stats(data,
                          outcomes   = c("MuchPov2", "leftrigh"),
                          statistics = c("perc", "count", "mean", "median"),
                          conf       = "ci",
                          multicode  = list(c("ben_a", "ben_b", "ben_c")))

print(as.data.frame(reshape_calc_stats_summary(totals_only)$table), na.print = "", right = FALSE)
