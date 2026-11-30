# =============================================================================
# Walkthrough: step 4 of the crosstab reshape, as raw code rather than a
# function, printing each interim result.
#
# Step 4 takes step 1's columns table (one row per table column) and makes
# the header rows that sit above the table: one row per header row, one
# column per table column.
#
# Two examples:
#   1. a mixed call - sex x age group (nested) and age group (flat), with
#      pairwise tests - so every header row turns up
#   2. a flat call without pairwise tests, to show what changes when a
#      table doesn't need them all
# =============================================================================

# The draft's functions, for step 1. Sourcing it also prints its own
# examples, which capture.output() hides.
invisible(capture.output(source(here::here("dtab", "dev", "crosstab_long_to_wide.R"))))
options(width = 200)

data <- readRDS(here::here("data", "synthetic_bsa_clean.rds"))

# A three-group age, so the nested set stays small.
data$age_group <- case_when(
  data$RAgeCat %in% c("18-24", "25-34")          ~ "18-34",
  data$RAgeCat %in% c("35-44", "45-54", "55-59") ~ "35-59",
  data$RAgeCat %in% c("60-64", "65+")            ~ "60+")
data$age_group <- factor(data$age_group, levels = c("18-34", "35-59", "60+"))
attr(data$age_group, "label") <- "Age group"


# =============================================================================
# Example 1: a mixed call
# =============================================================================

stats <- calc_stats(data,
                    outcomes   = "MuchPov2",
                    predictors = list(c("RSex", "age_group"), "age_group"),
                    statistics = "perc",
                    pairwise   = TRUE)


# ---- the starting point: step 1's columns table ------------------------------------
# One row per table column, in display order. Everything the headers need
# is here: the labels, the levels, has_inner and the letters.

columns <- create_column_header_ids(stats)$columns

columns %>%
  select(column, cross_break, p_lab1, p_cat1, p_lab2, p_cat2, has_inner, sig_letter) %>%
  print(n = Inf)


# ---- 4a. fill in anything missing -------------------------------------------------------
# A flat-only call has no has_inner, p_lab2 or p_cat2; a call without
# pairwise tests has no sig_letter. This call has them all, so nothing
# changes here. (Example 2 shows it doing something.)

if (!"has_inner" %in% names(columns)) {
  columns <- columns %>% mutate(has_inner = FALSE, p_lab2 = NA_character_, p_cat2 = NA_character_)
}
if (!"sig_letter" %in% names(columns)) {
  columns <- columns %>% mutate(sig_letter = NA_character_)
}


# ---- 4b. each header row's text, for every column ------------------------------------
# Still one row per table column. Each new column is one header row:
#   label        the set's label - "Total" for the Total column
#   outer_level  nested columns only: e.g. "Male"
#   inner_label  nested columns only: e.g. "Age group"
#   level        the column's own level: the inner one for a nested column,
#                the only one for a flat column, none for Total
#   letter       "(a)" etc., none for Total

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

headers %>% print(n = Inf)

# Compare the nested and flat 18-34 columns: the same "18-34" lands on the
# level row for both. Only the nested one has an outer level and inner label.
headers %>% filter(str_detect(column, "18-34"))


# ---- 4c. turn it round ----------------------------------------------------------------
# The table has its columns across, so the headers need them across too.
# Two pivots:

# First, longer: one row per column and header row.
headers_long <- headers %>%
  pivot_longer(-column, names_to = "header_row", values_to = "text")

headers_long %>% print(n = 12)          # the first two columns' five header rows

# Then wider: one row per header row, the columns across. pivot_wider()
# makes the new columns in the order it meets them, which is step 1's
# column order.
headers <- headers_long %>%
  pivot_wider(names_from = column, values_from = text)

# Printed with short names in place of the keys, so it fits on screen.
short_names <- case_when(
  columns$column == "Total" ~ "Total",
  columns$has_inner         ~ paste(columns$p_cat1, columns$p_cat2),
  TRUE                      ~ columns$p_cat1)

headers_on_screen <- headers
names(headers_on_screen) <- c("header_row", short_names)
print(as.data.frame(headers_on_screen), na.print = "", right = FALSE)

# The columns are step 1's, in step 1's order: TRUE.
identical(names(headers)[-1], columns$column)


# ---- 4d. keep only the header rows this table needs -----------------------------------
# The nested rows if there's a nested set; the letters if there are any.
# This call has both, so all five rows stay.

keep <- c("label",
          if (any(columns$has_inner)) c("outer_level", "inner_label"),
          "level",
          if (any(!is.na(columns$sig_letter))) "letter")

keep

headers <- headers %>% filter(header_row %in% keep)


# =============================================================================
# Example 2: a flat call without pairwise tests
# =============================================================================
# Sex and age group side by side, nothing nested, no letters. 4a fills in
# what's missing, so 4b runs as before; 4d then drops the three rows that
# are empty.

stats <- calc_stats(data,
                    outcomes   = "MuchPov2",
                    predictors = list("RSex", "age_group"),
                    statistics = "perc")

columns <- create_column_header_ids(stats)$columns

columns                                  # no has_inner, p_*2 or sig_letter


# ---- 4a. fill in anything missing ---------------------------------------------------------

if (!"has_inner" %in% names(columns)) {
  columns <- columns %>% mutate(has_inner = FALSE, p_lab2 = NA_character_, p_cat2 = NA_character_)
}
if (!"sig_letter" %in% names(columns)) {
  columns <- columns %>% mutate(sig_letter = NA_character_)
}

columns                                  # now has them, all FALSE or NA


# ---- 4b-4c. the same code as example 1 ----------------------------------------------------

headers <- columns %>%
  transmute(
    column,
    label       = if_else(cross_break == "Total", "Total", p_lab1),
    outer_level = if_else(has_inner, p_cat1, NA_character_),
    inner_label = if_else(has_inner, p_lab2, NA_character_),
    level       = case_when(cross_break == "Total" ~ NA_character_,
                            has_inner             ~ p_cat2,
                            TRUE                  ~ p_cat1),
    letter      = if_else(is.na(sig_letter), NA_character_, paste0("(", sig_letter, ")"))) %>%
  pivot_longer(-column, names_to = "header_row", values_to = "text") %>%
  pivot_wider(names_from = column, values_from = text)

print(as.data.frame(headers), na.print = "", right = FALSE)   # three rows are empty


# ---- 4d. keep only the header rows this table needs ---------------------------------------

keep <- c("label",
          if (any(columns$has_inner)) c("outer_level", "inner_label"),
          "level",
          if (any(!is.na(columns$sig_letter))) "letter")

keep                                     # just "label" and "level"

headers <- headers %>% filter(header_row %in% keep)

print(as.data.frame(headers), na.print = "", right = FALSE)

# The same as the function gives:
identical(headers, make_headers(create_column_header_ids(stats)$columns))
