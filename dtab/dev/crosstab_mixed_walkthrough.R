# =============================================================================
# Walkthrough: steps 1-4 of the crosstab reshape on a mixed call - a nested
# predictor set and a flat one in the same calc_stats() call.
#
#   nested: sex x age group   (6 columns: Male 18-34 ... Female 60+)
#   flat:   age group         (3 columns: 18-34, 35-59, 60+)
#
# Uses the functions in crosstab_long_to_wide.R, a step at a time, printing
# what each step gives. Then checks the finished table against calc_stats().
# =============================================================================

# The draft's functions. Sourcing it also prints its own examples, which
# capture.output() hides.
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

stats <- calc_stats(data,
                    outcomes   = c("MuchPov2", "leftrigh"),
                    predictors = list(c("RSex", "age_group"), "age_group"),
                    statistics = c("perc", "mean"),
                    conf       = "ci",
                    pairwise   = TRUE)


# ---- the starting point: how calc_stats() marks each kind of column -----------------
# Nested columns have a second predictor. Flat ones have "Total" in every
# *2 column, as does the Total column.

stats %>%
  distinct(cross_break, predictor1, p_cat1, predictor2, p_cat2) %>%
  print(n = Inf)


# ---- step 1: the columns table ----------------------------------------------------------
# One row per column, in display order: Total, then the nested set, then
# the flat one. has_inner says which columns have an inner level. Each set
# has its own letters: a-f for the nested set, a-c for the flat one.

step_1  <- create_column_header_ids(stats)
columns <- step_1$columns

columns %>%
  select(column, p_lab1, p_cat1, p_lab2, p_cat2, has_inner, sig_letter) %>%
  print(n = Inf)


# ---- step 2: the cells --------------------------------------------------------------------
# One row per cell. Nothing here knows about nested or flat: a column is
# just its key.

cells <- pivot_calc_stats_to_long(step_1$stats)

cells %>% count(row_kind)


# ---- step 3: the table --------------------------------------------------------------------

table <- pivot_calc_stats_to_wide(step_1$stats, cells, columns)

# Printed with short names in place of the keys, so it fits on screen:
# "Male 18-34" for a nested column, "18-34" for a flat one. (Roughly what
# the formatting stage's headers would say.)
short_names <- case_when(
  columns$column == "Total" ~ "Total",
  columns$has_inner         ~ paste(columns$p_cat1, columns$p_cat2),
  TRUE                      ~ columns$p_cat1)

on_screen <- table
# base change: the table now ends with multicode_group too.
names(on_screen) <- c("Variable", "Statistics", short_names, "row_kind", "multicode_group")
print(as.data.frame(on_screen), na.print = "", right = FALSE)


# ---- step 4: the header rows --------------------------------------------------------------
# Five rows here, as there's a nested set and pairwise letters. Each
# column's own level is always on the "level" row, so nested and flat
# levels line up. The flat age group columns have nothing in the two
# nested rows (outer_level, inner_label), nor does Total.

headers <- make_headers(columns)

# Printed with the same short names as the table above.
headers_on_screen <- headers
names(headers_on_screen) <- c("header_row", short_names)
print(as.data.frame(headers_on_screen), na.print = "", right = FALSE)


# ---- checks: is everything in the right place? -------------------------------------------

# 1. Bases. Each age group's nested bases (Male + Female) add up to its
#    flat base, and every set adds up to the Total base. If a base had
#    landed in the wrong column, these wouldn't match.
bases <- step_1$stats %>%
  filter(multicode_group == "MuchPov2") %>%
  distinct(cross_break, p_cat1, p_cat2, base)

bases %>%
  filter(cross_break == "RSex_X_age_group") %>%
  group_by(age_group = p_cat2) %>%
  summarise(male_plus_female = sum(base)) %>%
  left_join(bases %>% filter(cross_break == "age_group") %>%
              select(age_group = p_cat1, flat_base = base),
            by = "age_group")

# The two sets add up to the same number. Total is a little more: people
# with no age group count in Total, but in neither set.
bases %>% group_by(cross_break) %>% summarise(total = sum(base))

# 2. Every cell in the table is the value calc_stats() gave for it. Put the
#    table back into one row per cell, then compare with the cells from
#    step 2. Any row here is a cell that moved, went missing or was added.
#    (Bases are left out: they're checked above.)
from_table <- table %>%
  filter(row_kind %in% c("estimate", "ci", "sig")) %>%
  select(-Variable, -Statistics, -multicode_group) %>%   # base change: not a table column
  pivot_longer(-row_kind, names_to = "column", values_to = "value",
               values_drop_na = TRUE) %>%
  count(row_kind, column, value)

from_cells <- cells %>%
  filter(row_kind %in% c("estimate", "ci", "sig")) %>%
  count(row_kind, column, value)

full_join(from_table, from_cells, by = c("row_kind", "column", "value"),
          suffix = c("_table", "_cells")) %>%
  filter(is.na(n_table) | is.na(n_cells) | n_table != n_cells)  # should have no rows

# 3. A few cells by hand, straight from calc_stats().
#    MuchPov2's DK/REF % for Female 60+ (nested) and 60+ (flat). Both are
#    column "f"/"c" in their own set, and both differ from that set's "b".
stats %>%
  filter(outcome == "MuchPov2", o_cat == "DK/REF",
         (p_cat1 == "Female" & p_cat2 == "60+") | (cross_break == "age_group" & p_cat1 == "60+")) %>%
  select(cross_break, p_cat1, p_cat2, estimate, estimate_low, estimate_upp, sig_letter, sig_diff)

on_screen[11:13, c("Variable", "Statistics", "Female 60+", "60+")]   # DK/REF's rows

#    The leftrigh mean for Male 18-34:
stats %>%
  filter(outcome == "leftrigh", p_cat1 == "Male", p_cat2 == "18-34") %>%
  select(cross_break, p_cat1, p_cat2, estimate, estimate_low, estimate_upp, sig_diff)

# base change: rows 15-17, as MuchPov2's base is now at the bottom.
on_screen[15:17, c("Statistics", "Male 18-34")]                      # leftrigh's rows

# 4. The header rows have the table's columns, in the same order, so each
#    header sits over its own column when the two are stacked.
identical(names(headers)[-1],
          # base change: multicode_group left out too.
          names(table)[!names(table) %in% c("Variable", "Statistics", "row_kind", "multicode_group")])   # TRUE

