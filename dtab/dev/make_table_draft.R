# =============================================================================
# Draft: the new make_table() - calc_stats(), the reshape and the formatting
# in one call.
#
#   calc_stats()                 the statistics, one row per estimate
#   reshape_calc_stats()         flat, nested or mixed crosstabs
#     (or reshape_calc_stats_summary() for a Total-only table)
#   format_crosstab_hux()        the styled huxtable, printed as a flextable
#
# Replaces the package's make_table() (R/make_table.R) once the drafts move
# into the package. Defining it here masks the package's version, so
# sourcing this file gives a "masks dtab::make_table()" message.
# =============================================================================

# The reshape and formatting drafts. Sourcing crosstab_format.R also sources
# crosstab_long_to_wide.R, and runs both files' examples, which
# capture.output() hides.
invisible(capture.output(source(here::here("dtab", "dev", "crosstab_format.R"))))


make_table <- function(data,
                       outcomes          = NULL,
                       predictors        = NULL,
                       statistics        = c("count", "mean"),
                       conf              = NULL,
                       base              = NULL,
                       pval              = FALSE,
                       numeric_test      = "means",
                       multicode         = NULL,
                       pairwise          = FALSE,
                       pw_outcome_levels = NULL,
                       pw_crit_lev       = 0.05,
                       pw_adjust         = "BH",
                       drop_empty_levels = FALSE,
                       show_n            = FALSE,
                       title             = NULL,
                       notes             = NULL,
                       formatted         = TRUE) {

  # 1. Check: a nested set has at most two predictors (outer, inner).
  #    calc_stats() takes more, but the table only has header rows for two
  #    levels. A plain vector counts as one nested set, as in calc_stats():
  #    c("RSex", "RAgeCat") is sex x age.
  predictor_sets <- if (is.character(predictors)) list(predictors) else predictors
  too_deep <- predictor_sets[lengths(predictor_sets) > 2]
  if (length(too_deep) > 0) {
    stop("A nested predictor set can have two predictors at most (outer, inner). ",
         "This one has more: ",
         paste(map_chr(too_deep, ~ paste(.x, collapse = " x ")), collapse = "; "), ".")
  }

  # 2. The statistics. Every calc_stats() argument, by name, so a change in
  #    calc_stats()'s argument order can't mix them up.
  stats <- calc_stats(data,
                      outcomes          = outcomes,
                      predictors        = predictors,
                      statistics        = statistics,
                      conf              = conf,
                      base              = base,
                      pval              = pval,
                      numeric_test      = numeric_test,
                      multicode         = multicode,
                      pairwise          = pairwise,
                      pw_outcome_levels = pw_outcome_levels,
                      pw_crit_lev       = pw_crit_lev,
                      pw_adjust         = pw_adjust,
                      drop_empty_levels = drop_empty_levels)

  # 3. Total only: the summary table, reshaped, then formatted.
  #    formatted = FALSE stops after the reshape: the table and the base
  #    notes. show_n isn't used here: a summary has no n rows.
  if (is.null(predictors)) {
    result <- reshape_calc_stats_summary(stats)
    if (!formatted) return(result)
    return(format_summary_hux(result, title = title, notes = notes))
  }

  # 4. Crosstabs - flat, nested or both: reshaped, then formatted.
  #    formatted = FALSE stops after the reshape: the table, the columns
  #    table and the automatic notes, for further work.
  result <- reshape_calc_stats(stats, show_n = show_n)
  if (!formatted) return(result)

  format_crosstab_hux(result, title = title, notes = notes)
}


# =============================================================================
# Run it
# =============================================================================

data$age_group <- case_when(
  data$RAgeCat %in% c("18-24", "25-34")          ~ "18-34",
  data$RAgeCat %in% c("35-44", "45-54", "55-59") ~ "35-59",
  data$RAgeCat %in% c("60-64", "65+")            ~ "60+")
data$age_group <- factor(data$age_group, levels = c("18-34", "35-59", "60+"))
attr(data$age_group, "label") <- "Age group"

# Total only.
make_table(data,
           outcomes   = c("MuchPov2", "leftrigh"),
           statistics = c("perc", "mean"),
           conf       = "ci")

# Flat: sex and age group side by side, with p-values, letters and n.
make_table(data,
           outcomes   = c("MuchPov2", "leftrigh"),
           predictors = list("RSex", "age_group"),
           statistics = c("perc", "mean"),
           pval       = TRUE,
           pairwise   = TRUE,
           show_n     = TRUE,
           title      = "Table 1: Views on poverty, and left-right scale, by sex and age group",
           notes      = "Source: synthetic BSA data.")

# Mixed: sex x age group (nested) and age group (flat), with CIs.
make_table(data,
           outcomes   = c("MuchPov2", "leftrigh"),
           predictors = list(c("RSex", "age_group"), "age_group"),
           statistics = c("perc", "mean"),
           conf       = "ci",
           pval       = TRUE,
           title      = "Table 2: Views on poverty, and left-right scale, by sex and age group")

# Unformatted: the reshaped table, columns table and notes.
unformatted <- make_table(data,
                          outcomes   = "MuchPov2",
                          predictors = "RSex",
                          statistics = "perc",
                          formatted  = FALSE)
names(unformatted)

# A nested set of three is stopped - as a list, or as a plain vector.
try(make_table(data, outcomes = "MuchPov2", predictors = list(c("RSex", "age_group", "skipmeal2"))))
try(make_table(data, outcomes = "MuchPov2", predictors = c("RSex", "age_group", "skipmeal2")))
