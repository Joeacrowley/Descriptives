# =============================================================================
# Demo: confidence intervals for answers nobody gave.
#
# When nobody picks an answer, calc_stats() still shows it, as 0. It used to
# give those rows a confidence interval of "0 to 0" - as if we were sure
# nobody in the population would give that answer, just because nobody in
# our sample did.
#
# Now:
#   - unweighted percentages and counts get a proper interval, from 0 up to
#     a small upper limit;
#   - weighted ones get no interval (a blank cell), as the survey package
#     has nothing to work one out from.
# =============================================================================

suppressMessages(devtools::load_all(here::here("dtab"), quiet = TRUE))
suppressPackageStartupMessages(library(tidyverse))


# ---- 1. some made-up survey answers ---------------------------------------------
# 40 people, half "Yes", half "No". Nobody said "Maybe". Each person has a
# survey weight of 1 or 2, for the weighted statistics.

answers <- tibble(
  answer = factor(rep(c("Yes", "No"), each = 20), levels = c("Yes", "No", "Maybe")),
  weight = rep(c(1, 2), times = 20)
)

weighted_answers <- answers %>% as_survey_design(weight = weight)


# ---- 2. every statistic, with its confidence interval ----------------------------

unweighted <- calc_stats(answers, outcomes = "answer",
                         statistics = c("perc", "count"), conf = "ci")

weighted <- calc_stats(weighted_answers, outcomes = "answer",
                       statistics = c("w_perc", "w_count"), conf = "ci")


# ---- 3. what the "Maybe" rows show now ---------------------------------------------
# Percentages as whole-number %, counts to one decimal place.

show <- function(x, stat) {
  if_else(str_detect(stat, "perc"), paste0(round(x * 100), "%"), as.character(round(x, 1)))
}

bind_rows(unweighted, weighted) %>%
  filter(o_cat == "Maybe") %>%
  mutate(`Old CI` = paste(show(0, stat), "to", show(0, stat)),
         `New CI` = if_else(is.na(estimate_low), "(blank)",
                            paste(show(estimate_low, stat), "to", show(estimate_upp, stat)))) %>%
  select(Statistic = stat, Answer = o_cat, Estimate = estimate, `Old CI`, `New CI`)

# What to look for:
#   perc and count       - "0 to 0" becomes 0 up to about 9%, or about 3.5 people
#                          out of 40. Nobody said "Maybe" here, but a few might
#                          in the population.
#   w_perc and w_count   - "0 to 0" becomes blank, rather than a false certainty.
