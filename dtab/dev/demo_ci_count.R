# =============================================================================
# Demo: confidence intervals for unweighted counts.
#
# The old interval was count +/- 1.96 x SE. For a rare answer it could dip
# below zero - a count no survey could ever give. And when nobody (or
# everybody) gave an answer, it shrank to nothing: "0 to 0", "40 to 40".
#
# The new interval is the percentage's Wilson interval, turned back into a
# count. It stays between 0 and the base, and always has some width.
# =============================================================================

suppressMessages(devtools::load_all(here::here("dtab"), quiet = TRUE))
suppressPackageStartupMessages(library(tidyverse))


# ---- 1. some made-up survey answers ---------------------------------------------
# 40 people. Only 1 said "Yes" to the first question; all 40 said "Yes" to
# the second.

answers <- tibble(
  rare   = factor(c("Yes", rep("No", 39)), levels = c("Yes", "No")),
  common = factor(rep("Yes", 40),          levels = c("Yes", "No"))
)

answers

# ---- 2. counts, with their confidence intervals ----------------------------------

counts <- calc_stats(answers, outcomes = c("rare", "common"),
                     statistics = "count", conf = "ci")


# ---- 3. how each interval is worked out, for rare / Yes -------------------------
# 1 person out of 40 said "Yes".

# The old way: the count, plus or minus 1.96 x its SE.
se <- sqrt(40 * (1 / 40) * (1 - 1 / 40))
c(1 - 1.96 * se, 1 + 1.96 * se)              # -0.9 to 2.9 people

# The new way, step 1: the Wilson interval for the percentage, from base R's
# prop.test().
wilson <- prop.test(x = 1, n = 40, correct = FALSE)$conf.int
wilson                                       # 0.004 to 0.129, i.e. 0.4% to 12.9%

# Step 2: turn it back into a count by multiplying by the base.
wilson * 40                                  # 0.2 to 5.2 people

# The package does steps 1 and 2 with its own wilson_ci() function, which
# is just prop.test() run for each row. Here it is:
wilson_ci

# The same numbers from wilson_ci()...
wilson_ci(x = 1, n = 40)$low * 40
wilson_ci(x = 1, n = 40)$upp * 40

# ...and from calc_stats().
counts %>%
  filter(outcome == "rare", o_cat == "Yes") %>%
  select(estimate_low, estimate_upp)


# ---- 4. the old interval and the new one, side by side ----------------------------

counts %>%
  mutate(old_se   = sqrt(base * (estimate / base) * (1 - estimate / base)),
         `Old CI` = paste(round(estimate - 1.96 * old_se, 1), "to",
                          round(estimate + 1.96 * old_se, 1)),
         `New CI` = paste(round(estimate_low, 1), "to", round(estimate_upp, 1))) %>%
  select(Question = outcome, Answer = o_cat, Count = estimate, Base = base,
         `Old CI`, `New CI`)

# What to look for:
#   rare / Yes   - the old interval starts below zero. The new one starts just above it.
#   rare / No    - the old interval goes past 40, more people than were asked.
#   common       - the old intervals are "40 to 40" and "0 to 0", as if we were
#                  certain. The new ones leave room for a few people either way.
