# =============================================================================
# Demo: confidence intervals for unweighted sums.
#
# The same change as for means: the old interval was sum +/- 1.96 x SE, which
# is too narrow for small groups. The new one uses the t distribution, so
# small groups get a wider, more honest interval.
# =============================================================================

suppressMessages(devtools::load_all(here::here("dtab"), quiet = TRUE))
suppressPackageStartupMessages(library(tidyverse))


# ---- 1. some made-up survey answers ---------------------------------------------
# Hours volunteered last month, for groups of 3, 5, 10, 30 and 100 people.

set.seed(1)
group_sizes <- c(3, 5, 10, 30, 100)

hours <- tibble(
  group = factor(rep(paste(group_sizes, "people"), times = group_sizes),
                 levels = paste(group_sizes, "people")),
  hours = rpois(sum(group_sizes), lambda = 6)
)


# ---- 2. working it out by hand, for the 3-person group ---------------------------

three <- hours %>% filter(group == "3 people") %>% pull(hours)
three                                        # their 3 answers

n         <- length(three)
group_sum <- sum(three)

# The sum is the mean times n, so its standard error is the mean's SE times
# n: sd / sqrt(n) x n, which comes to sd x sqrt(n).
se <- sd(three) * sqrt(n)

# The old way: the sum, plus or minus 1.96 x SE.
c(group_sum - 1.96 * se, group_sum + 1.96 * se)

# The new way: the same, but with the t value in place of 1.96 - exactly as
# for the mean.
t_value <- qt(0.975, df = n - 1)
t_value                                      # 4.30 - much bigger than 1.96
c(group_sum - t_value * se, group_sum + t_value * se)

# The same thing as the mean's two-sided t-test interval, times n.
t.test(three)$conf.int * n


# ---- 3. the same steps as a function, applied to every group ----------------------

sum_ci <- function(values) {
  n       <- length(values)
  se      <- sd(values) * sqrt(n)
  t_value <- qt(0.975, df = n - 1)
  tibble(low = sum(values) - t_value * se,
         upp = sum(values) + t_value * se)
}

# The 3-person group again: the same as by hand.
sum_ci(three)

# Every group.
hours %>%
  group_by(group) %>%
  summarise(total = sum(hours), sum_ci(hours))


# ---- 4. each group's total, with its SE and its new confidence interval ----------

with_se <- calc_stats(hours, outcomes = "hours", predictors = "group",
                      statistics = "sum", conf = "se")
with_ci <- calc_stats(hours, outcomes = "hours", predictors = "group",
                      statistics = "sum", conf = "ci")

sums <- with_se %>%
  filter(cross_break == "group") %>%
  select(p_cat1, estimate, estimate_se, base) %>%
  left_join(with_ci %>% select(p_cat1, estimate_low, estimate_upp), by = "p_cat1")

# calc_stats() gives the same intervals as sum_ci() in step 3.
sums %>% select(group = p_cat1, total = estimate, estimate_low, estimate_upp)


# ---- 5. the old interval and the new one, side by side ----------------------------

sums %>%
  mutate(old_low  = estimate - 1.96 * estimate_se,
         old_upp  = estimate + 1.96 * estimate_se,
         `Old CI` = paste(round(old_low), "to", round(old_upp)),
         `New CI` = paste(round(estimate_low), "to", round(estimate_upp)),
         `How much wider` = paste0("+", round(100 * ((estimate_upp - estimate_low) /
                                                     (old_upp - old_low) - 1)), "%")) %>%
  select(Group = p_cat1, `Total hours` = estimate, `Old CI`, `New CI`, `How much wider`)

# What to look for:
#   3 people   - the new interval is more than twice as wide.
#   100 people - barely any change.
