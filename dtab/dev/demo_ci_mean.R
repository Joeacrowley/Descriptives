# =============================================================================
# Demo: confidence intervals for unweighted means.
#
# The old interval was mean +/- 1.96 x SE. 1.96 is right for big groups, but
# too small for small ones, so small groups got intervals that were too
# narrow - they looked more certain than they were.
#
# The new interval uses the t distribution instead of 1.96. For big groups
# it's almost the same; for small groups it's wider.
# =============================================================================

suppressMessages(devtools::load_all(here::here("dtab"), quiet = TRUE))
suppressPackageStartupMessages(library(tidyverse))


# ---- 1. some made-up survey answers ---------------------------------------------
# Life satisfaction scores (0-10), for groups of 3, 5, 10, 30 and 100 people.

set.seed(1)
group_sizes <- c(3, 5, 10, 30, 100)

scores <- tibble(
  group        = factor(rep(paste(group_sizes, "people"), times = group_sizes),
                        levels = paste(group_sizes, "people")),
  satisfaction = round(pmin(pmax(rnorm(sum(group_sizes), mean = 7, sd = 2), 0), 10))
)


# ---- 2. working it out by hand, for the 3-person group ---------------------------

three <- scores %>% filter(group == "3 people") %>% pull(satisfaction)
three                                        # their 3 scores

n          <- length(three)
group_mean <- mean(three)
se         <- sd(three) / sqrt(n)            # the mean's standard error

# The old way: the mean, plus or minus 1.96 x SE.
c(group_mean - 1.96 * se, group_mean + 1.96 * se)

# The new way: the same, but with a t value in place of 1.96. 0.975 because
# a 95% interval leaves 2.5% at each end; n - 1 is the "degrees of freedom".
t_value <- qt(0.975, df = n - 1)
t_value                                      # 4.30 - much bigger than 1.96
c(group_mean - t_value * se, group_mean + t_value * se)

# The t value shrinks towards 1.96 as groups get bigger, which is why big
# groups barely change.
qt(0.975, df = group_sizes - 1)              # for 3, 5, 10, 30 and 100 people


# ---- 3. the same steps as a function, applied to every group ----------------------

mean_ci <- function(values) {
  n       <- length(values)
  se      <- sd(values) / sqrt(n)
  t_value <- qt(0.975, df = n - 1)
  tibble(low = mean(values) - t_value * se,
         upp = mean(values) + t_value * se)
}

# The 3-person group again: the same as by hand.
mean_ci(three)

# Every group.
scores %>%
  group_by(group) %>%
  summarise(mean = mean(satisfaction), mean_ci(satisfaction))


# ---- 4. each group's mean, with its SE and its new confidence interval -----------

with_se <- calc_stats(scores, outcomes = "satisfaction", predictors = "group",
                      statistics = "mean", conf = "se")
with_ci <- calc_stats(scores, outcomes = "satisfaction", predictors = "group",
                      statistics = "mean", conf = "ci")

means <- with_se %>%
  filter(cross_break == "group") %>%
  select(p_cat1, estimate, estimate_se, base) %>%
  left_join(with_ci %>% select(p_cat1, estimate_low, estimate_upp), by = "p_cat1")

# calc_stats() gives the same intervals as mean_ci() in step 3.
means %>% select(group = p_cat1, mean = estimate, estimate_low, estimate_upp)


# ---- 5. the old interval and the new one, side by side ----------------------------

means %>%
  mutate(old_low  = estimate - 1.96 * estimate_se,
         old_upp  = estimate + 1.96 * estimate_se,
         `Old CI` = paste(round(old_low, 1), "to", round(old_upp, 1)),
         `New CI` = paste(round(estimate_low, 1), "to", round(estimate_upp, 1)),
         `How much wider` = paste0("+", round(100 * ((estimate_upp - estimate_low) /
                                                     (old_upp - old_low) - 1)), "%")) %>%
  select(Group = p_cat1, Mean = estimate, `Old CI`, `New CI`, `How much wider`) %>%
  mutate(Mean = round(Mean, 1))

# What to look for:
#   3 people   - the new interval is more than twice as wide. With 3 people
#                we really don't know the mean well, and now the table says so.
#   100 people - barely any change.
