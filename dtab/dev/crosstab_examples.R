# =============================================================================
# Example calc_stats() outputs (long format), for working out the crosstab
# reshape in crosstab_long_to_wide.R. Flat predictors only.
#
#   simple       one categorical outcome, one predictor, percentages only
#   with_ci      a percentage, a mean and a multicode, two predictors, 95% CIs
#   with_pw      different variables: perc + count, and a mean, two predictors,
#                pairwise tests
#
# And two awkward ones, made up to break things:
#   empty_level  an outcome nobody in one region answered, with pairwise tests
#   same_levels  two predictors with the same levels ("Male", "Female"), and a
#                predictor with a real level called "Total"
# =============================================================================

suppressMessages(devtools::load_all(here::here("dtab"), quiet = TRUE))
suppressPackageStartupMessages(library(tidyverse))

data <- readRDS(here::here("data", "synthetic_bsa_clean.rds"))


# ---- a made-up multicode: "Which benefits do you receive?" -------------------------
# Three Yes/No columns, each labelled "<question>: <option>".

set.seed(1)
data$ben_a <- factor(sample(c("Yes", "No"), nrow(data), TRUE, prob = c(0.3, 0.7)))
data$ben_b <- factor(sample(c("Yes", "No"), nrow(data), TRUE, prob = c(0.1, 0.9)))
data$ben_c <- factor(sample(c("Yes", "No"), nrow(data), TRUE, prob = c(0.5, 0.5)))
attr(data$ben_a, "label") <- "Benefits received: Universal Credit"
attr(data$ben_b, "label") <- "Benefits received: Housing Benefit"
attr(data$ben_c, "label") <- "Benefits received: Child Benefit"


# ---- the three main examples --------------------------------------------------------

simple <- calc_stats(data,
                     outcomes   = "MuchPov2",
                     predictors = "RSex",
                     statistics = "perc")

with_ci <- calc_stats(data,
                      outcomes   = c("MuchPov2", "leftrigh"),
                      predictors = list("RSex", "RAgeCat"),
                      statistics = c("perc", "mean"),
                      conf       = "ci",
                      multicode  = list(c("ben_a", "ben_b", "ben_c")))

with_pw <- calc_stats(data,
                      outcomes   = c("skipmeal2", "libauth"),
                      predictors = list("RSex", "RAgeCat"),
                      statistics = c("perc", "count", "mean"),
                      pairwise   = TRUE)

with_pw %>% print(n=1000)
with_pw %>% glimpse


# ---- the two awkward examples ---------------------------------------------------------

set.seed(1)
n <- 400
awkward <- tibble(
  region = factor(sample(c("North", "Middle", "South", "Total"), n, TRUE),
                  levels = c("North", "Middle", "South", "Total")),
  sex    = factor(sample(c("Male", "Female"), n, TRUE), levels = c("Male", "Female")),
  sex2   = factor(sample(c("Male", "Female"), n, TRUE), levels = c("Male", "Female")),
  ans    = factor(sample(c("Yes", "No"), n, TRUE)),
  score  = rnorm(n, mean = 5, sd = 2)
)
attr(awkward$sex2, "label") <- "Sex (second copy)"

# Nobody in Middle answered ans_nomid.
awkward$ans_nomid <- factor(if_else(awkward$region == "Middle", NA, as.character(awkward$ans)))

empty_level <- calc_stats(awkward,
                          outcomes   = c("ans_nomid", "ans"),
                          predictors = "region",
                          statistics = "perc",
                          pairwise   = TRUE)

empty_level

same_levels <- calc_stats(awkward,
                          outcomes   = c("score", "ans"),
                          predictors = list("sex", "sex2", "region"),
                          statistics = c("perc", "mean", "median"),
                          conf       = "ci",
                          pairwise   = TRUE)
