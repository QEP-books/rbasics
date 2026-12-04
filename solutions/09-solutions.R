# Solutions to the exercises of Chapter 9: Loops, functions and simulations
library(dplyr)
plants <- read.csv("data/plants.csv")

# 1. Read ------------------------------------------------------------------------
x <- c(3, 8, 1, 6)
out <- numeric(length(x))
for (i in seq_along(x)) {
  if (x[i] > 4) out[i] <- x[i] * 2 else out[i] <- 0
}
out   # 0 16 0 12

# 2. Modify ----------------------------------------------------------------------
simulate_food_effect <- function(n, mean_low = 1.8, mean_high = 2.6, sd = 0.35) {
  stopifnot(n >= 2, sd > 0)
  low <- rnorm(n, mean = mean_low, sd = sd)
  high <- rnorm(n, mean = mean_high, sd = sd)
  c(effect = mean(high) - mean(low), sd_low = sd(low), sd_high = sd(high))
}
set.seed(1)
simulate_food_effect(n = 8)
set.seed(303)
for (n in c(4, 8, 16, 32)) {
  est <- replicate(10000, simulate_food_effect(n = n)["effect"])
  print(round(c(n = n, quantile(est, c(0.025, 0.975))), 3))
}
# The 95 % ranges change only in the second decimal: 1,000 replicates were
# already enough to describe them.

# 3. Find the error --------------------------------------------------------------
# The argument is called site_code, but the body uses `site`, an object that the
# function finds outside itself (a leftover from a loop). Use the argument:
prop_flowering <- function(site_code) {
  mean(plants$flowering[plants$site == site_code])
}
prop_flowering("S01"); prop_flowering("S09")

# 4. On your own -----------------------------------------------------------------
simulate_beakers <- function(n_beakers, concentration, intercept = -3,
                             slope = 0.5, n_per_beaker = 10) {
  p <- plogis(intercept + slope * concentration)
  rbinom(n_beakers, size = n_per_beaker, prob = p)
}
set.seed(4)
for (k in c(2, 4, 8)) {
  props <- replicate(1000, sum(simulate_beakers(k, 6)) / (10 * k))
  print(c(beakers = k, quantile(props, c(0.025, 0.975))))
}
