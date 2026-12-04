# Chapter 4. Generating variation
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
library(ggplot2)
source("R/_common.R")   # viridis colours, theme and print options

# ---- Random numbers and seeds ----------------------------------------------

sites <- sprintf("S%02d", 1:9)
sample(sites, size = 3)
sample(sites, size = 3)

set.seed(42)
sample(sites, size = 3)
set.seed(42)
sample(sites, size = 3)

set.seed(1)
area <- sample(c(1, 2, 4), size = 80, replace = TRUE, prob = c(0.5, 0.3, 0.2))
table(area)

# ---- Expected and observed -------------------------------------------------

# Figure of the book
set.seed(1)
dist_df <- rbind(
  data.frame(panel = "(a) rnorm(): growth (mm)", value = rnorm(5000, 2.6, 0.35)),
  data.frame(panel = "(b) rlnorm(): height (cm)", value = rlnorm(5000, log(25), 0.3)),
  data.frame(panel = "(c) rpois(): stems per plot", value = rpois(5000, 3)),
  data.frame(panel = "(d) rbinom(): dead out of 10", value = rbinom(5000, 10, 0.3))
)
discrete <- grepl("rpois|rbinom", dist_df$panel)
ggplot() +
  geom_histogram(data = dist_df[!discrete, ], aes(value), bins = 40,
                 fill = "#440154", colour = "white", linewidth = 0.2) +
  geom_bar(data = dist_df[discrete, ], aes(value), fill = "#21908C",
           width = 0.7) +
  facet_wrap(~ panel, scales = "free") +
  labs(x = NULL, y = "Number of draws")

# ---- Continuous symmetric values: growth with `rnorm()` --------------------

set.seed(303)
growth_20_high <- rnorm(8, mean = 2.6, sd = 0.35)
round(growth_20_high, 2)
mean(growth_20_high)
sd(growth_20_high)

many <- rnorm(10000, mean = 2.6, sd = 0.35)
mean(many)
sd(many)

temperature <- rep(c(15, 20, 25), times = 4)
food <- rep(c("low", "high"), each = 6)
expected_low <- c(`15` = 1.2, `20` = 1.8, `25` = 2.2)
expected_high <- c(`15` = 1.6, `20` = 2.6, `25` = 3.6)
expected <- ifelse(food == "low",
                   expected_low[as.character(temperature)],
                   expected_high[as.character(temperature)])
data.frame(temperature, food, expected)

set.seed(303)
observed <- rnorm(length(expected), mean = expected, sd = 0.35)
round(observed - expected, 2)

# ---- Positive skewed values: height with `rlnorm()` ------------------------

set.seed(101)
height <- rlnorm(1000, meanlog = log(25), sdlog = 0.25)
median(height)
mean(height)
min(height)

mean(log(height))
sd(log(height))
log(25)

set.seed(101)
light <- c(20, 40, 60, 80)
expected_log <- log(25) + 0.012 * (light - 50)
round(exp(expected_log), 1)     # expected (median) height, cm
round(exp(expected_log + rnorm(4, mean = 0, sd = 0.25)), 1)

# ---- Counts: stems with `rpois()` ------------------------------------------

set.seed(202)
stems <- rpois(20, lambda = 3)
stems
mean(stems)
var(stems)
sum(stems == 0)

set.seed(202)
area <- c(1, 1, 2, 4, 1, 2)
density <- 3                        # stems per m2
expected_count <- density * area
observed_count <- rpois(length(area), lambda = expected_count)
data.frame(area, expected_count, observed_count)

set.seed(202)
nb <- rnbinom(10000, mu = 3, size = 1.5)
po <- rpois(10000, lambda = 3)
c(mean_poisson = mean(po), var_poisson = var(po),
  mean_nb = mean(nb), var_nb = var(nb))

# ---- Successes out of a total: deaths with `rbinom()` ----------------------

set.seed(404)
dead <- rbinom(6, size = 10, prob = 0.3)
dead
10 - dead      # survivors

concentration <- c(0, 2, 4, 6, 8, 10)
logit_p <- -3 + 0.5 * concentration
p_death <- plogis(logit_p)        # the same as 1 / (1 + exp(-logit_p))
round(p_death, 3)

set.seed(404)
dead <- rbinom(length(concentration), size = 10, prob = p_death)
data.frame(concentration, expected_dead = 10 * p_death, dead)

set.seed(101)
rbinom(10, size = 1, prob = 0.6)

# ---- Checks ----------------------------------------------------------------

set.seed(1)
c(normal_mean = mean(rnorm(1e5, 2.6, 0.35)),
  lognormal_median = median(rlnorm(1e5, log(25), 0.25)),
  poisson_var = var(rpois(1e5, 3)),
  binomial_prop = mean(rbinom(1e5, 10, 0.3)) / 10)
