# Chapter 9. Loops, functions and simulations
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
library(dplyr)
library(ggplot2)
source("R/_common.R")   # viridis colours, theme and print options

# ---- The data --------------------------------------------------------------

plants <- read.csv("data/plants.csv")
mortality <- read.csv("data/mortality.csv")

# ---- Loops -----------------------------------------------------------------

for (site in c("S01", "S02", "S03")) {
  mean_height <- mean(plants$height[plants$site == site])
  print(paste(site, round(mean_height, 1)))
}

sites <- unique(plants$site)
site_means <- numeric(length(sites))      # preallocate: 9 zeros
for (i in seq_along(sites)) {
  site_means[i] <- mean(plants$height[plants$site == sites[i]])
}
names(site_means) <- sites
round(site_means, 1)

concentrations <- sort(unique(mortality$concentration))
results <- vector("list", length(concentrations))
for (i in seq_along(concentrations)) {
  sub <- mortality[mortality$concentration == concentrations[i], ]
  results[[i]] <- data.frame(concentration = concentrations[i],
                             beakers = nrow(sub),
                             dead = sum(sub$dead),
                             exposed = sum(sub$exposed))
}
mortality_table <- bind_rows(results)
mortality_table$prop_dead <- mortality_table$dead / mortality_table$exposed
mortality_table

# ---- Decisions: `if` and `else` --------------------------------------------

n_flowering <- sum(plants$flowering[plants$site == "S07"])
if (n_flowering >= 8) {
  message("Enough flowering plants at S07 to collect seeds")
} else {
  message("Only ", n_flowering, " flowering plants at S07: survey another site")
}

# ---- Repeating until a condition: `while` ----------------------------------

vegetation <- read.csv("data/vegetation.csv")
set.seed(7)
plot_order <- sample(nrow(vegetation))
found <- 0
visited <- 0
while (found < 5 && visited < nrow(vegetation)) {
  visited <- visited + 1
  if (vegetation$stems[plot_order[visited]] > 0) found <- found + 1
}
visited

# ---- Functions -------------------------------------------------------------

pooled_proportion <- function(successes, totals) {
  p <- sum(successes) / sum(totals)
  return(p)
}
pooled_proportion(mortality$dead, mortality$exposed)

# The next lines stop with an error on purpose: read the message.
proportion_ci <- function(successes, totals, level = 0.95) {
  if (any(successes > totals)) stop("successes cannot exceed totals")
  if (level <= 0 || level >= 1) stop("level must be between 0 and 1")
  p <- sum(successes) / sum(totals)
  n <- sum(totals)
  z <- qnorm(1 - (1 - level) / 2)
  se <- sqrt(p * (1 - p) / n)
  c(proportion = p, lower = max(0, p - z * se), upper = min(1, p + z * se))
}
proportion_ci(c(3, 4), c(10, 10))
proportion_ci(c(3, 4), c(10, 10), level = 0.9)
proportion_ci(c(12, 4), c(10, 10))

exposed_per_beaker <- 10
deaths_to_prop <- function(dead) {
  dead / exposed_per_beaker            # uses an object from outside
}
deaths_to_prop(mortality$dead[1:3])
exposed_per_beaker <- 9                 # changed elsewhere in the script
deaths_to_prop(mortality$dead[1:3])     # same data, different answer

# ---- Simulating an experiment with a function ------------------------------

simulate_food_effect <- function(n, mean_low = 1.8, mean_high = 2.6, sd = 0.35) {
  stopifnot(n >= 2, sd > 0)
  low <- rnorm(n, mean = mean_low, sd = sd)
  high <- rnorm(n, mean = mean_high, sd = sd)
  mean(high) - mean(low)
}
set.seed(1)
simulate_food_effect(n = 8)
simulate_food_effect(n = 8)

set.seed(303)
sample_sizes <- c(4, 8, 16, 32)
sim <- vector("list", length(sample_sizes))
for (i in seq_along(sample_sizes)) {
  estimates <- replicate(1000, simulate_food_effect(n = sample_sizes[i]))
  sim[[i]] <- data.frame(n = sample_sizes[i], estimate = estimates)
}
sim <- bind_rows(sim)
sim |>
  group_by(n) |>
  summarise(mean_estimate = mean(estimate),
            sd_estimate = sd(estimate),
            lower_95 = quantile(estimate, 0.025),
            upper_95 = quantile(estimate, 0.975))

set.seed(303)
sds <- c(0.2, 0.35, 0.5)
grid <- list()
for (s in sds) {
  for (n in sample_sizes) {
    estimates <- replicate(1000, simulate_food_effect(n = n, sd = s))
    grid[[length(grid) + 1]] <- data.frame(
      sd = s, n = n,
      lower = quantile(estimates, 0.025),
      upper = quantile(estimates, 0.975),
      prop_below_half = mean(estimates < 0.4))
  }
}
grid <- bind_rows(grid)

ggplot(grid, aes(x = factor(n), ymin = lower, ymax = upper,
                 colour = factor(sd))) +
  geom_hline(yintercept = 0.8, linetype = "dashed", colour = "grey50") +
  geom_linerange(position = position_dodge(width = 0.5), linewidth = 1.2) +
  labs(x = "Snails per food level", y = "Estimated effect of food (mm)",
       colour = "SD between\nsnails (mm)")

# Values used in the text of the book
worst <- grid$prop_below_half[grid$sd == 0.5 & grid$n == 4]

# ---- Debugging -------------------------------------------------------------

site_means <- numeric(length(sites))
for (i in seq_along(sites)) {
  site_means <- mean(plants$height[plants$site == sites[i]])   # no [i]
}
site_means

# ---- Checks ----------------------------------------------------------------

theory_sd <- sqrt(2 * 0.35^2 / sample_sizes)
simulated_sd <- tapply(sim$estimate, sim$n, sd)
round(cbind(theory_sd, simulated_sd), 3)
