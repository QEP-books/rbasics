# Solutions to the exercises of Chapter 13: Linear mixed models
library(dplyr)
library(lme4)
growth <- read.csv("data/growth.csv") |>
  mutate(food = factor(food, levels = c("low", "high")),
         ftemp = factor(temperature))
m_growth <- lmer(growth ~ ftemp * food + (1 | block), data = growth)

# 1. Read ------------------------------------------------------------------------
summary(m_growth)
# 48 snails in 4 blocks; SD between blocks and residual SD (mm); foodhigh is the
# effect of high food at 15 °C, in mm of growth in 21 days.

# 2. Modify ----------------------------------------------------------------------
fit_design <- function(n_sites, n_plants, sd_site = 0.20, sd_plant = 0.25) {
  site_effect <- rnorm(n_sites, 0, sd_site)
  sim <- data.frame(site = factor(rep(seq_len(n_sites), each = n_plants)))
  sim$y <- log(25) + site_effect[as.integer(sim$site)] +
    rnorm(nrow(sim), 0, sd_plant)
  m <- lmer(y ~ 1 + (1 | site), data = sim)
  confint(m, method = "profile", parm = ".sig01")
}
set.seed(16)
fit_design(30, 3)
fit_design(3, 30)
# Thirty sites of three plants estimate the SD between sites much better than
# three sites of thirty plants: information about groups comes from groups.

# 3. Find the error --------------------------------------------------------------
# (1) The random effect is day, not tank: the experimental unit, the mesocosm,
#     is ignored, and samples of the same mesocosm are treated as independent.
#     (2) day is also a fixed effect, so the same variable is used twice. The
#     grouping variable should be tank: (1 | tank). log(count + 1) also ignores
#     the count nature of the data, and habitat is missing from the model
#     (Chapter 15 uses a negative binomial GLMM).

# 4. On your own -----------------------------------------------------------------
growth <- growth |> mutate(length4 = initial_length - 4)
m_len <- lmer(growth ~ ftemp * food + length4 + (1 | block), data = growth)
summary(m_len)
cbind(without = fixef(m_growth), with = fixef(m_len)[names(fixef(m_growth))])
# Initial length had no effect in the mechanism of data-raw/growth.R. Its
# estimate here (about -0.3 mm per mm, t close to -2) is a chance association
# in 48 snails: a reminder that a predictor added after looking at the data can
# look important by chance. The treatment effects barely change.
