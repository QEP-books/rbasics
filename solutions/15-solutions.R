# Solutions to the exercises of Chapter 15: the mesocosm experiment
library(dplyr)
library(glmmTMB)
library(lme4)
tanks <- read.csv("data/mesocosm_tanks.csv")
abundance <- read.csv("data/mesocosm_abundance.csv")
environment <- read.csv("data/mesocosm_environment.csv")
prep <- function(d) {
  d |>
    left_join(tanks, by = "tank") |>
    mutate(nutrients = factor(nutrients, levels = c("control", "added")),
           pesticide = factor(pesticide, levels = c("control", "applied")),
           fday = factor(day), tank = factor(tank))
}

# 1. Read ------------------------------------------------------------------------
# Each row of L is the difference between the model-matrix rows of applied and
# control tanks for one date and nutrient level: L %*% b is the log ratio. On day
# -7 the ratio is not exactly 1 because the groups of tanks differed by chance
# before the application; the model estimates the observed difference.

# 2. Modify ----------------------------------------------------------------------
rotifers <- prep(filter(abundance, taxon == "Rotifera"))
m_rot <- glmmTMB(count ~ nutrients * fday + pesticide * fday + (1 | tank),
                 family = nbinom2, data = rotifers)
summary(m_rot)
# Mechanism: rotifers x exp(0.7) = 2 in pesticide tanks up to day 28, then no
# effect.

# 3. Find the error --------------------------------------------------------------
# (1) fday is both a fixed effect and the grouping variable: the tank, the
#     experimental unit, is missing; it should be (1 | tank). (2) Nutrients, part
#     of the design, are omitted. The sentence: the 95 samples are repeated
#     measures of 16 tanks; the evidence rests on 4 tanks per treatment.

# 4. On your own -----------------------------------------------------------------
chl <- prep(filter(environment, !is.na(chlorophyll)))
m_chl <- lmer(log(chlorophyll) ~ nutrients * fday + pesticide * fday + (1 | tank),
              data = chl)
summary(m_chl)
grid <- expand.grid(fday = levels(chl$fday), pesticide = "control",
                    nutrients = c("control", "added"))
grid[] <- lapply(names(grid), function(v) factor(grid[[v]], levels = levels(chl[[v]])))
X <- model.matrix(~ nutrients * fday + pesticide * fday, grid)
L <- X[grid$nutrients == "added", ] - X[grid$nutrients == "control", ]
est <- L %*% fixef(m_chl)
se <- sqrt(diag(L %*% as.matrix(vcov(m_chl)) %*% t(L)))
data.frame(day = levels(chl$fday), ratio = exp(est), lower = exp(est - 1.96 * se),
           upper = exp(est + 1.96 * se))
# Pesticide effect on chlorophyll: look at the fday:pesticideapplied terms;
# chlorophyll rises in pesticide tanks while Daphnia are scarce.
