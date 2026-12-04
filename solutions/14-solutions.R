# Solutions to the exercises of Chapter 14: Generalized linear mixed models
library(dplyr)
library(glmmTMB)
library(DHARMa)
mortality <- read.csv("data/mortality.csv")
reproduction <- read.csv("data/reproduction.csv") |>
  mutate(length25 = initial_length - 2.5, fbrood = factor(brood))
vegetation <- read.csv("data/vegetation.csv") |>
  mutate(grazing = factor(grazing, levels = c("fenced", "grazed")),
         n100 = (nitrogen - 1200) / 100)

# 1. Read ------------------------------------------------------------------------
m_veg <- glmmTMB(stems ~ n100 + grazing + offset(log(area)) + (1 | site),
                 family = nbinom2, data = vegetation)
summary(m_veg)
exp(fixef(m_veg)$cond)   # density ratios
sigma(m_veg)             # theta of the negative binomial

# 2. Modify ----------------------------------------------------------------------
m_p <- glmmTMB(offspring ~ concentration + length25 + fbrood + (1 | female),
               family = poisson, data = reproduction)
m_nb <- glmmTMB(offspring ~ concentration + length25 + fbrood + (1 | female),
                family = nbinom2, data = reproduction)
AIC(m_p, m_nb)
rbind(poisson = fixef(m_p)$cond, nbinom2 = fixef(m_nb)$cond)
testDispersion(simulateResiduals(m_nb, n = 1000, seed = 1), plot = FALSE)
# The data were simulated as Poisson given the female. The negative binomial
# pushes theta towards infinity (no extra variation to describe) and glmmTMB
# warns about convergence: the Poisson GLMM is adequate and simpler.

# 3. Find the error --------------------------------------------------------------
# (1) A bare proportion as a binomial response, without the number exposed: use
#     cbind(dead, alive). (2) re.form = NA gives the prediction for a typical
#     batch (random effect at zero), not for an average organism; with a logit
#     link, averaging over batches gives a different, flatter curve.

# 4. On your own -----------------------------------------------------------------
plants <- read.csv("data/plants.csv") |>
  mutate(log_h = log(height / 25), light50 = light - 50)
m_fl <- glmmTMB(flowering ~ log_h + light50 + (1 | site), family = binomial,
                data = plants)
summary(m_fl)
plot(simulateResiduals(m_fl, n = 1000, seed = 1))
new <- data.frame(light = 10:95, site = NA) |>
  mutate(light50 = light - 50, log_h = log(median(plants$height) / 25))
new$p <- predict(m_fl, newdata = new, type = "response", re.form = NA)
plot(p ~ light, data = new, type = "l", ylim = c(0, 1))
