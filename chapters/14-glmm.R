# Chapter 14. Generalized linear mixed models
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
library(dplyr)
library(ggplot2)
library(glmmTMB)
library(DHARMa)
source("R/_common.R")   # viridis colours, theme and print options

# ---- The data --------------------------------------------------------------

mortality <- read.csv("data/mortality.csv")
reproduction <- read.csv("data/reproduction.csv") |>
  mutate(length25 = initial_length - 2.5, fbrood = factor(brood))
vegetation <- read.csv("data/vegetation.csv") |>
  mutate(grazing = factor(grazing, levels = c("fenced", "grazed")),
         n100 = (nitrogen - 1200) / 100)

# ---- A GLM with random effects ---------------------------------------------

m_glm <- glm(cbind(dead, alive) ~ concentration, family = binomial,
             data = mortality)
m_batch <- glmmTMB(cbind(dead, alive) ~ concentration + (1 | batch),
                   family = binomial, data = mortality)
summary(m_batch)

cbind(glm_est = coef(m_glm), glmm_est = fixef(m_batch)$cond,
      glm_se = sqrt(diag(vcov(m_glm))),
      glmm_se = sqrt(diag(vcov(m_batch)$cond)))

# Values used in the text of the book
sd_batch <- attr(VarCorr(m_batch)$cond$batch, "stddev")
b <- fixef(m_batch)$cond
lc50_typical <- -b[1] / b[2]

m_beaker <- glmmTMB(cbind(dead, alive) ~ concentration + (1 | batch) +
                      (1 | beaker),
                    family = binomial, data = mortality)
VarCorr(m_beaker)
AIC(m_glm, m_batch, m_beaker)

# ---- Checking GLMMs with simulated residuals -------------------------------

m_repro <- glmmTMB(offspring ~ concentration + length25 + fbrood + (1 | female),
                   family = poisson, data = reproduction)
set.seed(1)
sims <- as.matrix(simulate(m_repro, nsim = 1000))
dim(sims)
y <- reproduction$offspring
scaled_residual <- sapply(seq_along(y), function(i) {
  below <- mean(sims[i, ] < y[i])
  equal <- mean(sims[i, ] == y[i])
  below + runif(1) * equal
})
summary(scaled_residual)

sim_mean <- rowMeans(sims)
observed_var <- var(y - sim_mean)
simulated_var <- apply(sims, 2, function(s) var(s - sim_mean))
observed_var / mean(simulated_var)
mean(simulated_var >= observed_var)

# Values used in the text of the book
disp_ratio <- observed_var / mean(simulated_var)

res_repro <- simulateResiduals(m_repro, n = 1000, seed = 1)
# plot(res_repro) draws the same two panels side by side
par(mfrow = c(2, 1))     # the two panels one above the other
plotQQunif(res_repro)
plotResiduals(res_repro)

testDispersion(res_repro, plot = FALSE)
testZeroInflation(res_repro, plot = FALSE)

summary(m_repro)$coefficients$cond
exp(fixef(m_repro)$cond)

# Values used in the text of the book
rr <- exp(fixef(m_repro)$cond)

# ---- Counts with groups: the vegetation study ------------------------------

m_veg_glm <- glmmTMB(stems ~ n100 + grazing + offset(log(area)),
                     family = nbinom2, data = vegetation)
m_veg <- glmmTMB(stems ~ n100 + grazing + offset(log(area)) + (1 | site),
                 family = nbinom2, data = vegetation)
summary(m_veg)

res_veg <- simulateResiduals(m_veg, n = 1000, seed = 1)
par(mfrow = c(2, 1))     # the two panels one above the other
plotQQunif(res_veg)
plotResiduals(res_veg)

cbind(glm_est = fixef(m_veg_glm)$cond, glmm_est = fixef(m_veg)$cond,
      glm_se = sqrt(diag(vcov(m_veg_glm)$cond)),
      glmm_se = sqrt(diag(vcov(m_veg)$cond)))

# ---- When models do not fit: convergence and singular fits -----------------

m_lot <- glmmTMB(offspring ~ concentration + length25 + fbrood + (1 | female) +
                   (1 | lot), family = poisson, data = reproduction)
VarCorr(m_lot)

# ---- Predictions: typical group or average over groups ---------------------

new_conc <- data.frame(concentration = seq(0, 10, by = 0.25), batch = NA)
pr <- predict(m_batch, newdata = new_conc, type = "link", se.fit = TRUE,
              re.form = NA)
new_conc <- new_conc |>
  mutate(typical = plogis(pr$fit),
         lower = plogis(pr$fit - 1.96 * pr$se.fit),
         upper = plogis(pr$fit + 1.96 * pr$se.fit))

set.seed(1)
u <- rnorm(10000, mean = 0, sd = sd_batch)
new_conc$marginal <- sapply(pr$fit, function(eta) mean(plogis(eta + u)))
new_conc |> filter(concentration %in% c(0, 4, 6, 8, 10)) |>
  select(concentration, typical, marginal)

ggplot(new_conc, aes(x = concentration)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#440154", alpha = 0.15) +
  geom_line(aes(y = typical), colour = "#440154") +
  geom_line(aes(y = marginal), colour = "#440154", linetype = "dashed") +
  geom_point(data = mortality, aes(y = dead / exposed, colour = batch),
             position = position_jitter(width = 0.15, height = 0)) +
  labs(x = "Concentration (mg/L)", y = "Probability of death", colour = "Batch")
