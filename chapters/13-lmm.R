# Chapter 13. Linear mixed models
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
library(dplyr)
library(ggplot2)
library(lme4)
source("R/_common.R")   # viridis colours, theme and print options

# ---- Two levels of variation -----------------------------------------------

set.seed(16)
n_sites <- 8
n_plants <- 10
sd_site <- 0.20       # SD between site means (log scale)
sd_plant <- 0.25      # SD between plants within a site
site_effect <- rnorm(n_sites, mean = 0, sd = sd_site)

sim <- data.frame(site = factor(rep(sprintf("S%d", 1:n_sites), each = n_plants)))
sim$log_height <- log(25) + site_effect[as.integer(sim$site)] +
  rnorm(nrow(sim), mean = 0, sd = sd_plant)

m_sim <- lmer(log_height ~ 1 + (1 | site), data = sim)
summary(m_sim)

vc <- as.data.frame(VarCorr(m_sim))
vc
vc$vcov[1] / sum(vc$vcov)

site_estimates <- sim |>
  group_by(site) |>
  summarise(no_pooling = mean(log_height)) |>
  mutate(partial_pooling = fixef(m_sim)[1] + ranef(m_sim)$site[, 1],
         complete_pooling = mean(sim$log_height),
         true = log(25) + site_effect)
site_estimates

shrink_long <- rbind(
  data.frame(site = site_estimates$site, estimate = site_estimates$no_pooling,
             method = "Site alone"),
  data.frame(site = site_estimates$site, estimate = site_estimates$partial_pooling,
             method = "Mixed model"))
ggplot(shrink_long, aes(x = estimate, y = site)) +
  geom_vline(xintercept = fixef(m_sim)[1], colour = "grey60") +
  geom_line(aes(group = site), colour = "grey70") +
  geom_point(aes(shape = method), size = 2.5, colour = "#440154") +
  scale_shape_manual(values = c("Site alone" = 1, "Mixed model" = 16)) +
  labs(x = "Mean log height", y = NULL, shape = NULL)

with(site_estimates, c(no_pooling = mean((no_pooling - true)^2),
                       partial_pooling = mean((partial_pooling - true)^2)))

# ---- The plant study -------------------------------------------------------

plants <- read.csv("data/plants.csv") |>
  mutate(habitat = factor(habitat,
                          levels = c("grassland", "shrubland", "woodland_edge")),
         light50 = light - 50)
m_plants_lm <- lm(log(height) ~ light50 + habitat, data = plants)
m_plants <- lmer(log(height) ~ light50 + habitat + (1 | site), data = plants)
summary(m_plants)

cbind(lm_est = coef(m_plants_lm), lmm_est = fixef(m_plants),
      lm_se = sqrt(diag(vcov(m_plants_lm))),
      lmm_se = sqrt(diag(as.matrix(vcov(m_plants)))))

confint(m_plants, method = "profile")

m_full <- lmer(log(height) ~ light50 + habitat + (1 | site), data = plants,
               REML = FALSE)
m_nohab <- lmer(log(height) ~ light50 + (1 | site), data = plants, REML = FALSE)
anova(m_nohab, m_full)

# ---- The growth experiment: blocks -----------------------------------------

growth <- read.csv("data/growth.csv") |>
  mutate(food = factor(food, levels = c("low", "high")),
         ftemp = factor(temperature))
m_growth_lm <- lm(growth ~ ftemp * food, data = growth)
m_growth <- lmer(growth ~ ftemp * food + (1 | block), data = growth)
VarCorr(m_growth)
cbind(lm_se = sqrt(diag(vcov(m_growth_lm))),
      lmm_se = sqrt(diag(as.matrix(vcov(m_growth)))))

# Values used in the text of the book
sd_block <- attr(VarCorr(m_growth)$block, "stddev")
sd_resid <- sigma(m_growth)

# ---- Nested grouping -------------------------------------------------------

plants |> distinct(habitat, site) |> count(site) |> filter(n > 1)

# ---- Random slopes ---------------------------------------------------------

m_slope <- lmer(log(height) ~ light50 + habitat + (1 + light50 | site),
                data = plants)
VarCorr(m_slope)
isSingular(m_slope)

# ---- Predictions with uncertainty ------------------------------------------

new_plants <- expand.grid(light = seq(15, 90, by = 5),
                          habitat = levels(plants$habitat)) |>
  mutate(light50 = light - 50,
         habitat = factor(habitat, levels = levels(plants$habitat)))
X <- model.matrix(~ light50 + habitat, data = new_plants)
new_plants$fit <- as.vector(X %*% fixef(m_plants))
new_plants$se <- sqrt(diag(X %*% as.matrix(vcov(m_plants)) %*% t(X)))
new_plants <- new_plants |>
  mutate(height = exp(fit), lower = exp(fit - 1.96 * se),
         upper = exp(fit + 1.96 * se))
all.equal(new_plants$fit,
          unname(predict(m_plants, newdata = new_plants, re.form = NA)))

ggplot(plants, aes(x = light, y = height)) +
  geom_point(aes(colour = site), alpha = 0.6, size = 1.2) +
  geom_ribbon(data = new_plants, aes(y = height, ymin = lower, ymax = upper),
              alpha = 0.2) +
  geom_line(data = new_plants, aes(y = height)) +
  facet_wrap(~ habitat) +
  scale_y_log10() +
  labs(x = "Light (%)", y = "Height (cm, log scale)", colour = "Site") +
  theme(legend.position = "bottom")

# ---- Checking the model ----------------------------------------------------

library(patchwork)
res <- data.frame(fitted = fitted(m_plants), residual = residuals(m_plants))
re <- data.frame(effect = ranef(m_plants)$site[, 1])
p1 <- ggplot(res, aes(fitted, residual)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_point(colour = "#440154", alpha = 0.6) +
  labs(x = "Fitted log height", y = "Residual", title = "(a)")
p2 <- ggplot(re, aes(sample = effect)) +
  stat_qq(colour = "#440154") + stat_qq_line() +
  labs(x = "Normal quantiles", y = "Site effect", title = "(b)")
p1 + p2
