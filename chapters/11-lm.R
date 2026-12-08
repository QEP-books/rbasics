# Chapter 11. Linear models
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
library(dplyr)
library(ggplot2)
library(patchwork)
source("R/_common.R")   # viridis colours, theme and print options

# ---- The data --------------------------------------------------------------

growth <- read.csv("data/growth.csv") |>
  mutate(food = factor(food, levels = c("low", "high")),
         ftemp = factor(temperature))
plants <- read.csv("data/plants.csv") |>
  mutate(habitat = factor(habitat,
                          levels = c("grassland", "shrubland", "woodland_edge")))
str(growth)

# ---- A continuous predictor ------------------------------------------------

m_light <- lm(log(height) ~ light, data = plants)
coef(m_light)

plants <- plants |> mutate(light50 = light - 50)
m_light <- lm(log(height) ~ light50, data = plants)
coef(m_light)
exp(coef(m_light)[1])

exp(10 * coef(m_light)["light50"])

summary(m_light)

# Table of the book
cf <- summary(m_light)$coefficients
sm <- summary(m_light)
book_table(data.frame(
  element = c("Residuals", "Estimate", "Std. Error", "t value", "Pr(>|t|)",
              "Residual standard error", "Multiple R-squared",
              "F-statistic"),
  meaning = c("Distribution of the residuals (observed minus fitted): should be roughly symmetric around 0",
              "Estimated coefficient: the intercept (log height at 50 % light) and the slope (change in log height per 1 % of light)",
              "Standard error of the estimate: how much it would vary between samples",
              "Estimate divided by its standard error: how many SEs it lies from 0",
              "p-value: probability of a t value at least this far from 0 if the true coefficient were 0",
              "Estimate of sigma, the SD of the deviations around the line, with its degrees of freedom (n minus the number of coefficients)",
              "Proportion of the variance of the response explained by the model (adjusted: penalised for the number of predictors)",
              "Test of the whole model against a model with only an intercept"),
  value = c("Median close to 0",
            sprintf("%.3f and %.4f", cf[1, 1], cf[2, 1]),
            sprintf("%.3f and %.4f", cf[1, 2], cf[2, 2]),
            sprintf("%.1f and %.1f", cf[1, 3], cf[2, 3]),
            "< 0.001 for both",
            sprintf("%.3f on %d df", sm$sigma, sm$df[2]),
            sprintf("%.3f", sm$r.squared),
            sprintf("%.1f on 1 and %d df", sm$fstatistic[1], sm$df[2]))),
  labels = c(element = "Element", meaning = "What it means", value = "In this model"))

confint(m_light)

# ---- Effect sizes rather than p-values -------------------------------------

set.seed(11)
one_experiment <- function(n = 4, effect = 0.4, sd = 0.35) {
  low <- rnorm(n, mean = 1.2, sd = sd)
  high <- rnorm(n, mean = 1.2 + effect, sd = sd)
  test <- t.test(high, low)
  c(estimate = mean(high) - mean(low), p = test$p.value,
    lower = test$conf.int[1], upper = test$conf.int[2])
}
sims <- as.data.frame(t(replicate(5000, one_experiment())))
c(power = mean(sims$p < 0.05),
  mean_estimate_all = mean(sims$estimate),
  mean_estimate_significant = mean(sims$estimate[sims$p < 0.05]),
  ci_contains_truth = mean(sims$lower <= 0.4 & sims$upper >= 0.4))

# Values used in the text of the book
pw <- mean(sims$p < 0.05)
exag <- mean(sims$estimate[sims$p < 0.05]) / 0.4

# ---- Factors: differences between groups -----------------------------------

m_food <- lm(growth ~ food, data = filter(growth, temperature == 20))
coef(m_food)
growth |>
  filter(temperature == 20) |>
  group_by(food) |>
  summarise(mean = mean(growth))

head(model.matrix(m_food), 4)

# ---- Two treatments and their interaction ----------------------------------

m_add <- lm(growth ~ ftemp + food, data = growth)
m_int <- lm(growth ~ ftemp * food, data = growth)
coef(m_int)

# ---- Main effects in a model with an interaction ---------------------------

anova(m_add, m_int)

# Values used in the text of the book
p_int <- anova(m_add, m_int)$`Pr(>F)`[2]

# ---- Predictions -----------------------------------------------------------

grid <- expand.grid(ftemp = factor(c(15, 20, 25)),
                    food = factor(c("low", "high"), levels = c("low", "high")))
pred <- cbind(grid, predict(m_int, newdata = grid, interval = "confidence"))
pred

pred |>
  select(ftemp, food, fit) |>
  tidyr::pivot_wider(names_from = food, values_from = fit) |>
  mutate(effect_of_food = high - low)

ggplot(growth, aes(x = ftemp, y = growth, colour = food)) +
  geom_point(position = position_jitterdodge(jitter.width = 0.15,
                                             dodge.width = 0.5),
             alpha = 0.4, size = 1.2) +
  geom_pointrange(data = pred, aes(y = fit, ymin = lwr, ymax = upr),
                  position = position_dodge(width = 0.5)) +
  labs(x = "Temperature (°C)", y = "Growth in 21 days (mm)", colour = "Food")

m_plants <- lm(log(height) ~ light50 + habitat, data = plants)
coef(m_plants)
new_plants <- expand.grid(light = seq(15, 90, by = 5),
                          habitat = levels(plants$habitat)) |>
  mutate(light50 = light - 50)
pl <- predict(m_plants, newdata = new_plants, interval = "confidence")
new_plants <- cbind(new_plants, exp(pl))

ggplot(plants, aes(x = light, y = height, colour = habitat)) +
  geom_point(alpha = 0.5) +
  geom_ribbon(data = new_plants, aes(y = fit, ymin = lwr, ymax = upr,
                                     fill = habitat),
              alpha = 0.2, colour = NA) +
  geom_line(data = new_plants, aes(y = fit)) +
  scale_y_log10() +
  labs(x = "Light (canopy openness, %)", y = "Height (cm, log scale)",
       colour = "Habitat", fill = "Habitat")

# ---- Checking the model ----------------------------------------------------

res <- data.frame(fitted = fitted(m_int), residual = residuals(m_int),
                  block = growth$block)
p1 <- ggplot(res, aes(x = fitted, y = residual)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_point(colour = "#440154", alpha = 0.7) +
  labs(x = "Fitted growth (mm)", y = "Residual (mm)", title = "(a)")
p2 <- ggplot(res, aes(sample = residual)) +
  stat_qq(colour = "#440154", alpha = 0.7) +
  stat_qq_line() +
  labs(x = "Normal quantiles", y = "Residual quantiles", title = "(b)")
p1 + p2     # patchwork places the two figures side by side

res |>
  group_by(block) |>
  summarise(n = n(), mean_residual = mean(residual))
