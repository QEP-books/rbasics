# Chapter 12. Generalized linear models
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
library(dplyr)
library(ggplot2)
library(MASS, exclude = "select")   # glm.nb() and dose.p()
source("R/_common.R")   # viridis colours, theme and print options

# ---- The data --------------------------------------------------------------

mortality <- read.csv("data/mortality.csv")
reproduction <- read.csv("data/reproduction.csv")
vegetation <- read.csv("data/vegetation.csv") |>
  mutate(grazing = factor(grazing, levels = c("fenced", "grazed")))

# ---- Why a linear model is not enough --------------------------------------

m_lm <- lm(dead / exposed ~ concentration, data = mortality)
predict(m_lm, newdata = data.frame(concentration = c(0, 10, 14)))

# Values used in the text of the book
pred_lm <- predict(m_lm, newdata = data.frame(concentration = c(0, 10, 14)))

# ---- Binomial GLM: the mortality test --------------------------------------

m_mort <- glm(cbind(dead, alive) ~ concentration, family = binomial,
              data = mortality)
summary(m_mort)

# Table of the book
cf <- summary(m_mort)$coefficients
book_table(data.frame(
  element = c("Estimate: (Intercept)", "Estimate: concentration",
              "Std. Error", "z value", "Pr(>|z|)", "Null deviance",
              "Residual deviance", "AIC"),
  meaning = c("Logit of the probability of death at concentration 0 (the controls)",
              "Change in the logit of the probability of death for each 1 mg/L: the slope of the straight line on the logit scale",
              "Standard error of each estimate: its uncertainty",
              "Estimate divided by its standard error",
              "p-value: probability of a z value at least this far from 0 if the true coefficient were 0",
              "Deviance of a model with only an intercept (the same probability in every beaker), with its degrees of freedom",
              "Deviance of the fitted model; the drop from the null deviance is what concentration explains",
              "Akaike information criterion, for comparing models fitted to the same data (lower is better)"),
  value = c(sprintf("%.2f (probability %.3f)", cf[1, 1], plogis(cf[1, 1])),
            sprintf("%.3f per mg/L", cf[2, 1]),
            sprintf("%.3f and %.3f", cf[1, 2], cf[2, 2]),
            sprintf("%.1f and %.1f", cf[1, 3], cf[2, 3]),
            "< 0.001 for both",
            sprintf("%.1f on %d df", m_mort$null.deviance, m_mort$df.null),
            sprintf("%.1f on %d df", m_mort$deviance, m_mort$df.residual),
            sprintf("%.1f", AIC(m_mort)))),
  labels = c(element = "Element", meaning = "What it means", value = "In this model"))

# Figure of the book
library(patchwork)
b0 <- coef(m_mort)[1]; b1 <- coef(m_mort)[2]; lc <- -b0 / b1
curve_df <- data.frame(concentration = seq(0, 10, by = 0.1))
curve_df$logit <- b0 + b1 * curve_df$concentration
emp <- transform(mortality, logit = qlogis((dead + 0.5) / (exposed + 1)))
pa <- ggplot(curve_df, aes(concentration, logit)) +
  geom_hline(yintercept = 0, colour = "grey75") +
  geom_point(data = emp, colour = "#21908C", alpha = 0.6,
             position = position_jitter(width = 0.12, height = 0, seed = 1)) +
  geom_line(colour = "#440154", linewidth = 0.9) +
  annotate("point", x = 0, y = b0, size = 3, colour = "#440154") +
  annotate("label", label.size = 0, fill = "white", alpha = 0.85, x = 0.3, y = b0 - 0.55, hjust = 0, size = 3.6,
           label = sprintf("Intercept = %.2f", b0)) +
  annotate("segment", x = 2, xend = 4, y = b0 + 2 * b1, yend = b0 + 2 * b1,
           linetype = "dashed") +
  annotate("segment", x = 4, xend = 4, y = b0 + 2 * b1, yend = b0 + 4 * b1,
           linetype = "dashed") +
  annotate("label", label.size = 0, fill = "white", alpha = 0.85, x = 4.2, y = b0 + 3 * b1, hjust = 0, size = 3.6,
           label = sprintf("Slope = %.2f per mg/L
(rise of %.2f in 2 mg/L)", b1, 2 * b1)) +
  annotate("point", x = lc, y = 0, size = 3, shape = 21, fill = "white") +
  labs(x = "Concentration (mg/L)", y = "Logit of p(death)", title = "(a) Logit scale")
pb <- ggplot(curve_df, aes(concentration, plogis(logit))) +
  geom_hline(yintercept = 0.5, colour = "grey75") +
  geom_point(data = mortality, aes(y = dead / exposed), colour = "#21908C", alpha = 0.6,
             position = position_jitter(width = 0.12, height = 0, seed = 1)) +
  geom_line(colour = "#440154", linewidth = 0.9) +
  annotate("point", x = 0, y = plogis(b0), size = 3, colour = "#440154") +
  annotate("label", label.size = 0, fill = "white", alpha = 0.85, x = 0.3, y = plogis(b0) + 0.2, hjust = 0, size = 3.6,
           label = sprintf("plogis(intercept) = %.2f", plogis(b0))) +
  annotate("segment", x = lc, xend = lc, y = 0, yend = 0.5, linetype = "dashed") +
  annotate("point", x = lc, y = 0.5, size = 3, shape = 21, fill = "white") +
  annotate("label", label.size = 0, fill = "white", alpha = 0.85, x = lc + 0.25, y = 0.42, hjust = 0, size = 3.6,
           label = sprintf("LC50 = %.1f mg/L", lc)) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Concentration (mg/L)", y = "Probability of death", title = "(b) Probability scale")
pa / pb

plogis(coef(m_mort)[1])
exp(coef(m_mort)[2])

lc50 <- dose.p(m_mort, p = 0.5)
lc50

# Values used in the text of the book
lc50_est <- as.numeric(lc50)
lc50_se <- as.numeric(attr(lc50, "SE"))

new_conc <- data.frame(concentration = seq(0, 10, by = 0.25))
pr <- predict(m_mort, newdata = new_conc, type = "link", se.fit = TRUE)
new_conc <- new_conc |>
  mutate(fit = plogis(pr$fit),
         lower = plogis(pr$fit - 1.96 * pr$se.fit),
         upper = plogis(pr$fit + 1.96 * pr$se.fit))

ggplot(mortality, aes(x = concentration, y = dead / exposed)) +
  geom_ribbon(data = new_conc, aes(y = fit, ymin = lower, ymax = upper),
              fill = "#440154", alpha = 0.15) +
  geom_line(data = new_conc, aes(y = fit), colour = "#440154") +
  geom_jitter(width = 0.15, height = 0, alpha = 0.6, colour = "#21908C") +
  geom_vline(xintercept = lc50_est, linetype = "dashed", colour = "grey50") +
  geom_hline(yintercept = 0.5, linetype = "dashed", colour = "grey50") +
  labs(x = "Concentration (mg/L)", y = "Proportion dead")

m_wrong <- glm(dead / exposed ~ concentration, family = binomial,
               data = mortality)

# ---- Proportions and counts need their denominators ------------------------

cbind(correct = summary(m_mort)$coefficients[, "Std. Error"],
      no_denominator = summary(m_wrong)$coefficients[, "Std. Error"])

sum(residuals(m_mort, type = "pearson")^2) / df.residual(m_mort)

# Values used in the text of the book
disp_mort <- sum(residuals(m_mort, type = "pearson")^2) / df.residual(m_mort)

# ---- Poisson GLM: the reproduction test ------------------------------------

females <- reproduction |>
  group_by(female, lot, concentration, initial_length) |>
  summarise(broods = n(), offspring = sum(offspring), .groups = "drop") |>
  mutate(length25 = initial_length - 2.5)
head(females, 4)

m_repro <- glm(offspring ~ concentration + length25 + offset(log(broods)),
               family = poisson, data = females)
summary(m_repro)$coefficients
exp(coef(m_repro))

sum(residuals(m_repro, type = "pearson")^2) / df.residual(m_repro)

# Values used in the text of the book
disp_repro <- sum(residuals(m_repro, type = "pearson")^2) / df.residual(m_repro)

# ---- Negative binomial GLM: the vegetation study ---------------------------

vegetation <- vegetation |> mutate(n100 = (nitrogen - 1200) / 100)
m_pois <- glm(stems ~ n100 + grazing + offset(log(area)), family = poisson,
              data = vegetation)
m_nb <- glm.nb(stems ~ n100 + grazing + offset(log(area)), data = vegetation)
sum(residuals(m_pois, type = "pearson")^2) / df.residual(m_pois)
summary(m_nb)

cbind(poisson_est = coef(m_pois), nb_est = coef(m_nb),
      poisson_se = sqrt(diag(vcov(m_pois))), nb_se = sqrt(diag(vcov(m_nb))))
AIC(m_pois, m_nb)

exp(coef(m_nb))

mu <- fitted(m_nb)
c(observed = sum(vegetation$stems == 0),
  expected_nb = sum(dnbinom(0, mu = mu, size = m_nb$theta)),
  expected_poisson = sum(dpois(0, fitted(m_pois))))

# ---- Correlated predictors -------------------------------------------------

vegetation <- vegetation |> mutate(p10 = (phosphorus - 25) / 10)
m_np <- glm.nb(stems ~ n100 + p10 + grazing + offset(log(area)),
               data = vegetation)
round(summary(m_np)$coefficients, 3)
round(summary(m_nb)$coefficients, 3)

r <- cor(vegetation$nitrogen, vegetation$phosphorus)
1 / (1 - r^2)

# ---- Comparing models ------------------------------------------------------

m_nb0 <- glm.nb(stems ~ n100 + offset(log(area)), data = vegetation)
anova(m_nb0, m_nb, test = "Chisq")
