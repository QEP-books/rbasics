# Chapter 15. A complete study: the mesocosm experiment
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
library(dplyr)
library(tidyr)
library(ggplot2)
library(glmmTMB)
library(DHARMa)
source("R/_common.R")   # viridis colours, theme and print options

# ---- Reading, joining and checking -----------------------------------------

tanks <- read.csv("data/mesocosm_tanks.csv")
environment <- read.csv("data/mesocosm_environment.csv")
abundance <- read.csv("data/mesocosm_abundance.csv")

# Keys must be unique (Chapter 7)
stopifnot(nrow(count(tanks, tank) |> filter(n > 1)) == 0,
          nrow(count(environment, tank, day) |> filter(n > 1)) == 0,
          nrow(count(abundance, tank, day, taxon) |> filter(n > 1)) == 0)

daphnia <- abundance |>
  filter(taxon == "Daphnia") |>
  left_join(tanks, by = "tank", relationship = "many-to-one") |>
  left_join(environment, by = c("tank", "day"), relationship = "one-to-one") |>
  mutate(nutrients = factor(nutrients, levels = c("control", "added")),
         pesticide = factor(pesticide, levels = c("control", "applied")),
         fday = factor(day),
         tank = factor(tank))
nrow(daphnia)
daphnia |> count(nutrients, pesticide, name = "samples") |>
  left_join(daphnia |> distinct(tank, nutrients, pesticide) |>
              count(nutrients, pesticide, name = "tanks"),
            by = c("nutrients", "pesticide"))

# ---- Exploring the data ----------------------------------------------------

geo_mean <- daphnia |>
  group_by(nutrients, pesticide, day) |>
  summarise(count = exp(mean(log(count))), .groups = "drop")
ggplot(daphnia, aes(x = day, y = count, colour = pesticide)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_line(aes(group = tank), alpha = 0.35) +
  geom_line(data = geo_mean, linewidth = 1.1) +
  facet_wrap(~ nutrients, labeller = label_both) +
  scale_y_log10() +
  labs(x = "Day", y = "Daphnia per sample (log scale)", colour = "Pesticide")

# ---- The model -------------------------------------------------------------

m_full <- glmmTMB(count ~ nutrients * pesticide * fday + (1 | tank),
                  family = nbinom2, data = daphnia)
VarCorr(m_full)
sigma(m_full)        # dispersion parameter of the negative binomial

pesticide_ratio <- function(model, formula, data) {
  grid <- expand.grid(fday = levels(data$fday),
                      pesticide = levels(data$pesticide),
                      nutrients = levels(data$nutrients))
  grid <- grid |>
    mutate(across(c(fday, pesticide, nutrients),
                  ~ factor(.x, levels = levels(data[[cur_column()]]))))
  X <- model.matrix(formula, data = grid)
  applied <- grid$pesticide == "applied"
  L <- X[applied, ] - X[!applied, ]          # applied minus control
  b <- fixef(model)$cond
  V <- vcov(model)$cond
  est <- as.vector(L %*% b)
  se <- sqrt(diag(L %*% V %*% t(L)))
  data.frame(grid[applied, c("nutrients", "fday")],
             ratio = exp(est), lower = exp(est - 1.96 * se),
             upper = exp(est + 1.96 * se), row.names = NULL)
}
ratios_full <- pesticide_ratio(m_full, ~ nutrients * pesticide * fday, daphnia)
ratios_full

m_add <- glmmTMB(count ~ nutrients * fday + pesticide * fday + (1 | tank),
                 family = nbinom2, data = daphnia)
anova(m_add, m_full)

# Values used in the text of the book
p_three <- anova(m_add, m_full)[2, "Pr(>Chisq)"]

ratios_add <- pesticide_ratio(m_add, ~ nutrients * fday + pesticide * fday,
                              daphnia) |>
  filter(nutrients == "control")       # the same at both nutrient levels
ratios_add

# ---- Checking the model ----------------------------------------------------

res_add <- simulateResiduals(m_add, n = 1000, seed = 1)
plot(res_add)

daphnia$residual <- residuals(m_add, type = "pearson")
lagged <- daphnia |>
  arrange(tank, day) |>
  group_by(tank) |>
  mutate(previous = lag(residual)) |>
  ungroup()
cor(lagged$residual, lagged$previous, use = "complete.obs")

# Values used in the text of the book
ac1 <- cor(lagged$residual, lagged$previous, use = "complete.obs")

daphnia$times <- numFactor(daphnia$day)
m_ou <- glmmTMB(count ~ nutrients * fday + pesticide * fday +
                  ou(times + 0 | tank),
                family = nbinom2, data = daphnia)
AIC(m_add, m_ou)
ratios_ou <- pesticide_ratio(m_ou, ~ nutrients * fday + pesticide * fday,
                             daphnia) |>
  filter(nutrients == "control")

# ---- Comparing with the mechanism ------------------------------------------

truth <- data.frame(fday = factor(c(-7, 7, 14, 28, 42, 56)),
                    true_ratio = c(1, exp(-2 * exp(-c(7, 14, 28, 42, 56) / 18))))
comparison <- ratios_add |>
  select(fday, ratio, lower, upper) |>
  left_join(truth, by = "fday")
comparison

ggplot(comparison, aes(x = as.numeric(as.character(fday)))) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_pointrange(aes(y = ratio, ymin = lower, ymax = upper),
                  colour = "#440154") +
  geom_point(aes(y = true_ratio), shape = 1, size = 3, colour = "#21908C") +
  scale_y_log10() +
  labs(x = "Day", y = "Pesticide / control")

# Values used in the text of the book
covered <- with(comparison, sum(true_ratio >= lower & true_ratio <= upper))

# ---- Writing the report ----------------------------------------------------

# Not run: needs an account with an AI provider (see the book).
# sessionInfo()
