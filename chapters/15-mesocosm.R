# Chapter 15. A complete study: a real mesocosm experiment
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
plankton <- read.csv("data/mesocosm_plankton.csv")
abundance <- read.csv("data/mesocosm_abundance.csv")

# Keys must be unique (Chapter 7)
stopifnot(nrow(count(tanks, tank) |> filter(n > 1)) == 0,
          nrow(count(plankton, tank, day) |> filter(n > 1)) == 0,
          nrow(count(abundance, tank, day, taxon) |> filter(n > 1)) == 0)

# Every sample (a mesocosm on a date) with its chironomid count; samples
# without a record had no chironomids (zeros are not stored, Chapter 7)
chiro <- plankton |>
  select(tank, day) |>
  left_join(filter(abundance, taxon == "Chironomidae"),
            by = c("tank", "day"), relationship = "one-to-one") |>
  mutate(count = replace_na(count, 0L)) |>
  left_join(tanks, by = "tank", relationship = "many-to-one") |>
  mutate(habitat = factor(habitat, levels = c("lake", "spring")),
         fday = factor(day),
         tank = factor(tank),
         log_conc = log10(concentration + 1))
nrow(chiro)
chiro |> count(habitat, concentration, name = "samples")

# ---- Exploring the data ----------------------------------------------------

means <- chiro |>
  group_by(habitat, concentration, day) |>
  summarise(count = mean(count), .groups = "drop")
ggplot(chiro, aes(x = day, y = count + 1, colour = factor(concentration))) +
  geom_vline(xintercept = c(0, 14), linetype = "dashed", colour = "grey50") +
  geom_line(aes(group = tank), alpha = 0.35) +
  geom_line(data = means, linewidth = 1.1) +
  facet_wrap(~ habitat) +
  scale_y_log10() +
  labs(x = "Day", y = "Chironomids + 1 (log scale)",
       colour = "Azoxystrobin (µg/L)") +
  theme(legend.position = "bottom")

# ---- The model -------------------------------------------------------------

m_full <- glmmTMB(count ~ habitat * fday * log_conc + (1 | tank),
                  family = nbinom2, data = chiro)
VarCorr(m_full)
sigma(m_full)        # dispersion parameter of the negative binomial

conc_ratio <- function(model, formula, data, conc = 200) {
  grid <- expand.grid(fday = levels(data$fday),
                      habitat = levels(data$habitat),
                      log_conc = c(0, log10(conc + 1)))
  grid <- grid |>
    mutate(across(c(fday, habitat),
                  ~ factor(.x, levels = levels(data[[cur_column()]]))))
  X <- model.matrix(formula, data = grid)
  treated <- grid$log_conc > 0
  L <- X[treated, ] - X[!treated, ]          # treated minus control
  b <- fixef(model)$cond
  V <- vcov(model)$cond
  est <- as.vector(L %*% b)
  se <- sqrt(diag(L %*% V %*% t(L)))
  data.frame(grid[treated, c("habitat", "fday")],
             ratio = exp(est), lower = exp(est - 1.96 * se),
             upper = exp(est + 1.96 * se), row.names = NULL)
}
ratios_200 <- conc_ratio(m_full, ~ habitat * fday * log_conc, chiro)
ratios_200

m_same <- glmmTMB(count ~ habitat * fday + fday:log_conc + (1 | tank),
                  family = nbinom2, data = chiro)
anova(m_same, m_full)

# Values used in the text of the book
p_habitat <- anova(m_same, m_full)[2, "Pr(>Chisq)"]
p_text <- if (p_habitat < 0.001) "< 0.001" else paste("=", round(p_habitat, 3))

m_factor <- glmmTMB(count ~ habitat * fday * factor(concentration) + (1 | tank),
                    family = nbinom2, data = chiro)
AIC(m_full, m_factor)

# ---- Checking the model ----------------------------------------------------

res_full <- simulateResiduals(m_full, n = 1000, seed = 1)
par(mfrow = c(2, 1))     # the two panels one above the other
plotQQunif(res_full)
plotResiduals(res_full)

chiro$residual <- residuals(m_full, type = "pearson")
lagged <- chiro |>
  arrange(tank, day) |>
  group_by(tank) |>
  mutate(previous = lag(residual)) |>
  ungroup()
cor(lagged$residual, lagged$previous, use = "complete.obs")

# Values used in the text of the book
ac1 <- cor(lagged$residual, lagged$previous, use = "complete.obs")

# ---- Comparing with the published study ------------------------------------

ggplot(ratios_200, aes(x = as.numeric(as.character(fday)), y = ratio,
                       ymin = lower, ymax = upper, colour = habitat)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_vline(xintercept = c(0, 14), linetype = "dashed", colour = "grey80") +
  geom_pointrange(position = position_dodge(width = 4)) +
  scale_y_log10() +
  labs(x = "Day", y = "200 µg/L / control", colour = "Habitat")

# ---- Writing the report ----------------------------------------------------

# Not run: needs an account with an AI provider (see the book).
# sessionInfo()
