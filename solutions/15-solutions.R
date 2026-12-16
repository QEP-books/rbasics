# Solutions to the exercises of Chapter 15: a real mesocosm experiment
library(dplyr)
library(tidyr)
library(glmmTMB)
library(lme4)
tanks <- read.csv("data/mesocosm_tanks.csv")
plankton <- read.csv("data/mesocosm_plankton.csv")
abundance <- read.csv("data/mesocosm_abundance.csv")

# One taxon, with the zeros restored and the predictors of the chapter
prep <- function(which_taxon) {
  plankton |>
    select(tank, day) |>
    left_join(filter(abundance, taxon == which_taxon), by = c("tank", "day")) |>
    mutate(count = replace_na(count, 0L)) |>
    left_join(tanks, by = "tank") |>
    mutate(habitat = factor(habitat, levels = c("lake", "spring")),
           fday = factor(day), tank = factor(tank),
           log_conc = log10(concentration + 1))
}

# The function of the chapter
conc_ratio <- function(model, formula, data, conc = 200) {
  grid <- expand.grid(fday = levels(data$fday),
                      habitat = levels(data$habitat),
                      log_conc = c(0, log10(conc + 1)))
  grid <- grid |>
    mutate(across(c(fday, habitat),
                  ~ factor(.x, levels = levels(data[[cur_column()]]))))
  X <- model.matrix(formula, data = grid)
  treated <- grid$log_conc > 0
  L <- X[treated, ] - X[!treated, ]
  b <- fixef(model)$cond
  V <- vcov(model)$cond
  est <- as.vector(L %*% b)
  se <- sqrt(diag(L %*% V %*% t(L)))
  data.frame(grid[treated, c("habitat", "fday")],
             ratio = exp(est), lower = exp(est - 1.96 * se),
             upper = exp(est + 1.96 * se), row.names = NULL)
}

# 1. Read ------------------------------------------------------------------------
# Each row of L is the difference between the row of the model matrix for a
# treated mesocosm (200 ug/L) and the row for a control, for one habitat and
# date: L %*% b is the log ratio. On day -7 the ratio is not exactly 1 because
# the mesocosms of each group differed by chance before any application.
# With conc = 2, the function estimates the ratio at 2 ug/L. It uses all the
# mesocosms, through the slope of log_conc: the estimate at 2 ug/L comes
# largely from the assumed log-linear shape, fitted mostly to the differences
# between 0, 20 and 200 ug/L, not only from the three 2 ug/L mesocosms.

# 2. Modify ----------------------------------------------------------------------
micronecta <- prep("Micronecta scholtzi")
m_mic <- glmmTMB(count ~ habitat * fday * log_conc + (1 | tank),
                 family = nbinom2, data = micronecta)
VarCorr(m_mic)
# The SD of the random intercept is practically 0 (a singular fit, Chapter 13):
# once habitat, date and concentration are known, the mesocosms do not differ
# persistently in Micronecta beyond what the negative binomial already allows.
# The mesocosm stays in the model because it is the experimental unit.
conc_ratio(m_mic, ~ habitat * fday * log_conc, micronecta)
# In the lake, 200 ug/L reduces Micronecta to about 0.1-0.2 times the controls
# on every date after the application. In the spring the counts are small and
# the ratios vary wildly (very wide intervals), but on days 21 and 56 the
# backswimmer is almost absent from the treated mesocosms. This agrees with the
# published study, which found Micronecta scholtzi affected in both habitats.

# 3. Find the error --------------------------------------------------------------
echino <- prep("Echinogammarus")
echino |>
  group_by(habitat, concentration, day) |>
  summarise(mean = mean(count), .groups = "drop") |>
  pivot_wider(names_from = day, values_from = mean)
# (1) Echinogammarus is practically absent from the lake: whole combinations of
#     habitat, concentration and date are zero, and the model tries to estimate
#     log means of minus infinity. (2) In the spring, at 200 ug/L, it is zero in
#     every mesocosm from day 7, and on day 56 it is zero at every concentration
#     except the controls: the same problem (complete separation, Chapter 12).
#     The coefficients run off towards infinity and their SEs cannot be
#     computed.
# What to report: analyse the spring only, and describe what the data show
# without a model that cannot be estimated: 10-20 amphipods per mesocosm at
# every concentration before the application; none in any of the three
# mesocosms at 200 ug/L on every date after it, against 4-14 in the controls.
# That is the strongest effect in the experiment, and the table shows it.

# 4. On your own -----------------------------------------------------------------
zoo <- plankton |>
  left_join(tanks, by = "tank") |>
  mutate(habitat = factor(habitat, levels = c("lake", "spring")),
         fday = factor(day), tank = factor(tank),
         log_conc = log10(concentration + 1))
m_zoo <- lmer(log(zooplankton) ~ habitat * fday * log_conc + (1 | tank),
              data = zoo)
VarCorr(m_zoo)   # the SD between mesocosms is 0: a singular fit
plot(m_zoo)      # residuals against fitted values
grid <- expand.grid(fday = levels(zoo$fday), habitat = levels(zoo$habitat),
                    log_conc = c(0, log10(200 + 1)))
grid$fday <- factor(grid$fday, levels = levels(zoo$fday))
grid$habitat <- factor(grid$habitat, levels = levels(zoo$habitat))
X <- model.matrix(~ habitat * fday * log_conc, grid)
treated <- grid$log_conc > 0
L <- X[treated, ] - X[!treated, ]
est <- as.vector(L %*% fixef(m_zoo))
se <- sqrt(diag(L %*% as.matrix(vcov(m_zoo)) %*% t(L)))
data.frame(grid[treated, c("habitat", "fday")], ratio = exp(est),
           lower = exp(est - 1.96 * se), upper = exp(est + 1.96 * se))
# Results: total zooplankton at 200 ug/L was about 0.1-0.2 times the controls a
# week after the first application in both habitats, and again about 0.1 in
# the lake on day 56; in between, the intervals include 1. Before the
# application the ratios were close to 1. The random intercept for mesocosm is
# estimated at zero, so the mesocosms did not differ persistently once the
# treatments and dates were accounted for; the model keeps it as the
# experimental unit.
