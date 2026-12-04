# Study 6. Mesocosm experiment ------------------------------------------------
#
# Design: 16 outdoor tanks (mesocosms) arranged in a 4 x 4 grid. A 2 x 2
# factorial design, randomised to the tanks: nutrients (control or added) and
# pesticide (control or applied), four tanks per combination. The pesticide
# was applied once, on day 0; nutrients were added weekly from day 0. Tanks
# were sampled on days -7 (before the treatments), 7, 14, 28, 42 and 56.
# Three tables: the tanks and their treatments; the environmental
# conditions of each tank and date; the zooplankton counted in a 2-L sample
# of each tank and date, for three groups (Daphnia, copepods and rotifers).
# Mechanism: the pesticide reduces Daphnia sharply after the application and
# the populations recover over the following weeks; copepods are less
# sensitive; rotifers increase while Daphnia are scarce. Nutrients increase
# all groups and chlorophyll. Tanks differ persistently, and each tank also
# drifts from date to date in a way that carries over to the next date
# (temporal autocorrelation).
# Observations: negative binomial counts.
#
# Simulated values: a hypothetical mechanism, not evidence about any chemical.

set.seed(606)

# ---- Design -------------------------------------------------------------------
tank_names <- sprintf("T%02d", 1:16)
position   <- paste0(rep(c("A", "B", "C", "D"), each = 4), rep(1:4, times = 4))
treatment_combination <- sample(rep(c("C", "N", "P", "NP"), each = 4))
nutrients <- ifelse(treatment_combination %in% c("N", "NP"), "added", "control")
pesticide <- ifelse(treatment_combination %in% c("P", "NP"), "applied", "control")
tanks <- data.frame(tank = tank_names, position = position,
                    nutrients = nutrients, pesticide = pesticide,
                    volume_l = 1000)

days    <- c(-7, 7, 14, 28, 42, 56)
n_tanks <- length(tank_names)
n_days  <- length(days)

# One row per tank and date
tank_row <- rep(1:n_tanks, each = n_days)
day      <- rep(days, times = n_tanks)
after    <- as.numeric(day > 0)
nut      <- as.numeric(nutrients[tank_row] == "added")
pest     <- as.numeric(pesticide[tank_row] == "applied")

# ---- Mechanism ------------------------------------------------------------------
true_mesocosm <- list(
  daphnia_ref   = 40,     # expected Daphnia per 2-L sample before treatment
  daphnia_trend = 0.004,  # seasonal change in log mean per day
  nutrients     = 0.4,    # log ratio added / control after day 0
  pesticide_max = -2.0,   # log ratio applied / control just after application
  recovery_days = 18,     # e-folding time of the recovery (days)
  sd_tank       = 0.25,   # SD of persistent tank effects (log scale)
  sd_drift      = 0.30,   # SD of the date-to-date drift of each tank
  rho           = 0.6,    # correlation of the drift between consecutive dates
  theta         = 8       # negative binomial dispersion (size)
)
# Effect of the pesticide on log(Daphnia) on each date
pesticide_effect <- true_mesocosm$pesticide_max * exp(-day / true_mesocosm$recovery_days) * after

tank_effect <- rnorm(n_tanks, mean = 0, sd = true_mesocosm$sd_tank)

# Autocorrelated drift within each tank (a first-order autoregressive process)
drift <- numeric(length(day))
for (i in seq_along(day)) {
  if (i == 1 || tank_row[i] != tank_row[i - 1]) {
    drift[i] <- rnorm(1, mean = 0, sd = true_mesocosm$sd_drift)
  } else {
    drift[i] <- true_mesocosm$rho * drift[i - 1] +
      rnorm(1, mean = 0, sd = true_mesocosm$sd_drift * sqrt(1 - true_mesocosm$rho^2))
  }
}

log_daphnia <- log(true_mesocosm$daphnia_ref) + true_mesocosm$daphnia_trend * day +
  true_mesocosm$nutrients * nut * after + pest * pesticide_effect +
  tank_effect[tank_row] + drift
log_copepods <- log(25) + 0.3 * nut * after - 0.6 * pest * exp(-day / 25) * after +
  0.8 * tank_effect[tank_row] + rnorm(length(day), 0, 0.2)
log_rotifers <- log(60) + 0.5 * nut * after + 0.7 * pest * after * (day <= 28) +
  rnorm(n_tanks, 0, 0.2)[tank_row] + rnorm(length(day), 0, 0.25)

# ---- Observations: zooplankton ---------------------------------------------------
abundance <- data.frame(
  tank  = rep(tank_names[tank_row], times = 3),
  day   = rep(day, times = 3),
  taxon = rep(c("Daphnia", "Copepoda", "Rotifera"), each = length(day)),
  count = c(rnbinom(length(day), mu = exp(log_daphnia), size = true_mesocosm$theta),
            rnbinom(length(day), mu = exp(log_copepods), size = 6),
            rnbinom(length(day), mu = exp(log_rotifers), size = 4))
)
# The Daphnia sample of tank T07 on day 28 was lost
abundance <- abundance[!(abundance$tank == "T07" & abundance$day == 28 &
                           abundance$taxon == "Daphnia"), ]

# ---- Observations: environmental conditions ----------------------------------------
date_temperature <- c(17.8, 19.1, 20.4, 22.0, 23.1, 22.5)
environment <- data.frame(
  tank        = tank_names[tank_row],
  day         = day,
  temperature = round(date_temperature[match(day, days)] + rnorm(length(day), 0, 0.3), 1),
  ph          = round(8.1 + 0.3 * nut * after + rnorm(length(day), 0, 0.1), 2),
  oxygen      = round(9 - 0.04 * (day + 7) + 0.6 * nut * after + rnorm(length(day), 0, 0.4), 1),
  chlorophyll = round(exp(log(5) + 0.8 * nut * after +
                            0.5 * pest * after * exp(-day / 30) +
                            rnorm(length(day), 0, 0.3)), 1)
)
# The chlorophyll sample of tank T12 on day 42 could not be analysed
environment$chlorophyll[environment$tank == "T12" & environment$day == 42] <- NA

dir.create("data", showWarnings = FALSE)
write.csv(tanks, "data/mesocosm_tanks.csv", row.names = FALSE)
write.csv(environment, "data/mesocosm_environment.csv", row.names = FALSE)
write.csv(abundance, "data/mesocosm_abundance.csv", row.names = FALSE)
