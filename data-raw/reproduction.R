# Study 5. Reproduction test --------------------------------------------------
#
# Design: five concentrations of a chemical (0, 1, 2, 4 and 8 µg/L), ten
# females at each, kept one per vessel. The females came from two lots (A
# and B), five per lot at each concentration. Each female could produce up to
# three broods during the test; some died before the second or third brood,
# more often at high concentrations.
# Mechanism: the expected number of offspring per brood falls exponentially
# with concentration and increases with the initial body length of the
# female; second broods are the largest; females differ in ways not measured.
# Observations: the number of offspring in each brood (Poisson around the
# female's own expectation).
#
# Simulated values: a hypothetical mechanism, not evidence about any chemical.

set.seed(505)

# ---- Design -------------------------------------------------------------------
concentration <- rep(c(0, 1, 2, 4, 8), each = 10)
lot           <- rep(rep(c("A", "B"), each = 5), times = 5)
female        <- sprintf("F%02d", 1:50)
n             <- length(female)
initial_length <- round(rnorm(n, mean = 2.5, sd = 0.3), 2)   # mm

# ---- Survival: how many broods each female produced ----------------------------
p_survive <- 1 / (1 + exp(-(3 - 0.35 * concentration)))
reach_2   <- rbinom(n, size = 1, prob = p_survive)
reach_3   <- reach_2 * rbinom(n, size = 1, prob = p_survive)
n_broods  <- 1 + reach_2 + reach_3

# ---- Mechanism ------------------------------------------------------------------
true_reproduction <- list(
  offspring_ref = 12,      # expected offspring per first brood, control, 2.5 mm
  concentration = -0.12,   # change in log mean per µg/L
  length        = 0.6,     # change in log mean per mm of initial length
  brood         = c(0, 0.25, 0.15),
  lot           = c(A = 0, B = 0.1),
  sd_female     = 0.25     # SD of female effects on the log scale
)
female_effect <- rnorm(n, mean = 0, sd = true_reproduction$sd_female)

# One row per brood actually produced
row_female <- rep(1:n, times = n_broods)
brood      <- sequence(n_broods)

log_mu <- log(true_reproduction$offspring_ref) +
  true_reproduction$concentration * concentration[row_female] +
  true_reproduction$length * (initial_length[row_female] - 2.5) +
  true_reproduction$brood[brood] +
  true_reproduction$lot[lot[row_female]] +
  female_effect[row_female]

# ---- Observations ------------------------------------------------------------------
offspring <- rpois(length(log_mu), lambda = exp(log_mu))

reproduction <- data.frame(female = female[row_female], lot = lot[row_female],
                           concentration = concentration[row_female],
                           initial_length = initial_length[row_female],
                           brood = brood, offspring = offspring)

dir.create("data", showWarnings = FALSE)
write.csv(reproduction, "data/reproduction.csv", row.names = FALSE)
