# Study 4. Mortality test -----------------------------------------------------
#
# Design: six concentrations of a chemical (0, 2, 4, 6, 8 and 10 mg/L). The
# organisms came in five batches (cultures started on different days); each
# batch supplied one beaker per concentration, with ten organisms in each
# beaker: 6 x 5 = 30 beakers. In two beakers one organism was lost while
# setting up the test, so they started with nine.
# Mechanism: the probability of dying in 96 h increases with concentration on
# the logit scale; batches differ in sensitivity, and beakers differ a little
# beyond that.
# Observations: number of dead and alive organisms in each beaker.
#
# Simulated values: a hypothetical mechanism, not evidence about any chemical.

set.seed(404)

# ---- Design -------------------------------------------------------------------
concentrations <- c(0, 2, 4, 6, 8, 10)
batch         <- rep(c("L1", "L2", "L3", "L4", "L5"), each = 6)
concentration <- rep(concentrations, times = 5)
beaker        <- sprintf("M%02d", 1:30)
exposed       <- rep(10, 30)
exposed[c(9, 22)] <- 9

# ---- Mechanism ------------------------------------------------------------------
true_mortality <- list(
  intercept = -3,     # logit of mortality in the control
  slope     = 0.5,    # change in logit per mg/L
  sd_batch  = 0.6,    # SD of batch effects on the logit scale
  sd_beaker = 0.25    # SD of beaker effects on the logit scale
)
# The concentration that kills half of the organisms of an average batch
true_mortality$lc50 <- -true_mortality$intercept / true_mortality$slope

batch_effect <- rnorm(5, mean = 0, sd = true_mortality$sd_batch)
names(batch_effect) <- c("L1", "L2", "L3", "L4", "L5")
beaker_effect <- rnorm(30, mean = 0, sd = true_mortality$sd_beaker)

logit_p <- true_mortality$intercept + true_mortality$slope * concentration +
  batch_effect[batch] + beaker_effect
p_death <- 1 / (1 + exp(-logit_p))

# ---- Observations ------------------------------------------------------------------
dead  <- rbinom(30, size = exposed, prob = p_death)
alive <- exposed - dead

mortality <- data.frame(beaker = beaker, batch = batch,
                        concentration = concentration, exposed = exposed,
                        dead = dead, alive = alive)

dir.create("data", showWarnings = FALSE)
write.csv(mortality, "data/mortality.csv", row.names = FALSE)
