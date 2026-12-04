# Solutions to the exercises of Chapter 16: Reviewing and generating code with AI
library(dplyr)
library(glmmTMB)

# 1. Read ------------------------------------------------------------------------
# "Do not rewrite the script" prevents fixes that hide the problems. Asking for
# the line, the sentence of the specification and an R check for each point
# lets you settle every flag with evidence instead of trusting the assistant.

# 2. Modify ----------------------------------------------------------------------
simulate_test <- function(intercept = -3, slope = 0.5, sd_batch = 0.6,
                          sd_beaker = 0.25) {
  conc <- rep(c(0, 2, 4, 6, 8, 10), times = 5)
  batch <- rep(sprintf("L%d", 1:5), each = 6)
  eta <- intercept + slope * conc +
    rnorm(5, 0, sd_batch)[as.integer(factor(batch))] + rnorm(30, 0, sd_beaker)
  dead <- rbinom(30, size = 10, prob = plogis(eta))
  data.frame(concentration = conc, batch = batch, dead = dead, alive = 10 - dead)
}
fit_slope <- function(data, with_batch) {
  if (with_batch) {
    m <- glmmTMB(cbind(dead, alive) ~ concentration + (1 | batch),
                 family = binomial, data = data)
    est <- fixef(m)$cond["concentration"]
    se <- sqrt(vcov(m)$cond["concentration", "concentration"])
  } else {
    m <- glm(cbind(dead, alive) ~ concentration, family = binomial, data = data)
    est <- coef(m)["concentration"]
    se <- sqrt(vcov(m)["concentration", "concentration"])
  }
  c(estimate = unname(est), lower = unname(est - 1.96 * se),
    upper = unname(est + 1.96 * se))
}
set.seed(1)
res <- bind_rows(lapply(1:200, function(i) {
  d <- simulate_test(sd_batch = 0)
  rbind(data.frame(model = "GLM", t(fit_slope(d, FALSE))),
        data.frame(model = "GLMM", t(fit_slope(d, TRUE))))
}))
res |> group_by(model) |>
  summarise(mean_estimate = mean(estimate),
            coverage = mean(lower <= 0.5 & upper >= 0.5))
# Without differences between batches, both models recover the slope and the
# GLM reaches the nominal coverage too.
# Flag (c) matters in proportion to the variation between batches.

# 3. Find the error --------------------------------------------------------------
# Open exercise: the answer depends on the assistant. Record for each flag the
# check that settled it (row counts, comparison of models, hand calculations).

# 4. On your own -----------------------------------------------------------------
# Example of a function to test (whatever the assistant writes should pass the
# same test):
lc50_glmm <- function(data) {
  m <- glmmTMB(cbind(dead, alive) ~ concentration + (1 | batch),
               family = binomial, data = data)
  b <- fixef(m)$cond; V <- vcov(m)$cond
  lc50 <- -b[1] / b[2]
  grad <- c(-1 / b[2], b[1] / b[2]^2)          # delta method
  se <- sqrt(drop(t(grad) %*% V %*% grad))
  c(lc50 = unname(lc50), lower = unname(lc50 - 1.96 * se),
    upper = unname(lc50 + 1.96 * se))
}
set.seed(2)
tests <- t(replicate(100, lc50_glmm(simulate_test())))
c(bias = mean(tests[, "lc50"]) - 6,
  coverage = mean(tests[, "lower"] <= 6 & tests[, "upper"] >= 6))
# The LC50 is nearly unbiased, but its delta-method interval covers the true
# value in only about 85 % of the simulated tests: with five batches the
# interval is too narrow. A function can look right on the real data and still
# fail this test; report the interval with that caveat, or use a better one
# (for example a parametric bootstrap).
