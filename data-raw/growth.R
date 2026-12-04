# Study 3. Growth in the laboratory --------------------------------------------
#
# Design: a factorial experiment with three temperatures (15, 20 and 25 °C)
# and two food levels (low and high). It was run in four blocks (four
# incubators); each block holds two snails of every combination, each snail
# in its own beaker: 3 x 2 x 4 x 2 = 48 snails.
# Mechanism: growth increases with temperature and with food, and food
# matters more at higher temperatures (an interaction). Incubators differ.
# Observations: shell growth over 21 days (mm), initial shell length (mm).
#
# Simulated values: a hypothetical mechanism, not evidence about any species.

set.seed(303)

# ---- Design -------------------------------------------------------------------
temperature <- rep(c(15, 20, 25), times = 16)
food        <- rep(rep(c("low", "high"), each = 3), times = 8)
block       <- rep(c("B1", "B2", "B3", "B4"), each = 12)
snail_id    <- sprintf("G%02d", 1:48)
n           <- length(snail_id)
initial_length <- round(rnorm(n, mean = 4, sd = 0.4), 2)

# ---- Mechanism: expected growth (mm in 21 days) --------------------------------
true_growth <- list(
  low_food  = c(`15` = 1.2, `20` = 1.8, `25` = 2.2),  # means at low food
  high_food = c(`15` = 1.6, `20` = 2.6, `25` = 3.6),  # means at high food
  sd_block  = 0.25,
  sd_snail  = 0.35
)
expected <- ifelse(food == "low",
                   true_growth$low_food[as.character(temperature)],
                   true_growth$high_food[as.character(temperature)])
block_effect <- rnorm(4, mean = 0, sd = true_growth$sd_block)
names(block_effect) <- c("B1", "B2", "B3", "B4")

# ---- Observations ------------------------------------------------------------------
growth <- expected + block_effect[block] + rnorm(n, mean = 0, sd = true_growth$sd_snail)
growth <- round(growth, 2)

growth_lab <- data.frame(snail_id = snail_id, block = block,
                         temperature = temperature, food = food,
                         initial_length = initial_length, growth = growth)

dir.create("data", showWarnings = FALSE)
write.csv(growth_lab, "data/growth.csv", row.names = FALSE)
