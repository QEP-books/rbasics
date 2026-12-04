# Solutions to the exercises of Chapter 11: Linear models
library(dplyr)
growth <- read.csv("data/growth.csv") |>
  mutate(food = factor(food, levels = c("low", "high")),
         ftemp = factor(temperature))

# 1. Read ------------------------------------------------------------------------
m_add <- lm(growth ~ ftemp + food, data = growth)
m_int <- lm(growth ~ ftemp * food, data = growth)
coef(m_add)
# (Intercept): growth at 15 °C with low food; ftemp20, ftemp25: differences from
# 15 °C, the same at both food levels; foodhigh: effect of food, the same at
# every temperature.
grid <- expand.grid(ftemp = factor(c(15, 20, 25)),
                    food = factor(c("low", "high"), levels = c("low", "high")))
cbind(grid, additive = predict(m_add, grid), interaction = predict(m_int, grid))
# They differ most at 25 °C, where the effect of food is largest.

# 2. Modify ----------------------------------------------------------------------
m_num <- lm(growth ~ temperature * food, data = growth)
coef(m_num)   # 4 coefficients
# temperature:foodhigh: how much steeper the slope of growth against temperature
# is with high food (mm per °C). With low food, growth levels off between 20 and
# 25 °C, so a straight line is only a rough description.

# 3. Find the error --------------------------------------------------------------
# (1) Read without levels, food is character and its levels are alphabetical:
#     "high" becomes the reference, so the coefficient is foodlow.
# (2) temperature is numeric and interacts with food, so foodlow is the
#     difference between low and high food at temperature = 0 °C, an
#     extrapolation far outside the experiment, not the effect at 15 °C. Here it
#     is even positive. Centre temperature (e.g. temperature - 15) or predict the
#     means at 15 °C to get the effect the sentence describes.
coef(lm(growth ~ temperature * food, data = read.csv("data/growth.csv")))

# 4. On your own -----------------------------------------------------------------
reproduction <- read.csv("data/reproduction.csv")
females <- reproduction |>
  group_by(female, concentration, initial_length) |>
  summarise(broods = n(), offspring = sum(offspring), .groups = "drop") |>
  mutate(per_brood = offspring / broods)
m <- lm(per_brood ~ concentration + I(initial_length - 2.5), data = females)
summary(m)
par(mfrow = c(1, 2)); plot(m, which = 1:2)
# The response is a ratio of counts: its variance depends on the mean and on the
# number of broods, which the linear model ignores (Chapter 12).
