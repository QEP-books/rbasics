# Solutions to the exercises of Chapter 12: Generalized linear models
library(dplyr)
library(MASS, exclude = "select")
mortality <- read.csv("data/mortality.csv")
reproduction <- read.csv("data/reproduction.csv")
vegetation <- read.csv("data/vegetation.csv") |>
  mutate(grazing = factor(grazing, levels = c("fenced", "grazed")),
         n100 = (nitrogen - 1200) / 100)
m_mort <- glm(cbind(dead, alive) ~ concentration, family = binomial,
              data = mortality)

# 1. Read ------------------------------------------------------------------------
plogis(coef(m_mort)[1] + coef(m_mort)[2] * 4)
predict(m_mort, newdata = data.frame(concentration = 4), type = "response")

# 2. Modify ----------------------------------------------------------------------
females <- reproduction |>
  group_by(female, lot, concentration, initial_length) |>
  summarise(broods = n(), offspring = sum(offspring), .groups = "drop") |>
  mutate(length25 = initial_length - 2.5)
m_off <- glm(offspring ~ concentration + length25 + offset(log(broods)),
             family = poisson, data = females)
m_no <- glm(offspring ~ concentration + length25, family = poisson, data = females)
c(with_offset = coef(m_off)["concentration"],
  without = coef(m_no)["concentration"])
# Females at high concentrations had fewer broods; without the offset, the loss
# of broods (mortality) is added to the reduction per brood.
tapply(females$broods, females$concentration, mean)

# 3. Find the error --------------------------------------------------------------
# (1) Area should enter as an offset on the log scale, offset(log(area)), not as
#     a predictor with an estimated coefficient. (2) A Poisson family for counts
#     that are strongly overdispersed. The sentence: a larger area surveyed is
#     effort, not an ecological effect on the stems.
m_ok <- glm.nb(stems ~ n100 + grazing + offset(log(area)), data = vegetation)
summary(m_ok)

# 4. On your own -----------------------------------------------------------------
plants <- read.csv("data/plants.csv") |>
  mutate(log_h = log(height / 25), light50 = light - 50)
m_fl <- glm(flowering ~ log_h + light50, family = binomial, data = plants)
summary(m_fl)
# Mechanism: -0.5 + 2.0 * log(height / 25) + 0.03 * (light - 50)
new <- data.frame(light = 10:95) |>
  mutate(light50 = light - 50, log_h = log(median(plants$height) / 25))
new$p <- predict(m_fl, newdata = new, type = "response")
plot(p ~ light, data = new, type = "l", ylim = c(0, 1),
     ylab = "Probability of flowering", xlab = "Light (%)")
