# Solutions to the exercises of Chapter 8: Visualising with ggplot2
library(dplyr)
library(ggplot2)
vegetation <- read.csv("data/vegetation.csv")
tanks <- read.csv("data/mesocosm_tanks.csv")
abundance <- read.csv("data/mesocosm_abundance.csv")

# 1. Read ------------------------------------------------------------------------
# Ten panels (one per site) in two rows; in each, a boxplot of cover for grazed
# and fenced plots with the plots drawn on top. No colours are mapped.
ggplot(vegetation, aes(x = grazing, y = cover)) +
  geom_boxplot() +
  geom_jitter(width = 0.1, alpha = 0.5) +
  facet_wrap(~ site, nrow = 2)

# 2. Modify ----------------------------------------------------------------------
zoo <- abundance |>
  left_join(tanks, by = "tank") |>
  mutate(treatment = paste("N:", nutrients, "| P:", pesticide))
ggplot(filter(zoo, taxon == "Rotifera"),
       aes(day, count, colour = pesticide, group = tank)) +
  geom_line() + facet_wrap(~ treatment) + scale_y_log10()
ggplot(zoo, aes(day, count, colour = pesticide, group = tank)) +
  geom_line(alpha = 0.6) +
  facet_grid(taxon ~ treatment, scales = "free_y") +
  scale_y_log10()

# 3. Find the error --------------------------------------------------------------
# Without group = tank, ggplot2 joins all the points of each colour in order of
# day, jumping between tanks. Add the group aesthetic:
daphnia <- filter(zoo, taxon == "Daphnia")
ggplot(daphnia, aes(x = day, y = count, colour = pesticide, group = tank)) +
  geom_line()

# 4. On your own -----------------------------------------------------------------
reproduction <- read.csv("data/reproduction.csv")
ggplot(reproduction, aes(concentration, offspring)) +
  geom_line(aes(group = female), alpha = 0.3) +
  geom_point(alpha = 0.5) +
  stat_summary(fun = mean, geom = "line", colour = "#440154", linewidth = 1) +
  facet_wrap(~ brood, labeller = label_both) +
  labs(x = "Concentration (µg/L)", y = "Offspring per brood")
# Offspring decrease with concentration in every brood; second broods are the
# largest; fewer females reach broods 2 and 3 at high concentrations.
