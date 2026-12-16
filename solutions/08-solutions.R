# Solutions to the exercises of Chapter 8: Visualising with ggplot2
library(dplyr)
library(tidyr)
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
macro <- abundance |>
  complete(tank, day, taxon, fill = list(count = 0)) |>
  left_join(tanks, by = "tank") |>
  mutate(concentration = factor(concentration))
ggplot(filter(macro, taxon == "Micronecta scholtzi"),
       aes(day, count + 1, colour = concentration, group = tank)) +
  geom_line() + facet_wrap(~ habitat) + scale_y_log10()
ggplot(macro, aes(day, count + 1, colour = concentration, group = tank)) +
  geom_line(alpha = 0.6) +
  facet_grid(taxon ~ habitat, scales = "free_y") +
  scale_y_log10()
# Echinogammarus is almost absent from the lake mesocosms.

# 3. Find the error --------------------------------------------------------------
# Without group = tank, ggplot2 joins all the points of each colour in order of
# day, jumping between the three mesocosms of each concentration. Add the group
# aesthetic:
chiro <- filter(macro, taxon == "Chironomidae")
ggplot(chiro, aes(x = day, y = count + 1, colour = concentration, group = tank)) +
  geom_line() +
  facet_wrap(~ habitat)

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
