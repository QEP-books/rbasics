# Solutions to the exercises of Chapter 6: Transforming data with dplyr
library(dplyr)
plants <- read.csv("data/plants.csv")
vegetation <- read.csv("data/vegetation.csv")

# 1. Read ------------------------------------------------------------------------
# Plots of 1 m2 only, grouped by site and grazing; for each group the number of
# plots and their mean stem count, sorted from the highest mean. At most 20 rows
# (10 sites x 2 treatments), fewer if a combination has no 1-m2 plot.
vegetation |>
  filter(area == 1) |>
  group_by(site, grazing) |>
  summarise(n = n(), mean_stems = mean(stems), .groups = "drop") |>
  arrange(desc(mean_stems))

# 2. Modify ----------------------------------------------------------------------
plants |>
  group_by(habitat) |>
  summarise(n = n(), mean_height = mean(height), median_height = median(height),
            min_light = min(light), max_light = max(light),
            n_flowering = sum(flowering), prop_flowering = mean(flowering))

# 3. Find the error --------------------------------------------------------------
# After the first summarise() the data remain grouped by habitat, so the second
# summarise() averages within each habitat (3 rows), not overall. Moreover the
# overall mean of group means weights flowering and non-flowering groups equally.
plants |>
  group_by(habitat, flowering) |>
  summarise(mean_height = mean(height), .groups = "drop") |>
  summarise(overall = mean(mean_height))

# 4. On your own -----------------------------------------------------------------
growth <- read.csv("data/growth.csv")
growth |>
  group_by(temperature, food) |>
  summarise(n = n(), mean = mean(growth), sd = sd(growth), .groups = "drop") |>
  arrange(desc(mean))
growth |>
  group_by(block) |>
  summarise(block_mean = mean(growth)) |>
  mutate(difference = block_mean - mean(growth$growth))
