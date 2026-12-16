# Solutions to the exercises of Chapter 7: Organising studies with several tables
library(dplyr)
library(tidyr)
tanks <- read.csv("data/mesocosm_tanks.csv")
plankton <- read.csv("data/mesocosm_plankton.csv")
abundance <- read.csv("data/mesocosm_abundance.csv")
abundance_complete <- abundance |>
  complete(tank, day, taxon, fill = list(count = 0))

# 1. Read ------------------------------------------------------------------------
nrow(inner_join(tanks, plankton, by = "tank"))   # 120: each mesocosm has 5 dates
nrow(anti_join(tanks, plankton, by = "tank"))    # 0: every mesocosm has samples
nrow(abundance_complete |> filter(day == -7) |> left_join(tanks, by = "tank"))
# 72: 24 mesocosms x 3 taxa on day -7

# 2. Modify ----------------------------------------------------------------------
abundance_complete |>
  filter(taxon == "Micronecta scholtzi") |>
  left_join(tanks, by = "tank", relationship = "many-to-one") |>
  group_by(habitat, concentration, day) |>
  summarise(mean = mean(count), sd = sd(count), .groups = "drop") |>
  select(-sd) |>
  pivot_wider(names_from = day, values_from = mean) |>
  mutate(across(where(is.numeric), \(x) round(x, 1)))
# Micronecta is much more abundant in the lake, where it increases over the
# summer far less at 2-200 ug/L than in the controls; in the spring it is
# scarce, and on days 21 and 56 it is almost absent at 20 and 200 ug/L. Like the
# chironomids, it is reduced in the lake; unlike them, also in the spring.
# The SD column (drop the select() to see it) is often as large as the mean:
# three mesocosms per group vary a lot.

# 3. Find the error --------------------------------------------------------------
# bind_rows() duplicates the first four mesocosms, so their plankton samples are
# joined twice and count double in the means. The key `tank` is no longer
# unique; check it before joining:
treatments <- tanks |> select(habitat, concentration, tank)
treatments <- bind_rows(treatments, treatments[1:4, ])
treatments |> count(tank) |> filter(n > 1)
# Fix: use the original table, and state the relationship.
plankton |>
  left_join(select(tanks, tank, habitat, concentration), by = "tank",
            relationship = "many-to-one") |>
  group_by(habitat, concentration) |>
  summarise(mean_zoo = mean(zooplankton), .groups = "drop")

# 4. On your own -----------------------------------------------------------------
reproduction <- read.csv("data/reproduction.csv")
females <- reproduction |>
  group_by(female, lot, concentration, initial_length) |>
  summarise(broods = n(), offspring = sum(offspring), .groups = "drop")
nrow(females)   # 50
wide <- reproduction |>
  select(female, brood, offspring) |>
  pivot_wider(names_from = brood, values_from = offspring, names_prefix = "brood_")
head(wide)
# NA: broods that were never produced because the female died before them.
