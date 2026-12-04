# Solutions to the exercises of Chapter 7: Organising studies with several tables
library(dplyr)
library(tidyr)
tanks <- read.csv("data/mesocosm_tanks.csv")
environment <- read.csv("data/mesocosm_environment.csv")
abundance <- read.csv("data/mesocosm_abundance.csv")

# 1. Read ------------------------------------------------------------------------
nrow(inner_join(tanks, environment, by = "tank"))   # 96: each tank has 6 dates
nrow(anti_join(tanks, environment, by = "tank"))    # 0: every tank has records
nrow(abundance |> filter(day == -7) |> left_join(tanks, by = "tank"))  # 48

# 2. Modify ----------------------------------------------------------------------
abundance |>
  filter(taxon == "Rotifera") |>
  left_join(tanks, by = "tank") |>
  group_by(nutrients, pesticide, day) |>
  summarise(n_tanks = n(), mean = mean(count), sd = sd(count), .groups = "drop") |>
  select(-sd, -n_tanks) |>
  pivot_wider(names_from = day, values_from = mean) |>
  mutate(across(where(is.numeric), round))
# Rotifers increase in the pesticide tanks while Daphnia are scarce.

# 3. Find the error --------------------------------------------------------------
# bind_rows() duplicates the first four tanks, so their environmental records
# are joined twice and count double in the means. The key `tank` is no longer
# unique; check it before joining:
treatments <- tanks |> select(nutrients, pesticide, tank)
treatments <- bind_rows(treatments, treatments[1:4, ])
treatments |> count(tank) |> filter(n > 1)
# Fix: use the original table, and state the relationship.
environment |>
  left_join(select(tanks, tank, nutrients, pesticide), by = "tank",
            relationship = "many-to-one") |>
  group_by(nutrients, pesticide) |>
  summarise(mean_chl = mean(chlorophyll, na.rm = TRUE), .groups = "drop")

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
