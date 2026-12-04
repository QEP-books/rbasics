# Chapter 7. Organising studies with several tables
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
library(dplyr)
library(tidyr)
source("R/_common.R")   # viridis colours, theme and print options

# ---- The data --------------------------------------------------------------

tanks <- read.csv("data/mesocosm_tanks.csv")
environment <- read.csv("data/mesocosm_environment.csv")
abundance <- read.csv("data/mesocosm_abundance.csv")
dim(tanks); dim(environment); dim(abundance)
head(tanks, 4)
head(environment, 4)
head(abundance, 4)

# ---- Why several tables ----------------------------------------------------

tanks |> count(tank) |> filter(n > 1)
environment |> count(tank, day) |> filter(n > 1)
abundance |> count(tank, day, taxon) |> filter(n > 1)

# ---- Joins -----------------------------------------------------------------

counts <- abundance |>
  left_join(tanks, by = "tank")
nrow(abundance); nrow(counts)
head(counts, 3)

counts <- counts |>
  left_join(environment, by = c("tank", "day"))
nrow(counts)
names(counts)

bad <- abundance |>
  left_join(environment, by = "tank")
nrow(bad)

# The next lines stop with an error on purpose: read the message.
abundance |>
  left_join(environment, by = "tank", relationship = "many-to-one")

environment |>
  anti_join(filter(abundance, taxon == "Daphnia"), by = c("tank", "day"))

# ---- Long and wide formats -------------------------------------------------

wide <- abundance |>
  pivot_wider(names_from = taxon, values_from = count)
dim(wide)
head(wide, 3)
wide |> filter(tank == "T07")

long <- wide |>
  pivot_longer(cols = c(Daphnia, Copepoda, Rotifera),
               names_to = "taxon", values_to = "count")
nrow(long)
sum(is.na(long$count))

abundance_complete <- abundance |>
  complete(tank, day, taxon)
nrow(abundance_complete)
abundance_complete |> filter(is.na(count))

# ---- Putting it together ---------------------------------------------------

daphnia_summary <- counts |>
  filter(taxon == "Daphnia") |>
  group_by(nutrients, pesticide, day) |>
  summarise(n_tanks = n(),
            mean_daphnia = mean(count),
            mean_chl = mean(chlorophyll, na.rm = TRUE),
            .groups = "drop")
daphnia_summary |>
  select(-mean_chl) |>
  pivot_wider(names_from = day, values_from = mean_daphnia,
              id_cols = c(nutrients, pesticide)) |>
  mutate(across(where(is.numeric), round))

# ---- Checks ----------------------------------------------------------------

nrow(counts) == nrow(abundance)
counts |> count(tank, day, taxon) |> filter(n > 1) |> nrow()
sum(is.na(counts$nutrients))
daphnia_summary |> filter(n_tanks != 4)
