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
plankton <- read.csv("data/mesocosm_plankton.csv")
abundance <- read.csv("data/mesocosm_abundance.csv")
dim(tanks); dim(plankton); dim(abundance)
head(tanks, 4)
head(plankton, 4)
head(abundance, 4)

# ---- Why several tables ----------------------------------------------------

tanks |> count(tank) |> filter(n > 1)
plankton |> count(tank, day) |> filter(n > 1)
abundance |> count(tank, day, taxon) |> filter(n > 1)

# ---- Joins -----------------------------------------------------------------

counts <- abundance |>
  left_join(tanks, by = "tank")
nrow(abundance); nrow(counts)
head(counts, 3)

counts <- counts |>
  left_join(plankton, by = c("tank", "day"))
nrow(counts)
names(counts)

bad <- abundance |>
  left_join(plankton, by = "tank")
nrow(bad)

# The next lines stop with an error on purpose: read the message.
abundance |>
  left_join(plankton, by = "tank", relationship = "many-to-one")

plankton |>
  anti_join(filter(abundance, taxon == "Chironomidae"), by = c("tank", "day"))

# ---- Long and wide formats -------------------------------------------------

wide <- abundance |>
  pivot_wider(names_from = taxon, values_from = count)
dim(wide)
head(wide, 3)

wide <- abundance |>
  pivot_wider(names_from = taxon, values_from = count, values_fill = 0)
sum(is.na(wide))

long <- wide |>
  pivot_longer(cols = c(Chironomidae, `Micronecta scholtzi`, Echinogammarus),
               names_to = "taxon", values_to = "count")
nrow(long)
sum(long$count == 0)

abundance_complete <- abundance |>
  complete(tank, day, taxon, fill = list(count = 0))
nrow(abundance_complete)

# ---- Putting it together ---------------------------------------------------

chiro_summary <- abundance_complete |>
  filter(taxon == "Chironomidae") |>
  left_join(tanks, by = "tank", relationship = "many-to-one") |>
  group_by(habitat, concentration, day) |>
  summarise(n_tanks = n(),
            mean_chiro = mean(count),
            .groups = "drop")
chiro_summary |>
  pivot_wider(names_from = day, values_from = mean_chiro,
              id_cols = c(habitat, concentration)) |>
  mutate(across(where(is.numeric), round))

# ---- Checks ----------------------------------------------------------------

nrow(counts) == nrow(abundance)
counts |> count(tank, day, taxon) |> filter(n > 1) |> nrow()
sum(is.na(counts$habitat))
chiro_summary |> filter(n_tanks != 3)
