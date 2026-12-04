# Chapter 6. Transforming data with dplyr
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
library(dplyr)
source("R/_common.R")   # viridis colours, theme and print options

# ---- The data --------------------------------------------------------------

plants <- read.csv("data/plants.csv")
vegetation <- read.csv("data/vegetation.csv")
str(plants)
str(vegetation)

# ---- The pipe --------------------------------------------------------------

plants |>
  filter(habitat == "grassland") |>
  nrow()

# ---- The five verbs --------------------------------------------------------

plants |>
  filter(habitat == "woodland_edge", light > 40, flowering == 1)

plants |>
  select(plant_id, site, height) |>
  head(3)
plants |>
  select(-habitat, -flowering) |>
  head(3)

plants <- plants |>
  mutate(habitat = factor(habitat,
                          levels = c("grassland", "shrubland", "woodland_edge")),
         height_m = height / 100,
         log_height = log(height),
         light_class = if_else(light >= 50, "open", "shaded"))
head(plants, 3)

plants |>
  mutate(size = case_when(height < 20 ~ "small",
                          height < 40 ~ "medium",
                          .default = "large")) |>
  count(size)

plants |>
  arrange(desc(height)) |>
  select(plant_id, site, habitat, height) |>
  head(5)

# ---- Summaries by group ----------------------------------------------------

plants |>
  group_by(habitat) |>
  summarise(n = n(),
            mean_height = mean(height),
            sd_height = sd(height),
            flowering = mean(flowering),
            mean_light = mean(light))

site_summary <- plants |>
  group_by(habitat, site) |>
  summarise(n = n(),
            mean_height = mean(height),
            prop_flowering = mean(flowering),
            .groups = "drop")
site_summary

# ---- Values relative to a group --------------------------------------------

plants <- plants |>
  group_by(site) |>
  mutate(site_mean_height = mean(height),
         height_vs_site = height - site_mean_height) |>
  ungroup()
plants |>
  select(plant_id, site, height, site_mean_height, height_vs_site) |>
  head(4)

# ---- Missing values in summaries -------------------------------------------

plants_na <- plants |>
  mutate(height = if_else(plant_id %in% c("P004", "P050"), NA, height))
plants_na |>
  group_by(habitat) |>
  summarise(n = n(),
            n_measured = sum(!is.na(height)),
            mean_height = mean(height, na.rm = TRUE))

# ---- Counts per unit of effort ---------------------------------------------

vegetation <- vegetation |>
  mutate(density = stems / area)
vegetation |>
  group_by(grazing) |>
  summarise(n_plots = n(),
            total_area = sum(area),
            mean_density = mean(density),
            pooled_density = sum(stems) / sum(area),
            prop_empty = mean(stems == 0))

# ---- Checks ----------------------------------------------------------------

nrow(plants)                                   # rows unchanged by mutate()
plants |> count(site) |> filter(n != 15)       # sites without 15 plants
sum(is.na(vegetation$density))
plants |>
  filter(site == "S01") |>
  summarise(mean(height))
mean(plants$height[plants$site == "S01"])
