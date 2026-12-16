# Chapter 10. From design to model
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
library(dplyr)
library(ggplot2)
source("R/_common.R")   # viridis colours, theme and print options

# ---- The six studies -------------------------------------------------------

# Table of the book
book_table(data.frame(
  study = c("Plants", "Vegetation", "Growth", "Mortality", "Reproduction",
            "Mesocosm"),
  predictor = c("Light (plant); habitat (site)", "Grazing (plot); nitrogen (plot)",
                "Temperature, food (snail)", "Concentration (beaker)",
                "Concentration (female)", "Concentration (mesocosm); habitat (mesocosm)"),
  observation = c("Plant", "Plot", "Snail", "Organism, counted per beaker",
                  "Brood", "Sample of a mesocosm on a date"),
  replicates = c("9 sites (3 per habitat)", "10 sites x 2 treatments",
                 "8 snails per combination", "5 beakers per concentration",
                 "10 females per concentration", "3 mesocosms per concentration and habitat"),
  grouping = c("Site", "Site", "Block (incubator)", "Batch; beaker",
               "Female", "Mesocosm; date")),
  labels = c(study = "Study", predictor = "Predictor (unit at which it varies)",
             observation = "Observation", replicates = "Replicates",
             grouping = "Grouping"))

plants <- read.csv("data/plants.csv")
plants |> distinct(site, habitat) |> count(habitat)
plankton <- read.csv("data/mesocosm_plankton.csv")
tanks <- read.csv("data/mesocosm_tanks.csv")
plankton |>
  left_join(tanks, by = "tank") |>
  group_by(habitat, concentration) |>
  summarise(samples = n(), tanks = n_distinct(tank), .groups = "drop")

# ---- Variation and uncertainty ---------------------------------------------

plants |>
  filter(site == "S01") |>
  summarise(n = n(), sd = sd(height), se = sd(height) / sqrt(n()))

# ---- What ignoring dependence costs ----------------------------------------

simulate_habitats <- function(n_sites = 3, n_plants = 15, sd_site = 0.15,
                              sd_plant = 0.25) {
  site <- rep(1:(2 * n_sites), each = n_plants)
  habitat <- rep(c("A", "B"), each = n_sites * n_plants)
  site_effect <- rnorm(2 * n_sites, mean = 0, sd = sd_site)
  log_height <- log(25) + site_effect[site] +
    rnorm(length(site), mean = 0, sd = sd_plant)
  site_means <- tapply(log_height, site, mean)
  site_habitat <- rep(c("A", "B"), each = n_sites)
  c(plants = t.test(log_height ~ habitat)$p.value,
    sites = t.test(site_means ~ site_habitat)$p.value)
}
set.seed(10)
simulate_habitats()

set.seed(10)
p_values <- t(replicate(2000, simulate_habitats()))
colMeans(p_values < 0.05)

# Values used in the text of the book
fp <- colMeans(p_values < 0.05)

# ---- Gradients and assigned treatments -------------------------------------

vegetation <- read.csv("data/vegetation.csv")
cor(vegetation$nitrogen, vegetation$phosphorus)

# ---- Before the formula: describe the analysis -----------------------------

table(plants$site, plants$habitat)[1:4, ]
mortality <- read.csv("data/mortality.csv")
table(mortality$batch, mortality$concentration)
