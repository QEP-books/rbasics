# Study 6. Mesocosm experiment with the fungicide azoxystrobin (real data) ----
#
# Source: Amador P, Vega C, Navarro Pacheco NI, Moratalla-López J, Palacios J,
# Crettaz Minaglia MC, López I, Díaz M, Rico A (2024). Effects of the fungicide
# azoxystrobin in two habitats representative of Mediterranean coastal
# wetlands: a mesocosm experiment. Aquatic Toxicology 267, 106828.
# https://doi.org/10.1016/j.aquatox.2023.106828
# Licence of the data: CC BY 4.0, with the citation of the article.
#
# Unlike the other five studies, these data are not simulated: nobody knows
# the mechanism that produced them.
#
# Design: 24 outdoor mesocosms (1230 L) in the Albufera Natural Park
# (Valencia, Spain) with the communities of two habitats, a eutrophic lake and
# a water spring. In each habitat, three mesocosms were controls and three
# received each concentration of azoxystrobin (2, 20 and 200 µg/L), applied
# twice: on day 0 and on day 14. Samples were taken on day -7 (before the
# first application) and on days 7, 21, 35 and 56.
#
# The raw files are distributed with the R package bmassa (data set
# "azoxystrobin"), which keeps them as they were entered: one row per sample
# and one column per taxon. To run this script, install it first:
#   install.packages("remotes")
#   remotes::install_github("STABLE-uv/bmassa")
# The book reads only the files written in data/, so readers do not need it.
#
# Three tables are written:
#   mesocosm_tanks.csv      one row per mesocosm: its habitat and concentration
#   mesocosm_plankton.csv   one row per mesocosm and date: total phytoplankton
#                           (cells/mL) and total zooplankton (individuals/L)
#   mesocosm_abundance.csv  one row per mesocosm, date and taxon with at least
#                           one individual: macroinvertebrates caught in the
#                           two traps of the mesocosm. Zeros are not stored, as
#                           in many field databases.
# The three macroinvertebrate taxa are the backswimmer Micronecta scholtzi
# (column "Micronecta" of the raw file), the non-biting midges (Chironomidae:
# the sum of Chironomini, Orthocladiinae and Tanytarsini) and the amphipod
# Echinogammarus sp.

dir_raw <- system.file("extdata", "azoxystrobin", package = "bmassa")
stopifnot("Install bmassa first (see the top of this script)" = nzchar(dir_raw))

design <- read.csv(file.path(dir_raw, "design.csv"))
phyto  <- read.csv(file.path(dir_raw, "phytoplankton.csv"), check.names = FALSE)
zoo    <- read.csv(file.path(dir_raw, "zooplankton.csv"), check.names = FALSE)
macro  <- read.csv(file.path(dir_raw, "macroinvertebrates.csv"), check.names = FALSE)

# ---- Tanks -------------------------------------------------------------------------
# Codes of the raw files: W = eutrophic lake, S = water spring. In the book the
# tanks are named by habitat (L, S), concentration and replicate, e.g. "L-20-2".
habitat_code <- c(W = "L", S = "S")
tanks <- data.frame(
  tank          = paste(habitat_code[design$treatment], design$concentration_ug_L,
                        design$replicate, sep = "-"),
  habitat       = ifelse(design$habitat == "eutrophic_lake", "lake", "spring"),
  concentration = design$concentration_ug_L,
  replicate     = design$replicate,
  volume_l      = design$volume_L
)
tanks <- tanks[order(tanks$habitat, tanks$concentration, tanks$replicate), ]

# The raw files have no tank identifier: within a date, habitat and
# concentration, the three rows are replicates 1 to 3, always in the same order.
tank_of <- function(d) {
  replicate <- ave(d$Day, d$Day, d$Treatment, d$Concentration, FUN = seq_along)
  paste(habitat_code[d$Treatment], d$Concentration, replicate, sep = "-")
}
taxa_cols <- function(d) setdiff(names(d), c("Day", "Treatment", "Concentration"))

# ---- Plankton ----------------------------------------------------------------------
plankton <- data.frame(
  tank          = tank_of(phyto),
  day           = phyto$Day,
  phytoplankton = round(rowSums(phyto[taxa_cols(phyto)])),
  zooplankton   = round(rowSums(zoo[taxa_cols(zoo)]), 1)
)
stopifnot(identical(tank_of(phyto), tank_of(zoo)))
plankton <- plankton[order(plankton$tank, plankton$day), ]

# ---- Macroinvertebrates --------------------------------------------------------------
macro$Chironomidae <- macro$Chironomini + macro$Orthocladineae + macro$Tanytarsini
selected <- c("Micronecta scholtzi" = "Micronecta",
              "Chironomidae"        = "Chironomidae",
              "Echinogammarus"      = "Echinogammarus")
abundance <- do.call(rbind, lapply(names(selected), function(taxon) {
  data.frame(tank = tank_of(macro), day = macro$Day, taxon = taxon,
             count = macro[[selected[[taxon]]]])
}))
abundance <- abundance[abundance$count > 0, ]
abundance <- abundance[order(abundance$tank, abundance$day, abundance$taxon), ]

stopifnot(nrow(tanks) == 24, nrow(plankton) == 120,
          all(plankton$tank %in% tanks$tank), all(abundance$tank %in% tanks$tank))

dir.create("data", showWarnings = FALSE)
write.csv(tanks, "data/mesocosm_tanks.csv", row.names = FALSE)
write.csv(plankton, "data/mesocosm_plankton.csv", row.names = FALSE)
write.csv(abundance, "data/mesocosm_abundance.csv", row.names = FALSE)
