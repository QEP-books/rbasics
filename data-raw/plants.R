# Study 1. Plants in the field ------------------------------------------------
#
# Design: nine sites, three in each of three habitats (grassland, shrubland
# and woodland edge); 15 plants measured at each site.
# Mechanism: the logarithm of plant height increases with light (canopy
# openness); for the same light, plants of shrubland and woodland edges are
# taller; sites differ beyond their habitat. The probability of flowering
# increases with height and with light.
# Observations: light (%), height (cm) and flowering (0 = no, 1 = yes).
#
# The values are simulated: they illustrate a hypothetical mechanism and are
# not evidence about any real species. Run from the project folder.

set.seed(101)

# ---- Design -------------------------------------------------------------------
n_sites    <- 9
n_per_site <- 15
site_names <- sprintf("S%02d", 1:n_sites)
habitat_of_site <- rep(c("grassland", "shrubland", "woodland_edge"), each = 3)
names(habitat_of_site) <- site_names

site     <- rep(site_names, each = n_per_site)
habitat  <- habitat_of_site[site]
plant_id <- sprintf("P%03d", seq_along(site))
n        <- length(site)

# ---- Light: canopy openness (%), darker towards woodland edges -----------------
mean_light <- c(grassland = 75, shrubland = 55, woodland_edge = 35)
site_light <- mean_light[habitat_of_site] + rnorm(n_sites, mean = 0, sd = 5)
names(site_light) <- site_names
light <- rnorm(n, mean = site_light[site], sd = 10)
light <- round(pmin(pmax(light, 2), 100), 1)

# ---- Mechanism ------------------------------------------------------------------
true_plants <- list(
  height_at_50 = 25,      # median height (cm) at 50 % light in grassland
  light_slope  = 0.012,   # change in log(height) per 1 % of light
  habitat      = c(grassland = 0, shrubland = 0.10, woodland_edge = 0.20),
  sd_site      = 0.15,    # SD of site effects on log(height)
  sd_plant     = 0.25,    # SD of plant-level variation on log(height)
  flower_b0    = -0.5,    # logit of flowering for a 25-cm plant at 50 % light
  flower_size  = 2.0,     # per unit of log(height / 25)
  flower_light = 0.03     # per 1 % of light
)
site_effect <- rnorm(n_sites, mean = 0, sd = true_plants$sd_site)
names(site_effect) <- site_names

log_height_expected <- log(true_plants$height_at_50) +
  true_plants$light_slope * (light - 50) +
  true_plants$habitat[habitat] +
  site_effect[site]

# ---- Observations ------------------------------------------------------------------
height <- exp(log_height_expected + rnorm(n, mean = 0, sd = true_plants$sd_plant))
height <- round(height, 1)

logit_flower <- true_plants$flower_b0 +
  true_plants$flower_size * log(height / 25) +
  true_plants$flower_light * (light - 50)
p_flower  <- 1 / (1 + exp(-logit_flower))
flowering <- rbinom(n, size = 1, prob = p_flower)

plants <- data.frame(plant_id = plant_id, site = site, habitat = unname(habitat),
                     light = light, height = height, flowering = flowering)

dir.create("data", showWarnings = FALSE)
write.csv(plants, "data/plants.csv", row.names = FALSE)
