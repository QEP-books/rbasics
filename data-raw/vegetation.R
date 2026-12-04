# Study 2. Vegetation in plots ------------------------------------------------
#
# Design: ten sites; in each, eight plots, four open to grazing and four
# fenced. The surveyed area differs between plots (1, 2 or 4 m2).
# Mechanism: the density of a small grassland forb (stems per m2) falls with
# soil nitrogen and is higher where livestock graze, because grazing keeps
# taller competitors down. Phosphorus is correlated with nitrogen but has no
# effect of its own. Sites differ in ways not measured. Vegetation cover
# rises with nitrogen and falls with grazing.
# Observations: stem counts in the surveyed area (negative binomial),
# vegetation cover (%), soil nitrogen and phosphorus (mg/kg).
#
# Simulated values: a hypothetical mechanism, not evidence about any species.

set.seed(202)

# ---- Design -------------------------------------------------------------------
n_sites    <- 10
n_per_site <- 8
site_names <- sprintf("V%02d", 1:n_sites)
site    <- rep(site_names, each = n_per_site)
plot_id <- sprintf("%s-%d", site, rep(1:n_per_site, times = n_sites))
grazing <- rep(rep(c("grazed", "fenced"), each = 4), times = n_sites)
n       <- length(site)
# Area surveyed: most plots 1 m2, some 2 or 4 m2
area <- sample(c(1, 2, 4), size = n, replace = TRUE, prob = c(0.5, 0.3, 0.2))

# ---- Soil nutrients: nitrogen and a correlated phosphorus ----------------------
site_n <- rnorm(n_sites, mean = 0, sd = 0.6)
names(site_n) <- site_names
z_n <- site_n[site] + rnorm(n, mean = 0, sd = 0.8)
z_p <- 0.75 * z_n + rnorm(n, mean = 0, sd = 0.5)
nitrogen   <- round(1200 + 300 * z_n)        # total N, mg/kg
phosphorus <- round(25 + 6 * z_p, 1)         # available P, mg/kg

# ---- Mechanism ------------------------------------------------------------------
true_vegetation <- list(
  density_ref = 3,        # stems per m2 at 1200 mg/kg N in fenced plots
  nitrogen    = -0.0015,  # change in log density per mg/kg of nitrogen
  grazed      = 0.5,      # log ratio grazed / fenced
  phosphorus  = 0,        # no effect
  sd_site     = 0.4,      # SD of site effects on log density
  theta       = 1.5       # negative binomial dispersion (size)
)
site_effect <- rnorm(n_sites, mean = 0, sd = true_vegetation$sd_site)
names(site_effect) <- site_names

log_density <- log(true_vegetation$density_ref) +
  true_vegetation$nitrogen * (nitrogen - 1200) +
  true_vegetation$grazed * (grazing == "grazed") +
  site_effect[site]
expected_count <- exp(log_density) * area

# ---- Observations ------------------------------------------------------------------
stems <- rnbinom(n, mu = expected_count, size = true_vegetation$theta)

logit_cover <- 0.8 + 0.002 * (nitrogen - 1200) - 0.6 * (grazing == "grazed") +
  0.5 * site_effect[site] + rnorm(n, mean = 0, sd = 0.4)
cover <- round(100 / (1 + exp(-logit_cover)))

vegetation <- data.frame(plot_id = plot_id, site = site, grazing = grazing,
                         area = area, nitrogen = nitrogen,
                         phosphorus = phosphorus, cover = cover, stems = stems)

dir.create("data", showWarnings = FALSE)
write.csv(vegetation, "data/vegetation.csv", row.names = FALSE)
