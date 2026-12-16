# Solutions to the exercises of Chapter 10: From design to model

# 1. Read ------------------------------------------------------------------------
# Five fish in each of six aquaria: subsamples (the aquarium is the unit).
# One fish weighed weekly in each aquarium: repeated measures of the unit.
# Thirty fish in their own aquaria: replicates (fish = aquarium = unit).

# 2. Modify ----------------------------------------------------------------------
simulate_habitats <- function(n_sites = 3, n_plants = 15, sd_site = 0.15,
                              sd_plant = 0.25) {
  site <- rep(1:(2 * n_sites), each = n_plants)
  habitat <- rep(c("A", "B"), each = n_sites * n_plants)
  site_effect <- rnorm(2 * n_sites, mean = 0, sd = sd_site)
  log_height <- log(25) + site_effect[site] + rnorm(length(site), 0, sd_plant)
  site_means <- tapply(log_height, site, mean)
  site_habitat <- rep(c("A", "B"), each = n_sites)
  c(plants = t.test(log_height ~ habitat)$p.value,
    sites = t.test(site_means ~ site_habitat)$p.value)
}
set.seed(10)
colMeans(t(replicate(2000, simulate_habitats(sd_site = 0))) < 0.05)
colMeans(t(replicate(2000, simulate_habitats(sd_site = 0.3))) < 0.05)
# Without site differences, both analyses keep about 5 % (the plants are then
# truly independent). The larger the site differences, the more the analysis
# of plants exceeds 5 %; the analysis of site means stays at or below 5 %.

# 3. Find the error --------------------------------------------------------------
# The 30 samples per treatment come from 6 mesocosms (3 per habitat) sampled 5
# times: they are repeated measures, not replicates, and the two habitats are
# mixed. A valid simple comparison uses one value per mesocosm, e.g. the mean
# log(count + 1) after day 0, compared between the 3 + 3 mesocosms of each
# habitat (or a mixed model with mesocosm as a random effect, Chapter 15).

# 4. On your own -----------------------------------------------------------------
# Reproduction: question: effect of concentration on offspring per brood;
# response: offspring per brood (count); predictors: concentration (female),
# initial length (female), brood (within female); unit: female, 10 per
# concentration; grouping: broods within females; effort: number of broods
# (if totals are analysed). Many replicates for brood differences (within
# females), fewer for concentration (between females).
# Vegetation: question: effects of grazing and nitrogen on forb density;
# response: stems (count); predictors: grazing (plot, 4 + 4 per site),
# nitrogen (plot); unit: plot; grouping: plots within sites (10); effort: area.
