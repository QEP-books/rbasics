# Chapter 8. Visualising with ggplot2
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
library(dplyr)
library(tidyr)
library(ggplot2)
source("R/_common.R")   # viridis colours, theme and print options

# ---- The data --------------------------------------------------------------

plants <- read.csv("data/plants.csv") |>
  mutate(habitat = factor(habitat, levels = c("grassland", "shrubland",
                                              "woodland_edge")))
growth <- read.csv("data/growth.csv") |>
  mutate(food = factor(food, levels = c("low", "high")))
mortality <- read.csv("data/mortality.csv")
vegetation <- read.csv("data/vegetation.csv")
tanks <- read.csv("data/mesocosm_tanks.csv")
abundance <- read.csv("data/mesocosm_abundance.csv")

# ---- The grammar of graphics -----------------------------------------------

ggplot(plants, aes(x = light, y = height)) +
  geom_point()

# ---- Distributions ---------------------------------------------------------

ggplot(plants, aes(x = height)) +
  geom_histogram(binwidth = 2.5, fill = "#440154", colour = "white") +
  facet_wrap(~ habitat) +
  labs(x = "Height (cm)", y = "Number of plants")

ggplot(growth, aes(x = factor(temperature), y = growth, colour = food)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.15,
                                              dodge.width = 0.6),
              alpha = 0.7) +
  stat_summary(fun = mean, geom = "crossbar", width = 0.4,
               position = position_dodge(width = 0.6)) +
  labs(x = "Temperature (°C)", y = "Growth in 21 days (mm)", colour = "Food")

ggplot(plants, aes(x = habitat, y = height)) +
  geom_boxplot(outlier.shape = NA, width = 0.5) +
  geom_jitter(width = 0.12, alpha = 0.5, colour = "#21908C") +
  labs(x = NULL, y = "Height (cm)")

# ---- Relationships along gradients -----------------------------------------

ggplot(plants, aes(x = light, y = height, colour = habitat)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  scale_y_log10() +
  labs(x = "Light (canopy openness, %)", y = "Height (cm, log scale)",
       colour = "Habitat")

# ---- Counts and proportions ------------------------------------------------

pooled <- mortality |>
  group_by(concentration) |>
  summarise(prop = sum(dead) / sum(exposed), .groups = "drop")
ggplot(mortality, aes(x = concentration, y = dead / exposed)) +
  geom_jitter(aes(size = exposed), width = 0.15, height = 0,
              alpha = 0.6, colour = "#440154") +
  geom_line(data = pooled, aes(y = prop), colour = "#21908C") +
  scale_size_continuous(range = c(1.5, 3), breaks = c(9, 10)) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Concentration (mg/L)", y = "Proportion dead",
       size = "Exposed")

ggplot(vegetation, aes(x = nitrogen, y = stems / area, colour = grazing)) +
  geom_point(alpha = 0.8) +
  scale_y_sqrt() +
  labs(x = "Soil nitrogen (mg/kg)", y = expression("Stems per m"^2),
       colour = NULL)

# ---- Trajectories through time ---------------------------------------------

chiro <- abundance |>
  complete(tank, day, taxon, fill = list(count = 0)) |>
  filter(taxon == "Chironomidae") |>
  left_join(tanks, by = "tank") |>
  mutate(concentration = factor(concentration))
chiro_mean <- chiro |>
  group_by(habitat, concentration, day) |>
  summarise(count = mean(count), .groups = "drop")
ggplot(chiro, aes(x = day, y = count + 1, colour = concentration)) +
  geom_vline(xintercept = c(0, 14), linetype = "dashed", colour = "grey50") +
  geom_line(aes(group = tank), alpha = 0.4) +
  geom_line(data = chiro_mean, linewidth = 1.1) +
  facet_wrap(~ habitat) +
  scale_y_log10() +
  labs(x = "Day", y = "Chironomids + 1 (log scale)",
       colour = "Azoxystrobin (µg/L)") +
  theme(legend.position = "bottom")

# ---- Summaries with uncertainty --------------------------------------------

growth_means <- growth |>
  group_by(temperature, food) |>
  summarise(n = n(), mean = mean(growth), se = sd(growth) / sqrt(n),
            lower = mean - qt(0.975, df = n - 1) * se,
            upper = mean + qt(0.975, df = n - 1) * se,
            .groups = "drop")
growth_means
ggplot(growth_means, aes(x = temperature, y = mean, colour = food)) +
  geom_line(position = position_dodge(width = 1)) +
  geom_pointrange(aes(ymin = lower, ymax = upper),
                  position = position_dodge(width = 1)) +
  scale_x_continuous(breaks = c(15, 20, 25)) +
  labs(x = "Temperature (°C)", y = "Growth in 21 days (mm)", colour = "Food")

# ---- Exporting figures -----------------------------------------------------

p <- ggplot(growth_means, aes(x = temperature, y = mean, colour = food)) +
  geom_pointrange(aes(ymin = lower, ymax = upper)) +
  labs(x = "Temperature (°C)", y = "Growth (mm)", colour = "Food")
dir.create("figures", showWarnings = FALSE)
ggsave("figures/growth_means.pdf", p, width = 12, height = 8, units = "cm")
ggsave("figures/growth_means.png", p, width = 12, height = 8, units = "cm",
       dpi = 300)
