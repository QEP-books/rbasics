# Solutions to the exercises of Chapter 5: Building and saving data sets

survey <- data.frame(
  plant = sprintf("P%02d", 1:10),
  habitat = c("grassland", "grassland", "shrubland", "grassland", "grassland",
              "shrubland", "shrubland", "grassland", "shrubland", "grassland"),
  light = c(72, 81, 55, 66, 88, 60, 48, 75, 42, 84),
  height = c(32, 41, 28, 36, 45, 30, NA, 38, 25, 43),
  flowering = c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE)
)

# 1. Read ------------------------------------------------------------------------
survey[3, "height"]                       # 28
survey[survey$light > 80, "plant"]        # "P02" "P05" "P10"
nrow(survey[survey$flowering, ])          # 6
class(survey$flowering)                   # "logical"
levels(factor(c("high", "low", "medium")))  # alphabetical: high, low, medium

# 2. Modify ----------------------------------------------------------------------
growth <- read.csv("data/growth.csv")
growth$food <- factor(growth$food, levels = c("low", "high"))
growth$ftemp <- factor(growth$temperature, levels = c(15, 20, 25))
levels(growth$food); levels(growth$ftemp)
growth$growth_per_day <- growth$growth / 21
head(growth)

# 3. Find the error --------------------------------------------------------------
# as.numeric() of a factor returns the level codes 1, 2, 3, whose mean is 2.
growth <- read.csv("data/growth.csv")
growth$temperature <- factor(growth$temperature)
mean(as.numeric(as.character(growth$temperature)))   # 20

# 4. On your own -----------------------------------------------------------------
tanks <- read.csv("data/mesocosm_tanks.csv")
plankton <- read.csv("data/mesocosm_plankton.csv")
abundance <- read.csv("data/mesocosm_abundance.csv")
for (d in list(tanks, plankton, abundance)) {
  print(dim(d)); str(d); print(colSums(is.na(d)))
}
24 * 5 * 3          # 360 rows if every count were stored
nrow(abundance)     # 239: only the taxa that were found are recorded; the
                    # 121 missing combinations are zeros, not lost samples
