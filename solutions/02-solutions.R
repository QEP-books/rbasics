# Solutions to the exercises of Chapter 2: Building a survey with vectors

# 1. Read ------------------------------------------------------------------------
rep(c("low", "high"), times = 3)   # "low" "high" "low" "high" "low" "high"
rep(c("low", "high"), each = 3)    # "low" "low" "low" "high" "high" "high"
seq(0, 1, by = 0.25)               # 0.00 0.25 0.50 0.75 1.00
c(TRUE, FALSE, TRUE) + 1           # 2 1 2 (TRUE is 1, FALSE is 0)
class(c(1, "2", 3))                # "character": one text value coerces all

# 2. Modify ----------------------------------------------------------------------
site <- rep(sprintf("S%02d", 1:9), each = 15)
plant_in_site <- rep(1:15, times = 9)
length(site); length(plant_in_site)   # 135 and 135
site[16]; plant_in_site[16]           # "S02" and 1

# 3. Find the error --------------------------------------------------------------
# (1) "27" is typed as text, so the whole vector is character and mean() fails.
# (2) The fourth plant is recorded as 0: if it could not be measured, it must
#     be NA. Fixing only the quotes would include a false 0 in the mean.
height_s02 <- c(29, 35, 41, NA, 38, 33, 27, 40)
mean(height_s02, na.rm = TRUE)        # mean of the 7 plants measured

# 4. On your own -----------------------------------------------------------------
site <- rep(sprintf("V%02d", 1:10), each = 8)
plot_in_site <- rep(1:8, times = 10)
grazing <- rep(rep(c("grazed", "fenced"), each = 4), times = 10)
table(site, grazing)
