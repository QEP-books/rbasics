# Chapter 2. Building a survey with vectors
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
source("R/_common.R")   # viridis colours, theme and print options

# ---- The data --------------------------------------------------------------

height <- c(32, 41, 28, 36, 45, 30, NA, 38, 25, 43)  # cm
light <- c(72, 81, 55, 66, 88, 60, 48, 75, 42, 84)    # canopy openness, %
habitat <- c("grassland", "grassland", "shrubland", "grassland", "grassland",
             "shrubland", "shrubland", "grassland", "shrubland", "grassland")
flowering <- c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE)

# ---- Vectors ---------------------------------------------------------------

height

1:30

length(light)
mean(light)
range(light)
sum(light)

distance <- seq(from = 0, to = 45, by = 5)
distance

seq(from = 10, to = 90, length.out = 5)

rep(c("S01", "S02", "S03"), each = 2)
rep(c("S01", "S02", "S03"), times = 2)

site <- rep(c("S01", "S02", "S03"), each = 4)
plant_in_site <- rep(1:4, times = 3)
site
plant_in_site

table(site)

plant_id <- sprintf("P%03d", seq_len(135))
head(plant_id)
tail(plant_id, n = 3)

# ---- Types of data ---------------------------------------------------------

class(height)
class(habitat)
class(flowering)
class(1:10)
is.numeric(light)

c(1.5, TRUE, FALSE)
c(32, 41, "28")

height_text <- c(32, 41, "28")
mean(height_text)

as.numeric(c("32", "41", "28 cm"))

sum(flowering)
mean(flowering)

# ---- Names and length ------------------------------------------------------

names(height) <- sprintf("P%02d", 1:10)
height

length(height) == length(light)
length(habitat) == length(flowering)

habitat_label <- c(grassland = "Grassland", shrubland = "Shrubland")
habitat_label["shrubland"]

# ---- Missing values --------------------------------------------------------

mean(height)

mean(height, na.rm = TRUE)

is.na(height)
sum(is.na(height))

# ---- Checks ----------------------------------------------------------------

length(height); length(light); length(habitat); length(flowering)
class(height); class(light); class(habitat); class(flowering)
sum(is.na(height)); sum(is.na(light))
range(light)
