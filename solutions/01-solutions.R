# Solutions to the exercises of Chapter 1: Starting with R
# Run from the project folder (open rbasics.Rproj).

# 1. Read ------------------------------------------------------------------------
a <- 10
b <- a * 2      # b is 20, computed when this line runs
a <- 3          # changing a afterwards does not change b
b               # 20
round(2.567, digits = 1) + 1   # 2.6 + 1 = 3.6

# 2. Modify ----------------------------------------------------------------------
height <- c(32, 41, 28, 36, 45, 39)   # only this line changes
mean(height)                           # 36.83
sum(height) / length(height)           # the same, by hand
# Lines that use `height` give the new result without changes.

# 3. Find the error --------------------------------------------------------------
# (1) setwd() with an absolute path: the folder exists only on Ana's computer.
# (2) The backslash in "data\plants.csv" is an escape character in R strings.
# Fix: open the RStudio project and use a relative path with forward slashes:
plants <- read.csv("data/plants.csv")

# 4. On your own -----------------------------------------------------------------
# Leaf lengths (mm) of eight leaves measured today in the garden (example values)
leaf_length <- c(54, 61, 48, 57, 66, 52, 59, 63)
mean(leaf_length)
min(leaf_length)
max(leaf_length)
