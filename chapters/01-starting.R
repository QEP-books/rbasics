# Chapter 1. Starting with R
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
source("R/_common.R")   # viridis colours, theme and print options

# ---- The console: R as a calculator ----------------------------------------

32 + 41 + 28 + 36 + 45
(32 + 41 + 28 + 36 + 45) / 5

2 + 3 * 4
(2 + 3) * 4
2^3

# ---- Scripts ---------------------------------------------------------------

# Heights (cm) of five plants measured on 12 May in the north meadow
(32 + 41 + 28 + 36 + 45) / 5   # mean height

# ---- Objects ---------------------------------------------------------------

n_plants <- 5
total_height <- 32 + 41 + 28 + 36 + 45
total_height / n_plants

total_height

n_plants <- 6
n_plants

# ---- Functions -------------------------------------------------------------

sqrt(16)
round(36.4567, digits = 1)
round(36.4567)

round(x = 36.4567, digits = 2)
round(36.4567, 2)

height <- c(32, 41, 28, 36, 45)
mean(height)

# ---- Projects and paths ----------------------------------------------------

file.exists("data-raw/plants.R")

# ---- Errors and warnings ---------------------------------------------------

# The next lines stop with an error on purpose: read the message.
mean(heigth)

sqrt(-4)
