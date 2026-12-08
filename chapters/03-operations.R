# Chapter 3. Operating on the data
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
source("R/_common.R")   # viridis colours, theme and print options

# ---- The data --------------------------------------------------------------

plant <- sprintf("P%02d", 1:10)
height_may <- c(32, 41, 28, 36, 45, 30, NA, 38, 25, 43)   # cm
height_june <- c(39, 50, 31, 44, 55, 35, 29, 47, 27, 52)  # cm
light <- c(72, 81, 55, 66, 88, 60, 48, 75, 42, 84)        # %
habitat <- c("grassland", "grassland", "shrubland", "grassland", "grassland",
             "shrubland", "shrubland", "grassland", "shrubland", "grassland")
flowering <- c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE)
names(height_may) <- plant
names(height_june) <- plant

# ---- Operations on vectors -------------------------------------------------

growth <- height_june - height_may
growth

height_june / 100                      # metres
round(growth / height_may * 100, 1)    # relative growth, %

mean(growth, na.rm = TRUE)
sd(growth, na.rm = TRUE)

# ---- Comparisons -----------------------------------------------------------

height_june > 40

habitat == "shrubland"

plant %in% c("P02", "P05", "P09")

light > 70 & flowering
light > 70 | flowering
!flowering

sum(light > 70)
sum(light > 70 & flowering)

# ---- Selecting elements: indexing ------------------------------------------

height_june[3]
height_june[c(1, 5, 10)]
height_june[2:4]

height_june[-7]

height_june[c("P02", "P09")]

height_june[flowering]
height_june[habitat == "shrubland"]
plant[light > 70 & height_june > 50]

which(height_june > 50)
which.max(growth)

height_june["P03"] <- 34
growth <- height_june - height_may
growth["P03"]

# ---- Proportions and their denominators ------------------------------------

mean(flowering[habitat == "grassland"])
mean(flowering[habitat == "shrubland"])

sum(habitat == "grassland")
sum(habitat == "shrubland")

# ---- Classifying values with `ifelse()` ------------------------------------

size_class <- ifelse(height_june >= 40, "tall", "short")
size_class
table(size_class, habitat)

# ---- Two silent errors -----------------------------------------------------

height_june * c(10, 1)

height_june * c(10, 1, 1)

# ---- Recycling gives no warning when lengths are multiples -----------------

height_may > 40
height_may[height_may > 40]

height_may[which(height_may > 40)]
height_may[!is.na(height_may) & height_may > 40]

0.1 + 0.2 == 0.3
isTRUE(all.equal(0.1 + 0.2, 0.3))

# ---- Interpretation --------------------------------------------------------

# Values used in the text of the book
cor_growth_light <- cor(growth, light, use = "complete.obs")
mean_growth <- mean(growth, na.rm = TRUE)
