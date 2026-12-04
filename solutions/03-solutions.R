# Solutions to the exercises of Chapter 3: Operating on the data

plant <- sprintf("P%02d", 1:10)
height_may <- c(32, 41, 28, 36, 45, 30, NA, 38, 25, 43)
height_june <- c(39, 50, 34, 44, 55, 35, 29, 47, 27, 52)   # P03 corrected
light <- c(72, 81, 55, 66, 88, 60, 48, 75, 42, 84)
flowering <- c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE)

# 1. Read ------------------------------------------------------------------------
x <- c(5, 10, 15, 20)
x[x > 8]          # 10 15 20
x[-1] - x[-4]     # 5 5 5 (differences between consecutive values)
sum(x >= 10)      # 3
x * c(1, 2)       # 5 20 15 40 (recycling)
which(x == 15)    # 3

# 2. Modify ----------------------------------------------------------------------
high_light <- light > 60
mean(flowering[high_light]); sum(high_light)     # proportion and denominator
mean(flowering[!high_light]); sum(!high_light)

# 3. Find the error --------------------------------------------------------------
# height_may has an NA, so the condition has an NA and the selection returns an
# NA element; mean() of it is NA.
mean(height_june[which(height_may > 35)])
mean(height_june[!is.na(height_may) & height_may > 35])

# 4. On your own -----------------------------------------------------------------
inches <- c(15.2, 17.8, 12.4, 19.1, 16.5)
cm <- inches * 2.54
size <- ifelse(cm >= 40, "tall", "short")
table(size)
