# Solutions to the exercises of Chapter 4: Generating variation

# 1. Read ------------------------------------------------------------------------
# rnorm(): can be negative and has decimals.
# rlnorm(): never negative, has decimals.
# rpois(): whole numbers, never negative, no upper limit.
# rbinom(5, size = 10, ...): whole numbers between 0 and 10.

# 2. Modify ----------------------------------------------------------------------
# The LC50 is -intercept / slope. Keeping the intercept at -3, the slope must be
# 3 / 3 = 1 (twice the original 0.5).
plogis(-3 + 1 * 3)   # 0.5 at 3 mg/L

# 3. Find the error --------------------------------------------------------------
# The expected count ignores the area: lambda should be 3 * area.
set.seed(2)
area <- sample(c(1, 2, 4), size = 30, replace = TRUE)
stems <- rpois(30, lambda = 3 * area)
mean(stems[area == 4])   # close to 12

# 4. On your own -----------------------------------------------------------------
set.seed(505)
concentration <- rep(c(0, 1, 2, 4, 8), each = 10)
expected <- 12 * exp(-0.12 * concentration)
offspring <- rpois(length(expected), lambda = expected)
cbind(expected = tapply(expected, concentration, mean),
      observed = tapply(offspring, concentration, mean))
# With 1,000 females per concentration the means are much closer:
concentration <- rep(c(0, 1, 2, 4, 8), each = 1000)
expected <- 12 * exp(-0.12 * concentration)
offspring <- rpois(length(expected), lambda = expected)
cbind(expected = tapply(expected, concentration, mean),
      observed = tapply(offspring, concentration, mean))
