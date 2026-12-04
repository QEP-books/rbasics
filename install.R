# Install the packages used in the book (run once).
# Open rbasics.Rproj and run: source("install.R")

packages <- c("dplyr", "tidyr", "ggplot2", "patchwork", "lme4", "glmmTMB",
              "DHARMa")
missing <- setdiff(packages, rownames(installed.packages()))
if (length(missing) > 0) install.packages(missing)

# Check that every package loads
for (p in packages) {
  ok <- requireNamespace(p, quietly = TRUE)
  message(sprintf("%-10s %s", p, if (ok) "ok" else "NOT INSTALLED"))
}

# Optional, only for the last section of Chapter 16:
# install.packages("ellmer")
