# Record the versions of R and of the packages used to produce the results
# printed in the book. Run from the project folder; it writes
# package-versions.csv.

packages <- c("dplyr", "tidyr", "ggplot2", "patchwork", "lme4", "glmmTMB",
              "DHARMa", "MASS")
versions <- data.frame(
  package = c("R", packages),
  version = c(paste(R.version$major, R.version$minor, sep = "."),
              vapply(packages, function(p) as.character(packageVersion(p)),
                     character(1)))
)
write.csv(versions, "package-versions.csv", row.names = FALSE)
versions
