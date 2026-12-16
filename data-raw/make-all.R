# Build every data set of the book ---------------------------------------------
#
# Each script simulates one study and writes its files to data/. Each one
# sets its own seed, so the order does not matter and the files are the same
# every time. Run from the project folder (open rbasics.Rproj).
# The sixth study, the mesocosm experiment, is real: its files are already in
# data/, and data-raw/mesocosm.R, which needs the package bmassa, shows how
# they were prepared from the published data.

scripts <- c("data-raw/plants.R", "data-raw/vegetation.R", "data-raw/growth.R",
             "data-raw/mortality.R", "data-raw/reproduction.R")

for (script in scripts) {
  # local = new.env() keeps the objects of each script out of the session
  source(script, local = new.env())
}

list.files("data", pattern = "\\.csv$")
