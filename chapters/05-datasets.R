# Chapter 5. Building and saving data sets
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
source("R/_common.R")   # viridis colours, theme and print options

# ---- Data frames -----------------------------------------------------------

survey <- data.frame(
  plant = sprintf("P%02d", 1:10),
  habitat = c("grassland", "grassland", "shrubland", "grassland", "grassland",
              "shrubland", "shrubland", "grassland", "shrubland", "grassland"),
  light = c(72, 81, 55, 66, 88, 60, 48, 75, 42, 84),
  height = c(32, 41, 28, 36, 45, 30, NA, 38, 25, 43),
  flowering = c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE)
)
survey

dim(survey)        # rows and columns
names(survey)      # column names
str(survey)        # structure: type and first values of each column

summary(survey)

survey$height
mean(survey$light)

survey[2, ]                                  # second row
survey[, c("plant", "height")]               # two columns
survey[survey$habitat == "shrubland", c("plant", "light", "height")]

survey$height_m <- survey$height / 100
survey$site <- "S01"
head(survey, 3)

# ---- Factors ---------------------------------------------------------------

survey$habitat <- factor(survey$habitat)
levels(survey$habitat)
str(survey$habitat)

food <- factor(c("low", "high", "high", "low"), levels = c("low", "high"))
food
as.integer(food)

temperature <- factor(c(15, 20, 25, 20))
as.numeric(temperature)                  # codes: wrong
as.numeric(as.character(temperature))    # values: right

food[2] <- "hihg"
food

# ---- Lists -----------------------------------------------------------------

mortality_study <- list(
  name = "Mortality test",
  concentrations = c(0, 2, 4, 6, 8, 10),          # mg/L
  mechanism = list(intercept = -3, slope = 0.5),  # a list inside a list
  first_beakers = data.frame(beaker = c("M01", "M02"), dead = c(1, 0))
)
length(mortality_study)
names(mortality_study)
str(mortality_study)

mortality_study$concentrations         # the element itself, by name
mortality_study[["concentrations"]]    # the same, with double brackets
mortality_study[["mechanism"]]$slope   # one level deeper
class(mortality_study["concentrations"])
class(mortality_study[["concentrations"]])

mortality_study$duration_h <- 96                 # new element
mortality_study$mechanism$slope <- 0.6           # change a nested value
mortality_study$first_beakers <- NULL            # remove an element
names(mortality_study)
mortality_study$mechanism$slope

by_habitat <- split(survey, survey$habitat)
names(by_habitat)
by_habitat$shrubland

lapply(by_habitat, nrow)
sapply(by_habitat, function(d) mean(d$height, na.rm = TRUE))

test <- t.test(height ~ habitat, data = survey)
class(test)
names(test)
test$estimate

# ---- Saving and reading files ----------------------------------------------

dir.create("data", showWarnings = FALSE)
write.csv(survey, "data/survey_s01.csv", row.names = FALSE)

survey_again <- read.csv("data/survey_s01.csv")
str(survey_again)

# ---- Check every file after reading it -------------------------------------

codes <- data.frame(id = c("007", "012", "105"), mass = c(1.2, 0.8, 1.5))
write.csv(codes, "data/codes_tmp.csv", row.names = FALSE)
str(read.csv("data/codes_tmp.csv"))
str(read.csv("data/codes_tmp.csv", colClasses = c(id = "character")))

survey_again$habitat <- factor(survey_again$habitat)
all.equal(survey, survey_again)

# Values used in the text of the book
file.remove("data/codes_tmp.csv")

# ---- The six studies -------------------------------------------------------

source("data-raw/make-all.R")

plants <- read.csv("data/plants.csv")
str(plants)
mortality <- read.csv("data/mortality.csv")
str(mortality)

# ---- Checks ----------------------------------------------------------------

nrow(plants) == 9 * 15
length(unique(plants$plant_id)) == nrow(plants)
range(plants$light)
all(mortality$dead + mortality$alive == mortality$exposed)
table(plants$site)
