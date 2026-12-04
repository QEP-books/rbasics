# Chapter 16. Reviewing and generating code with AI
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
library(dplyr)
library(ggplot2)
library(glmmTMB)
source("R/_common.R")   # viridis colours, theme and print options

# ---- Screening a script against its specification --------------------------

mort <- read.csv("data/mortality.csv")
mort <- mort[mort$concentration > 0, ]               # (a)
mort$prop <- mort$dead / mort$exposed
m <- glm(prop ~ concentration, family = quasibinomial, data = mort)  # (b, c)
lc50 <- coef(m)[1] / coef(m)[2]                      # (d)
round(abs(lc50), 2)

# (a) Were rows lost? Compare with the file and the specification.
full <- read.csv("data/mortality.csv")
c(in_file = nrow(full), in_model = nrow(mort))

# (b) Does the model know how many organisms each proportion comes from?
m_counts <- glm(cbind(dead, alive) ~ concentration, family = binomial,
                data = full)
m_props <- glm(dead / exposed ~ concentration, family = quasibinomial,
               data = full)
cbind(counts = sqrt(diag(vcov(m_counts))), proportions = sqrt(diag(vcov(m_props))))

# (d) Is the LC50 formula right? Check by hand at the estimated LC50.
b <- coef(m_counts)
lc50_formula <- -b[1] / b[2]
plogis(b[1] + b[2] * lc50_formula)     # must be 0.5
b[1] / b[2]                            # the script's formula, before abs()
plogis(b[1] + b[2] * (b[1] / b[2]))    # probability of death at that value

# ---- Checking a decision by simulation -------------------------------------

simulate_test <- function(intercept = -3, slope = 0.5, sd_batch = 0.6,
                          sd_beaker = 0.25) {
  conc <- rep(c(0, 2, 4, 6, 8, 10), times = 5)
  batch <- rep(sprintf("L%d", 1:5), each = 6)
  eta <- intercept + slope * conc + rnorm(5, 0, sd_batch)[as.integer(factor(batch))] +
    rnorm(30, 0, sd_beaker)
  dead <- rbinom(30, size = 10, prob = plogis(eta))
  data.frame(concentration = conc, batch = batch, dead = dead, alive = 10 - dead)
}

fit_slope <- function(data, with_batch) {
  if (with_batch) {
    m <- glmmTMB(cbind(dead, alive) ~ concentration + (1 | batch),
                 family = binomial, data = data)
    est <- fixef(m)$cond["concentration"]
    se <- sqrt(vcov(m)$cond["concentration", "concentration"])
  } else {
    m <- glm(cbind(dead, alive) ~ concentration, family = binomial, data = data)
    est <- coef(m)["concentration"]
    se <- sqrt(vcov(m)["concentration", "concentration"])
  }
  c(estimate = unname(est), lower = unname(est - 1.96 * se),
    upper = unname(est + 1.96 * se))
}

set.seed(2026)
results <- vector("list", 300)
for (i in seq_along(results)) {
  d <- simulate_test()
  results[[i]] <- rbind(
    data.frame(model = "GLM, batches ignored", t(fit_slope(d, FALSE))),
    data.frame(model = "GLMM, batch random", t(fit_slope(d, TRUE))))
}
results <- bind_rows(results)
recovery <- results |>
  group_by(model) |>
  summarise(mean_estimate = mean(estimate),
            coverage = mean(lower <= 0.5 & upper >= 0.5),
            mean_width = mean(upper - lower))
recovery

# Values used in the text of the book
cov_glm <- recovery$coverage[recovery$model == "GLM, batches ignored"]
cov_glmm <- recovery$coverage[recovery$model == "GLMM, batch random"]

ggplot(results, aes(x = estimate, fill = model)) +
  geom_histogram(bins = 40, position = "identity", alpha = 0.55) +
  geom_vline(xintercept = 0.5, linetype = "dashed") +
  labs(x = "Estimated slope (logit per mg/L)", y = "Simulated tests", fill = NULL) +
  theme(legend.position = "bottom")

# ---- Generating code from a specification ----------------------------------

full <- read.csv("data/mortality.csv")
stopifnot(
  nrow(full) == 30,                                   # every beaker
  all(full$dead + full$alive == full$exposed),        # denominators
  all(table(full$batch, full$concentration) == 1)     # crossed design
)

# ---- AI inside RStudio -----------------------------------------------------

# Not run: needs an account with an AI provider (see the book).
# library(ellmer)
# chat <- chat_anthropic()          # or chat_openai(), chat_ollama(), ...
# spec <- paste(readLines("analysis-spec.md"), collapse = "\n")
# code <- paste(readLines("analysis.R"), collapse = "\n")
# chat$chat(paste(
#   "Compare the specification and the R script below line by line.",
#   "List every discrepancy with the line, the sentence of the specification,",
#   "why it matters and an R check to confirm it. Do not rewrite the script.",
#   "\n\nSPECIFICATION:\n", spec, "\n\nSCRIPT:\n", code))
