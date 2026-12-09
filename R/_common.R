# Settings shared by every chapter of the book.
# Each chapter script runs source("R/_common.R") at the top.

# Messages, warnings and errors in English, as they appear in the book.
# Delete these lines if you prefer them in the language of your computer.
if (exists("Sys.setLanguage")) {
  invisible(Sys.setLanguage("en"))
} else {
  Sys.setenv(LANGUAGE = "en")
}

library(ggplot2)

options(
  digits = 3,
  width = 72,
  # Every ggplot without its own colour scale uses viridis
  ggplot2.discrete.colour   = function(...) scale_colour_viridis_d(..., end = 0.85),
  ggplot2.discrete.fill     = function(...) scale_fill_viridis_d(..., end = 0.85),
  ggplot2.continuous.colour = function(...) scale_colour_viridis_c(...),
  ggplot2.continuous.fill   = function(...) scale_fill_viridis_c(...),
  ggplot2.ordinal.colour    = function(...) scale_colour_viridis_d(..., end = 0.85),
  ggplot2.ordinal.fill      = function(...) scale_fill_viridis_d(..., end = 0.85)
)

# The figures of the book have no grid lines: a white panel with a thin
# frame, so that the data carry the ink.
theme_set(theme_bw(base_size = 11) +
            theme(panel.grid = element_blank(),
                  strip.background = element_rect(fill = "#F4F1F6",
                                                  colour = "grey20")))

# Reference tables of the book. In the book they are typeset; here they are
# printed as a data frame with readable column names.
#   data      a data frame
#   labels    named character vector: new column headers
#   decimals  named integer vector: decimals per numeric column
#   ...       other arguments of the book version (ignored here)
book_table <- function(data, labels = NULL, decimals = NULL, ...) {
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  for (col in names(decimals)) data[[col]] <- round(data[[col]], decimals[[col]])
  if (!is.null(labels)) {
    names(data)[match(names(labels), names(data))] <- unname(labels)
  }
  print(data, right = FALSE, row.names = FALSE)
  invisible(data)
}
