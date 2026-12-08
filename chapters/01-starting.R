# Chapter 1. Starting with R
# Code of the chapter, in the order of the book.
# Open rbasics.Rproj and run this script line by line
# (Ctrl + Enter), reading the book alongside.

# Packages and shared settings of the book
source("R/_common.R")   # viridis colours, theme and print options

# ---- Installing R and RStudio ----------------------------------------------

# Figure of the book
panes <- data.frame(
  xmin = c(0, 0, 10.2, 10.2), xmax = c(10, 10, 18, 18),
  ymin = c(5.3, 0, 5.3, 0), ymax = c(10, 5.1, 10, 5.1),
  title = c("Editor (Source)", "Console | Terminal | Background jobs",
            "Environment | History | Connections",
            "Files | Plots | Packages | Help | Viewer"),
  text = c("Scripts (.R) and Quarto files (.qmd).\nWrite code here and run it with Ctrl + Enter.\nSave it: this is the record of your analysis.",
           "Console: where R runs each command and prints\nthe result (> is the prompt). Terminal: the\nsystem shell, for commands such as quarto render.",
           "Environment: the objects in memory\n(data frames, vectors, models),\nwith their size and type.",
           "Files: the folders of the project.\nPlots: the last figure. Help: the\nhelp pages opened with ?name."),
  fill = c("#FEF8F1", "#FFFFFF", "#F4F1F6", "#EEF5FC"))
ggplot(panes) +
  annotate("rect", xmin = 0, xmax = 18, ymin = 10.25, ymax = 11.1,
           fill = "#E9E6EC", colour = "grey40", linewidth = 0.3) +
  annotate("text", x = 0.3, y = 10.68, hjust = 0, size = 3.1,
           label = "File  Edit  Code  View  Session  Build  Tools  Help") +
  annotate("text", x = 17.7, y = 10.68, hjust = 1, size = 3.1, fontface = "bold",
           colour = "#440154", label = "Project: rbasics") +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = I(fill)),
            colour = "grey40", linewidth = 0.3) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymax - 0.65, ymax = ymax),
            fill = "#440154", colour = "grey40", linewidth = 0.3) +
  geom_text(aes(x = xmin + 0.25, y = ymax - 0.33, label = title),
            hjust = 0, colour = "white", size = 3, fontface = "bold") +
  geom_text(aes(x = xmin + 0.25, y = ymax - 0.95, label = text),
            hjust = 0, vjust = 1, size = 2.9, lineheight = 1.05, colour = "grey15") +
  annotate("text", x = 0.3, y = 1.4, hjust = 0, size = 3, family = "mono",
           label = "> height <- c(32, 41, 28, 36, 45)\n> mean(height)\n[1] 36.4", colour = "#440154") +
  annotate("text", x = 0.3, y = 6.9, hjust = 0, size = 3, family = "mono",
           label = "height <- c(32, 41, 28, 36, 45)\nmean(height)", colour = "#440154") +
  annotate("text", x = 10.45, y = 7.2, hjust = 0, size = 3, family = "mono",
           label = "height   num [1:5] 32 41 28 36 45", colour = "#440154") +
  coord_fixed(xlim = c(0, 18), ylim = c(0, 11.1), expand = FALSE) +
  theme_void()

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
