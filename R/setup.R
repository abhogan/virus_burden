library(tidyverse)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggpubr)
library(lme4)
library(forestploter)
library(grid)
library(magick)

tm <- forest_theme(base_size = 12,
                   refline_col = "darkred",
                   arrow_type = "closed",
                   footnote_gp = gpar(col = "blue", cex = 0.6),
                   # Graphical parameters of diamond shaped summary CI
                   summary_fill = "#006400",
                   summary_col = "#006400")

cols1 <- c(
  "#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd",
  "#8c564b", "#e377c2", "#7f7f7f", "#bcbd22", "#17becf",
  "#393b79", "#637939", "#8c6d31", "#843c39", "#7b4173",
  "#5254a3", "#6b6ecf", "#9c9ede", "#8ca252", "#b5cf6b",
  "#cedb9c", "#bd9e39", "#e7ba52", "#e7cb94", "#ad494a",
  "#d6616b", "#e7969c", "#a55194", "#ce6dbd"
)


# Age_Levels <- c(
#   "Young Infant",
#   "Infant Toddler",
#   "Toddler",
#   "Preschooler",
#   "Child",
#   "Adult",
#   "Older Adult"
# )

Age_Levels <- c(
  "Infant",
  "Toddler",
  "Preschooler",
  "Child",
  "Adult",
  "Older Adult"
)

replace_consecutive_repeats_tbl <- function(x, empty = "") {
  tibble(x) |>
    mutate(out = if_else(x != lag(x, default = NA_character_) | row_number() == 1,
                         x, empty)) |>
    pull(out)
}

theme_set(theme_bw(base_size = 14))

th <- theme(strip.background = element_rect(fill = NA),
            panel.border = element_blank(),
            axis.line = element_line(),
            legend.text=element_text(size=16, hjust = 0),
            legend.title=element_text(size=16),
            axis.text=element_text(size=16),
            axis.title=element_text(size=18),
            strip.text = element_text(size = 14))
