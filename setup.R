library(tidyverse)
library(dplyr)
library(tidyr)
library(ggplot2)
library(lme4)
library(forestploter)
library(grid)

tm <- forest_theme(base_size = 12,
                   refline_col = "darkred",
                   arrow_type = "closed",
                   footnote_gp = gpar(col = "blue", cex = 0.6),
                   # Graphical parameters of diamond shaped summary CI
                   summary_fill = "#006400",
                   summary_col = "#006400")

Age_Levels <- c(
  "Infant",
  "Infant Toddler",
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
