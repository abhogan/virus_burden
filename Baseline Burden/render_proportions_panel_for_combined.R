source("R/setup.R")

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)

base_dir <- "Baseline Burden"
output_figures_dir <- file.path(base_dir, "figures")
dir.create(output_figures_dir, showWarnings = FALSE, recursive = TRUE)

output_png <- file.path(output_figures_dir, "proportions_for_combined.png")

df <- read_csv("data/data_hic_RPHI.csv", show_col_types = FALSE) %>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = Age_Levels
    )
  )

df_prop_long <- df %>%
  select(
    Study_ID, Age_Category, Combined_Total,
    RSV_prop, hMPV_prop, PIV_prop, IFV_prop
  ) %>%
  pivot_longer(
    cols = c(RSV_prop, hMPV_prop, PIV_prop, IFV_prop),
    names_to = "Virus",
    values_to = "Proportion"
  ) %>%
  mutate(
    Virus = recode(
      Virus,
      RSV_prop = "RSV",
      hMPV_prop = "hMPV",
      PIV_prop = "PIV",
      IFV_prop = "IFV"
    )
  )

p <- ggplot(df_prop_long, aes(x = Age_Category, y = Proportion)) +
  geom_jitter(
    aes(size = Combined_Total),
    width = 0.35,
    height = 0,
    alpha = 0.75,
    fill = "gray30",
    col = "gray30"
  ) +
  facet_wrap(~ Virus, nrow = 2) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1)
  ) +
  scale_size_continuous(range = c(1.4, 5.7)) +
  labs(
    x = "Age Category",
    y = "Proportion of detections",
    size = "Number of\npositive\ncases"
  ) +
  th +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1, size = 13),
    axis.text.y = element_text(size = 13),
    axis.title.x = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 13),
    strip.text = element_text(size = 13),
    plot.margin = margin(8, 8, 8, 8)
  )

ggsave(output_png, p, width = 13.2, height = 6, dpi = 300, bg = "white")

message("Saved: ", output_png)
