
Age_Levels <- c(
  "Child < 5",
  "Child",
  "Adult",
  "Older Adult"
)

df <- read_csv("data/data_hic_RPHI_test.csv") %>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = Age_Levels))

#####################################################################
# Produce figures
#####################################################################

#----- Plot: Proportionate hospital  burden of respiratory viruses by age group -----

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
      RSV_prop  = "RSV",
      hMPV_prop = "hMPV",
      PIV_prop  = "PIV",
      IFV_prop  = "IFV"
    )
  )

ggplot(df_prop_long, aes(x = Age_Category, y = Proportion)) +
  geom_jitter(
    aes(
      #colour = Study_ID,
      size = Combined_Total
    ),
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
  scale_size_continuous(range = c(1.5, 6)) +
  labs(
    #title = "Proportion of virus detections by age group in high-income countries",
    x = "Age Category",
    y = "Proportion of detections",
    #color = "Study ID",
    size = "Number of positive cases"
  ) +
  th +
  theme(    axis.text.x = element_text(angle = 30, hjust = 1),
  )

#----- Plot: proportion of total viruses that are non-influenza -----
p1 <- ggplot(df, aes(x = Age_Category, y = nonIFV_Total/Combined_Total)) +
  #geom_line(aes(group = Study_ID))+
  geom_jitter(
    aes(
      #colour = Study_ID,
      size = Combined_Total
    ),
    width = 0.35,
    height = 0,
    alpha = 0.75,
    fill = "gray30",
    col = "gray30"
  ) +
  # scale_y_continuous(
  #   trans = "log10",
  #   breaks = c(0.01, 0.1, 0.5, 1, 2, 5, 10, 20),
  #   labels = scales::label_number()
  # ) +
  scale_size_continuous(range = c(1.5, 6)) +
  labs(
    #title = "Non-influenza : influenza medically attended detections \nby age group in high-income countries",
    x = "Age Category",
    y = "Proportion of total cases\nthat are non-influenza",
    #color = "Study ID",
    size = "Number of positive cases"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1)) +
  th

p1

saveRDS(p1, "figures/proportion_nonIFV_combined_test.rds")

ggsave("figures/proportion_nonIFV_combined_test.png", height = 6, width = 11)

p2 <- ggplot(df, aes(x = Age_Category, y = nonIFV_Total/Combined_Total)) +
  geom_line(aes(group = Study_ID, col = Study_ID))+
  geom_point(
    aes(
      colour = Study_ID,
      size = Combined_Total
    ),
    width = 0.35,
    height = 0,
    alpha = 0.75
  ) +
  # scale_y_continuous(
  #   trans = "log10",
  #   breaks = c(0.01, 0.1, 0.5, 1, 2, 5, 10, 20),
  #   labels = scales::label_number()
  # ) +
  scale_size_continuous(range = c(1.5, 6)) +
  labs(
    #title = "Non-influenza : influenza medically attended detections \nby age group in high-income countries",
    x = "Age Category",
    y = "Proportion of total cases\nthat are non-influenza",
    color = "Study ID",
    size = "Number of positive cases"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1)) +
  th +
  scale_color_manual(values = cols1)

p2

saveRDS(p2, "figures/proportion_nonIFV_combined_cols_test.rds")
ggsave("figures/proportion_nonIFV_combined_cols_test.png", height = 6, width = 11)

comparison_plot <- readRDS("figures/comparison_child_u5.rds")
blank_plot <- ggplot() + theme_void()
ggarrange(p2, ggarrange(comparison_plot, blank_plot, nrow = 1, widths = c(1,0.2)), nrow = 2,  widths = c(1, 0.6), heights = c(1, 0.8), labels = c("A", "B"))

ggsave("figures/comparison_plot_group_childu5.png", height = 13, width = 13)
ggsave("figures/FigS5.png", height = 13, width = 13)
