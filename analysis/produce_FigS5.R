# overlay the 0-5 results as well but remove the datapoints
result05 <- read_csv("data/model_fit_absolute_main_test.csv") %>%
  mutate(Dataset = "Combined child < 5") %>%
  select(Estimate, Upper, Lower, Dataset, Age_Category)

out_absolute <- readRDS("data/model_fit_out_absolute.rds")

data <- out_absolute %>% mutate(Dataset = "Main") %>%
  select(Estimate, Upper, Lower, Dataset, Age_Category) %>%
  rbind(result05) %>%
  mutate(Age_Category = factor(Age_Category, levels = c("Infant", "Toddler", "Preschooler", "Child < 5", "Child", "Adult", "Older Adult")))

pd <- position_dodge(width = 0.2)

comparison_plot <- ggplot() + geom_point(data = data, aes(x = Age_Category, y = Estimate, col = Dataset), size = 3, position = pd) +
  geom_errorbar(data = data, aes(x = Age_Category, ymin = Lower, ymax= Upper, col = Dataset), width= 0.3, position = pd)+
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1)) +
  th +
  labs(x = "Age Category",
       y = "Proportion of total cases\nthat are non-influenza") +
  scale_y_continuous(
    # labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1)
  ) +
  scale_color_manual(values = c("dodgerblue3", "red3"))

comparison_plot
saveRDS(comparison_plot, "figures/comparison_child_u5.rds")


p2 <- readRDS("figures/proportion_nonIFV_combined_cols_test.rds")
comparison_plot <- readRDS("figures/comparison_child_u5.rds")

blank_plot <- ggplot() + theme_void()
ggarrange(p2, ggarrange(comparison_plot, blank_plot, nrow = 1, widths = c(1,0.2)), nrow = 2,  widths = c(1, 0.6), heights = c(1, 0.8), labels = c("A", "B"))

ggsave("figures/comparison_plot_group_childu5.png", height = 13, width = 13)
ggsave("figures/FigS5.png", height = 13, width = 13)
