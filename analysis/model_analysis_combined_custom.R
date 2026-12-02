if (!exists("Age_Levels")) {
  source("R/setup.R")
}

# Custom combined A+B figure

data_rphi <- read_csv("data/data_hic_RPHI.csv") %>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = Age_Levels
    )
  )

fit_4virus <- glmer(
  cbind(nonIFV_Total, IFV_Total) ~ Age_Category + (1 | Study_ID),
  family = "binomial",
  data = data_rphi,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 1e5)
  )
)

p <- summary(fit_4virus)$coefficients
out <- data.frame(
  Age_Category = Age_Levels,
  Estimate = p[, 1],
  Error = p[, 2]
) %>%
  mutate(
    Upper = Estimate + 1.96 * Error,
    Lower = Estimate - 1.96 * Error,
    Estimate = exp(Estimate),
    Upper = exp(Upper),
    Lower = exp(Lower)
  ) %>%
  select(Age_Category, Estimate, Upper, Lower)

fit_4virus_absolute <- glmer(
  cbind(nonIFV_Total, IFV_Total) ~ 0 + Age_Category + (1 | Study_ID),
  family = "binomial",
  data = data_rphi
)

p_abs <- summary(fit_4virus_absolute)$coefficients
out_absolute <- data.frame(
  Age_Category = Age_Levels,
  Estimate = p_abs[, 1],
  Error = p_abs[, 2]
) %>%
  mutate(
    Upper = Estimate + 1.96 * Error,
    Lower = Estimate - 1.96 * Error,
    Estimate = plogis(Estimate),
    Upper = plogis(Upper),
    Lower = plogis(Lower)
  ) %>%
  select(Age_Category, Estimate, Upper, Lower) %>%
  mutate(
    nonIFV_Total = 0,
    Combined_Total = 1
  )

p1 <- readRDS("figures/proportion_nonIFV_combined.rds")

out[1, ] <- c("Infant", 1, 1, 1)
out$` ` <- paste(rep(" ", 18), collapse = " ")
out <- out %>%
  mutate(
    Estimate = as.numeric(Estimate),
    Lower = as.numeric(Lower),
    Upper = as.numeric(Upper)
  ) %>%
  mutate(
    `OR [95% CI]` = if_else(
      Estimate == 1,
      "Reference",
      paste0(round(Estimate, 2), " [", round(Lower, 2), ", ", round(Upper, 2), "]")
    )
  ) %>%
  rename(`Age Category` = Age_Category)

forestplot_main_plot <- forestploter::forest(
  out[, c(1, 5, 6)],
  est = out$Estimate,
  lower = out$Lower,
  upper = out$Upper,
  ci_column = 2,
  ref_line = 1,
  xlim = c(0, 1),
  ticks_at = c(0, 0.25, 0.5, 0.75, 1),
  theme = tm
)

ggsave(
  "figures/.tmp_forest_panel_custom.png",
  ggplotify::as.ggplot(forestplot_main_plot),
  width = 15.2,
  height = 11.1,
  dpi = 600,
  bg = "white"
)

illustrate_model_fit_combined <- p1 +
  geom_point(
    data = out_absolute,
    aes(x = Age_Category, y = Estimate),
    size = 2.0,
    col = "red3"
  ) +
  geom_errorbar(
    data = out_absolute,
    aes(x = Age_Category, ymin = Lower, ymax = Upper),
    col = "red3",
    width = 0.24,
    linewidth = 0.55
  ) +
  scale_size_continuous(range = c(0.9, 3.6)) +
  labs(size = "Number of\npositive\ncases") +
  theme(
    axis.title.x = element_text(size = 17),
    axis.title.y = element_text(size = 17),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 14),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 12),
    legend.box.spacing = unit(2.5, "pt"),
    legend.margin = margin(0, 0, 0, 0),
    legend.spacing.x = unit(2, "pt")
  )

ggsave(
  "figures/.tmp_fit_panel_custom.png",
  illustrate_model_fit_combined,
  width = 6.5,
  height = 4.4,
  dpi = 600,
  bg = "white"
)

imgA <- image_read("figures/.tmp_forest_panel_custom.png")
imgB <- image_read("figures/.tmp_fit_panel_custom.png")

imgA <- image_trim(image_background(imgA, "white", flatten = TRUE))
imgB <- image_trim(image_background(imgB, "white", flatten = TRUE))

target_h <- max(image_info(imgA)$height, image_info(imgB)$height)

imgA <- image_extent(
  imgA,
  geometry = paste0(image_info(imgA)$width, "x", target_h),
  gravity = "center",
  color = "white"
)

imgB <- image_extent(
  imgB,
  geometry = paste0(image_info(imgB)$width, "x", target_h),
  gravity = "center",
  color = "white"
)

imgA <- image_border(imgA, color = "white", geometry = "4x4")
imgB <- image_border(imgB, color = "white", geometry = "5x4")
gap <- image_blank(width = 60, height = target_h, color = "white")
combined <- image_append(c(imgA, gap, imgB), stack = FALSE)

bottom_margin <- 180
combined <- image_extent(
  combined,
  geometry = paste0(image_info(combined)$width, "x", image_info(combined)$height + bottom_margin),
  gravity = "north",
  color = "white"
)

wA <- image_info(imgA)$width
wG <- image_info(gap)$width
wB <- image_info(imgB)$width
xA <- wA / 2
xB <- wA + wG + wB / 2
y <- target_h + 24

combined <- image_annotate(
  combined,
  "A",
  size = 150,
  color = "black",
  location = paste0("+", round(xA - 52), "+", round(y)),
  gravity = "northwest"
)

combined <- image_annotate(
  combined,
  "B",
  size = 150,
  color = "black",
  location = paste0("+", round(xB - 52), "+", round(y)),
  gravity = "northwest"
)

image_write(combined, "figures/Figure_combined_custom.png", format = "png")
file.remove("figures/.tmp_forest_panel_custom.png", "figures/.tmp_fit_panel_custom.png")
