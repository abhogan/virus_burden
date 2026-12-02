
source("R/setup.R")

# Create a stacked A+B figure that overlays OG and HOSP model outputs.

# repeated code block from other scripts to make script run by itself
## Important: if changing model/code, change here as well ##

make_model_outputs <- function(input_csv) {
  data_rphi <- read_csv(input_csv) %>%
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
  ))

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

  # Infant category is plotted as reference = 1.
  out[1, ] <- c("Infant", 1, 1, 1)
  out <- out %>%
    mutate(
      Estimate = as.numeric(Estimate),
      Lower = as.numeric(Lower),
      Upper = as.numeric(Upper),
      Age_Category = factor(Age_Category, levels = Age_Levels)
    )

  fit_4virus_absolute <- glmer(
    cbind(nonIFV_Total, IFV_Total) ~ 0 + Age_Category + (1 | Study_ID),
    family = "binomial",
    data = data_rphi,
    control = glmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 1e5)
  ))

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
      Lower = plogis(Lower),
      Age_Category = factor(Age_Category, levels = Age_Levels)
    ) %>%
    select(Age_Category, Estimate, Upper, Lower)

  list(data = data_rphi, forest = out, absolute = out_absolute)
}

og <- make_model_outputs("data/data_hic_RPHI.csv")
hosp <- make_model_outputs("data/data_hic_hosp.csv")

# Match prepare_data.R hospitalised definition:
# filter non hosp data
non_hosp_data <- og$data %>%
  filter(is.na(Severity) | !(Severity %in% c("HOS-RI", "ICU-RI", "ED-RI", "ED-RI-ADM")))

# Combine series so dodging can place groups side-by-side.
fit_points_data <- bind_rows(
  non_hosp_data %>% mutate(Series = "Non-hospitalised data"),
  hosp$data %>% mutate(Series = "Hospitalised data")
)

model_fit_overlay <- bind_rows(
  og$absolute %>% mutate(Series = "Medically-attended disease model fit"),
  hosp$absolute %>% mutate(Series = "Hospitalised model fit")
)

# Panel A: HOSP only data forest plot
forest_hosp <- hosp$forest
forest_hosp$` ` <- paste(rep(" ", 30), collapse = " ")
forest_hosp <- forest_hosp %>%
  mutate(
    `OR [95% CI]` = if_else(
      Estimate == 1,
      "Reference",
      paste0(round(Estimate, 2), " [", round(Lower, 2), ", ", round(Upper, 2), "]")
    )
  ) %>%
  rename(`Age Category` = Age_Category)

forest_panel <- forestploter::forest(
  forest_hosp[, c(1, 5, 6)],
  est = forest_hosp$Estimate,
  lower = forest_hosp$Lower,
  upper = forest_hosp$Upper,
  ci_column = 2,
  ref_line = 1,
  xlim = c(0, 1),
  ticks_at = c(0, 0.25, 0.5, 0.75, 1),
  theme = tm
)

# Panel B: overlaid model fit chart (OG + HOSP data and model estimates)
fit_panel <- ggplot() +
  geom_point(
    data = fit_points_data,
    aes(
      x = Age_Category,
      y = nonIFV_Total / Combined_Total,
      size = Combined_Total,
      color = Series,
      group = Series
    ),
    alpha = 0.75,
    position = position_jitterdodge(
      dodge.width = 0.46,
      jitter.width = 0.11,
      jitter.height = 0
    ),
    show.legend = TRUE
  ) +
  geom_point(
    data = model_fit_overlay,
    aes(x = Age_Category, y = Estimate, color = Series, group = Series),
    size = 1.5,
    alpha = 0.85,
    position = position_dodge(width = 0.46)
  ) +
  geom_errorbar(
    data = model_fit_overlay,
    aes(x = Age_Category, ymin = Lower, ymax = Upper, color = Series, group = Series),
    width = 0.24,
    linewidth = 0.55,
    position = position_dodge(width = 0.46)
  ) +
  scale_color_manual(
    values = c(
      "Non-hospitalised data" = "gray35",
      "Hospitalised data" = "#8AA8C4",
      "Medically-attended disease model fit" = "red3",
      "Hospitalised model fit" = "blue1"
    ),
    breaks = c(
      "Non-hospitalised data",
      "Hospitalised data",
      "Medically-attended disease model fit",
      "Hospitalised model fit"
    ),
    labels = c(
      "Non-hospitalised\ndata",
      "Hospitalised\ndata",
      "Medically-attended \ndata model fit",
      "Hospitalised\nmodel fit"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 1.02),
    breaks = c(0, 0.25, 0.5, 0.75, 1.0),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  scale_size_continuous(range = c(0.9, 3.6)) +
  labs(
    x = "Age category",
    y = "Proportion non-influenza \namong total positives",
    color = NULL,
    size = "Number of\npositive cases"
  ) +
  th +
  theme(
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12),
    axis.text.x = element_text(size = 12, angle = 30, hjust = 1),
    axis.text.y = element_text(size = 12),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 9),
    legend.position = "right",
    legend.box.spacing = unit(2.2, "pt"),
    legend.margin = margin(0, 0, 0, 0),
    legend.spacing.x = unit(2, "pt"),
    legend.spacing.y = unit(7, "pt"),
    legend.key.height = unit(14, "pt")
  ) +
  guides(
    size = guide_legend(order = 1),
    color = guide_legend(order = 2, override.aes = list(alpha = 1, size = 2.5))
  )

# ----controls for resizing ----
forest_w <- 16.4
forest_h <- 13
fit_w <- 6.5
fit_h <- 3.5
dpi_out <- 600

# space between top and bottom stacked panels.
vertical_gap_px <- 90

# Panel label font size and offset
panel_label_size <- 130
panel_label_offset <- "+18+10"

ggsave(
  "figures/.tmp_forest_panel_stacked_overlay.png",
  ggplotify::as.ggplot(forest_panel),
  width = forest_w,
  height = forest_h,
  dpi = dpi_out,
  bg = "white"
)

ggsave(
  "figures/.tmp_fit_panel_stacked_overlay.png",
  fit_panel,
  width = fit_w,
  height = fit_h,
  dpi = dpi_out,
  bg = "white"
)

imgA <- image_read("figures/.tmp_forest_panel_stacked_overlay.png")
imgB <- image_read("figures/.tmp_fit_panel_stacked_overlay.png")

imgA <- image_trim(image_background(imgA, "white", flatten = TRUE))
imgB <- image_trim(image_background(imgB, "white", flatten = TRUE))

target_w <- max(image_info(imgA)$width, image_info(imgB)$width)

format_panel <- function(img, label, target_w) {
  padded <- image_extent(
    img,
    geometry = paste0(image_info(img)$width, "x", image_info(img)$height + 55),
    gravity = "south",
    color = "white"
  )

  padded %>%
    image_extent(
      geometry = paste0(target_w, "x", image_info(.)$height),
      gravity = "center",
      color = "white"
    ) %>%
    image_border(color = "white", geometry = "10x6") %>%
    image_annotate(
      label,
      size = panel_label_size,
      color = "black",
      font = "sans",
      location = panel_label_offset,
      gravity = "northwest"
    )
}

imgA <- format_panel(imgA, "A", target_w)
imgB <- format_panel(imgB, "B", target_w)

v_gap <- image_blank(width = target_w, height = vertical_gap_px, color = "white")
combined <- image_append(c(imgA, v_gap, imgB), stack = TRUE)

image_write(combined, "figures/Figure_combined_stacked_overlay.png", format = "png")
image_write(combined, "figures/FigS2.png", format = "png")

file.remove(
  "figures/.tmp_forest_panel_stacked_overlay.png",
  "figures/.tmp_fit_panel_stacked_overlay.png"
)
