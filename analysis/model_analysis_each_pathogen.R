#####################################################################
### model relationship between each non-influenza pathogen and influenza
#####################################################################

data_rphi <- read_csv("data/data_hic_all.csv")%>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = Age_Levels))

build_each_virus_subset <- function(data, included_codes, numerator_col, prop_col, size_col) {
  data %>%
    # Keep only studies that tested the virus used in this panel.
    filter(Viruses_Included %in% included_codes) %>%
    filter((.data[[numerator_col]] + IFV_Total) > 0) %>%
    mutate(
      # Recompute the virus-vs-influenza proportion within the filtered subset.
      !!prop_col := .data[[numerator_col]] / (.data[[numerator_col]] + IFV_Total),
      !!size_col := .data[[numerator_col]] + IFV_Total
    )
}

build_forest_table <- function(fit_summary) {
  data.frame(
    Age_Category = Age_Levels,
    Estimate = fit_summary[, 1],
    Error = fit_summary[, 2]
  ) %>%
    mutate(
      Upper = Estimate + 1.96 * Error,
      Lower = Estimate - 1.96 * Error,
      Estimate = exp(Estimate),
      Upper = exp(Upper),
      Lower = exp(Lower)
    ) %>%
    select(Age_Category, Estimate, Upper, Lower)
}

format_forest_table <- function(out) {
  out[1, ] <- c("Infant", 1, 1, 1)
  out$` ` <- paste(rep(" ", 30), collapse = " ")

  out %>%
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
}

build_absprop_overlay <- function(data, numerator_col, denominator_col) {
  fit <- glmer(
    reformulate(
      c("0 + Age_Category", "(1 | Study_ID)"),
      response = paste0("cbind(", numerator_col, ", ", denominator_col, ")")
    ),
    family = "binomial",
    data = data
  )

  coef_tbl <- summary(fit)$coefficients

  data.frame(
    Age_Category = Age_Levels,
    Estimate = coef_tbl[, 1],
    Error = coef_tbl[, 2]
  ) %>%
    mutate(
      Upper = plogis(Estimate + 1.96 * Error),
      Lower = plogis(Estimate - 1.96 * Error),
      Estimate = plogis(Estimate)
    ) %>%
    select(Age_Category, Estimate, Upper, Lower)
}

build_absprop_panel <- function(data, prop_col, size_col, title_text, y_text, overlay_data) {
  ggplot(
    data,
    aes(
      x = Age_Category,
      y = .data[[prop_col]]
    )
  ) +
    geom_jitter(
      aes(size = .data[[size_col]]),
      width = 0.35,
      height = 0,
      alpha = 0.75,
      fill = "gray30",
      col = "gray30"
    ) +
    geom_point(
      data = overlay_data,
      aes(x = Age_Category, y = Estimate),
      inherit.aes = FALSE,
      size = 1.8,
      col = "red3"
    ) +
    geom_errorbar(
      data = overlay_data,
      aes(x = Age_Category, ymin = Lower, ymax = Upper),
      inherit.aes = FALSE,
      col = "red3",
      width = 0.20,
      linewidth = 0.50
    ) +
    scale_y_continuous(limits = c(0, 1)) +
    scale_size_continuous(
      range = c(0.8, 2.8),
      breaks = c(1000, 5000, 10000),
      labels = scales::label_comma()
    ) +
    labs(
      title = title_text,
      x = "Age Category",
      y = y_text,
      size = "Number of positive cases"
    ) +
    theme_minimal(base_size = 12) +
    th +
    theme(
      plot.title = element_text(face = "bold", size = 12),
      axis.text.x = element_text(angle = 30, hjust = 1, size = 9),
      axis.text.y = element_text(size = 10),
      axis.title.x = element_text(size = 10),
      axis.title.y = element_text(size = 8, lineheight = 0.92, margin = margin(r = 4)),
      legend.title = element_text(size = 9),
      legend.text = element_text(size = 9),
      legend.box.spacing = unit(2.0, "pt"),
      legend.margin = margin(0, 0, 0, 0),
      legend.spacing.x = unit(2, "pt"),
      legend.direction = "horizontal",
      plot.margin = margin(2, 6, 10, 6)
    ) +
    guides(
      size = guide_legend(
        title.position = "left",
        nrow = 1,
        byrow = TRUE
      )
    )
}

#####################################################################
### RSV
#####################################################################

data_rsv <- build_each_virus_subset(
  data = data_rphi,
  included_codes = c("RPI", "RHI", "RI", "RPHI"),
  numerator_col = "RSV_Total",
  prop_col = "RSV_prop",
  size_col = "RSV_IFV"
)

# fit number of RSV out of number of RSV plus influenza, where the outcome is the proportion of cases that are positive on the logit scale (i.e. log odds)
fit_rsv <- glmer(cbind(RSV_Total, IFV_Total) ~ Age_Category + (1 | Study_ID),
                 family = "binomial",
                 data = data_rsv)

summary(fit_rsv)

p <- summary(fit_rsv)$coefficients

out <- build_forest_table(p) %>%
  format_forest_table()

# Create the plot
p_RSV <- forestploter::forest(out[,c(1,5,6)],
                          est = out$Estimate,
                          lower = out$Lower,
                          upper = out$Upper,
                          ci_column = 2,
                          ref_line = 1,
                          xlim = c(0,1.25),
                          ticks_at = c(0,0.25,0.5,0.75,1,1.25),
                          theme = tm)

g_RSV <- insert_text(p_RSV,
                 text = "RSV relative to Influenza",
                 col = 1,
                 part = "header",
                 gp = gpar(fontface = "bold", fontsize = 16))

g_RSV <- edit_plot(g_RSV, col = 1,
               part= "header",
               which = c("text"),
               hjust = unit(0, "npc"),
               vjust = unit(0,"npc"),
               x = unit(0, "npc"))

# Add underline at the bottom of the header
g_RSV <- add_border(g_RSV, part = "header", row = 1:2, where = "bottom", gp = gpar(lwd = 0.5))

g_RSV

#####################################################################
### PIV
#####################################################################

data_piv <- build_each_virus_subset(
  data = data_rphi,
  included_codes = c("PHI", "RPI", "PI", "RPHI"),
  numerator_col = "PIV_Total",
  prop_col = "PIV_prop",
  size_col = "PIV_IFV"
)

fit_piv <- glmer(cbind(PIV_Total, IFV_Total) ~ Age_Category + (1 | Study_ID),
                 family = "binomial",
                 data = data_piv)

p <- summary(fit_piv)$coefficients

out <- build_forest_table(p) %>%
  format_forest_table()

# Create the plot
p_piv <- forestploter::forest(out[,c(1,5,6)],
                          est = out$Estimate,
                          lower = out$Lower,
                          upper = out$Upper,
                          ci_column = 2,
                          ref_line = 1,
                          xlim = c(0,1.25),
                          ticks_at = c(0,0.25,0.5,0.75,1,1.25),
                          theme = tm)

g_piv <- insert_text(p_piv,
                 text = "PIV relative to Influenza",
                 col = 1,
                 part = "header",
                 gp = gpar(fontface = "bold", fontsize = 16))

g_piv <- edit_plot(g_piv, col = 1,
               part= "header",
               which = c("text"),
               hjust = unit(0, "npc"),
               vjust = unit(0,"npc"),
               x = unit(0, "npc"))

# Add underline at the bottom of the header
g_piv <- add_border(g_piv, part = "header", row = 1:2, where = "bottom", gp = gpar(lwd = 0.5))

#####################################################################
### hMPV
#####################################################################

data_hmpv <- build_each_virus_subset(
  data = data_rphi,
  included_codes = c("PHI", "RHI", "HI", "RPHI"),
  numerator_col = "hMPV",
  prop_col = "hMPV_prop",
  size_col = "hMPV_IFV"
)

fit_hmpv <- glmer(cbind(hMPV, IFV_Total) ~ Age_Category + (1 | Study_ID),
                  family = "binomial",
                  data = data_hmpv)

summary(fit_hmpv)

p <- summary(fit_hmpv)$coefficients

out <- build_forest_table(p) %>%
  format_forest_table()

# Create the plot
p_hmpv <- forestploter::forest(out[,c(1,5,6)],
                          est = out$Estimate,
                          lower = out$Lower,
                          upper = out$Upper,
                          ci_column = 2,
                          ref_line = 1,
                          xlim = c(0,1.25),
                          ticks_at = c(0,0.25,0.5,0.75,1,1.25),
                          theme = tm)

# # Insert text at the top
g_hmpv <- insert_text(p_hmpv,
                 text = "hMPV relative to Influenza",
                 col = 1,
                 part = "header",
                 gp = gpar(fontface = "bold", fontsize = 16))

g_hmpv <- edit_plot(g_hmpv, col = 1,
               part= "header",
               which = c("text"),
               hjust = unit(0, "npc"),
               vjust = unit(0,"npc"),
               x = unit(0, "npc"))

# Add underline at the bottom of the header
g_hmpv <- add_border(g_hmpv, part = "header", row = 1:2, where = "bottom", gp = gpar(lwd = 0.5))

g_hmpv

#####################################################################
### Combine plots
#####################################################################

ggarrange(g_RSV, g_piv, g_hmpv, ncol = 1)
ggsave("figures/each_virus_forestplot.png", height = 8, width = 6)
ggsave("figures/Fig4.png", height = 8, width = 6)

#####################################################################
### Absolute proportion scatter plots for each pathogen
#####################################################################

# Fit age-specific absolute proportions for the filtered scatter panels.
rsv_overlay <- build_absprop_overlay(data_rsv, "RSV_Total", "IFV_Total")
piv_overlay <- build_absprop_overlay(data_piv, "PIV_Total", "IFV_Total")
hmpv_overlay <- build_absprop_overlay(data_hmpv, "hMPV", "IFV_Total")

model_fit_each_virus_absprop_main <- bind_rows(
  hmpv_overlay %>% mutate(Section = "C", Measure = "hMPV"),
  piv_overlay %>% mutate(Section = "C", Measure = "PIV"),
  rsv_overlay %>% mutate(Section = "C", Measure = "RSV")
) %>%
  select(Section, Measure, Age_Category, Estimate, Lower, Upper)

write_csv(model_fit_each_virus_absprop_main, "data/model_fit_each_virus_absprop_main.csv")

p_rsv_absprop <- build_absprop_panel(
  data = data_rsv,
  prop_col = "RSV_prop",
  size_col = "RSV_IFV",
  title_text = "RSV relative to Influenza",
  y_text = "Proportion of cases\nthat are target virus",
  overlay_data = rsv_overlay
)

p_piv_absprop <- build_absprop_panel(
  data = data_piv,
  prop_col = "PIV_prop",
  size_col = "PIV_IFV",
  title_text = "PIV relative to Influenza",
  y_text = "Proportion of cases\nthat are target virus",
  overlay_data = piv_overlay
)

p_hmpv_absprop <- build_absprop_panel(
  data = data_hmpv,
  prop_col = "hMPV_prop",
  size_col = "hMPV_IFV",
  title_text = "hMPV relative to Influenza",
  y_text = "Proportion of cases\nthat are target virus",
  overlay_data = hmpv_overlay
)

each_virus_absprop_ABC <- ggarrange(
  p_rsv_absprop,
  p_piv_absprop,
  p_hmpv_absprop,
  ncol = 1,
  common.legend = TRUE,
  legend = "bottom",
  align = "v"
)

ggsave(
  "figures/each_virus_absprop_ABC.png",
  each_virus_absprop_ABC,
  height = 7.7,
  width = 4.5,
  dpi = 300,
  bg = "white"
)

ggsave(
  "figures/FigS3.png",
  each_virus_absprop_ABC,
  height = 7.7,
  width = 4.5,
  dpi = 300,
  bg = "white"
)

# OPTIONAL: combine the forest plots and scatter into combined figure
# set to 1 for combined
stitch_each_pathogen_figures <- 0

if (stitch_each_pathogen_figures == 1) {
  img_forest <- image_read("figures/each_virus_forestplot.png")
  img_absprop <- image_read("figures/each_virus_absprop_ABC.png")

  img_forest <- image_trim(image_background(img_forest, "white", flatten = TRUE))
  img_absprop <- image_trim(image_background(img_absprop, "white", flatten = TRUE))

  # Shrink the forest figure slightly so the two columns feel more balanced.
  img_forest <- image_resize(img_forest, geometry = "88%")

  # Match heights and top-align the two saved figures.
  target_h <- max(image_info(img_forest)$height, image_info(img_absprop)$height)

  img_forest <- image_extent(
    img_forest,
    geometry = paste0(image_info(img_forest)$width, "x", target_h),
    gravity = "north",
    color = "white"
  )

  img_absprop <- image_extent(
    img_absprop,
    geometry = paste0(image_info(img_absprop)$width, "x", target_h),
    gravity = "north",
    color = "white"
  )

  gap <- image_blank(width = 28, height = target_h, color = "white")
  img_combined <- image_append(c(img_forest, gap, img_absprop), stack = FALSE)

  image_write(
    img_combined,
    "figures/each_virus_forest_and_absprop_combined.png",
    format = "png"
  )
}
