Age_Levels <- c(
  "Infant",
  "Toddler",
  "Preschooler",
  "Child",
  "Adult",
  "Older Adult"
)

data_rphi <- read_csv("data/data_hic_RPHI.csv")%>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = Age_Levels))

#####################################################################
# model relationship between aggregated non-influenza to influenza
fit_4virus <- glmer(cbind(nonIFV_Total, IFV_Total) ~ Age_Category + (1 | Study_ID),
                  family = "binomial",
                  data = data_rphi,
                  control = glmerControl(
                    optimizer = "bobyqa",
                    optCtrl = list(maxfun = 1e5)
                  ))

summary(fit_4virus)

#x <- data_rphi %>%
#  mutate(Age_Category = relevel(Age_Category, ref = "Toddler"))

#fit_4virus <- glmer(cbind(nonIFV_Total, IFV_Total) ~ Age_Category + (1 | Study_ID),
#      family = "binomial",
#      data = x)

p <- summary(fit_4virus)$coefficients

out <- data.frame(Age_Category = Age_Levels,
                  Estimate = (p[,1]),
                  Error = (p[,2])) %>%
  mutate(Upper = Estimate + 1.96*Error,
         Lower = Estimate - 1.96*Error,
         Estimate = exp(Estimate),
         Upper = exp(Upper),
         Lower = exp(Lower)) %>%
  select(Age_Category, Estimate, Upper, Lower)

fit_4virus_absolute <- glmer(cbind(nonIFV_Total, IFV_Total) ~ 0 + Age_Category + (1 | Study_ID),
                    family = "binomial",
                    data = data_rphi)

summary(fit_4virus_absolute)
p <- summary(fit_4virus_absolute)$coefficients

out_absolute <- data.frame(Age_Category = Age_Levels,
                  Estimate = (p[,1]),
                  Error = (p[,2])) %>%
  mutate(Upper = Estimate + 1.96*Error,
         Lower = Estimate - 1.96*Error,
         Estimate = plogis(Estimate),
         Upper = plogis(Upper),
         Lower = plogis(Lower))%>%
  select(Age_Category, Estimate, Upper, Lower) %>%
  mutate(nonIFV_Total = 0,
         Combined_Total = 1)

saveRDS(out_absolute, "data/model_fit_out_absolute.rds")

model_fit_absolute_main <- out_absolute %>%
  transmute(
    Section = "A",
    Measure = "Non-influenza",
    Age_Category,
    Estimate,
    Lower,
    Upper
  )

write_csv(model_fit_absolute_main, "data/model_fit_absolute_main.csv")

p1 <- readRDS("figures/proportion_nonIFV_combined.rds")

p2 <- p1 +
  geom_point(data = out_absolute, aes(x = Age_Category, y = Estimate), size = 3, col = "red3") +
  geom_errorbar(data = out_absolute, aes(x = Age_Category, ymin = Lower, ymax= Upper), col = "red3", width= 0.3)
p2

illustrate_model_fit <- p2
print(illustrate_model_fit)

ggsave("figures/illustrate_model_fit.png", illustrate_model_fit, height = 6, width = 10, dpi=300, bg="white")



out[1,] <- c("Infant", 1, 1, 1)

# determine width of CI plot column
out$` ` <- paste(rep(" ", 18), collapse = " ")

# format the OR and CI numbers column
out <- out %>%
  mutate(Estimate = as.numeric(Estimate),
         Lower = as.numeric(Lower),
         Upper = as.numeric(Upper)) %>%
  mutate(`OR [95% CI]` = if_else(Estimate == 1, "Reference",
                                 paste0( round(Estimate, 2)," [", round(Lower, 2), ", ", round(Upper, 2), "]" )))%>%
  rename(`Age Category` = Age_Category)

# Create the plot
forestplot_main_plot <- forestploter::forest(out[,c(1,5,6)],
                          est = out$Estimate,
                          lower = out$Lower,
                          upper = out$Upper,
                          ci_column = 2,
                          ref_line = 1,
                          xlim = c(0,1),
                          ticks_at = c(0,0.25,0.5,0.75,1),
                          theme = tm)

print(forestplot_main_plot)
ggsave("figures/forestplot_main.png", forestplot_main_plot, height = 6, width = 10, dpi=300, bg="white")

showfit <- predict(fit_4virus, type = "link", se.fit = TRUE)
showfit$upper = showfit$fit + 1.96*showfit$se.fit
showfit$lower = showfit$fit - 1.96*showfit$se.fit

showfit <- cbind(data_rphi, showfit) %>%
  arrange(Age_Category, fit) %>%
  mutate(rownum  = 1:71)

ages <- showfit$Age_Category
ages <- replace_consecutive_repeats_tbl(ages)

dat_reformat <- showfit %>%
  mutate(fit = plogis(fit),
         data = nonIFV_Total/Combined_Total) %>%
  pivot_longer(cols = c(fit, data))

ggplot(data = dat_reformat, aes(x= value, y = rownum)) +
  geom_point(aes(col = name)) +
  scale_color_manual(values = c("red3", "blue2")) +
  geom_errorbarh(aes(xmin = plogis(lower), xmax = plogis(upper)), col = "blue2") +
  labs(x = "probability",
       y = "observation (ordered)",
       col = "") +
  scale_y_continuous(breaks = c(1:71),
                     labels = ages, trans = "reverse") +
  theme(axis.text.x = element_text(size = 13),
        axis.text.y = element_text(size = 13)) +
  th

ggsave("figures/fit_data_points.png", height = 12, width = 10)
ggsave("figures/FigS4.png", height = 12, width = 10)

# ==========================================================
### Combine Forest Plot and Illustrate Model Fit ###
# ==========================================================
## Forest Plot Settings
ggsave(
  "figures/.tmp_forest_panel.png",
  ggplotify::as.ggplot(forestplot_main_plot),
  width = 14.8,
  height = 13,
  dpi = 600,
  bg = "white"
)

# Narrower legend for combined panel B
illustrate_model_fit_combined <- p1 +
  geom_point(data = out_absolute, aes(x = Age_Category, y = Estimate), size = 2.0, col = "red3") +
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
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 12),
    legend.box.spacing = unit(2.2, "pt"),
    legend.margin = margin(0, 0, 0, 0),
    legend.spacing.x = unit(2, "pt")
  )

# Model Fit Plot Settings
ggsave(
  "figures/.tmp_fit_panel.png",
  illustrate_model_fit_combined,
  width = 6.5,
  height = 3.5,
  dpi = 600,
  bg = "white"
)

# read updated plot settings
imgA <- image_read("figures/.tmp_forest_panel.png")
imgB <- image_read("figures/.tmp_fit_panel.png")


# Trim background & set to white
imgA <- image_trim(image_background(imgA, "white", flatten = TRUE))
imgB <- image_trim(image_background(imgB, "white", flatten = TRUE))

# create dimensions of comb plot
target_w <- max(image_info(imgA)$width, image_info(imgB)$width)
format_panel <- function(img, label, target_w) {
  img %>%
    image_extent(
      geometry = paste0(target_w, "x", image_info(.)$height),
      gravity = "center",
      color = "white"
    ) %>%
    image_border(color = "white", geometry = "10x10") %>%
    image_annotate(
      label,
      size = 130,
      color = "black",
      font = "sans",
      location = "+18+12",
      gravity = "northwest"
    )
}

imgA <- format_panel(imgA, "A", target_w)
imgB <- format_panel(imgB, "B", target_w)

#set gap between plots
v_gap <- image_blank(width = target_w, height = 50, color = "white")

# combine plots with gap in a vertical stack
combined <- image_append(c(imgA, v_gap, imgB), stack = TRUE)

# write new comb plot
image_write(combined, "figures/Figure_combined.png", format = "png")
image_write(combined, "figures/Fig3.png", format = "png")

# remove temp plots
file.remove("figures/.tmp_forest_panel.png", "figures/.tmp_fit_panel.png")

