data_rphi <- read_csv("data/data_hic_RPHI.csv")%>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = Age_Levels))

#####################################################################
# model relationship between aggregated non-influenza to influenza
fit_4virus <- glmer(cbind(nonIFV_Total, IFV_Total) ~ Age_Category + (1 | Study_ID),
                  family = "binomial",
                  data = data_rphi)

summary(fit_4virus)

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

p1 <- readRDS("figures/proportion_nonIFV_combined.rds")

p2 <- p1 +
  geom_point(data = out_absolute, aes(x = Age_Category, y = Estimate), size = 3, col = "red3") +
  geom_errorbar(data = out_absolute, aes(x = Age_Category, ymin = Lower, ymax= Upper), col = "red3", width= 0.3)
p2

ggsave("figures/illustrate_model_fit.png", p2, height = 6, width = 10)

out[1,] <- c("Infant", 1, 1, 1)

# determine width of CI plot column
out$` ` <- paste(rep(" ", 30), collapse = " ")

# format the OR and CI numbers column
out <- out %>%
  mutate(Estimate = as.numeric(Estimate),
         Lower = as.numeric(Lower),
         Upper = as.numeric(Upper)) %>%
  mutate(`OR [95% CI]` = if_else(Estimate == 1, "Reference",
                                 paste0( round(Estimate, 2)," [", round(Lower, 2), ", ", round(Upper, 2), "]" )))%>%
  rename(`Age Category` = Age_Category)

# Create the plot
p <- forestploter::forest(out[,c(1,5,6)],
                          est = out$Estimate,
                          lower = out$Lower,
                          upper = out$Upper,
                          ci_column = 2,
                          ref_line = 1,
                          xlim = c(0,1),
                          ticks_at = c(0,0.25,0.5,0.75,1),
                          theme = tm)

p
ggsave("figures/forestplot_main.png", p, height = 6, width = 10)


showfit <- predict(fit_4virus, type = "link", se.fit = TRUE)
showfit$upper = showfit$fit + 1.96*showfit$se.fit
showfit$lower = showfit$fit - 1.96*showfit$se.fit

showfit <- cbind(data_rphi, showfit) %>%
  arrange(Age_Category, fit) %>%
  mutate(rownum  = 1:79)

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
  scale_y_continuous(breaks = c(1:79),
                     labels = ages, trans = "reverse") +
  theme(axis.text.x = element_text(size = 13),
        axis.text.y = element_text(size = 13)) +
  th

# ggplot(data = showfit, aes(x= nonIFV_Total/Combined_Total, y = rownum)) +
#   geom_point(col = 'red3') +
#   geom_point(aes(x = plogis(fit), y = rownum), col = "blue2") +
#   geom_errorbarh(aes(xmin = plogis(lower), xmax = plogis(upper)), col = "blue2") +
#   labs(x = "probability",
#        y = "observation (ordered)") +
#   scale_y_continuous(breaks = c(1:76),
#                      labels = ages, trans = "reverse") +
#   theme(axis.text.x = element_text(size = 13),
#         axis.text.y = element_text(size = 13)) +
#   th

ggsave("figures/fit_data_points.png", height = 12, width = 10)




#####################################################################
# sensitivity 1. if we broaden criteria to retain all studies with at least 2 viruses
# model relationship between each non-influenza to influenza - is it different?

#####################################################################
# sensitivity 2.
