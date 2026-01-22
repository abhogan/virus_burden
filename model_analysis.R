data_rphi <- read_csv("data_hic_RPHI.csv")%>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = Age_Levels
    )
  )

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
  mutate(rownum  = 1:76)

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
  scale_y_continuous(breaks = c(1:76),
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
# analysis 1. Retain only data where all 4 viruses are captured.

# model relationship between each non-influenza pathogen and influenza

# fit number of RSV out of number of RSV plus influenza, where the outcome is the proportion of cases that are positive on the logit scale (i.e. log odds) (have I done this correctly? Yes)
fit_rsv <- glmer(cbind(RSV_Total, RSV_IFV) ~ Age_Category + (1 | Study_ID),
                 family = "binomial",
                 data = data_rphi)

summary(fit_rsv)

p <- summary(fit_rsv)$coefficients

out <- data.frame(Age_Category = Age_Levels,
                  Estimate = (p[,1]),
                  Error = (p[,2])) %>%
  mutate(Upper = Estimate + 1.96*Error,
         Lower = Estimate - 1.96*Error,
         Estimate = exp(Estimate),
         Upper = exp(Upper),
         Lower = exp(Lower)) %>%
  select(Age_Category, Estimate, Upper, Lower)

out[1,] <- c("Infant", 1, 1, 1)

# determine width of CI plot column
out$` ` <- paste(rep(" ", 30), collapse = " ")

# format the OR and CI numbers column
out <- out %>%
  mutate(Estimate = as.numeric(Estimate),
         Lower = as.numeric(Lower),
         Upper = as.numeric(Upper)) %>%
  mutate(`OR [95% CI]` = if_else(Estimate == 1, "Reference",
                                 paste0( round(Estimate, 2)," [", round(Lower, 2), ", ", round(Upper, 2), "]" ))) %>%
  rename(`Age Category` = Age_Category)

# Create the plot
p <- forestploter::forest(out[,c(1,5,6)],
                          est = out$Estimate,
                          lower = out$Lower,
                          upper = out$Upper,
                          ci_column = 2,
                          # logical vector indicating which are the summary rows
                          #is_summary = pooled_vec,
                          ref_line = 1,
                          xlim = c(0,1.25),
                          ticks_at = c(0, 0.25, 0.5, 0.75, 1, 1.25),
                          theme = tm)

p

# # Insert text at the top
g <- insert_text(p,
                 text = "RSV:Influenza",
                 col = 1,
                 part = "header",
                 gp = gpar(fontface = "bold", fontsize = 16))
g <- edit_plot(g, col = 1,
               part= "header",
               which = c("text"),
               hjust = unit(0, "npc"),
               vjust = unit(0,"npc"),
               x = unit(0, "npc"))
g


# # Add underline at the bottom of the header
# g <- add_border(g, part = "header", row = 1:2, where = "bottom")
# g <- add_border(g, part = "header", row = 1, col = 2:3,
#                 gp = gpar(lwd = 0.5))
# g
# Note these estimates are all on the logit scale. I could take the exp of each estimate which would be the odds ratio. It is telling us that there are lower odds of it being rsv in all other age groups and that this is significant

exp(-0.26)
# ie the odds of a postive test being RSV versus something else are 0.77 in toddlers compared to infants

predict(fit_rsv, type = "response")
# this is the modelled estimate of each datapoint

# or could use the predict function and specify newdata, and give it the combination of values for the age categories that we want (re.form = NA???)


fit_piv <- glmer(cbind(PIV_Total, Combined_Total) ~ Age_Category + (1 | Study_ID),
                 family = "binomial",
                 data = data_rphi)

p <- summary(fit_piv)$coefficients


out <- data.frame(Age_Category = rownames(p),
                  Estimate = (p[,1]),
                  Error = (p[,2])) %>%
  mutate(Upper = Estimate + 1.96*Error,
         Lower = Estimate - 1.96*Error,
         Estimate = exp(Estimate),
         Upper = exp(Upper),
         Lower = exp(Lower)) %>%
  select(Age_Category, Estimate, Upper, Lower)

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
                          # logical vector indicating which are the summary rows
                          #is_summary = pooled_vec,
                          ref_line = 1,
                          # xlim = c(0, 2),
                          # ticks_at = c(0,0.5,1,1.5,2),
                          #x_trans = "log10",
                          xlim = c(1,7),
                          ticks_at = c(1,3,5,7),
                          theme = tm)

p

fit_hmpv <- glmer(cbind(hMPV, Combined_Total) ~ Age_Category + (1 | Study_ID),
                  family = "binomial",
                  data = data_rphi)

summary(fit_hmpv)

p <- summary(fit_hmpv)$coefficients


out <- data.frame(Age_Category = rownames(p),
                  Estimate = (p[,1]),
                  Error = (p[,2])) %>%
  mutate(Upper = Estimate + 1.96*Error,
         Lower = Estimate - 1.96*Error,
         Estimate = exp(Estimate),
         Upper = exp(Upper),
         Lower = exp(Lower)) %>%
  select(Age_Category, Estimate, Upper, Lower)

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
                          # logical vector indicating which are the summary rows
                          #is_summary = pooled_vec,
                          ref_line = 1,
                          # xlim = c(0, 2),
                          # ticks_at = c(0,0.5,1,1.5,2),
                          #x_trans = "log10",
                          xlim = c(0.8,4),
                          ticks_at = c(1,2,3,4),
                          theme = tm)

p

#####################################################################
# sensitivity 1. if we broaden criteria to retain all studies with at least 2 viruses
# model relationship between each non-influenza to influenza - is it different?

#####################################################################
# sensitivity 2.
