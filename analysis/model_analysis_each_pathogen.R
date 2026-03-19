#####################################################################
### model relationship between each non-influenza pathogen and influenza
#####################################################################

data_rphi <- read_csv("data/data_hic_all.csv")%>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = Age_Levels))

#####################################################################
### RSV
#####################################################################

# fit number of RSV out of number of RSV plus influenza, where the outcome is the proportion of cases that are positive on the logit scale (i.e. log odds)
fit_rsv <- glmer(cbind(RSV_Total, IFV_Total) ~ Age_Category + (1 | Study_ID),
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
                                 paste0( round(Estimate, 2)," [", round(Lower, 2), ", ", round(Upper, 2), "]" )))%>%
  rename(`Age Category` = Age_Category)

# Create the plot
p_RSV <- forestploter::forest(out[,c(1,5,6)],
                          est = out$Estimate,
                          lower = out$Lower,
                          upper = out$Upper,
                          ci_column = 2,
                          ref_line = 1,
                          xlim = c(0,1.25),
                          ticks_at = c(0,0.25,0.5,0.75,1.25),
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

fit_piv <- glmer(cbind(PIV_Total, IFV_Total) ~ Age_Category + (1 | Study_ID),
                 family = "binomial",
                 data = data_rphi)

p <- summary(fit_piv)$coefficients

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
                                 paste0( round(Estimate, 2)," [", round(Lower, 2), ", ", round(Upper, 2), "]" )))%>%
  rename(`Age Category` = Age_Category)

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

fit_hmpv <- glmer(cbind(hMPV, IFV_Total) ~ Age_Category + (1 | Study_ID),
                  family = "binomial",
                  data = data_rphi)

summary(fit_hmpv)

p <- summary(fit_hmpv)$coefficients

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
                                 paste0( round(Estimate, 2)," [", round(Lower, 2), ", ", round(Upper, 2), "]" )))%>%
  rename(`Age Category` = Age_Category)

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
library(ggpubr)
ggarrange(g_RSV, g_piv, g_hmpv, ncol = 1)
ggsave("figures/each_virus_forestplot.png", height = 8, width = 6)

