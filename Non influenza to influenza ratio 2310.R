library(dplyr)
library(ggplot2)

virus2 <- read.csv("Final Included_23.10.csv")

# Clean data
virus_clean2 <- virus2 %>%
  mutate(
    `non.IFV.IFV` = suppressWarnings(as.numeric(`non.IFV.IFV`)),
    `Total.positives` = suppressWarnings(as.numeric(`Total.positives`)),
    `PIV` = suppressWarnings(as.numeric(`PIV`)),
    `Age.Category` = factor(
      `Age.Category`,
      levels = c("Infant", "Toddler", "Preschooler", "Child", "Adult", "Older adult")
    )
  ) %>%
  filter(!is.na(`non.IFV.IFV`),
         !is.na(`PIV`))

# Plot one graph by age category
ggplot(virus_clean2, aes(x = Age.Category, y = non.IFV.IFV)) +
  geom_jitter(
    aes(
      colour = Author..Year.,
      size = Total.positives
    ),
    width = 0.2,
    alpha = 0.8
  ) +
  labs(
    title = "Non-influenza : Influenza hospital detection ratio by age group",
    x = "Age Category",
    y = "Ratio (log10)",
    color = "Author (Year)",
    size = "Total Positive Cases"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.title = element_text(size = 13),
    legend.text = element_text(size = 11),
    plot.title = element_text(size = 18, hjust = 0.5),
    panel.border = element_rect(color = "black", fill = NA, size = 0.5)
  ) +
  scale_y_continuous(
    trans = "log10",
    breaks = c(0.1, 0.5, 1, 2, 5, 10, 20, 50, 100),
    labels = scales::label_number()
  ) +
  scale_size_continuous(range = c(2, 10)) +
  guides(
    color = guide_legend(order = 1, override.aes = list(size = 6)),
    size = guide_legend(order = 2)
  )


##### model fitting starts here #####

library(lme4)

# fit ratio between non-IFV and IFV. Note here, the ratio is the outputs, and I am assigning the weights as the total positives
fit <- lmer(non.IFV.IFV ~ 0 + Age.Category + (1 |  Author..Year.), data = virus_clean2,
            REML = T,
            weights = Total.positives)

summary(fit)

# fit number of RSV out of number of total total positives where the outcome is the proportion of cases that are positive on the logit scale (i.e. log odds) (have I done this correctly? Yes)
fit2 <- glmer(cbind(RSV, Total.positives) ~ Age.Category + (1 | Author..Year.),
             family = "binomial",
             data = virus_clean2)

summary(fit2)
# Note these estimates are all on the logit scale. I could take the exp of each estimate which would be the odds ratio. It is telling us that there are lower odds of it being rsv in all other age groups and that this is significant

exp(-0.37075)
# ie the odds of an RSV test being positive are 0.7 in toddlers compared to infants

predict(fit2, type = "response")


# this is the mdoelled estimate of each datapoint

# or could use the predict function and specify newdata, and give it the combination of values for the age categories that we want (re.form = NA???)

# option 3: fit number of non-influenza out of total positives (where total is non-influenza + influenza)
fit3 <- glmer(cbind(non.IFV, Total.positives) ~ Age.Category + (1 | Author..Year.),
              family = "binomial",
              data = virus_clean2)
AIC(fit3)
summary(fit3)

predict(fit3)

# could show a forest plot - plot of odds ratios from each study, and then pooled estimate of odds ratio?
