library(tidyverse)
library(dplyr)
library(tidyr)
library(ggplot2)

hic_burden <- read.csv("Virus Burden HIC.csv")
colnames(hic_burden)

#PLOTS FOR STUDIES WITH ALL 4 VIRUSES
df <- hic_burden %>%
  select(Study_ID, Author, Year, Age_Category, Viruses_Included, RSV._Comb, RSV_A, RSV_B, PIV_Comb, PIV1, PIV2, PIV3, PIV4, hMPV, IFV_Comb, IFVA, H1N1, H3N2, IFVB, IFV.C, RSV._Total, PIV_Total, IFV_Total) %>%
  # filter out rows that dont have an age category
  filter(!is.na(Age_Category) & Age_Category != "") %>%
  filter(Viruses_Included == "RPHI") %>%
  # sum across age groups 
group_by(Study_ID, Age_Category, Author, Year, Viruses_Included) %>%
  summarise(across(where(is.numeric), sum, na.rm = TRUE)) %>%
  ungroup() %>%
  filter(IFV_Total != 0) %>%

#calculate ratio between IFV and non-IFV viruses
  mutate(
    hMPV_IFV_ratio   = hMPV / IFV_Total,
    RSV_IFV_ratio    = RSV._Total / IFV_Total,
    PIV_IFV_ratio    = PIV_Total / IFV_Total
  ) %>%

#calculate total number of positives
mutate(
  Combined_Total = hMPV + IFV_Total + RSV._Total + PIV_Total
) 

# Calculate non-IFV total and calculate ratio
df <- df %>%
  mutate(
    nonIFV_Total = RSV._Total + PIV_Total + hMPV,
    nonIFV_IFV_ratio = nonIFV_Total / IFV_Total
  )

df <- df %>%
  mutate(
    Age_Category = stringi::stri_replace_all_regex(
      Age_Category,
      "\\p{Z}+",   # all unicode spaces
      " "
    ),
    Age_Category = str_trim(Age_Category),
    Age_Category = str_to_title(Age_Category)
  )

df <- df %>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = c(
        "Infant",
        "Toddler",
        "Infant Toddler",
        "Preschooler",
        "Child",
        "Adult",
        "Older Adult"
      )
    )
  )


#convert to long form
df_long <- df %>%
  select(
    Study_ID, Author, Year, Age_Category, Combined_Total,
    hMPV_IFV_ratio, RSV_IFV_ratio, PIV_IFV_ratio
  ) %>%
  pivot_longer(
    cols = c(hMPV_IFV_ratio, RSV_IFV_ratio, PIV_IFV_ratio),
    names_to = "Virus",
    values_to = "Ratio"
  ) %>%
  mutate(
    Virus = recode(
      Virus,
      hMPV_IFV_ratio = "hMPV",
      RSV_IFV_ratio  = "RSV",
      PIV_IFV_ratio  = "PIV"
    ),
    Author_Year = paste0(Author, " (", Year, ")"))



#----- Plot: ratio between non-influenza viruses(separate) and influenza -----
ggplot(df_long, aes(x = Age_Category, y = Ratio)) +
  geom_jitter(
    aes(
      colour = Study_ID,
      size = Combined_Total
    ),
    width = 0.35,
    height = 0,
    alpha = 0.75
  ) +
  facet_wrap(~ Virus, nrow = 1) +
  scale_y_continuous(
    trans = "log10",
    breaks = c(0.01, 0.1, 0.5, 1, 2, 5, 10, 20),
    labels = scales::label_number()
  ) +
  scale_size_continuous(range = c(1.5, 6)) +
  labs(
    title = "Ratio of non-influenza to influenza medically attended \ninfections by age group in high-income countries",
    x = "Age Category",
    y = "Ratio (log10)",
    color = "Study ID",
    size = "Number of positive cases"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.spacing = unit(2, "lines"),
    strip.text = element_text(size = 14),
    axis.text.x = element_text(angle = 30, hjust = 1),
    panel.border = element_rect(color = "black", fill = NA),
    plot.title = element_text(hjust = 0.5)
  )

#----- Plot: ratio between non-influenza viruses (combined) and influenza -----
ggplot(df, aes(x = Age_Category, y = nonIFV_IFV_ratio)) +
  geom_jitter(
    aes(
      colour = Study_ID,
      size = Combined_Total
    ),
    width = 0.35,
    height = 0,
    alpha = 0.75
  ) +
  scale_y_continuous(
    trans = "log10",
    breaks = c(0.01, 0.1, 0.5, 1, 2, 5, 10, 20),
    labels = scales::label_number()
  ) +
  scale_size_continuous(range = c(1.5, 6)) +
  labs(
    title = "Non-influenza : influenza medically attended detections \nby age group in high-income countries",
    x = "Age Category",
    y = "Ratio (log10)",
    color = "Study ID",
    size = "Number of positive cases"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.spacing = unit(2, "lines"),
    axis.text.x = element_text(angle = 30, hjust = 1),
    panel.border = element_rect(color = "black", fill = NA),
    plot.title = element_text(hjust = 0.5)
  )

#----- Plot: Proportionate hospital  burden of respiratory viruses by age group -----
df <- df %>%
  mutate(
    RSV_prop  = RSV._Total / Combined_Total,
    hMPV_prop = hMPV / Combined_Total,
    PIV_prop  = PIV_Total / Combined_Total,
    IFV_prop  = IFV_Total / Combined_Total
  )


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
      colour = Study_ID,
      size = Combined_Total
    ),
    width = 0.35,
    height = 0,
    alpha = 0.75
  ) +
  facet_wrap(~ Virus, nrow = 2) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1)
  ) +
  scale_size_continuous(range = c(1.5, 6)) +
  labs(
    title = "Proportion of virus detections by age group in high-income countries",
    x = "Age Category",
    y = "Proportion of detections",
    color = "Study ID",
    size = "Number of positive cases"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.spacing = unit(2, "lines"),
    strip.text = element_text(size = 14),
    axis.text.x = element_text(angle = 30, hjust = 1),
    panel.border = element_rect(color = "black", fill = NA),
    plot.title = element_text(hjust = 0.5)
  )

# ---- PLOTS FOR ALL STUDIES WITH RSV -----
df_rsv <- hic_burden %>%
  select(Study_ID, Author, Year, Age_Category, Viruses_Included, RSV._Comb, RSV_A, RSV_B,RSV._Total, IFV_Total) %>%
  # filter out rows that dont have an age category
  filter(!is.na(Age_Category) & Age_Category != "") %>%
  filter(Viruses_Included %in% c("RPI", "RHI","RI", "RPHI"))%>%
  # sum across age groups 
  group_by(Study_ID, Age_Category, Author, Year, Viruses_Included) %>%
  summarise(across(where(is.numeric), sum, na.rm = TRUE)) %>%
  ungroup() %>%
  filter(IFV_Total != 0)

df_rsv <- df_rsv %>%
  mutate(
    Age_Category = stringi::stri_replace_all_regex(
      Age_Category,
      "\\p{Z}+",   # all unicode spaces
      " "
    ),
    Age_Category = str_trim(Age_Category),
    Age_Category = str_to_title(Age_Category)
  )

df_rsv <- df_rsv %>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = c(
        "Infant",
        "Toddler",
        "Infant Toddler",
        "Preschooler",
        "Child",
        "Adult",
        "Older Adult"
      )
    )
  )

  
df_rsv <- df_rsv %>%
  mutate(
    RSV_IFV_ratio = RSV._Total / IFV_Total)


ggplot(df_rsv, aes(x = Age_Category, y = RSV_IFV_ratio)) +
  geom_jitter(
    aes(
      colour = Study_ID, 
      size=RSV._Total
    ),
    width = 0.35,
    height = 0,
    alpha = 0.75
  ) +
  scale_y_continuous(
    trans = "log10",
    breaks = c(0.01, 0.1, 0.5, 1, 2, 5, 10, 20),
    labels = scales::label_number()
  ) +
  scale_size_continuous(range = c(1.5, 6)) +
  labs(
    title = "Ratio between RSV and influenza medically attended \ninfections by age group in high-income countries",
    x = "Age Category",
    y = "Ratio (log10)",
    color = "Study ID",
    size = "Number of RSV positive cases"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.spacing = unit(2, "lines"),
    strip.text = element_text(size = 14),
    axis.text.x = element_text(angle = 30, hjust = 1),
    panel.border = element_rect(color = "black", fill = NA),
    plot.title = element_text(hjust = 0.5)
  ) +
  guides(
    colour = guide_legend(ncol=4))

# ---- PLOTS FOR ALL STUDIES WITH PIV ----
df_piv <- hic_burden %>%
  select(Study_ID, Author, Year, Age_Category, Viruses_Included, PIV_Comb, PIV1, PIV2, PIV3, PIV4, PIV_Total, IFV_Total) %>%
  # filter out rows that dont have an age category
  filter(!is.na(Age_Category) & Age_Category != "") %>%
  filter(Viruses_Included %in% c("PHI", "RPI","PI", "RPHI"))%>%
  # sum across age groups 
  group_by(Study_ID, Age_Category, Author, Year, Viruses_Included) %>%
  summarise(across(where(is.numeric), sum, na.rm = TRUE)) %>%
  ungroup() %>%
  filter(IFV_Total != 0)

df_piv <- df_piv %>%
  mutate(
    Age_Category = stringi::stri_replace_all_regex(
      Age_Category,
      "\\p{Z}+",   # all unicode spaces
      " "
    ),
    Age_Category = str_trim(Age_Category),
    Age_Category = str_to_title(Age_Category)
  )

df_piv <- df_piv %>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = c(
        "Infant",
        "Toddler",
        "Infant Toddler",
        "Preschooler",
        "Child",
        "Adult",
        "Older Adult"
      )
    )
  )


df_piv <- df_piv %>%
  mutate(
    PIV_IFV_ratio = PIV_Total / IFV_Total)


ggplot(df_piv, aes(x = Age_Category, y = PIV_IFV_ratio)) +
  geom_jitter(
    aes(
      colour = Study_ID, 
      size=PIV_Total
    ),
    width = 0.35,
    height = 0,
    alpha = 0.75
  ) +
  scale_y_continuous(
    trans = "log10",
    breaks = c(0.01, 0.1, 0.5, 1, 2, 5, 10, 20),
    labels = scales::label_number()
  ) +
  scale_size_continuous(range = c(1.5, 6)) +
  labs(
    title = "Ratio between PIV and influenza medically attended \ninfections by age group in high-income countries",
    x = "Age Category",
    y = "Ratio (log10)",
    color = "Study ID",
    size = "Number of PIV positive cases"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.spacing = unit(2, "lines"),
    strip.text = element_text(size = 14),
    axis.text.x = element_text(angle = 30, hjust = 1),
    panel.border = element_rect(color = "black", fill = NA),
    plot.title = element_text(hjust = 0.5)
  ) +
  guides(
    colour = guide_legend(ncol=3))


# --- PLOTS FOR ALL STUDIES WITH hMPV -----
df_hMPV <- hic_burden %>%
  select(Study_ID, Author, Year, Age_Category, Viruses_Included, hMPV, IFV_Total) %>%
  # filter out rows that dont have an age category
  filter(!is.na(Age_Category) & Age_Category != "") %>%
  filter(Viruses_Included %in% c("PHI", "RHI","HI", "RPHI"))%>%
  # sum across age groups 
  group_by(Study_ID, Age_Category, Author, Year, Viruses_Included) %>%
  summarise(across(where(is.numeric), sum, na.rm = TRUE)) %>%
  ungroup() %>%
  filter(IFV_Total != 0)

df_hMPV <- df_hMPV %>%
  mutate(
    Age_Category = stringi::stri_replace_all_regex(
      Age_Category,
      "\\p{Z}+",   # all unicode spaces
      " "
    ),
    Age_Category = str_trim(Age_Category),
    Age_Category = str_to_title(Age_Category)
  )

df_hMPV <- df_hMPV %>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = c(
        "Infant",
        "Toddler",
        "Infant Toddler",
        "Preschooler",
        "Child",
        "Adult",
        "Older Adult"
      )
    )
  )


df_hMPV <- df_hMPV %>%
  mutate(
    hMPV_IFV_ratio = hMPV / IFV_Total)


ggplot(df_hMPV, aes(x = Age_Category, y = hMPV_IFV_ratio)) +
  geom_jitter(
    aes(
      colour = Study_ID, 
      size=hMPV
    ),
    width = 0.35,
    height = 0,
    alpha = 0.75
  ) +
  scale_y_continuous(
    trans = "log10",
    breaks = c(0.01, 0.1, 0.5, 1, 2, 5, 10, 20),
    labels = scales::label_number()
  ) +
  scale_size_continuous(range = c(1.5, 6)) +
  labs(
    title = "Ratio between hMPV and influenza medically attended \ninfections by age group in high-income countries",
    x = "Age Category",
    y = "Ratio (log10)",
    color = "Study ID",
    size = "Number of hMPV positive cases"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.spacing = unit(2, "lines"),
    strip.text = element_text(size = 14),
    axis.text.x = element_text(angle = 30, hjust = 1),
    panel.border = element_rect(color = "black", fill = NA),
    plot.title = element_text(hjust = 0.5)
  ) +
  guides(
    colour = guide_legend(ncol=3))
