source("setup.R")

hic_burden_raw <- read.csv("Virus Burden HIC.csv")
colnames(hic_burden_raw)

# clean up the data
hic_burden <- hic_burden_raw %>%
  select(Study_ID, Author, Year, Viruses_Included, Age_Category, RSV_Comb, RSV_A, RSV_B, PIV_Comb, PIV1, PIV2, PIV3, PIV4, hMPV, IFV_Comb, IFVA, H1N1, H3N2, IFVB, IFVC, SARSCoV2, RSV_Total, PIV_Total, IFV_Total) %>%
  # filter out rows that don't have an age category
  filter(!is.na(Age_Category) & Age_Category != "") %>%
  # tidy up age category names
  mutate(
    Age_Category = stringi::stri_replace_all_regex(
      Age_Category,
      "\\p{Z}+",   # all unicode spaces
      " "
    ),
    Age_Category = str_trim(Age_Category),
    Age_Category = str_to_title(Age_Category)
  ) %>%
  # filter out rows with 0 influenza cases
  filter(IFV_Total != 0) %>%
  # sum across age groups
  group_by(Study_ID, Age_Category, Author, Year, Viruses_Included) %>%
  summarise(across(where(is.integer), ~ sum(.x, na.rm = TRUE))) %>%
  ungroup()

# prepare data: studies with all 4 pathogens
df <- hic_burden %>%
  select(Study_ID, Author, Year, Age_Category, Viruses_Included, RSV_Comb, RSV_A, RSV_B, PIV_Comb, PIV1, PIV2, PIV3, PIV4, hMPV, IFV_Comb, IFVA, H1N1, H3N2, IFVB, IFVC, RSV_Total, PIV_Total, IFV_Total) %>%
  # retain only rows with all four viruses
  filter(Viruses_Included == "RPHI") %>%
#calculate ratio between IFV and non-IFV viruses
  mutate(
    hMPV_IFV_ratio   = hMPV / IFV_Total,
    RSV_IFV_ratio    = RSV_Total / IFV_Total,
    PIV_IFV_ratio    = PIV_Total / IFV_Total
  ) %>%
#calculate total number of positives
mutate(
  Combined_Total = hMPV + IFV_Total + RSV_Total + PIV_Total
) %>%
# Calculate non-IFV total and calculate ratio
  mutate(
    nonIFV_Total = RSV_Total + PIV_Total + hMPV,
    nonIFV_IFV_ratio = nonIFV_Total / IFV_Total
  ) %>%
# Calculate positives as proportion of total
mutate(
  RSV_prop  = RSV_Total / Combined_Total,
  hMPV_prop = hMPV / Combined_Total,
  PIV_prop  = PIV_Total / Combined_Total,
  IFV_prop  = IFV_Total / Combined_Total
) %>%
  # calculate each virus plus influenza
  mutate(RSV_IFV = RSV_Total + IFV_Total,
         PIV_IFV = PIV_Total + IFV_Total,
         hMPV_IFV = hMPV + IFV_Total) %>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = Age_Levels
    )
  )

# save dataset for additional analysis
write_csv(df, "data_hic_RPHI.csv")


