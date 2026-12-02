######################################################################
### read in raw data and clean up
######################################################################

Age_Levels <- c(
  "Child < 5",
  "Child",
  "Adult",
  "Older Adult"
)

hic_burden_raw <- readxl::read_excel("raw_data/Virus Burden Data Collection - Mastersheet_updated.xlsx", sheet = "FINAL HIC DATA") %>%
  #mutate(Age_Category = if_else(Age_Category == "Infant", "Young Infant", Age_Category)) %>%
  # combine Infant Toddler and Toddler age groups
  mutate(Age_Category = if_else(Age_Category == "Infant", "Child_05", Age_Category)) %>%
  mutate(Age_Category = if_else(Age_Category == "Infant toddler", "Child_05", Age_Category)) %>%
  mutate(Age_Category = if_else(Age_Category == "Toddler", "Child_05", Age_Category)) %>%
  mutate(Age_Category = if_else(Age_Category == "Preschooler", "Child_05", Age_Category)) %>%
  mutate(Age_Category = if_else(Age_Category == "Child_05", "Child < 5", Age_Category)) %>%
  filter(Age_Category != "")

colnames(hic_burden_raw)

hic_burden <- hic_burden_raw %>%
  # filter out repeated subsets
  filter(Set %in% c("Main", "Main-w-sub", "Multiple")) %>%
  # select desired columns
  select(Set, Study_ID, Author, Year, Viruses_Included, Severity, Age_Category, RSV_Comb, RSV_A, RSV_B, PIV_Comb, PIV1, PIV2, PIV3, PIV4, hMPV, IFV_Comb, IFVA, H1N1, H3N2, IFVB, IFVC, RSV_Total, PIV_Total, IFV_Total) %>%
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
  # sum across age groups
  mutate(across(RSV_Comb:IFV_Total, as.integer)) %>%
  group_by(Set, Study_ID, Age_Category, Author, Year, Severity, Viruses_Included) %>%
  summarise(across(where(is.integer), ~ sum(.x, na.rm = TRUE))) %>%
  ungroup()

######################################################################
### prepare data: studies with all 4 pathogens
######################################################################

df <- hic_burden %>%
  select(Study_ID, Author, Year, Age_Category, Severity, Viruses_Included, RSV_Comb, RSV_A, RSV_B, PIV_Comb, PIV1, PIV2, PIV3, PIV4, hMPV, IFV_Comb, IFVA, H1N1, H3N2, IFVB, IFVC, RSV_Total, PIV_Total, IFV_Total) %>%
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
      levels = Age_Levels))

write_csv(df, "data/data_hic_RPHI_test.csv")

######################################################################
### prepare data: all studies (not limited to all 4 pathogens)
######################################################################

df_all <- hic_burden %>%
  select(Study_ID, Author, Year, Age_Category, Severity, Viruses_Included, RSV_Comb, RSV_A, RSV_B, PIV_Comb, PIV1, PIV2, PIV3, PIV4, hMPV, IFV_Comb, IFVA, H1N1, H3N2, IFVB, IFVC, RSV_Total, PIV_Total, IFV_Total) %>%
  #calculate proportions relative to influenza
  mutate(
    hMPV_prop   = hMPV / (IFV_Total + hMPV),
    RSV_prop    = RSV_Total / (IFV_Total + RSV_Total),
    PIV_prop    = PIV_Total / (IFV_Total + PIV_Total)
  ) %>%
  # calculate each virus plus influenza
  mutate(RSV_IFV = RSV_Total + IFV_Total,
         PIV_IFV = PIV_Total + IFV_Total,
         hMPV_IFV = hMPV + IFV_Total) %>%
  mutate(
    Age_Category = factor(
      Age_Category,
      levels = Age_Levels))

write_csv(df_all, "data/data_hic_all_test.csv")

######################################################################
### prepare data: studies with all 4 pathogens (hospitalisation only)
# includes admissions to hosp (from ED or unspecified) and ICU
# excludes outpatient or ED only visits w/o admission
######################################################################

df_hosp <- hic_burden_raw %>%
  filter(Severity %in% c("HOS-RI", "ICU-RI", "ED-RI-ADM")) %>%
  #filter(Severity %in% c("HOS-RI", "ICU-RI", "ED-RI", "ED-RI-ADM")) %>%

  # filter out repeated subsets, but manually include those where the hospitalised data is a subset rather than the main
  filter(Set %in% c("Main", "Main-w-sub", "Multiple") | Study_ID == "S39") %>%
  # select desired columns
  select(Set, Country, Study_ID, Author, Year, Viruses_Included, Severity, Age_Category, RSV_Comb, RSV_A, RSV_B, PIV_Comb, PIV1, PIV2, PIV3, PIV4, hMPV, IFV_Comb, IFVA, H1N1, H3N2, IFVB, IFVC, RSV_Total, PIV_Total, IFV_Total) %>%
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
  # sum across age groups
  mutate(across(RSV_Comb:IFV_Total, as.integer)) %>%
  group_by(Set, Study_ID, Country, Age_Category, Author, Year, Severity, Viruses_Included) %>%
  summarise(across(where(is.integer), ~ sum(.x, na.rm = TRUE))) %>%
  ungroup()

######################################################################
### prepare data: studies with all 4 pathogens, hospitalised only
######################################################################

df_hosp <- df_hosp %>%
  select(Study_ID, Country, Author, Year, Age_Category, Severity, Viruses_Included, RSV_Comb, RSV_A, RSV_B, PIV_Comb, PIV1, PIV2, PIV3, PIV4, hMPV, IFV_Comb, IFVA, H1N1, H3N2, IFVB, IFVC, RSV_Total, PIV_Total, IFV_Total) %>%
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
      levels = Age_Levels))


write_csv(df_hosp, "data/data_hic_hosp_test.csv")
unique(df_hosp$Study_ID)
length(unique(df_hosp$Country))

