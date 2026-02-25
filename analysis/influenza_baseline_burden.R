if (!exists("Age_Levels")) {
  source("R/setup.R")
}

library(readxl)
library(stringr)

# -------------------------------------------------------------------
# Influenza baseline burden extraction from:
#   Principal-Diagnosis-cube-2023-24.xlsx
#   Sheet: "PDx Counts Data July-June"
#
# Workflow:
# 1) Filter rows to user-supplied ICD codes (flexible 3/4/5-digit input).
# 2) Save filtered rows to CSV.
# 3) Collapse Male/Female/Other by summing separations.
# 4) Summarise total influenza burden by age group.
# 5) Plot separations by age group.
# -------------------------------------------------------------------

input_file <- "Principal-Diagnosis-cube-2023-24.xlsx"
input_sheet <- "PDx Counts Data July-June"
abs_file <- "ABS_Australia_age_structure_in_2024.xlsx"
abs_sheet <- "Sheet1"

# Flexible ICD input list: update this vector as needed.
icd_codes_input <- c("J09", "J10.0", "J10.1", "J10.8")

# Rate denominator: rates per N population (edit as needed).
rate_per_population <- 100000

# Output files
filtered_output_csv <- "data/influenza_baseline_filtered_rows_2023_24.csv"
collapsed_output_csv <- "data/influenza_baseline_collapsed_sex_2023_24.csv"
plot_output_png <- "figures/influenza_baseline_separations_by_age_2023_24.png"
abs_population_output_csv <- "data/abs_population_by_age_2024.csv"
rate_output_csv <- "data/influenza_baseline_rates_by_age_2023_24.csv"
rate_plot_output_png <- "figures/influenza_baseline_rates_by_age_2023_24.png"
age_mapping_qc_output_csv <- "data/influenza_age_mapping_qc_2023_24.csv"
population_plot_output_png <- "figures/abs_population_by_age_2024.png"

# Use project palette from setup.R for consistent figure styling.
burden_fill_col <- cols1[4]
population_fill_col <- cols1[1]

# Helper: standardise ICD code formatting for reliable matching.
normalise_icd <- function(x) {
  x %>%
    str_to_upper() %>%
    str_trim()
}

# Helper: extract leading ICD token from diagnosis text like:
# "J10.1 Influenza with other respiratory manifestations..."
extract_icd_token <- function(x) {
  str_extract(
    x,
    "^[A-Z][0-9]{2}(?:\\.[0-9A-Z]{1,2})?"
  )
}

# Helper: derive a 3-digit parent code (e.g., J10.1 -> J10).
to_icd3 <- function(x) {
  str_extract(x, "^[A-Z][0-9]{2}")
}

# Helper: basic deterministic column-name cleaning.
clean_colnames <- function(x) {
  x %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9]+", "_") %>%
    str_replace_all("^_|_$", "")
}

# Helper: map PDx age text into PDx-conformant buckets:
# under 1, 1-4, then 5-year bins, then 85+.
map_pdx_age_to_bucket <- function(x) {
  if (is.na(x) || str_trim(x) == "") return(NA_character_)
  x_low <- str_to_lower(x)
  x_low <- str_replace_all(x_low, "years?|yrs?", "yrs")

  if (str_detect(x_low, "not reported|^n\\.p\\.?$")) return(NA_character_)
  if (str_detect(x_low, "under\\s*1|<\\s*1|age\\s*under\\s*1|^0$")) return("Age under 1")
  if (str_detect(x_low, "\\b1\\s*[-–]\\s*4\\b")) return("Age 1-4 yrs")
  if (str_detect(x_low, "85\\s*\\+|85\\s*yrs\\s*\\+|age\\s*85\\s*\\+|85\\s*(and|or)\\s*over")) return("Age 85+ yrs")

  m <- str_match(x_low, "(\\d{1,2})\\s*[-–]\\s*(\\d{1,2})")
  if (!is.na(m[1, 1])) {
    lo <- as.integer(m[1, 2])
    hi <- as.integer(m[1, 3])
    if (lo == 1 && hi == 4) return("Age 1-4 yrs")
    return(paste0("Age ", lo, "-", hi, " yrs"))
  }

  NA_character_
}

# Canonical bucket order that matches PDx outputs.
pdx_bucket_levels <- c(
  "Age under 1",
  "Age 1-4 yrs",
  paste0("Age ", seq(5, 80, by = 5), "-", seq(9, 84, by = 5), " yrs"),
  "Age 85+ yrs"
)

icd_codes_input <- normalise_icd(icd_codes_input)

# Header row starts at Excel row 5 for this sheet.
raw <- read_excel(input_file, sheet = input_sheet, skip = 4)
names(raw) <- clean_colnames(names(raw))

# Robust column lookup to tolerate small header variations.
find_col <- function(nms, pattern, label) {
  idx <- which(str_detect(nms, pattern))
  if (length(idx) == 0) {
    stop("Could not find required column for: ", label, call. = FALSE)
  }
  nms[idx[1]]
}

col_3digit <- find_col(names(raw), "^3[_]?digit[_]?diagnosis$|^3_digit_diagnosis$", "3 digit diagnosis")
col_4digit <- find_col(names(raw), "^4[_]?digit[_]?diagnosis$|^4_digit_diagnosis$", "4 digit diagnosis")
col_5digit <- find_col(names(raw), "^5[_]?digit[_]?diagnosis$|^5_digit_diagnosis$", "5 digit diagnosis")
col_age <- find_col(names(raw), "^age[_]?group$", "Age Group")
col_sex <- find_col(names(raw), "^sex$", "Sex")
col_same_day <- find_col(names(raw), "^same[_]?day[_]?flag$", "Same-day Flag")
col_sep <- find_col(names(raw), "^separations[_]?july[_]?june$", "Separations July - June")
col_days <- find_col(names(raw), "^patient[_]?days[_]?july[_]?june$", "Patient Days July - June")

data_use <- raw %>%
  transmute(
    diagnosis_3digit_raw = .data[[col_3digit]],
    diagnosis_4digit_raw = .data[[col_4digit]],
    diagnosis_5digit_raw = .data[[col_5digit]],
    age_group = .data[[col_age]],
    sex = .data[[col_sex]],
    same_day_flag = .data[[col_same_day]],
    separations = suppressWarnings(as.numeric(.data[[col_sep]])),
    patient_days = suppressWarnings(as.numeric(.data[[col_days]]))
  ) %>%
  mutate(
    icd_3 = normalise_icd(extract_icd_token(diagnosis_3digit_raw)),
    icd_4 = normalise_icd(extract_icd_token(diagnosis_4digit_raw)),
    icd_5 = normalise_icd(extract_icd_token(diagnosis_5digit_raw))
  ) %>%
  # Identify first matching ICD code across 3/4/5-digit diagnosis columns.
  rowwise() %>%
  mutate(
    matched_icd = {
      matches <- c(icd_3, icd_4, icd_5)
      hit <- matches[matches %in% icd_codes_input]
      if (length(hit) > 0) hit[1] else NA_character_
    }
  ) %>%
  ungroup() %>%
  filter(!is.na(matched_icd)) %>%
  mutate(
    diagnosis_3digit = to_icd3(matched_icd),
    age_group = as.character(age_group),
    sex = as.character(sex)
  )

# Save filtered rows exactly as selected from the target sheet.
write_csv(data_use, filtered_output_csv, na = "")

# Collapse across sex categories (male/female/other/etc.) by summing separations.
collapsed <- data_use %>%
  filter(
    !is.na(separations),
    !is.na(age_group),
    !str_detect(str_to_lower(str_trim(age_group)), "^n\\.p\\.?$|not reported")
  ) %>%
  group_by(age_group) %>%
  summarise(
    separations = sum(separations, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(collapsed, collapsed_output_csv, na = "")

# Keep age groups in source order as they appear in the filtered data.
age_levels_source <- data_use %>%
  filter(
    !is.na(age_group),
    !str_detect(str_to_lower(str_trim(age_group)), "^n\\.p\\.?$|not reported")
  ) %>%
  distinct(age_group) %>%
  pull(age_group)

plot_data <- collapsed %>%
  mutate(age_group = factor(age_group, levels = age_levels_source))

total_cases <- sum(plot_data$separations, na.rm = TRUE)
label_total <- paste0("Total separations: ", scales::comma(total_cases))
n_age_counts <- nlevels(plot_data$age_group)
idx_max_counts <- which.max(plot_data$separations)
x_box_counts <- if (idx_max_counts > n_age_counts / 2) 2.2 else max(1.8, n_age_counts - 0.2)
hjust_box_counts <- if (idx_max_counts > n_age_counts / 2) 0 else 1

p <- ggplot(plot_data, aes(x = age_group, y = separations)) +
  geom_col(fill = burden_fill_col, width = 0.82) +
  geom_text(
    aes(label = scales::comma(separations)),
    vjust = -0.35,
    size = 3.6,
    color = "#2F2F2F"
  ) +
  annotate(
    "label",
    x = x_box_counts,
    y = Inf,
    label = label_total,
    hjust = hjust_box_counts,
    vjust = 1.15,
    size = 4,
    label.size = 0,
    fill = "white",
    color = "#1F1F1F"
  ) +
  scale_x_discrete(labels = function(x) str_replace(x, "^[0-9]{2}-\\s*", "")) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.18))
  ) +
  labs(
    title = "Influenza Virus Burden in Australia July 2023 - June 2024",
    subtitle = "PDx Counts Data July-June",
    x = "Age group",
    y = "Separations"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.border = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.8),
    axis.ticks = element_line(color = "black", linewidth = 0.6),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11, color = "#444444"),
    axis.text.x = element_text(angle = 30, hjust = 1, size = 11),
    axis.text.y = element_text(size = 11),
    plot.margin = margin(10, 14, 8, 8)
  )

ggsave(plot_output_png, p, width = 12, height = 6, dpi = 300, bg = "white")

# -------------------------------------------------------------------
# ABS population denominator extraction (single-year ages)
# -------------------------------------------------------------------
abs_single_age <- read_excel(abs_file, sheet = abs_sheet, skip = 1) %>%
  transmute(
    age = suppressWarnings(as.integer(Age)),
    male = suppressWarnings(as.numeric(Male)),
    female = suppressWarnings(as.numeric(Female))
  ) %>%
  filter(!is.na(age), !is.na(male), !is.na(female)) %>%
  mutate(population = male + female)

abs_population_by_age <- abs_single_age %>%
  mutate(
    abs_age_group = case_when(
      age == 0 ~ "Age under 1",
      age >= 1 & age <= 4 ~ "Age 1-4 yrs",
      age >= 5 & age <= 84 ~ paste0(
        "Age ",
        5 * floor((age - 5) / 5) + 5,
        "-",
        5 * floor((age - 5) / 5) + 9,
        " yrs"
      ),
      age >= 85 ~ "Age 85+ yrs",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(abs_age_group)) %>%
  group_by(abs_age_group) %>%
  summarise(population = sum(population, na.rm = TRUE), .groups = "drop") %>%
  mutate(abs_age_group = factor(abs_age_group, levels = pdx_bucket_levels)) %>%
  arrange(abs_age_group) %>%
  mutate(abs_age_group = as.character(abs_age_group))

write_csv(abs_population_by_age, abs_population_output_csv, na = "")

# -------------------------------------------------------------------
# Age-specific rates (influenza separations per N population)
# -------------------------------------------------------------------
rate_data <- data_use %>%
  filter(
    !is.na(separations),
    !is.na(age_group),
    !str_detect(str_to_lower(str_trim(age_group)), "^n\\.p\\.?$|not reported")
  ) %>%
  mutate(abs_age_group = map_chr(age_group, map_pdx_age_to_bucket)) %>%
  filter(!is.na(abs_age_group)) %>%
  group_by(abs_age_group) %>%
  summarise(separations = sum(separations, na.rm = TRUE), .groups = "drop") %>%
  right_join(abs_population_by_age, by = "abs_age_group") %>%
  mutate(
    separations = replace_na(separations, 0),
    rate = separations / population * rate_per_population
  )

# QC export: verify PDx age groups map cleanly to ABS buckets.
age_mapping_qc <- data_use %>%
  filter(
    !is.na(separations),
    !is.na(age_group),
    !str_detect(str_to_lower(str_trim(age_group)), "^n\\.p\\.?$|not reported")
  ) %>%
  mutate(abs_age_group = map_chr(age_group, map_pdx_age_to_bucket)) %>%
  group_by(age_group, abs_age_group) %>%
  summarise(
    rows = n(),
    separations = sum(separations, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(is.na(abs_age_group), age_group)

write_csv(age_mapping_qc, age_mapping_qc_output_csv, na = "")

write_csv(rate_data, rate_output_csv, na = "")

abs_age_levels <- pdx_bucket_levels
rate_plot_data <- rate_data %>%
  mutate(abs_age_group = factor(abs_age_group, levels = abs_age_levels))

total_population <- sum(rate_plot_data$population, na.rm = TRUE)
total_cases_for_rate <- sum(rate_plot_data$separations, na.rm = TRUE)
label_rate_totals <- paste0(
  "Total separations: ", scales::comma(total_cases_for_rate), "\n",
  "Total population: ", scales::comma(total_population)
)
n_age_rates <- nlevels(rate_plot_data$abs_age_group)
idx_max_rates <- which.max(rate_plot_data$rate)
x_box_rates <- if (idx_max_rates > n_age_rates / 2) 2.2 else max(1.8, n_age_rates - 0.2)
hjust_box_rates <- if (idx_max_rates > n_age_rates / 2) 0 else 1

p_rate <- ggplot(rate_plot_data, aes(x = abs_age_group, y = rate)) +
  geom_col(fill = burden_fill_col, width = 0.82) +
  geom_text(
    aes(label = sprintf("%.1f", rate)),
    vjust = -0.35,
    size = 3.6,
    color = "#2F2F2F"
  ) +
  annotate(
    "label",
    x = x_box_rates,
    y = Inf,
    label = label_rate_totals,
    hjust = hjust_box_rates,
    vjust = 1.15,
    size = 4,
    label.size = 0,
    fill = "white",
    color = "#1F1F1F"
  ) +
  scale_y_continuous(
    labels = function(x) sprintf("%.1f", x),
    expand = expansion(mult = c(0, 0.18))
  ) +
  labs(
    title = "Influenza Virus Burden in Australia July 2023 - June 2024",
    subtitle = "PDx Counts Data July-June",
    x = "Age group",
    y = paste0("Rate per ", scales::comma(rate_per_population))
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.border = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.8),
    axis.ticks = element_line(color = "black", linewidth = 0.6),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11, color = "#444444"),
    axis.text.x = element_text(angle = 30, hjust = 1, size = 11),
    axis.text.y = element_text(size = 11),
    plot.margin = margin(10, 14, 8, 8)
  )

ggsave(rate_plot_output_png, p_rate, width = 12, height = 6, dpi = 300, bg = "white")

# Population-by-age verification plot (same style family).
p_pop <- ggplot(
  abs_population_by_age %>% mutate(abs_age_group = factor(abs_age_group, levels = pdx_bucket_levels)),
  aes(x = abs_age_group, y = population)
) +
  geom_col(fill = population_fill_col, width = 0.82) +
  geom_text(
    aes(label = scales::comma(population)),
    vjust = -0.35,
    size = 3.4,
    color = "#2F2F2F"
  ) +
  annotate(
    "label",
    x = if (which.max(abs_population_by_age$population) > nrow(abs_population_by_age) / 2) 2.2 else max(1.8, nrow(abs_population_by_age) - 0.2),
    y = Inf,
    label = paste0("Total population: ", scales::comma(total_population)),
    hjust = if (which.max(abs_population_by_age$population) > nrow(abs_population_by_age) / 2) 0 else 1,
    vjust = 1.15,
    size = 4,
    label.size = 0,
    fill = "white",
    color = "#1F1F1F"
  ) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.18))
  ) +
  labs(
    title = "Australian Population by Age Group (ABS 2024)",
    x = "Age group",
    y = "Population"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.border = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.8),
    axis.ticks = element_line(color = "black", linewidth = 0.6),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11, color = "#444444"),
    axis.text.x = element_text(angle = 30, hjust = 1, size = 11),
    axis.text.y = element_text(size = 11),
    plot.margin = margin(10, 14, 8, 8)
  )

ggsave(population_plot_output_png, p_pop, width = 12, height = 6, dpi = 300, bg = "white")

message("Saved: ", filtered_output_csv)
message("Saved: ", collapsed_output_csv)
message("Saved: ", plot_output_png)
message("Saved: ", abs_population_output_csv)
message("Saved: ", rate_output_csv)
message("Saved: ", rate_plot_output_png)
message("Saved: ", age_mapping_qc_output_csv)
message("Saved: ", population_plot_output_png)
