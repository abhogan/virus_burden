library(tidyverse)
library(readxl)
library(stringr)
library(ggpubr)

base_dir <- "Baseline Burden"
output_data_dir <- file.path(base_dir, "data")
output_figures_dir <- file.path(base_dir, "figures")

dir.create(output_data_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(output_figures_dir, showWarnings = FALSE, recursive = TRUE)

plot_data_output_csv <- file.path(output_data_dir, "influenza_country_panels_plot_data.csv")
qc_output_csv <- file.path(output_data_dir, "influenza_country_panels_qc.csv")
plot_output_png <- file.path(output_figures_dir, "influenza_country_panels_rate_by_age.png")

aus_abs_file <- file.path(base_dir, "ABS,ERP_Q,1.0.0,filtered,2026-03-04 11-20-34.xlsx")
aus_dx_candidates <- c(
  file.path(base_dir, "Principal-Diagnosis-cube-2023-24.xlsx"),
  "Principal-Diagnosis-cube-2023-24.xlsx"
)
aus_fallback_rates_file <- "data/influenza_baseline_rates_by_age_categories_2023_24.csv"
us_file <- file.path(base_dir, "US-cdc-flu-disease-burden-past-season-estimates.csv")
uk_file <- file.path(base_dir, "ukhsa-chart-download.csv")

aus_period <- "2023-2024"
us_period <- "2023-2024"
uk_period <- "2023-07-01 to 2024-06-30"
uk_season_start <- as.Date("2023-07-01")
uk_season_end <- as.Date("2024-06-30")

standardise_age_label <- function(x) {
  x %>%
    str_replace_all("yrs", "years") %>%
    str_replace_all("^0([0-9])", "\\1") %>%
    str_replace_all("^([0-9]{1,2})-0([0-9])", "\\1-\\2") %>%
    str_replace_all("^([0-9]{1,2})-([0-9]{1,2})$", "\\1-\\2 years") %>%
    str_replace_all("^([0-9]{1,2})-([0-9]{1,2})\\s+years$", "\\1-\\2 years") %>%
    str_replace_all("^([0-9]{1,2})\\+$", "\\1+ years")
}

clean_colnames <- function(x) {
  x %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9]+", "_") %>%
    str_replace_all("^_|_$", "")
}

normalise_icd <- function(x) {
  x %>%
    str_to_upper() %>%
    str_trim()
}

extract_icd_token <- function(x) {
  str_extract(x, "^[A-Z][0-9]{2}(?:\\.[0-9A-Z]{1,2})?")
}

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

find_col <- function(nms, pattern, label) {
  idx <- which(str_detect(nms, pattern))
  if (length(idx) == 0) {
    stop("Could not find required column for: ", label, call. = FALSE)
  }
  nms[idx[1]]
}

read_aus_from_source <- function(dx_file, abs_file) {
  icd_codes_input <- normalise_icd(c("J09", "J10.0", "J10.1", "J10.8"))
  target_age_groups <- tibble(
    age_group = c("<1 year", "1-4 years", "5-19 years", "20-64 years", "65+ years"),
    lower = c(0, 1, 5, 20, 65),
    upper = c(0, 4, 19, 64, 200)
  )

  raw <- read_excel(dx_file, sheet = "PDx Counts Data July-June", skip = 4)
  names(raw) <- clean_colnames(names(raw))

  col_3digit <- find_col(names(raw), "^3[_]?digit[_]?diagnosis$|^3_digit_diagnosis$", "3 digit diagnosis")
  col_4digit <- find_col(names(raw), "^4[_]?digit[_]?diagnosis$|^4_digit_diagnosis$", "4 digit diagnosis")
  col_5digit <- find_col(names(raw), "^5[_]?digit[_]?diagnosis$|^5_digit_diagnosis$", "5 digit diagnosis")
  col_age <- find_col(names(raw), "^age[_]?group$", "Age Group")
  col_sep <- find_col(names(raw), "^separations[_]?july[_]?june$", "Separations July - June")

  data_use <- raw %>%
    transmute(
      diagnosis_3digit_raw = .data[[col_3digit]],
      diagnosis_4digit_raw = .data[[col_4digit]],
      diagnosis_5digit_raw = .data[[col_5digit]],
      age_group_raw = as.character(.data[[col_age]]),
      separations = suppressWarnings(as.numeric(.data[[col_sep]]))
    ) %>%
    mutate(
      icd_3 = normalise_icd(extract_icd_token(diagnosis_3digit_raw)),
      icd_4 = normalise_icd(extract_icd_token(diagnosis_4digit_raw)),
      icd_5 = normalise_icd(extract_icd_token(diagnosis_5digit_raw))
    ) %>%
    rowwise() %>%
    mutate(
      matched_icd = {
        matches <- c(icd_3, icd_4, icd_5)
        hit <- matches[matches %in% icd_codes_input]
        if (length(hit) > 0) hit[1] else NA_character_
      }
    ) %>%
    ungroup() %>%
    filter(
      !is.na(matched_icd),
      !is.na(separations),
      !is.na(age_group_raw),
      !str_detect(str_to_lower(str_trim(age_group_raw)), "^n\\.p\\.?$|not reported")
    )

  abs_erp <- read_excel(abs_file, sheet = "Table", skip = 7)
  names(abs_erp) <- clean_colnames(names(abs_erp))

  age_col <- names(abs_erp)[str_detect(names(abs_erp), "^age$|^age_")]
  pop_col <- names(abs_erp)[str_detect(names(abs_erp), "^population$|^value$|^estimated_resident_population")]

  if (length(age_col) == 0 || length(pop_col) == 0) {
    stop("Could not identify Age/Population columns in ABS ERP file.", call. = FALSE)
  }

  abs_single_age <- abs_erp %>%
    transmute(
      age = suppressWarnings(as.integer(.data[[age_col[1]]])),
      population = suppressWarnings(as.numeric(.data[[pop_col[1]]]))
    ) %>%
    filter(!is.na(age), !is.na(population), age >= 0, age <= 120)

  out <- target_age_groups %>%
    rowwise() %>%
    mutate(
      cases = sum(
        data_use$separations[
          map_int(map_chr(data_use$age_group_raw, map_pdx_age_to_bucket), function(bucket) {
            if (is.na(bucket)) return(NA_integer_)
            if (bucket == "Age under 1") return(0L)
            if (bucket == "Age 1-4 yrs") return(1L)
            if (bucket == "Age 85+ yrs") return(85L)
            as.integer(str_match(bucket, "Age\\s+(\\d+)-(\\d+)\\s+yrs")[1, 2])
          }) >= lower &
            map_int(map_chr(data_use$age_group_raw, map_pdx_age_to_bucket), function(bucket) {
              if (is.na(bucket)) return(NA_integer_)
              if (bucket == "Age under 1") return(0L)
              if (bucket == "Age 1-4 yrs") return(4L)
              if (bucket == "Age 85+ yrs") return(200L)
              as.integer(str_match(bucket, "Age\\s+(\\d+)-(\\d+)\\s+yrs")[1, 3])
            }) <= upper
        ],
        na.rm = TRUE
      ),
      population = sum(abs_single_age$population[abs_single_age$age >= lower & abs_single_age$age <= upper], na.rm = TRUE),
      rate_per_100k = cases / population * 100000
    ) %>%
    ungroup() %>%
    select(age_group, cases, population, rate_per_100k)

  out
}

build_aus_panel <- function() {
  dx_file <- aus_dx_candidates[file.exists(aus_dx_candidates)][1]

  if (!is.na(dx_file)) {
    aus_rates <- read_aus_from_source(dx_file, aus_abs_file)
    qc_source <- dx_file
    qc_method <- "derived from diagnosis workbook and ABS ERP workbook"
  } else {
    aus_rates <- readr::read_csv(aus_fallback_rates_file, show_col_types = FALSE) %>%
      transmute(
        age_group = standardise_age_label(report_group),
        cases = separations,
        population = population,
        rate_per_100k = rate
      )
    qc_source <- aus_fallback_rates_file
    qc_method <- "fallback to precomputed Australia coarse-bin rates because diagnosis workbook was not found"
  }

  list(
    data = aus_rates %>%
      mutate(
        country = "Australia",
        source_file = qc_source,
        source_label = "Australian PDx July-June hospital separations",
        period = aus_period,
        measure = "hospital_separation_rate_per_100k"
      ) %>%
      select(country, source_file, source_label, period, measure, age_group, cases, population, rate_per_100k),
    qc = tibble(
      country = "Australia",
      item = c("source_file", "method"),
      value = c(qc_source, qc_method)
    )
  )
}

build_us_panel <- function() {
  us_data <- readr::read_csv(us_file, show_col_types = FALSE) %>%
    filter(`Flu Season` == "2023-2024", `Age Group` != "All Ages") %>%
    transmute(
      country = "United States",
      source_file = us_file,
      source_label = "CDC influenza burden estimates",
      period = us_period,
      measure = "hospitalization_rate_per_100k",
      age_group = standardise_age_label(`Age Group`),
      cases = Hospitalizations,
      population = Population,
      rate_per_100k = `Hospitalization Rate`
    )

  list(
    data = us_data,
    qc = tibble(
      country = "United States",
      item = c("season_filter", "excluded_age_group", "measure_column"),
      value = c("2023-2024", "All Ages", "Hospitalization Rate")
    )
  )
}

build_uk_panel <- function() {
  uk_filtered <- readr::read_csv(uk_file, show_col_types = FALSE) %>%
    filter(
      metric == "influenza_healthcare_hospitalAdmissionRateByWeek",
      geography == "England",
      sex == "all",
      date >= uk_season_start,
      date <= uk_season_end
    )

  uk_data <- uk_filtered %>%
    group_by(age) %>%
    summarise(rate_per_100k = sum(metric_value, na.rm = TRUE), weeks_included = n(), .groups = "drop") %>%
    transmute(
      country = "United Kingdom",
      source_file = uk_file,
      source_label = "UKHSA England weekly influenza hospital admission rates",
      period = uk_period,
      measure = "season_total_hospital_admission_rate_per_100k",
      age_group = standardise_age_label(age),
      cases = NA_real_,
      population = NA_real_,
      rate_per_100k = rate_per_100k
    )

  list(
    data = uk_data,
    qc = tibble(
      country = "United Kingdom",
      item = c("season_window_start", "season_window_end", "geography", "aggregation_rule", "measure_column", "weeks_per_age_band"),
      value = c(as.character(uk_season_start), as.character(uk_season_end), "England", "sum of weekly rates across season window", "metric_value", as.character(n_distinct(uk_filtered$date)))
    )
  )
}

aus_panel <- build_aus_panel()
us_panel <- build_us_panel()
uk_panel <- build_uk_panel()

plot_data <- bind_rows(aus_panel$data, us_panel$data, uk_panel$data) %>%
  mutate(country = factor(country, levels = c("Australia", "United States", "United Kingdom")))

plot_display_data <- bind_rows(
  plot_data %>%
    filter(country == "Australia") %>%
    mutate(age_order = 1:5, x_pos = seq(1, 8, length.out = 5)),
  plot_data %>%
    filter(country == "United States") %>%
    mutate(age_order = 1:5, x_pos = seq(1, 8, length.out = 5)),
  plot_data %>%
    filter(country == "United Kingdom") %>%
    mutate(age_order = 1:8, x_pos = seq(1, 8, length.out = 8))
)

qc_data <- bind_rows(
  aus_panel$qc,
  us_panel$qc,
  uk_panel$qc
)

qc_data <- bind_rows(
  qc_data,
  tibble(
      country = "Figure",
      item = c("panel_layout", "bar_width"),
      value = c("three equal-width arranged panels", "0.64 on shared 0.5-8.5 x-range")
  )
)

write_csv(plot_data, plot_data_output_csv, na = "")
write_csv(qc_data, qc_output_csv, na = "")

panel_fill <- "#C24E3A"
y_max <- max(plot_data$rate_per_100k, na.rm = TRUE) * 1.16

make_country_panel <- function(df, panel_title) {
  ggplot(df, aes(x = x_pos, y = rate_per_100k)) +
    geom_col(fill = panel_fill, width = 0.64) +
    geom_text(
      aes(label = sprintf("%.1f", rate_per_100k)),
      vjust = -0.35,
      size = 3.3,
      color = "#2F2F2F"
    ) +
    scale_x_continuous(
      limits = c(0.5, 8.5),
      breaks = df$x_pos,
      labels = df$age_group,
      expand = c(0, 0)
    ) +
    scale_y_continuous(
      limits = c(0, y_max),
      labels = function(x) sprintf("%.1f", x),
      expand = expansion(mult = c(0, 0))
    ) +
    labs(title = panel_title, x = NULL, y = NULL) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.border = element_blank(),
      axis.line = element_line(color = "black", linewidth = 0.8),
      axis.ticks = element_line(color = "black", linewidth = 0.6),
      plot.title = element_text(face = "bold", size = 12, hjust = 0.5),
      axis.text.x = element_text(angle = 30, hjust = 1, size = 10),
      axis.text.y = element_text(size = 10),
      plot.margin = margin(8, 8, 8, 8)
    )
}

p_aus <- make_country_panel(filter(plot_display_data, country == "Australia"), "Australia")
p_us <- make_country_panel(filter(plot_display_data, country == "United States"), "United States")
p_uk <- make_country_panel(filter(plot_display_data, country == "United Kingdom"), "United Kingdom")

p <- ggarrange(
  p_aus,
  p_us,
  p_uk,
  ncol = 3,
  widths = c(1, 1, 1),
  align = "hv"
)

top_header <- ggarrange(
  text_grob("Baseline Influenza Hospitalisation Burden by Age", face = "bold", size = 16, x = 0.06, hjust = 0),
  text_grob("2023-2024 in Australia, United Kingdom & United States", face = "plain", size = 12, x = 0.06, hjust = 0),
  ncol = 1,
  heights = c(0.58, 0.42)
)

p <- ggarrange(
  top_header,
  p,
  ncol = 1,
  heights = c(0.11, 0.89)
)

p <- annotate_figure(
  p,
  bottom = text_grob("Age group", face = "bold", size = 13),
  left = text_grob("Rate per 100,000", rot = 90, face = "bold", size = 13)
)

ggsave(plot_output_png, p, width = 14, height = 5.8, dpi = 600, bg = "white")

message("Saved: ", plot_data_output_csv)
message("Saved: ", qc_output_csv)
message("Saved: ", plot_output_png)
