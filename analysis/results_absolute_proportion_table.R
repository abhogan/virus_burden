if (!exists("Age_Levels")) {
  source("R/setup.R")
}

required_result_files <- c(
  "data/model_fit_absolute_main.csv",
  "data/model_fit_absolute_hosp.csv",
  "data/model_fit_each_virus_absprop_main.csv"
)

missing_result_files <- required_result_files[!file.exists(required_result_files)]
if (length(missing_result_files) > 0) {
  stop(
    "Missing saved model-fit result file(s): ",
    paste(missing_result_files, collapse = ", "),
    ". Run analysis/model_analysis.R and analysis/model_analysis_hosp.R before this table script.",
    call. = FALSE
  )
}

format_ci_cell <- function(estimate, lower, upper, digits = 1) {
  paste0(
    sprintf(paste0("%.", digits, "f"), estimate * 100),
    " [",
    sprintf(paste0("%.", digits, "f"), lower * 100),
    ", ",
    sprintf(paste0("%.", digits, "f"), upper * 100),
    "]"
  )
}

format_model_results <- function(results, value_name) {
  results %>%
    mutate(
      Age_Category = factor(Age_Category, levels = Age_Levels),
      value = format_ci_cell(Estimate, Lower, Upper)
    ) %>%
    arrange(Age_Category) %>%
    select(Age_Category, value) %>%
    rename(`Age category` = Age_Category, !!value_name := value)
}

format_multi_model_results <- function(results) {
  results %>%
    mutate(
      Age_Category = factor(Age_Category, levels = Age_Levels),
      Measure = factor(Measure, levels = c("hMPV", "PIV", "RSV")),
      value = format_ci_cell(Estimate, Lower, Upper)
    ) %>%
    arrange(Age_Category, Measure) %>%
    select(Age_Category, Measure, value) %>%
    pivot_wider(names_from = Measure, values_from = value) %>%
    rename(
      `Age category` = Age_Category,
      `hMPV [95% CI]` = hMPV,
      `PIV [95% CI]` = PIV,
      `RSV [95% CI]` = RSV
    )
}

section_a_title <- "A) Absolute proportion of non-influenza detections in main dataset"
section_b_title <- "B) Absolute proportion of non-influenza detections in hospitalised dataset"
section_c_title <- "C) Absolute proportion of detections for each virus relative to influenza virus"

model_fit_absolute_main <- read_csv("data/model_fit_absolute_main.csv", show_col_types = FALSE)
model_fit_absolute_hosp <- read_csv("data/model_fit_absolute_hosp.csv", show_col_types = FALSE)
model_fit_each_virus_absprop_main <- read_csv("data/model_fit_each_virus_absprop_main.csv", show_col_types = FALSE)

section_a <- format_model_results(model_fit_absolute_main, "Non-influenza proportion [95% CI]")
section_b <- format_model_results(model_fit_absolute_hosp, "Non-influenza proportion [95% CI]")
section_c <- format_multi_model_results(model_fit_each_virus_absprop_main)

absolute_proportion_results_table <- bind_rows(
  section_a %>%
    mutate(Section = "A", Title = section_a_title, .before = 1),
  section_b %>%
    mutate(Section = "B", Title = section_b_title, .before = 1),
  section_c %>%
    mutate(Section = "C", Title = section_c_title, .before = 1)
)

write_csv(absolute_proportion_results_table, "data/absolute_proportion_results_table.csv", na = "")

draw_table <- function(table_data, title, x, y, width, height, col_widths = NULL, title_wrap_width = 90) {
  n_rows <- nrow(table_data)
  n_cols <- ncol(table_data)
  col_widths <- col_widths %||% rep(1 / n_cols, n_cols)
  col_widths <- col_widths / sum(col_widths)
  title_text <- paste(strwrap(title, width = title_wrap_width), collapse = "\n")

  title_h <- 0.155
  header_h <- 0.090
  row_h <- (1 - title_h - header_h) / n_rows

  grid.rect(
    x = x,
    y = y,
    width = width,
    height = height,
    just = c("left", "top"),
    gp = gpar(fill = "white", col = NA)
  )

  grid.text(
    title_text,
    x = x,
    y = y - height * title_h / 2,
    just = c("left", "center"),
    gp = gpar(fontface = "bold", fontsize = 6.8, col = "black", fontfamily = "sans", lineheight = 0.92)
  )

  header_y <- y - height * title_h

  grid.lines(
    x = c(x, x + width),
    y = rep(header_y, 2),
    gp = gpar(col = "black", lwd = 0.55)
  )

  col_left <- x + width * c(0, cumsum(col_widths[-length(col_widths)]))
  col_center <- col_left + width * col_widths / 2

  for (i in seq_len(n_cols)) {
    header_x <- if (i == 1) col_left[i] + width * col_widths[i] * 0.035 else col_left[i] + width * col_widths[i] * 0.035
    grid.text(
      names(table_data)[i],
      x = header_x,
      y = header_y - height * header_h / 2,
      just = c("left", "center"),
      gp = gpar(fontface = "bold", fontsize = 6.8, col = "black", fontfamily = "sans")
    )
  }

  grid.lines(
    x = c(x, x + width),
    y = rep(header_y - height * header_h, 2),
    gp = gpar(col = "black", lwd = 0.25)
  )

  for (r in seq_len(n_rows)) {
    row_top <- header_y - height * header_h - height * row_h * (r - 1)
    fill_col <- if (r %% 2 == 1) "#edf2f1" else "white"

    grid.rect(
      x = x,
      y = row_top,
      width = width,
      height = height * row_h,
      just = c("left", "top"),
      gp = gpar(fill = fill_col, col = NA)
    )

    for (i in seq_len(n_cols)) {
      cell_x <- col_left[i] + width * col_widths[i] * 0.035
      grid.text(
        as.character(table_data[[i]][r]),
        x = cell_x,
        y = row_top - height * row_h / 2,
        just = c("left", "center"),
        gp = gpar(fontsize = 6.7, col = "black", fontfamily = "sans")
      )
    }
  }

  grid.lines(
    x = c(x, x + width),
    y = rep(y - height, 2),
    gp = gpar(col = "black", lwd = 0.25)
  )
}

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

png(
  filename = "figures/absolute_proportion_results_table.png",
  width = 9.8,
  height = 5.4,
  units = "in",
  res = 300,
  bg = "white"
)

grid.newpage()
grid.rect(gp = gpar(fill = "white", col = NA))

draw_table(
  section_a,
  title = section_a_title,
  x = 0.055,
  y = 0.920,
  width = 0.415,
  height = 0.340,
  col_widths = c(0.42, 0.58),
  title_wrap_width = 120
)

draw_table(
  section_b,
  title = section_b_title,
  x = 0.530,
  y = 0.920,
  width = 0.415,
  height = 0.340,
  col_widths = c(0.42, 0.58),
  title_wrap_width = 120
)

draw_table(
  section_c,
  title = section_c_title,
  x = 0.055,
  y = 0.565,
  width = 0.890,
  height = 0.340,
  col_widths = c(0.25, 0.25, 0.25, 0.25),
  title_wrap_width = 105
)

dev.off()
