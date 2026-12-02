library(magick)

base_dir <- "Baseline Burden"
output_figures_dir <- file.path(base_dir, "figures")
dir.create(output_figures_dir, showWarnings = FALSE, recursive = TRUE)

proportions_plot_path <- "figures/proportions.png"
combined_proportions_plot_path <- file.path(output_figures_dir, "proportions_for_combined.png")
country_panels_plot_path <- file.path(output_figures_dir, "influenza_country_panels_rate_by_age.png")
combined_output_png <- file.path(output_figures_dir, "influenza_combined_proportions_and_country_panels.png")

top_panel_path <- if (file.exists(combined_proportions_plot_path)) {
  combined_proportions_plot_path
} else {
  proportions_plot_path
}

if (!file.exists(top_panel_path)) {
  stop("Required file not found: ", top_panel_path, call. = FALSE)
}

if (!file.exists(country_panels_plot_path)) {
  stop("Required file not found: ", country_panels_plot_path, call. = FALSE)
}

# Second-pass layout:
# 1) Trim both panels.
# 2) Expand the combined width beyond the trimmed top-panel width so panel B
#    can use more horizontal space and therefore scale up vertically.
# 3) Center panel A on that wider canvas and scale panel B to the wider width
#    while preserving its aspect ratio.
panel_label_size <- 95
panel_label_offset <- "+16+10"
vertical_gap_px <- 72
combined_width_scale <- 1.28
top_panel_scale <- combined_width_scale

top_img <- image_trim(image_background(image_read(top_panel_path), "white", flatten = TRUE))
bottom_img <- image_trim(image_background(image_read(country_panels_plot_path), "white", flatten = TRUE))

target_width <- as.integer(image_info(top_img)$width * combined_width_scale)

top_img <- image_resize(top_img, geometry = paste0(as.integer(image_info(top_img)$width * top_panel_scale), "x"))
bottom_img <- image_resize(bottom_img, geometry = paste0(target_width, "x"))

format_panel <- function(img, label, target_width) {
  padded <- image_extent(
    img,
    geometry = paste0(image_info(img)$width, "x", image_info(img)$height + 50),
    gravity = "south",
    color = "white"
  )

  padded %>%
    image_extent(
      geometry = paste0(target_width, "x", image_info(.)$height),
      gravity = "center",
      color = "white"
    ) %>%
    image_border(color = "white", geometry = "8x6") %>%
    image_annotate(
      label,
      size = panel_label_size,
      color = "black",
      font = "sans",
      location = panel_label_offset,
      gravity = "northwest"
    )
}

top_img <- format_panel(top_img, "A", target_width)
bottom_img <- format_panel(bottom_img, "B", target_width)

v_gap <- image_blank(width = target_width, height = vertical_gap_px, color = "white")

combined <- image_append(c(top_img, v_gap, bottom_img), stack = TRUE)

image_write(combined, path = combined_output_png, format = "png")
image_write(combined, path = "figures/Fig2.png", format = "png")

message("Saved: ", combined_output_png)
