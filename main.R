source("R/setup.R")

dir.create("figures", showWarnings = FALSE)
dir.create("data", showWarnings = FALSE)

# clean up data, and create the different subsets we need
source("analysis/prepare_data.R")

# summary plots
source("analysis/produce_summary_plots.R")

# summary plots for data restricted to severe only
source("analysis/produce_summary_plots_hosp.R")

# main model analysis (all 4 viruses only)
source("analysis/model_analysis.R")

# custom combined figure layout
source("analysis/model_analysis_combined_custom.R")

# data restricted to severe only (and all 4 viruses)
source("analysis/model_analysis_hosp.R")

# analysis of each pathogen separately
source("analysis/model_analysis_each_pathogen.R")

# absolute proportion results table
source("analysis/results_absolute_proportion_table.R")

# stacked combined figure layout
source("analysis/stacked_combined_plots.R")

# influenza baseline burden analysis
source("Baseline Burden/influenza_country_panels.R")
source("Baseline Burden/render_proportions_panel_for_combined.R")
source("Baseline Burden/combine_country_panels_with_proportions.R")
