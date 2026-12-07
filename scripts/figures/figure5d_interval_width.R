# STAT 431 Figure 5 individual panel: figure5d_interval_width
# Requires results/models/Figure5_final_experiment.rds from
# scripts/analysis/figure5_ivr_analysis.R.

source("R/figure5_plot_helpers.R")

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
grDevices::pdf(
  file = file.path("figures", "figure5d_interval_width.pdf"),
  width = 7.6,
  height = 6.2,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(show_figure5d(), finally = grDevices::dev.off())

# Display in RStudio after exporting.
show_figure5d()
cat("Exported figures/figure5d_interval_width.pdf\n")
