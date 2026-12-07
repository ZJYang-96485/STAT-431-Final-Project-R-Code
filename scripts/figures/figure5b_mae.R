# STAT 431 Figure 5 individual panel: figure5b_mae
# Requires results/models/Figure5_final_experiment.rds from
# scripts/analysis/figure5_ivr_analysis.R.

source("R/figure5_plot_helpers.R")

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
grDevices::pdf(
  file = file.path("figures", "figure5b_mae.pdf"),
  width = 7.6,
  height = 6.2,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(show_figure5b(), finally = grDevices::dev.off())

# Display in RStudio after exporting.
show_figure5b()
cat("Exported figures/figure5b_mae.pdf\n")
