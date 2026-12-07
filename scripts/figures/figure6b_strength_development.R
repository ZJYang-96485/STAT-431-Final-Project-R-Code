# STAT 431 Figure 6 individual panel: figure6b_strength_development
# Requires the CSV outputs from scripts/analysis/figure6_model_selection.R.

source("R/figure6_plot_helpers.R")

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
grDevices::pdf(
  file = file.path("figures", "figure6b_strength_development.pdf"),
  width = 13.0,
  height = 7.4,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(show_figure6b(), finally = grDevices::dev.off())

# Display in RStudio after exporting.
show_figure6b()
cat("Exported figures/figure6b_strength_development.pdf\n")
