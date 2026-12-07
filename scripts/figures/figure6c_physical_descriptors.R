# STAT 431 Figure 6 individual panel: figure6c_physical_descriptors
# Requires the CSV outputs from scripts/analysis/figure6_model_selection.R.

source("R/figure6_plot_helpers.R")

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
grDevices::pdf(
  file = file.path("figures", "figure6c_physical_descriptors.pdf"),
  width = 11.0,
  height = 6.6,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(show_figure6c(), finally = grDevices::dev.off())

# Display in RStudio after exporting.
show_figure6c()
cat("Exported figures/figure6c_physical_descriptors.pdf\n")
