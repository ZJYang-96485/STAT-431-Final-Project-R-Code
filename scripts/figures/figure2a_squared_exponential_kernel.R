# ============================================================
# Figure 2(a): Squared-Exponential Covariance Kernel
# Standalone, reproducible figure script.
# Run from the STAT 431 project root.
# Output: figures/figure2a_squared_exponential_kernel.pdf
# ============================================================


draw_figure_2a <- function() {
# ============================================================
# STAT 431 FINAL PROJECT
# Figure 2(a): Squared-Exponential Covariance Kernel
# Gaussian Process Regression
#
# Publication-style scientific figure
# Output: RStudio Plots pane and a standalone PDF in figures/
# ============================================================


# 1. PARAMETERS
# ============================================================

distance <- seq(0, 1, length.out = 1000)

length_scales <- c(0.10, 0.20, 0.40)

kernel_colors <- c(
  "#245E91",
  "#C17A36",
  "#6E8A69"
)

kernel_function <- function(r, ell) {
  exp(-0.5 * (r / ell)^2)
}

major_ticks <- seq(0, 1, by = 0.2)
minor_ticks <- seq(0.1, 0.9, by = 0.1)


# 2. GRAPHICAL PARAMETERS
# ============================================================

old_par <- par(no.readonly = TRUE)

par(
  family = "serif",
  cex = 1,
  mar = c(3.9, 4.0, 2.5, 0.8),
  mgp = c(2.1, 0.65, 0),
  xaxs = "i",
  yaxs = "i"
)


# 3. INITIALIZE PLOT
# ============================================================

plot(
  NA,
  xlim = c(0, 1),
  ylim = c(0, 1),
  type = "n",
  axes = FALSE,
  ann = FALSE,
  frame.plot = FALSE
)


# 4. COVARIANCE CURVES
# ============================================================

for (i in seq_along(length_scales)) {
  
  lines(
    distance,
    kernel_function(distance, length_scales[i]),
    col = kernel_colors[i],
    lwd = 2.2,
    lty = 1
  )
}


# 5. FULL BLACK FRAME
# ============================================================

box(
  col = "black",
  lwd = 2.2
)


# 6. MAJOR TICKS
# ============================================================

axis(
  1,
  at = major_ticks,
  labels = sprintf("%.1f", major_ticks),
  lwd = 0,
  lwd.ticks = 1.4,
  tcl = 0.35
)

axis(
  2,
  at = major_ticks,
  labels = sprintf("%.1f", major_ticks),
  las = 1,
  lwd = 0,
  lwd.ticks = 1.4,
  tcl = 0.35
)

axis(
  3,
  at = major_ticks,
  labels = FALSE,
  lwd = 0,
  lwd.ticks = 1.4,
  tcl = 0.35
)

axis(
  4,
  at = major_ticks,
  labels = FALSE,
  lwd = 0,
  lwd.ticks = 1.4,
  tcl = 0.35
)


# 7. MINOR TICKS
# ============================================================

minor_only <- setdiff(minor_ticks, major_ticks)

for (side in 1:4) {
  
  axis(
    side,
    at = minor_only,
    labels = FALSE,
    lwd = 0,
    lwd.ticks = 1.0,
    tcl = 0.18
  )
}


# 8. TITLE
# ============================================================

title(
  main = "Squared-Exponential Covariance Kernel",
  line = 1.0,
  cex.main = 1.0,
  font.main = 2
)


# ============================================================
# 9. CLEAN AXIS ANNOTATIONS
# ============================================================

mtext(
  expression(paste("Input separation, ", italic(r))),
  side = 1,
  line = 2.0,
  cex = 1.0,
  font = 2
)

mtext(
  expression(paste("Correlation, ", rho(r))),
  side = 2,
  line = 2.0,
  cex = 1.0,
  font = 2
)


# ============================================================
# 10. CLEAN LEGEND
# ============================================================

legend(
  "topright",
  legend = c(
    "Length scale = 0.10",
    "Length scale = 0.20",
    "Length scale = 0.40"
  ),
  col = kernel_colors,
  lty = 1,
  lwd = 2.2,
  bty = "n",
  cex = 0.85,
  inset = 0.025,
  y.intersp = 1.1
)



# 11. RESTORE GRAPHICAL PARAMETERS
# ============================================================

par(old_par)

cat("STAT 431 Final Project: Figure 2(a) displayed.\n")

}

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
grDevices::pdf(
  file = file.path("figures", "figure2a_squared_exponential_kernel.pdf"),
  width = 7.5,
  height = 5.0,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(
  draw_figure_2a(),
  finally = grDevices::dev.off()
)

# Also display the figure in the active RStudio graphics device.
draw_figure_2a()
cat("Exported figures/figure2a_squared_exponential_kernel.pdf\n")
