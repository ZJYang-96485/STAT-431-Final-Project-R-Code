# ============================================================
# Figure 4(a): Compressive Strength Distribution
# Standalone, reproducible figure script.
# Run from the STAT 431 project root.
# Output: figures/figure4a_strength_distribution.pdf
# ============================================================

dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)
draw_figure_4a <- function() {
# ============================================================
# STAT 431 FINAL PROJECT
# Figure 4(a): Compressive Strength Distribution
#
# Publication style: 7.5 x 5.0 inches
# Base R graphics only
# ============================================================


# 1. LOAD DATA
# ============================================================

dat <- read.csv(
  file.path("data", "processed", "concrete_cleaned.csv")
)

y <- dat$strength_mpa


# 2. COLOR PALETTE
# ============================================================

navy   <- "#13294B"
blue   <- "#245E91"
orange <- "#C17A36"
green  <- "#6E8A69"

hist_fill <- "#C5DCEE"
black <- "#000000"


# 3. SUMMARY STATISTICS
# ============================================================

n_obs <- length(y)

y_mean   <- mean(y)
y_median <- median(y)
y_sd     <- sd(y)


# 4. HISTOGRAM AND DENSITY
# ============================================================

# Preserve the original 25-bin specification
hist_breaks <- seq(
  min(y),
  max(y),
  length.out = 26
)

hist_obj <- hist(
  y,
  breaks = hist_breaks,
  probability = TRUE,
  plot = FALSE,
  include.lowest = TRUE
)

dens <- density(
  y,
  adjust = 1
)

# Y-axis range with space for the legend
y_max <- max(hist_obj$density, dens$y) * 1.18
y_max <- ceiling(y_max / 0.005) * 0.005


# 5. GRAPHICS SETTINGS
# ============================================================

old_par <- par(no.readonly = TRUE)

par(
  family = "serif",
  ps = 12,
  
  mar = c(3.7, 4.0, 2.6, 0.8),
  mgp = c(2.15, 0.65, 0),
  
  xaxs = "i",
  yaxs = "i",
  
  tcl = -0.28,
  
  bg = "white",
  fg = black,
  
  cex = 1
)


# 6. DRAW HISTOGRAM
# ============================================================

hist(
  y,
  breaks = hist_breaks,
  probability = TRUE,
  
  col = hist_fill,
  border = "white",
  lwd = 0.8,
  
  main = "",
  xlab = "",
  ylab = "",
  
  xlim = c(0, 90),
  ylim = c(0, y_max),
  
  axes = FALSE,
  
  xaxs = "i",
  yaxs = "i"
)


# 7. DENSITY CURVE
# ============================================================

lines(
  dens,
  col = blue,
  lwd = 2.2
)


# 8. MEAN AND MEDIAN
# ============================================================

abline(
  v = y_mean,
  col = orange,
  lwd = 2.2,
  lty = 2
)

abline(
  v = y_median,
  col = green,
  lwd = 2.2,
  lty = 3
)


# 9. MAJOR AND MINOR TICKS
# ============================================================

x_major <- seq(0, 80, by = 20)
x_minor <- seq(0, 90, by = 10)

x_minor <- setdiff(x_minor, x_major)

y_major <- seq(0, y_max, by = 0.005)

y_minor <- seq(0, y_max, by = 0.0025)

y_minor <- y_minor[
  !sapply(
    y_minor,
    function(v) any(abs(v - y_major) < 1e-8)
  )
]

# Bottom major ticks
axis(
  1,
  at = x_major,
  labels = x_major,
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28,
  cex.axis = 0.82,
  font = 2
)

# Left major ticks
axis(
  2,
  at = y_major,
  labels = sprintf("%.3f", y_major),
  las = 1,
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28,
  cex.axis = 0.80,
  font = 2
)

# Top and right major ticks
axis(
  3,
  at = x_major,
  labels = FALSE,
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28
)

axis(
  4,
  at = y_major,
  labels = FALSE,
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28
)

# Bottom and left minor ticks
axis(
  1,
  at = x_minor,
  labels = FALSE,
  lwd = 0,
  lwd.ticks = 0.9,
  tcl = -0.14
)

axis(
  2,
  at = y_minor,
  labels = FALSE,
  lwd = 0,
  lwd.ticks = 0.9,
  tcl = -0.14
)

# Top and right minor ticks
axis(
  3,
  at = x_minor,
  labels = FALSE,
  lwd = 0,
  lwd.ticks = 0.9,
  tcl = -0.14
)

axis(
  4,
  at = y_minor,
  labels = FALSE,
  lwd = 0,
  lwd.ticks = 0.9,
  tcl = -0.14
)


# 10. FULL FOUR-SIDED BLACK FRAME
# ============================================================

box(
  col = black,
  lwd = 1.25
)


# 11. TITLE AND AXIS LABELS
# ============================================================

title(
  main = "(a) Compressive strength distribution",
  xlab = "",
  ylab = "",
  font.main = 2,
  cex.main = 1.0,
  col.main = black
)

mtext(
  "Compressive strength (MPa)",
  side = 1,
  line = 2.15,
  font = 2,
  cex = 0.92
)

mtext(
  "Density",
  side = 2,
  line = 2.35,
  font = 2,
  cex = 0.92
)


# 12. SINGLE CLEAN ANNOTATION BLOCK
# ============================================================

# All four statistics share one frameless legend.
# No separate text annotation is drawn.

legend_x0 <- 52
legend_x1 <- 56
legend_text_x <- 58

legend_y <- c(
  y_max * 0.88,
  y_max * 0.80,
  y_max * 0.72,
  y_max * 0.64
)

# Mean line sample
segments(
  legend_x0, legend_y[1],
  legend_x1, legend_y[1],
  col = orange,
  lwd = 2.2,
  lty = 2
)

# Median line sample
segments(
  legend_x0, legend_y[2],
  legend_x1, legend_y[2],
  col = green,
  lwd = 2.2,
  lty = 3
)

# Aligned annotation text
text(
  legend_text_x,
  legend_y[1],
  sprintf("Mean = %.2f MPa", y_mean),
  adj = c(0, 0.5),
  cex = 0.79
)

text(
  legend_text_x,
  legend_y[2],
  sprintf("Median = %.2f MPa", y_median),
  adj = c(0, 0.5),
  cex = 0.79
)

text(
  legend_text_x,
  legend_y[3],
  sprintf("n = %s", format(n_obs, big.mark = ",")),
  adj = c(0, 0.5),
  cex = 0.79
)

text(
  legend_text_x,
  legend_y[4],
  sprintf("SD = %.2f MPa", y_sd),
  adj = c(0, 0.5),
  cex = 0.79
)


# 13. RESTORE GRAPHICS PARAMETERS
# ============================================================

par(old_par)

cat(
  "STAT 431 Final Project: Figure 4(a) completed.\n"
)

}

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
grDevices::pdf(
  file = file.path("figures", "figure4a_strength_distribution.pdf"),
  width = 7.5,
  height = 5.0,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(
  draw_figure_4a(),
  finally = grDevices::dev.off()
)

# Also display the figure in the active RStudio graphics device.
draw_figure_4a()
cat("Exported figures/figure4a_strength_distribution.pdf\n")
