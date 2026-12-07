# ============================================================
# Figure 4(b): Zero-Concentration Proportions
# Standalone, reproducible figure script.
# Run from the STAT 431 project root.
# Output: figures/figure4b_zero_concentration.pdf
# ============================================================

dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)
draw_figure_4b <- function() {
# ============================================================
# STAT 431 FINAL PROJECT
# Figure 4(b): Zero-Concentration Proportions
#
# Publication style: 7.5 x 5.0 inches
# Base R graphics only
# ============================================================


# 1. LOAD DATA
# ============================================================

dat <- read.csv(
  file.path("data", "processed", "concrete_cleaned.csv")
)

mixture_vars <- c(
  "cement",
  "slag",
  "fly_ash",
  "water",
  "superplasticizer",
  "coarse_aggregate",
  "fine_aggregate"
)

display_names <- c(
  "Cement",
  "Blast furnace slag",
  "Fly ash",
  "Water",
  "Superplasticizer",
  "Coarse aggregate",
  "Fine aggregate"
)


# 2. CALCULATE ZERO PROPORTIONS
# ============================================================

zero_prop <- sapply(
  dat[mixture_vars],
  function(x) mean(x == 0, na.rm = TRUE) * 100
)

# Sort from highest to lowest
ord <- order(zero_prop, decreasing = TRUE)

zero_prop <- zero_prop[ord]
plot_names <- display_names[ord]


# 3. COLOR PALETTE
# ============================================================

navy <- "#13294B"
blue <- "#245E91"
bar_fill <- "#B8D5EA"
dark_gray <- "#333333"
black <- "#000000"


# 4. GRAPHICS SETTINGS
# ============================================================

old_par <- par(no.readonly = TRUE)

par(
  family = "serif",
  ps = 12,
  
  mar = c(3.7, 6.0, 2.6, 0.8),
  mgp = c(2.15, 0.65, 0),
  
  xaxs = "i",
  yaxs = "i",
  
  tcl = -0.28,
  
  bg = "white",
  fg = black,
  
  cex = 1
)


# 5. PLOT REGION
# ============================================================

x_max <- min(
  100,
  ceiling((max(zero_prop) + 15) / 10) * 10
)

y_pos <- rev(seq_along(zero_prop))

plot(
  NA,
  xlim = c(0, x_max),
  ylim = c(0.5, length(zero_prop) + 0.5),
  
  axes = FALSE,
  xlab = "",
  ylab = "",
  
  main = "",
  xaxs = "i",
  yaxs = "i"
)


# 6. HORIZONTAL BARS
# ============================================================

for (i in seq_along(zero_prop)) {
  
  rect(
    xleft = 0,
    ybottom = y_pos[i] - 0.29,
    xright = zero_prop[i],
    ytop = y_pos[i] + 0.29,
    
    col = bar_fill,
    border = blue,
    lwd = 1.0
  )
}


# 7. DIRECT PERCENTAGE ANNOTATIONS
# ============================================================

text(
  x = pmin(zero_prop + 1.5, x_max - 0.8),
  y = y_pos,
  
  labels = sprintf("%.1f%%", zero_prop),
  
  adj = c(0, 0.5),
  cex = 0.79,
  font = 2,
  col = dark_gray
)


# 8. MAJOR AND MINOR X-AXIS TICKS
# ============================================================

x_major <- seq(0, x_max, by = 10)

x_minor <- seq(0, x_max, by = 5)
x_minor <- setdiff(x_minor, x_major)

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

# Top major ticks
axis(
  3,
  at = x_major,
  labels = FALSE,
  
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28
)

# Bottom minor ticks
axis(
  1,
  at = x_minor,
  labels = FALSE,
  
  lwd = 0,
  lwd.ticks = 0.9,
  tcl = -0.14
)

# Top minor ticks
axis(
  3,
  at = x_minor,
  labels = FALSE,
  
  lwd = 0,
  lwd.ticks = 0.9,
  tcl = -0.14
)


# 9. Y-AXIS INGREDIENT LABELS
# ============================================================

axis(
  2,
  at = y_pos,
  labels = plot_names,
  
  las = 1,
  
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28,
  
  cex.axis = 0.78,
  font = 2
)

# Right-side ticks
axis(
  4,
  at = y_pos,
  labels = FALSE,
  
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28
)


# 10. FULL BLACK FRAME
# ============================================================

box(
  col = black,
  lwd = 1.25
)


# 11. TITLE AND AXIS LABEL
# ============================================================

title(
  main = "(b) Frequency of zero-valued constituents",
  font.main = 2,
  cex.main = 1.0,
  col.main = black
)

mtext(
  "Observations with zero constituent content (%)",
  side = 1,
  line = 2.15,
  font = 2,
  cex = 0.92
)


# 12. RESTORE GRAPHICS PARAMETERS
# ============================================================

par(old_par)


# 13. PRINT RESULTS
# ============================================================

zero_audit <- data.frame(
  constituent = plot_names,
  zero_count = as.integer(
    sapply(
      dat[mixture_vars[ord]],
      function(x) sum(x == 0, na.rm = TRUE)
    )
  ),
  zero_percentage = round(zero_prop, 2)
)

cat("\nSTAT 431 FINAL PROJECT\n")
cat("(b) Frequency of zero-valued constituents\n\n")

print(zero_audit)

cat("\nFigure 4(b) displayed successfully.\n")

}

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
grDevices::pdf(
  file = file.path("figures", "figure4b_zero_concentration.pdf"),
  width = 7.5,
  height = 5.0,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(
  draw_figure_4b(),
  finally = grDevices::dev.off()
)

# Also display the figure in the active RStudio graphics device.
draw_figure_4b()
cat("Exported figures/figure4b_zero_concentration.pdf\n")
