# ============================================================
# Figure 4(c): Pearson Correlation Matrix
# Standalone, reproducible figure script.
# Run from the STAT 431 project root.
# Output: figures/figure4c_pearson_correlation_matrix.pdf
# ============================================================

dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)
draw_figure_4c <- function() {
# ============================================================
# STAT 431 FINAL PROJECT
# Figure 4(c): Pearson Correlation Matrix
#
# 9 x 9 annotated heatmap
# Base R only
# Publication-style formatting
# ============================================================


# 1. LOAD DATA
# ============================================================

dat <- read.csv(
  file.path("data", "processed", "concrete_cleaned.csv")
)

variables <- c(
  "cement",
  "slag",
  "fly_ash",
  "water",
  "superplasticizer",
  "coarse_aggregate",
  "fine_aggregate",
  "age_days",
  "strength_mpa"
)

display_names <- c(
  "Cement",
  "Slag",
  "Fly ash",
  "Water",
  "Superplast.",
  "Coarse agg.",
  "Fine agg.",
  "Age",
  "Strength"
)

cor_mat <- cor(
  dat[variables],
  method = "pearson",
  use = "complete.obs"
)

n_vars <- length(variables)


# 2. SAVE CORRELATION MATRIX
# ============================================================

dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(
  cor_mat,
  "results/tables/correlation_matrix.csv",
  row.names = TRUE
)


# 3. COLOR PALETTE
# ============================================================

blue <- "#245E91"
orange <- "#C17A36"
dark_gray <- "#333333"
black <- "#000000"

heat_colors <- colorRampPalette(
  c(
    blue,
    "#F7F7F7",
    orange
  )
)(201)


# 4. GRAPHICS SETTINGS
# ============================================================

old_par <- par(no.readonly = TRUE)

par(
  family = "serif",
  ps = 12,
  
  mar = c(6.2, 5.6, 2.7, 1.0),
  mgp = c(2.15, 0.65, 0),
  
  xaxs = "i",
  yaxs = "i",
  
  tcl = -0.28,
  
  bg = "white",
  fg = black,
  
  cex = 1
)


# 5. INITIALIZE PLOT
# ============================================================

plot(
  NA,
  
  xlim = c(0.5, 10.8),
  ylim = c(0.5, 10.0),
  
  type = "n",
  axes = FALSE,
  
  xlab = "",
  ylab = "",
  main = "",
  
  asp = 1
)


# 6. DRAW CORRELATION MATRIX
# ============================================================

for (i in seq_len(n_vars)) {
  
  for (j in seq_len(n_vars)) {
    
    r <- cor_mat[i, j]
    
    color_index <- max(
      1,
      min(201, round((r + 1) * 100) + 1)
    )
    
    cell_color <- heat_colors[color_index]
    
    # Cement at top, Strength at bottom
    cell_x <- j
    cell_y <- n_vars - i + 1
    
    rect(
      xleft = cell_x - 0.5,
      ybottom = cell_y - 0.5,
      xright = cell_x + 0.5,
      ytop = cell_y + 0.5,
      
      col = cell_color,
      border = "white",
      lwd = 1.1
    )
    
    # Avoid negative zero
    r_label <- if (abs(r) < 0.005) {
      "0.00"
    } else {
      sprintf("%.2f", r)
    }
    
    label_color <- if (abs(r) >= 0.60) {
      "white"
    } else {
      dark_gray
    }
    
    text(
      cell_x,
      cell_y,
      
      labels = r_label,
      
      cex = 0.74,
      font = 2,
      col = label_color
    )
  }
}


# 7. X-AXIS LABELS
# ============================================================

axis(
  1,
  
  at = seq_len(n_vars),
  labels = display_names,
  
  las = 2,
  pos = 0.5,
  
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28,
  
  cex.axis = 0.75,
  font = 2
)


# 8. Y-AXIS LABELS
# ============================================================

axis(
  2,
  
  at = rev(seq_len(n_vars)),
  labels = display_names,
  
  las = 1,
  pos = 0.5,
  
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28,
  
  cex.axis = 0.75,
  font = 2
)


# 9. TOP AND RIGHT TICKS
# ============================================================

axis(
  3,
  
  at = seq_len(n_vars),
  labels = FALSE,
  pos = 9.5,
  
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28
)

axis(
  4,
  
  at = rev(seq_len(n_vars)),
  labels = FALSE,
  pos = 9.5,
  
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28
)


# 10. MATRIX FRAME
# ============================================================

rect(
  0.5, 0.5,
  9.5, 9.5,
  
  border = black,
  col = NA,
  lwd = 1.25
)


# 11. COLORBAR
# ============================================================

colorbar_x0 <- 9.78
colorbar_x1 <- 9.96

n_colors <- length(heat_colors)

for (k in seq_len(n_colors)) {
  
  y0 <- 0.5 + (k - 1) / n_colors * 9
  y1 <- 0.5 + k / n_colors * 9
  
  rect(
    colorbar_x0,
    y0,
    colorbar_x1,
    y1,
    
    col = heat_colors[k],
    border = NA
  )
}

rect(
  colorbar_x0,
  0.5,
  colorbar_x1,
  9.5,
  
  border = black,
  col = NA,
  lwd = 0.8
)


# 12. COLORBAR LABELS
# ============================================================

scale_values <- c(-1, -0.5, 0, 0.5, 1)

scale_positions <- 0.5 +
  (scale_values + 1) / 2 * 9

segments(
  colorbar_x1,
  scale_positions,
  colorbar_x1 + 0.07,
  scale_positions,
  
  col = black,
  lwd = 1.0
)

text(
  x = 10.12,
  y = scale_positions,
  
  labels = sprintf("%.1f", scale_values),
  
  adj = c(0, 0.5),
  cex = 0.70,
  font = 2,
  col = black
)

text(
  x = 9.77,
  y = 9.78,
  
  labels = "Pearson r",
  
  cex = 0.72,
  font = 2,
  col = dark_gray
)


# 14. SINGLE FIGURE TITLE
# ============================================================

# IMPORTANT:
# Use mtext() only.
# Do not add title(main = ...) elsewhere.

mtext(
  "(c) Pearson correlation matrix",
  
  side = 3,
  line = 1.0,
  
  font = 2,
  cex = 1.0,
  col = black,
  family = "serif"
)


# 15. RESTORE GRAPHICS PARAMETERS
# ============================================================

par(old_par)


# 16. DISPLAY KEY CORRELATIONS
# ============================================================

cat("\nSTAT 431 FINAL PROJECT\n")
cat("Figure 4(c): Pearson correlation matrix\n\n")

strength_cor <- cor_mat[
  "strength_mpa",
  setdiff(variables, "strength_mpa")
]

print(
  sort(strength_cor, decreasing = TRUE)
)

cat("\nFigure 4(c) displayed successfully.\n")

}

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
grDevices::pdf(
  file = file.path("figures", "figure4c_pearson_correlation_matrix.pdf"),
  width = 7.5,
  height = 5.0,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(
  draw_figure_4c(),
  finally = grDevices::dev.off()
)

# Also display the figure in the active RStudio graphics device.
draw_figure_4c()
cat("Exported figures/figure4c_pearson_correlation_matrix.pdf\n")
