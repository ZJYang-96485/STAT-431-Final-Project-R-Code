# Appendix Figure D5: Development/Test Distribution Balance
#
# Panel (a): Compressive-strength distributions
# Panel (b): Predictor standardized mean differences
#
# Uses the exact provisional partition from D4
# No new random split is generated
#
# Base R graphics only
# ============================================================


# 1. LOAD D4 PARTITIONED DATA
# ============================================================

dev <- read.csv(
  "results/data/concrete_development_provisional.csv"
)

test <- read.csv(
  "results/data/concrete_test_provisional.csv"
)

predictor_vars <- c(
  "cement",
  "slag",
  "fly_ash",
  "water",
  "superplasticizer",
  "coarse_aggregate",
  "fine_aggregate",
  "age_days"
)

response_var <- "strength_mpa"

required_vars <- c(
  predictor_vars,
  response_var,
  "formulation_id",
  "original_row_index"
)

stopifnot(
  all(required_vars %in% names(dev)),
  all(required_vars %in% names(test))
)

if (anyNA(dev[required_vars]) ||
    anyNA(test[required_vars])) {
  stop("Missing values detected.")
}


# 2. VALIDATE PARTITION INTEGRITY
# ============================================================

n_dev <- nrow(dev)
n_test <- nrow(test)

n_total <- n_dev + n_test

# Check formulation overlap
shared_ids <- intersect(
  unique(dev$formulation_id),
  unique(test$formulation_id)
)

stopifnot(length(shared_ids) == 0)

# Check original row indices
all_rows <- c(
  dev$original_row_index,
  test$original_row_index
)

stopifnot(
  length(all_rows) == 1030,
  !anyDuplicated(all_rows),
  setequal(all_rows, seq_len(1030))
)

# Check formulation allocation
stopifnot(
  all(dev$partition == "Development"),
  all(test$partition == "Test")
)


# 3. RESPONSE DISTRIBUTION
# ============================================================

y_dev <- dev[[response_var]]
y_test <- test[[response_var]]

# Common bandwidth ensures comparable density estimates
common_bw <- bw.nrd0(
  c(y_dev, y_test)
)

density_dev <- density(
  y_dev,
  bw = common_bw,
  from = 0,
  to = 90,
  n = 512,
  cut = 0
)

density_test <- density(
  y_test,
  bw = common_bw,
  from = 0,
  to = 90,
  n = 512,
  cut = 0
)

density_max <- max(
  density_dev$y,
  density_test$y
)

mean_dev_response <- mean(y_dev)
mean_test_response <- mean(y_test)


# 4. CALCULATE STANDARDIZED MEAN DIFFERENCES
# ============================================================

smd <- vapply(
  predictor_vars,
  
  function(v) {
    
    x_dev <- dev[[v]]
    x_test <- test[[v]]
    
    n1 <- length(x_dev)
    n2 <- length(x_test)
    
    pooled_sd <- sqrt(
      (
        (n1 - 1) * var(x_dev) +
          (n2 - 1) * var(x_test)
      ) /
        (n1 + n2 - 2)
    )
    
    if (pooled_sd == 0) {
      return(NA_real_)
    }
    
    (mean(x_test) - mean(x_dev)) / pooled_sd
  },
  
  numeric(1)
)

if (anyNA(smd)) {
  stop("A predictor has zero pooled standard deviation.")
}


# 5. PREDICTOR LABELS
# ============================================================

predictor_labels <- c(
  "Cement",
  "Blast furnace slag",
  "Fly ash",
  "Water",
  "Superplasticizer",
  "Coarse aggregate",
  "Fine aggregate",
  "Curing age"
)

balance_table <- data.frame(
  predictor = predictor_labels,
  
  development_mean = vapply(
    predictor_vars,
    function(v) mean(dev[[v]]),
    numeric(1)
  ),
  
  test_mean = vapply(
    predictor_vars,
    function(v) mean(test[[v]]),
    numeric(1)
  ),
  
  standardized_mean_difference = as.numeric(smd),
  
  absolute_smd = abs(as.numeric(smd))
)


# 6. COLORS
# ============================================================

navy <- "#13294B"
blue <- "#245E91"
orange <- "#C17A36"

bar_fill_dev <- "#A9CBE3"
bar_fill_test <- "#E7B77F"

dark_gray <- "#333333"
black <- "#000000"


# 7. FIGURE DRAWING FUNCTION
# ============================================================

draw_figure_D5 <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  layout(
    matrix(c(1, 2), nrow = 1),
    widths = c(1, 1.15)
  )
  
  
  # ----------------------------------------------------------
  # PANEL (a): RESPONSE DISTRIBUTION
  # ----------------------------------------------------------
  
  par(
    family = "serif",
    ps = 12,
    
    mar = c(4.4, 4.2, 3.0, 0.8),
    
    mgp = c(2.15, 0.65, 0),
    tcl = -0.28,
    
    bg = "white",
    fg = black
  )
  
  plot(
    NA,
    
    xlim = c(0, 90),
    ylim = c(0, density_max * 1.18),
    
    type = "n",
    axes = FALSE,
    
    xlab = "",
    ylab = "",
    main = "",
    
    xaxs = "i",
    yaxs = "i"
  )
  
  
  # Density curves
  lines(
    density_dev$x,
    density_dev$y,
    
    col = blue,
    lwd = 2.2
  )
  
  lines(
    density_test$x,
    density_test$y,
    
    col = orange,
    lwd = 2.2,
    lty = 2
  )
  
  
  # Major and minor X-axis ticks
  x_major <- seq(0, 80, by = 20)
  
  x_minor <- seq(10, 90, by = 10)
  
  x_minor <- setdiff(
    x_minor,
    x_major
  )
  
  axis(
    1,
    at = x_major,
    labels = x_major,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.80,
    font = 2
  )
  
  axis(
    3,
    at = x_major,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  axis(
    1,
    at = x_minor,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 0.9,
    tcl = -0.14
  )
  
  axis(
    3,
    at = x_minor,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 0.9,
    tcl = -0.14
  )
  
  
  # Major and minor Y-axis ticks
  y_major <- pretty(
    c(0, density_max * 1.18),
    n = 5
  )
  
  y_major <- y_major[y_major >= 0]
  
  axis(
    2,
    at = y_major,
    labels = sprintf("%.3f", y_major),
    
    las = 1,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.76,
    font = 2
  )
  
  axis(
    4,
    at = y_major,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  if (length(y_major) > 1) {
    
    y_minor <- head(y_major, -1) +
      diff(y_major) / 2
    
    axis(
      2,
      at = y_minor,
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
  }
  
  
  # Frame
  box(
    col = black,
    lwd = 1.2
  )
  
  
  # Panel title
  mtext(
    "(a) Compressive-strength distribution",
    
    side = 3,
    line = 0.9,
    
    font = 2,
    cex = 0.86
  )
  
  
  # Axis labels
  mtext(
    "Compressive strength (MPa)",
    
    side = 1,
    line = 2.3,
    
    font = 2,
    cex = 0.80
  )
  
  mtext(
    "Density",
    
    side = 2,
    line = 2.6,
    
    font = 2,
    cex = 0.80
  )
  
  
  # Legend
  legend(
    "topright",
    
    legend = c(
      sprintf("Development (n = %d)", n_dev),
      sprintf("Test (n = %d)", n_test)
    ),
    
    col = c(blue, orange),
    lty = c(1, 2),
    lwd = c(2.2, 2.2),
    
    bty = "n",
    cex = 0.68
  )
  
  
  # ----------------------------------------------------------
  # PANEL (b): PREDICTOR BALANCE
  # ----------------------------------------------------------
  
  par(
    family = "serif",
    ps = 12,
    
    mar = c(4.4, 5.9, 3.0, 0.8),
    
    mgp = c(2.15, 0.65, 0),
    tcl = -0.28
  )
  
  max_abs_smd <- max(
    abs(smd)
  )
  
  x_limit <- max(
    0.20,
    ceiling(max_abs_smd * 10) / 10 + 0.10
  )
  
  y_pos <- rev(seq_along(smd))
  
  plot(
    NA,
    
    xlim = c(-x_limit, x_limit),
    ylim = c(0.4, length(smd) + 0.6),
    
    type = "n",
    axes = FALSE,
    
    xlab = "",
    ylab = "",
    main = "",
    
    xaxs = "i",
    yaxs = "i"
  )
  
  
  # Reference thresholds
  abline(
    v = c(-0.10, 0.10),
    
    col = dark_gray,
    lty = 3,
    lwd = 1.0
  )
  
  # Zero reference
  abline(
    v = 0,
    
    col = black,
    lty = 2,
    lwd = 1.1
  )
  
  
  # Horizontal stems
  for (i in seq_along(smd)) {
    
    current_color <- if (
      abs(smd[i]) <= 0.10
    ) {
      blue
    } else {
      orange
    }
    
    segments(
      0,
      y_pos[i],
      
      smd[i],
      y_pos[i],
      
      col = current_color,
      lwd = 2.0
    )
  }
  
  
  # Points
  point_colors <- ifelse(
    abs(smd) <= 0.10,
    blue,
    orange
  )
  
  points(
    smd,
    y_pos,
    
    pch = 21,
    bg = point_colors,
    col = black,
    
    cex = 1.05,
    lwd = 0.9
  )
  
  
  # Numeric annotations
  for (i in seq_along(smd)) {
    
    text(
      x = smd[i] +
        ifelse(smd[i] >= 0, 0.025, -0.025) *
        x_limit / 0.5,
      
      y = y_pos[i],
      
      labels = sprintf(
        "%+.2f",
        smd[i]
      ),
      
      adj = c(
        ifelse(smd[i] >= 0, 0, 1),
        0.5
      ),
      
      cex = 0.70,
      font = 2,
      col = dark_gray
    )
  }
  
  
  # X-axis
  x_ticks <- pretty(
    c(-x_limit, x_limit),
    n = 5
  )
  
  axis(
    1,
    at = x_ticks,
    labels = sprintf("%.2f", x_ticks),
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.72,
    font = 2
  )
  
  axis(
    3,
    at = x_ticks,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  
  # Y-axis
  axis(
    2,
    at = y_pos,
    labels = predictor_labels,
    
    las = 1,
    
    lwd = 0,
    lwd.ticks = 1.0,
    tcl = -0.28,
    
    cex.axis = 0.73,
    font = 2
  )
  
  axis(
    4,
    at = y_pos,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.0,
    tcl = -0.28
  )
  
  
  # Frame
  box(
    col = black,
    lwd = 1.2
  )
  
  
  # Panel title
  mtext(
    "(b) Predictor balance",
    
    side = 3,
    line = 0.9,
    
    font = 2,
    cex = 0.86
  )
  
  
  # Axis label
  mtext(
    "Observation-weighted standardized mean difference",
    
    side = 1,
    line = 2.3,
    
    font = 2,
    cex = 0.74
  )
  
  
  # Threshold legend
  # Reference threshold annotation
  text(
    x = x_limit * 0.96,
    y = 8.48,
    
    labels = "Dashed reference limits: +/- 0.10",
    
    adj = c(1, 0.5),
    cex = 0.65,
    col = dark_gray
  )
  
  
  # ----------------------------------------------------------
  # OVERALL TITLE
  # ----------------------------------------------------------
  
  mtext(
    "Development/test partition balance",
    
    side = 3,
    outer = TRUE,
    line = 0.55,
    
    font = 2,
    cex = 0.95
  )
}


# 8. DISPLAY FIGURE
# ============================================================

draw_figure_D5()


# 9. EXPORT PDF
# ============================================================

dir.create(
  "figures",
  recursive = TRUE,
  showWarnings = FALSE
)

pdf(
  "figures/figureD5_partition_balance.pdf",
  
  width = 7.5,
  height = 4.8,
  
  family = "serif",
  useDingbats = FALSE
)

draw_figure_D5()

dev.off()


# 10. EXPORT BALANCE DIAGNOSTICS
# ============================================================

dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(
  balance_table,
  "results/tables/C5_predictor_balance.csv",
  row.names = FALSE
)


# 11. PRINT FINAL SUMMARY
# ============================================================

cat("\n========================================\n")
cat("APPENDIX FIGURE D5: PARTITION BALANCE\n")
cat("========================================\n\n")

cat("Development observations:", n_dev, "\n")
cat("Test observations:", n_test, "\n")

cat("\nResponse distribution:\n")

cat(
  "Development mean:",
  round(mean_dev_response, 3), "MPa\n"
)

cat(
  "Test mean:",
  round(mean_test_response, 3), "MPa\n"
)

cat(
  "Development SD:",
  round(sd(y_dev), 3), "MPa\n"
)

cat(
  "Test SD:",
  round(sd(y_test), 3), "MPa\n"
)

cat("\nPredictor balance:\n")

print(
  transform(
    balance_table,
    development_mean = round(development_mean, 3),
    test_mean = round(test_mean, 3),
    standardized_mean_difference =
      round(standardized_mean_difference, 3),
    absolute_smd = round(absolute_smd, 3)
  ),
  row.names = FALSE
)

cat("\nMaximum absolute SMD:",
    round(max(abs(smd)), 4), "\n")

cat(
  "Predictors within |SMD| <= 0.10:",
  sum(abs(smd) <= 0.10),
  "of", length(smd), "\n"
)

cat("\nShared formulations:", length(shared_ids), "\n")

cat("\nC5 completed successfully.\n")
cat("D4 partition retained without modification.\n")
cat("Figure D5 exported successfully.\n")


# ============================================================
# STAT 431 FINAL PROJECT
