# Appendix Figure D7: GP Hyperparameter Diagnostics
#
# Panel (a): ARD length-scale estimates
# Panel (b): Estimated variance components
#
# Uses the existing D6 fitted model
# No model refitting
# Base R graphics only
# ============================================================


# 1. LOAD FITTED MODEL
# ============================================================

model_path <- "results/models/D6_initial_gp_model.rds"

if (!file.exists(model_path)) {
  stop("D6 fitted model was not found.")
}

gp_fit <- readRDS(model_path)

if (!methods::is(gp_fit, "km")) {
  stop("Invalid DiceKriging model object.")
}


# 2. DEFINE PREDICTORS
# ============================================================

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


# 3. EXTRACT HYPERPARAMETERS
# ============================================================

cov_obj <- methods::slot(
  gp_fit,
  "covariance"
)

required_slots <- c(
  "range.val",
  "sd2",
  "nugget",
  "nugget.flag",
  "nugget.estim"
)

if (!all(
  required_slots %in% methods::slotNames(cov_obj)
)) {
  stop("Unexpected covariance object structure.")
}


# ARD length scales
theta <- as.numeric(
  methods::slot(
    cov_obj,
    "range.val"
  )
)

if (
  length(theta) != 8 ||
  any(!is.finite(theta)) ||
  any(theta <= 0)
) {
  stop("Invalid ARD length-scale estimates.")
}


# Process variance
signal_var <- as.numeric(
  methods::slot(
    cov_obj,
    "sd2"
  )
)


# Nugget variance
nugget_flag <- isTRUE(
  methods::slot(
    cov_obj,
    "nugget.flag"
  )
)

nugget_estim <- isTRUE(
  methods::slot(
    cov_obj,
    "nugget.estim"
  )
)

nugget_raw <- as.numeric(
  methods::slot(
    cov_obj,
    "nugget"
  )
)

nugget_var <- if (
  nugget_flag && length(nugget_raw) > 0
) {
  nugget_raw[1]
} else {
  0
}


# Validate estimates
if (!is.finite(signal_var) || signal_var <= 0) {
  stop("Invalid process variance.")
}

if (!is.finite(nugget_var) || nugget_var < 0) {
  stop("Invalid nugget variance.")
}


# 4. ADDITIONAL MODEL INFORMATION
# ============================================================

trend_coef <- methods::slot(
  gp_fit,
  "trend.coef"
)

log_likelihood <- tryCatch(
  as.numeric(logLik(gp_fit)),
  error = function(e) NA_real_
)

nugget_fraction <- 100 * nugget_var /
  (signal_var + nugget_var)


# 5. BUILD PARAMETER TABLES
# ============================================================

ard_table <- data.frame(
  predictor = predictor_labels,
  predictor_name = predictor_vars,
  range_parameter = theta
)

variance_table <- data.frame(
  component = c(
    "Process variance",
    "Nugget variance"
  ),
  
  estimate = c(
    signal_var,
    nugget_var
  ),
  
  fraction_percent = c(
    100 * signal_var /
      (signal_var + nugget_var),
    
    nugget_fraction
  )
)


# 6. COLORS
# ============================================================

navy <- "#13294B"
blue <- "#245E91"
orange <- "#C17A36"

bar_fill <- "#A9CBE3"
dark_gray <- "#333333"
black <- "#000000"


# 7. FIGURE DRAWING FUNCTION
# ============================================================

draw_figure_D7 <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  # Increase inter-panel separation
  layout(
    matrix(c(1, 2), nrow = 1),
    widths = c(1.20, 1.00)
  )
  
  par(
    family = "serif",
    ps = 12,
    
    oma = c(0, 0, 3.0, 0),
    
    bg = "white",
    fg = black
  )
  
  
  # ----------------------------------------------------------
  # PANEL (a): ARD LENGTH-SCALE ESTIMATES
  # ----------------------------------------------------------
  
  par(
    mar = c(4.5, 5.8, 3.0, 2.0),
    
    mgp = c(2.15, 0.65, 0),
    tcl = -0.28
  )
  
  n_pred <- length(theta)
  
  y_pos <- rev(seq_len(n_pred))
  
  theta_ticks <- 0:6
  
  x_right <- 6.5
  
  plot(
    NA,
    
    xlim = c(0, x_right),
    ylim = c(0.4, n_pred + 0.6),
    
    type = "n",
    axes = FALSE,
    
    xlab = "",
    ylab = "",
    main = "",
    
    xaxs = "i",
    yaxs = "i"
  )
  
  
  # Horizontal lollipop stems
  for (i in seq_len(n_pred)) {
    
    segments(
      0,
      y_pos[i],
      
      theta[i],
      y_pos[i],
      
      col = adjustcolor(
        blue,
        alpha.f = 0.70
      ),
      
      lwd = 2.0
    )
  }
  
  
  # Parameter points
  points(
    theta,
    y_pos,
    
    pch = 21,
    bg = bar_fill,
    col = navy,
    
    cex = 1.15,
    lwd = 1.1
  )
  
  
  # Numerical labels: two decimal places
  for (i in seq_len(n_pred)) {
    
    text(
      theta[i] + 0.15,
      y_pos[i],
      
      labels = sprintf(
        "%.2f",
        theta[i]
      ),
      
      adj = c(0, 0.5),
      
      cex = 0.76,
      font = 2,
      col = dark_gray
    )
  }
  
  
  # X-axis
  axis(
    1,
    
    at = theta_ticks,
    labels = sprintf("%.1f", theta_ticks),
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.80,
    font = 2
  )
  
  axis(
    3,
    
    at = theta_ticks,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  
  # Minor ticks
  theta_minor <- seq(
    0.5,
    5.5,
    by = 1
  )
  
  axis(
    1,
    at = theta_minor,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 0.9,
    tcl = -0.14
  )
  
  axis(
    3,
    at = theta_minor,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 0.9,
    tcl = -0.14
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
    
    cex.axis = 0.77,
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
    "(a) ARD length-scale estimates",
    
    side = 3,
    line = 0.9,
    
    font = 2,
    cex = 0.90
  )
  
  
  # Axis label
  mtext(
    "Estimated range parameter (standardized units)",
    
    side = 1,
    line = 2.4,
    
    font = 2,
    cex = 0.77
  )
  
  
  # ----------------------------------------------------------
  # PANEL (b): VARIANCE COMPONENTS
  # ----------------------------------------------------------
  
  # Wider left margin accommodates category labels
  par(
    mar = c(4.5, 3.9, 3.0, 1.2),
    
    mgp = c(2.15, 0.65, 0),
    tcl = -0.28
  )
  
  
  # Logarithmic horizontal axis
  x_min <- 5
  x_max <- 2000
  
  variance_values <- c(
    signal_var,
    nugget_var
  )
  
  variance_labels <- c(
    "Process",
    "Nugget (MLE)"
  )
  
  y_var <- c(1.25, 0.65)
  
  plot(
    NA,
    
    xlim = c(x_min, x_max),
    ylim = c(0.25, 1.65),
    
    log = "x",
    
    type = "n",
    axes = FALSE,
    
    xlab = "",
    ylab = "",
    main = "",
    
    xaxs = "i",
    yaxs = "i"
  )
  
  
  # Variance stems
  for (i in seq_along(variance_values)) {
    
    if (variance_values[i] > 0) {
      
      segments(
        x_min,
        y_var[i],
        
        variance_values[i],
        y_var[i],
        
        col = if (i == 1) {
          blue
        } else {
          orange
        },
        
        lwd = 2.2
      )
    }
  }
  
  
  # Process variance point
  points(
    signal_var,
    y_var[1],
    
    pch = 21,
    bg = bar_fill,
    col = navy,
    
    cex = 1.25,
    lwd = 1.1
  )
  
  
  # Nugget variance point
  if (nugget_var > 0) {
    
    points(
      nugget_var,
      y_var[2],
      
      pch = 21,
      bg = orange,
      col = orange,
      
      cex = 1.25,
      lwd = 1.1
    )
    
  } else {
    
    points(
      x_min,
      y_var[2],
      
      pch = 4,
      col = orange,
      
      cex = 1.3,
      lwd = 1.5
    )
  }
  
  
  # Ordinary numerical labels
  format_variance <- function(value) {
    
    if (value == 0) {
      return("0")
    }
    
    if (value >= 100) {
      
      return(
        formatC(
          value,
          format = "f",
          digits = 0,
          big.mark = ","
        )
      )
    }
    
    formatC(
      value,
      format = "f",
      digits = 1
    )
  }
  
  
  for (i in seq_along(variance_values)) {
    
    value <- variance_values[i]
    
    if (value > 0) {
      
      label_x <- value * 1.16
      label_adj <- 0
      
      if (label_x > x_max / 1.3) {
        
        label_x <- value / 1.16
        label_adj <- 1
      }
      
    } else {
      
      label_x <- x_min * 1.5
      label_adj <- 0
    }
    
    text(
      label_x,
      y_var[i],
      
      labels = format_variance(value),
      
      adj = c(label_adj, 0.5),
      
      cex = 0.80,
      font = 2,
      col = dark_gray
    )
  }
  
  
  # X-axis major ticks
  x_major <- c(10, 100, 1000)
  
  axis(
    1,
    
    at = x_major,
    labels = c("10", "100", "1,000"),
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.79,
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
  
  
  # Minor ticks
  x_minor <- c(
    20, 50, 200, 500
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
  
  
  # Y-axis
  axis(
    2,
    
    at = y_var,
    labels = variance_labels,
    
    las = 1,
    
    lwd = 0,
    lwd.ticks = 1.0,
    tcl = -0.28,
    
    cex.axis = 0.75,
    font = 2
  )
  
  axis(
    4,
    
    at = y_var,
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
    "(b) Estimated variance components",
    
    side = 3,
    line = 0.9,
    
    font = 2,
    cex = 0.90
  )
  
  
  # Axis label with mathematical notation
  mtext(
    expression(
      "Variance (" * MPa^2 *
        "; logarithmic scale)"
    ),
    
    side = 1,
    line = 2.4,
    
    font = 2,
    cex = 0.77
  )
  
  
  # ----------------------------------------------------------
  # OVERALL TITLE
  # ----------------------------------------------------------
  
  mtext(
    "Gaussian process hyperparameter estimates",
    
    side = 3,
    outer = TRUE,
    line = 0.55,
    
    font = 2,
    cex = 0.98
  )
}


# 8. DISPLAY FIGURE
# ============================================================

draw_figure_D7()


# 9. EXPORT PDF
# ============================================================

dir.create(
  "figures",
  recursive = TRUE,
  showWarnings = FALSE
)

pdf(
  "figures/figureD7_gp_hyperparameter_diagnostics.pdf",
  
  width = 8.5,
  height = 5.2,
  
  family = "serif",
  useDingbats = FALSE
)

draw_figure_D7()

dev.off()


# 10. EXPORT PARAMETER TABLES
# ============================================================

dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(
  ard_table,
  
  "results/tables/C7_ard_length_scales.csv",
  
  row.names = FALSE
)

write.csv(
  variance_table,
  
  "results/tables/C7_variance_components.csv",
  
  row.names = FALSE
)


# 11. EXPORT MODEL SUMMARY
# ============================================================

summary_lines <- capture.output(
  print(summary(gp_fit))
)

writeLines(
  summary_lines,
  
  "results/tables/C7_gp_model_summary.txt"
)


# 12. PRINT PARAMETER ESTIMATES
# ============================================================

cat("\n========================================\n")
cat("APPENDIX FIGURE D7: GP HYPERPARAMETERS\n")
cat("========================================\n\n")

cat("ARD range parameters:\n")

print(
  transform(
    ard_table,
    range_parameter = round(
      range_parameter,
      4
    )
  ),
  row.names = FALSE
)

cat("\nProcess variance:\n")

cat(
  format(
    signal_var,
    big.mark = ",",
    scientific = FALSE
  ),
  "MPa^2\n"
)

cat("\nNugget variance:\n")

cat(
  format(
    nugget_var,
    big.mark = ",",
    scientific = FALSE
  ),
  "MPa^2\n"
)

cat(
  "Nugget estimated by MLE:",
  nugget_estim,
  "\n"
)

cat(
  "Nugget fraction:",
  round(nugget_fraction, 3),
  "%\n"
)

cat("\nTrend coefficients:\n")
print(trend_coef)

cat("\nLog-likelihood:\n")
print(log_likelihood)


# 13. FINAL INTEGRITY CHECKS
# ============================================================

stopifnot(
  length(theta) == 8,
  all(theta > 0),
  signal_var > 0,
  nugget_var >= 0
)

cat("\nAll extraction checks passed.\n")
cat("No model refitting performed.\n")
cat("D6 model unchanged.\n")
cat("Figure D7 exported successfully.\n")


# ============================================================
# STAT 431 FINAL PROJECT
