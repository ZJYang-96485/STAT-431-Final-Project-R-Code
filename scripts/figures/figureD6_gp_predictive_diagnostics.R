# Appendix Figure D6: Gaussian Process Predictive Diagnostics
#
# Panel (a): Observed versus predicted compressive strength
# Panel (b): Residuals versus predicted compressive strength
#
# Model: Anisotropic squared-exponential Gaussian process
# Package: DiceKriging
#
# Uses provisional D4 formulation-grouped partition
# Original observations retained
#
# Base R graphics only
# ============================================================


# 1. CHECK REQUIRED PACKAGE
# ============================================================

if (!requireNamespace("DiceKriging", quietly = TRUE)) {
  stop(
    "DiceKriging is not installed. Run install.packages('DiceKriging') first."
  )
}


# 2. LOAD PROVISIONAL PARTITION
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

n_dev <- nrow(dev)
n_test <- nrow(test)

y_dev <- dev[[response_var]]
y_test <- test[[response_var]]


# 3. VERIFY FORMULATION-GROUPED PARTITION
# ============================================================

shared_formulations <- intersect(
  unique(dev$formulation_id),
  unique(test$formulation_id)
)

stopifnot(
  length(shared_formulations) == 0
)

stopifnot(
  length(unique(c(
    dev$original_row_index,
    test$original_row_index
  ))) == n_dev + n_test
)

cat("\nPartition verification passed.\n")
cat("Development observations:", n_dev, "\n")
cat("Test observations:", n_test, "\n")
cat("Shared formulations:", length(shared_formulations), "\n")


# 4. STANDARDIZE PREDICTORS
# ============================================================

# All scaling parameters are estimated using development data only.

X_dev_raw <- as.matrix(
  dev[predictor_vars]
)

X_test_raw <- as.matrix(
  test[predictor_vars]
)

x_center <- colMeans(X_dev_raw)
x_scale <- apply(X_dev_raw, 2, sd)

if (any(!is.finite(x_scale)) || any(x_scale <= 0)) {
  stop("Invalid predictor standard deviations.")
}

X_dev <- as.data.frame(
  scale(
    X_dev_raw,
    center = x_center,
    scale = x_scale
  )
)

X_test <- as.data.frame(
  scale(
    X_test_raw,
    center = x_center,
    scale = x_scale
  )
)

stopifnot(
  all(is.finite(as.matrix(X_dev))),
  all(is.finite(as.matrix(X_test)))
)


# 5. FIT GAUSSIAN PROCESS
# ============================================================

cat("\n========================================\n")
cat("FITTING GAUSSIAN PROCESS\n")
cat("========================================\n")

set.seed(431)

fit_start <- Sys.time()

gp_fit <- DiceKriging::km(
  formula = ~1,
  
  design = X_dev,
  response = y_dev,
  
  covtype = "gauss",
  
  # Anisotropic covariance with separate length scales
  iso = FALSE,
  
  # Predictors have already been standardized
  scaling = FALSE,
  
  # Estimate observation noise
  nugget.estim = TRUE,
  
  estim.method = "MLE",
  
  multistart = 5,
  
  control = list(
    trace = 0
  )
)

fit_end <- Sys.time()

fit_time <- as.numeric(
  difftime(
    fit_end,
    fit_start,
    units = "mins"
  )
)

cat(
  "GP fitting time:",
  round(fit_time, 2),
  "minutes\n"
)

print(summary(gp_fit))


# 6. PREDICT HELD-OUT OBSERVATIONS
# ============================================================

cat("\nGenerating held-out predictions...\n")

gp_prediction <- predict(
  gp_fit,
  
  newdata = X_test,
  
  type = "UK",
  
  se.compute = TRUE
)

pred_mean <- as.numeric(
  gp_prediction$mean
)

pred_sd <- as.numeric(
  gp_prediction$sd
)

stopifnot(
  length(pred_mean) == n_test,
  all(is.finite(pred_mean)),
  all(is.finite(pred_sd)),
  all(pred_sd >= 0)
)


# 7. CALCULATE PREDICTIVE DIAGNOSTICS
# ============================================================

residuals <- y_test - pred_mean

rmse <- sqrt(
  mean(residuals^2)
)

mae <- mean(
  abs(residuals)
)

test_r2 <- 1 -
  sum(residuals^2) /
  sum((y_test - mean(y_test))^2)

mean_residual <- mean(residuals)

residual_sd <- sd(residuals)

correlation <- cor(
  y_test,
  pred_mean
)

diagnostic_summary <- data.frame(
  metric = c(
    "RMSE (MPa)",
    "MAE (MPa)",
    "Test R-squared",
    "Pearson correlation",
    "Mean residual (MPa)",
    "Residual SD (MPa)"
  ),
  
  value = c(
    rmse,
    mae,
    test_r2,
    correlation,
    mean_residual,
    residual_sd
  )
)

cat("\n========================================\n")
cat("HELD-OUT GP PERFORMANCE\n")
cat("========================================\n")

print(
  transform(
    diagnostic_summary,
    value = round(value, 4)
  ),
  row.names = FALSE
)


# 8. COLORS
# ============================================================

navy <- "#13294B"
blue <- "#245E91"
orange <- "#C17A36"
bar_fill <- "#A9CBE3"
dark_gray <- "#333333"
black <- "#000000"


# 9. FIGURE DRAWING FUNCTION
# ============================================================

draw_figure_D6 <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  par(
    mfrow = c(1, 2),
    
    family = "serif",
    ps = 12,
    
    mar = c(4.3, 4.3, 3.0, 0.8),
    oma = c(0, 0, 2.0, 0),
    
    mgp = c(2.15, 0.65, 0),
    tcl = -0.28,
    
    bg = "white",
    fg = black
  )
  
  
  # ----------------------------------------------------------
  # PANEL (a): OBSERVED VERSUS PREDICTED
  # ----------------------------------------------------------
  
  plot(
    NA,
    
    xlim = c(0, 90),
    ylim = c(0, 90),
    
    type = "n",
    axes = FALSE,
    
    xlab = "",
    ylab = "",
    main = "",
    
    xaxs = "i",
    yaxs = "i"
  )
  
  
  # One-to-one reference line
  abline(
    a = 0,
    b = 1,
    
    col = dark_gray,
    lty = 2,
    lwd = 1.5
  )
  
  
  # Test observations
  points(
    y_test,
    pred_mean,
    
    pch = 21,
    
    bg = adjustcolor(
      bar_fill,
      alpha.f = 0.72
    ),
    
    col = navy,
    
    cex = 0.95,
    lwd = 0.9
  )
  
  
  # X-axis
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
  
  
  # Y-axis
  y_major <- seq(0, 80, by = 20)
  y_minor <- seq(10, 90, by = 10)
  
  y_minor <- setdiff(
    y_minor,
    y_major
  )
  
  axis(
    2,
    at = y_major,
    labels = y_major,
    
    las = 1,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.80,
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
  
  
  # Frame
  box(
    col = black,
    lwd = 1.2
  )
  
  
  # Panel title
  mtext(
    "(a) Observed versus predicted",
    
    side = 3,
    line = 0.9,
    
    font = 2,
    cex = 0.86
  )
  
  
  # Compact performance annotation
  legend(
    "topleft",
    
    legend = c(
      sprintf("RMSE = %.2f MPa", rmse),
      sprintf("MAE = %.2f MPa", mae),
      sprintf("Test R-squared = %.3f", test_r2)
    ),
    
    bty = "n",
    cex = 0.72,
    
    text.col = dark_gray
  )
  
  
  # Axis labels
  mtext(
    "Observed compressive strength (MPa)",
    
    side = 1,
    line = 2.3,
    
    font = 2,
    cex = 0.79
  )
  
  mtext(
    "Predicted compressive strength (MPa)",
    
    side = 2,
    line = 2.7,
    
    font = 2,
    cex = 0.79
  )
  
  
  # ----------------------------------------------------------
  # PANEL (b): RESIDUALS VERSUS PREDICTED
  # ----------------------------------------------------------
  
  residual_limit <- max(
    10,
    ceiling(max(abs(residuals)) / 10) * 10
  )
  
  residual_ticks <- pretty(
    c(-residual_limit, residual_limit),
    n = 5
  )
  
  residual_limit <- max(
    abs(residual_ticks)
  )
  
  plot(
    NA,
    
    xlim = c(0, 90),
    
    ylim = c(
      -residual_limit,
      residual_limit
    ),
    
    type = "n",
    axes = FALSE,
    
    xlab = "",
    ylab = "",
    main = "",
    
    xaxs = "i",
    yaxs = "i"
  )
  
  
  # Zero reference
  abline(
    h = 0,
    
    col = dark_gray,
    lty = 2,
    lwd = 1.5
  )
  
  
  # Residual observations
  points(
    pred_mean,
    residuals,
    
    pch = 21,
    
    bg = adjustcolor(
      bar_fill,
      alpha.f = 0.72
    ),
    
    col = navy,
    
    cex = 0.95,
    lwd = 0.9
  )
  
  
  # LOWESS trend
  residual_smooth <- lowess(
    pred_mean,
    residuals,
    f = 0.65,
    iter = 3
  )
  
  lines(
    residual_smooth$x,
    residual_smooth$y,
    
    col = orange,
    lwd = 2.0
  )
  
  
  # X-axis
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
  
  
  # Y-axis
  axis(
    2,
    at = residual_ticks,
    labels = residual_ticks,
    
    las = 1,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.78,
    font = 2
  )
  
  axis(
    4,
    at = residual_ticks,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  
  # Frame
  box(
    col = black,
    lwd = 1.2
  )
  
  
  # Panel title
  mtext(
    "(b) Residuals versus predicted",
    
    side = 3,
    line = 0.9,
    
    font = 2,
    cex = 0.86
  )
  
  
  # Mean residual annotation
  text(
    x = 4,
    y = residual_limit * 0.88,
    
    labels = sprintf(
      "Mean residual = %.2f MPa",
      mean_residual
    ),
    
    adj = c(0, 0.5),
    
    cex = 0.70,
    col = dark_gray
  )
  
  
  # Axis labels
  mtext(
    "Predicted compressive strength (MPa)",
    
    side = 1,
    line = 2.3,
    
    font = 2,
    cex = 0.79
  )
  
  mtext(
    "Residual (MPa)",
    
    side = 2,
    line = 2.7,
    
    font = 2,
    cex = 0.79
  )
  
  
  # ----------------------------------------------------------
  # OVERALL TITLE
  # ----------------------------------------------------------
  
  mtext(
    "Initial Gaussian process predictive diagnostics",
    
    side = 3,
    outer = TRUE,
    line = 0.45,
    
    font = 2,
    cex = 0.95
  )
}


# 10. DISPLAY FIGURE
# ============================================================

draw_figure_D6()


# 11. EXPORT PDF
# ============================================================

dir.create(
  "figures",
  recursive = TRUE,
  showWarnings = FALSE
)

pdf(
  "figures/figureD6_gp_predictive_diagnostics.pdf",
  
  width = 7.5,
  height = 4.8,
  
  family = "serif",
  useDingbats = FALSE
)

draw_figure_D6()

dev.off()


# 12. SAVE HELD-OUT PREDICTIONS
# ============================================================

dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

prediction_results <- data.frame(
  original_row_index = test$original_row_index,
  
  formulation_id = test$formulation_id,
  
  observed_strength = y_test,
  
  predicted_strength = pred_mean,
  
  predictive_sd_reported_by_model = pred_sd,
  
  residual = residuals,
  
  absolute_error = abs(residuals)
)

write.csv(
  prediction_results,
  
  "results/tables/C6_gp_test_predictions.csv",
  
  row.names = FALSE
)

write.csv(
  diagnostic_summary,
  
  "results/tables/C6_gp_diagnostic_metrics.csv",
  
  row.names = FALSE
)


# 13. SAVE MODEL OBJECT
# ============================================================

dir.create(
  "results/models",
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  gp_fit,
  "results/models/D6_initial_gp_model.rds"
)


# 14. FINAL VERIFICATION
# ============================================================

cat("\n========================================\n")
cat("APPENDIX FIGURE D6 COMPLETED\n")
cat("========================================\n\n")

cat("Training observations:", n_dev, "\n")
cat("Test observations:", n_test, "\n")

cat("RMSE:", round(rmse, 4), "MPa\n")
cat("MAE:", round(mae, 4), "MPa\n")
cat("Test R-squared:", round(test_r2, 4), "\n")
cat("Pearson correlation:", round(correlation, 4), "\n")
cat("Mean residual:", round(mean_residual, 4), "MPa\n")
cat("Residual SD:", round(residual_sd, 4), "MPa\n")

cat("Model fitting time:", round(fit_time, 2), "minutes\n")

cat("\nOriginal formulation overlap:", length(shared_formulations), "\n")

stopifnot(
  length(pred_mean) == n_test,
  all(is.finite(residuals))
)

cat("\nAll prediction integrity checks passed.\n")
cat("Original data retained.\n")
cat("Figure D6 exported successfully.\n")


# ============================================================
# STAT 431 FINAL PROJECT
