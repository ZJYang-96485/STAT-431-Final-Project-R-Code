# Appendix Figure D9: Repeated-Input Treatment Sensitivity
#
# Treatment 1: Original observations
# Treatment 2: Exact duplicate records removed
# Treatment 3: Unique predictor vectors, responses averaged
#
# All models evaluated on the SAME original test set.
#
# GP: ARD squared-exponential
# Estimation: Maximum likelihood
# Multi-start: 5
#
# Base R graphics only
# ============================================================


# 1. LOAD PACKAGES AND DATA
# ============================================================

if (!requireNamespace("DiceKriging", quietly = TRUE)) {
  stop("Please install DiceKriging.")
}

dev <- read.csv(
  "results/data/concrete_development_provisional.csv",
  stringsAsFactors = FALSE
)

test <- read.csv(
  "results/data/concrete_test_provisional.csv",
  stringsAsFactors = FALSE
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

if (
  anyNA(dev[required_vars]) ||
  anyNA(test[required_vars])
) {
  stop("Missing values detected.")
}

n_dev_original <- nrow(dev)
n_test <- nrow(test)

y_test <- test[[response_var]]


# 2. VERIFY THE ORIGINAL PARTITION
# ============================================================

shared_formulations <- intersect(
  unique(dev$formulation_id),
  unique(test$formulation_id)
)

stopifnot(
  length(shared_formulations) == 0
)

all_original_rows <- c(
  dev$original_row_index,
  test$original_row_index
)

stopifnot(
  length(all_original_rows) == 1030,
  !anyDuplicated(all_original_rows),
  setequal(all_original_rows, seq_len(1030))
)

cat("\nPartition integrity verified.\n")
cat("Development observations:", n_dev_original, "\n")
cat("Test observations:", n_test, "\n")


# 3. CREATE EXACT RECORD KEYS
# ============================================================

make_key <- function(data, variables) {
  
  do.call(
    paste,
    
    c(
      lapply(
        data[variables],
        
        function(z) {
          sprintf("%.17g", as.numeric(z))
        }
      ),
      
      sep = "\r"
    )
  )
}

record_vars <- c(
  predictor_vars,
  response_var
)

dev_record_key <- make_key(
  dev,
  record_vars
)

test_record_key <- make_key(
  test,
  record_vars
)


# 4. TREATMENT 1: ORIGINAL RECORDS
# ============================================================

train_original <- dev

n_original_records <- nrow(
  train_original
)


# 5. TREATMENT 2: REMOVE EXACT DUPLICATES
# ============================================================

keep_unique_records <- !duplicated(
  dev_record_key
)

train_deduplicated <- dev[
  keep_unique_records,
  ,
  drop = FALSE
]

n_exact_duplicates_removed <- sum(
  !keep_unique_records
)


# 6. TREATMENT 3: AVERAGE DISTINCT RESPONSES
# ============================================================

# First remove exact copies.
# Then group records by their complete eight-dimensional
# predictor vector and average distinct response values.

dedup_input_key <- make_key(
  train_deduplicated,
  predictor_vars
)

input_id <- match(
  dedup_input_key,
  unique(dedup_input_key)
)

input_groups <- split(
  seq_len(nrow(train_deduplicated)),
  
  factor(
    input_id,
    levels = seq_len(max(input_id))
  )
)

train_aggregated <- do.call(
  rbind,
  
  lapply(
    seq_along(input_groups),
    
    function(g) {
      
      idx <- input_groups[[g]]
      
      result <- data.frame(
        train_deduplicated[
          idx[1],
          predictor_vars,
          drop = FALSE
        ],
        
        strength_mpa = mean(
          train_deduplicated$strength_mpa[idx]
        ),
        
        n_distinct_responses = length(idx),
        
        stringsAsFactors = FALSE
      )
      
      result
    }
  )
)

rownames(train_aggregated) <- NULL


# 7. VERIFY THE THREE REPRESENTATIONS
# ============================================================

n_unique_inputs <- length(
  unique(
    make_key(dev, predictor_vars)
  )
)

n_dedup_inputs <- length(
  unique(
    make_key(
      train_deduplicated,
      predictor_vars
    )
  )
)

stopifnot(
  nrow(train_original) == n_dev_original,
  
  nrow(train_deduplicated) ==
    n_dev_original - n_exact_duplicates_removed,
  
  nrow(train_aggregated) == n_unique_inputs,
  
  n_unique_inputs == n_dedup_inputs
)


# 8. COMMON PREDICTOR STANDARDIZATION
# ============================================================

# Use the original D6 development-data scaling.
# This ensures all three treatments use exactly
# the same predictor coordinate system.

X_dev_raw <- as.matrix(
  dev[, predictor_vars, drop = FALSE]
)

X_test_raw <- as.matrix(
  test[, predictor_vars, drop = FALSE]
)

x_center <- colMeans(X_dev_raw)

x_scale <- apply(
  X_dev_raw,
  2,
  sd
)

if (
  any(!is.finite(x_scale)) ||
  any(x_scale <= 0)
) {
  stop("Invalid predictor scaling.")
}


scale_design <- function(data) {
  
  X <- as.matrix(
    data[, predictor_vars, drop = FALSE]
  )
  
  X <- sweep(
    X,
    2,
    x_center,
    "-"
  )
  
  X <- sweep(
    X,
    2,
    x_scale,
    "/"
  )
  
  result <- as.data.frame(X)
  
  names(result) <- predictor_vars
  
  result
}


X_original <- scale_design(
  train_original
)

X_deduplicated <- scale_design(
  train_deduplicated
)

X_aggregated <- scale_design(
  train_aggregated
)

X_test_scaled <- scale_design(
  test
)


# 9. LOAD ORIGINAL D6 MODEL
# ============================================================

c6_model_path <- "results/models/D6_initial_gp_model.rds"

if (!file.exists(c6_model_path)) {
  stop(
    "D6 model not found. Run D6 before D9."
  )
}

gp_original <- readRDS(
  c6_model_path
)

if (!methods::is(gp_original, "km")) {
  stop("Invalid D6 GP model.")
}


# Verify that the saved D6 model uses the current
# original development data and predictor scaling.

X_c6 <- as.matrix(
  methods::slot(gp_original, "X")
)

y_c6 <- as.numeric(
  methods::slot(gp_original, "y")
)

if (
  nrow(X_c6) != nrow(X_original) ||
  ncol(X_c6) != ncol(X_original)
) {
  stop("D6 model dimensions do not match the current data.")
}

if (!isTRUE(all.equal(
  unname(X_c6),
  unname(as.matrix(X_original)),
  tolerance = 1e-8
))) {
  stop("D6 model predictor scaling does not match.")
}

if (!isTRUE(all.equal(
  y_c6,
  train_original$strength_mpa,
  tolerance = 1e-10
))) {
  stop("D6 model response data do not match.")
}

cat("\nOriginal D6 model successfully recovered.\n")
cat("No refitting required for Treatment 1.\n")


# 10. GP FITTING FUNCTION
# ============================================================

fit_sensitivity_gp <- function(
    X,
    y,
    label,
    seed = 432
) {
  
  cat("\n----------------------------------------\n")
  cat("Fitting:", label, "\n")
  cat("Training observations:", nrow(X), "\n")
  cat("----------------------------------------\n")
  
  warning_messages <- character()
  
  set.seed(seed)
  
  timing <- system.time({
    
    model <- withCallingHandlers(
      
      DiceKriging::km(
        
        formula = ~1,
        
        design = X,
        
        response = y,
        
        covtype = "gauss",
        
        iso = FALSE,
        
        scaling = FALSE,
        
        nugget.estim = TRUE,
        
        estim.method = "MLE",
        
        multistart = 5,
        
        control = list(
          trace = 0
        )
      ),
      
      warning = function(w) {
        
        warning_messages <<- c(
          warning_messages,
          conditionMessage(w)
        )
        
        invokeRestart("muffleWarning")
      }
    )
    
  })
  
  cat(
    "Elapsed fitting time:",
    round(timing[["elapsed"]] / 60, 2),
    "minutes\n"
  )
  
  if (length(warning_messages) > 0) {
    
    cat("\nOptimization warnings:\n")
    
    print(
      unique(warning_messages)
    )
    
  } else {
    
    cat("No fitting warnings captured.\n")
  }
  
  list(
    model = model,
    elapsed = timing[["elapsed"]],
    warnings = warning_messages
  )
}


# 11. FIT TREATMENT 2
# ============================================================

fit_deduplicated <- fit_sensitivity_gp(
  
  X = X_deduplicated,
  
  y = train_deduplicated$strength_mpa,
  
  label = "Exact duplicates removed",
  
  seed = 432
)

gp_deduplicated <- fit_deduplicated$model


# 12. FIT TREATMENT 3
# ============================================================

fit_aggregated <- fit_sensitivity_gp(
  
  X = X_aggregated,
  
  y = train_aggregated$strength_mpa,
  
  label = "Unique inputs with averaged responses",
  
  seed = 433
)

gp_aggregated <- fit_aggregated$model


# 13. PREDICT THE SAME HELD-OUT TEST SET
# ============================================================

predict_gp <- function(model, newdata) {
  
  prediction <- predict(
    
    model,
    
    newdata = newdata,
    
    type = "UK",
    
    se.compute = TRUE
  )
  
  result <- list(
    
    mean = as.numeric(
      prediction$mean
    ),
    
    sd = as.numeric(
      prediction$sd
    )
  )
  
  if (
    length(result$mean) != n_test ||
    any(!is.finite(result$mean)) ||
    any(!is.finite(result$sd))
  ) {
    stop("Invalid held-out predictions.")
  }
  
  result
}


cat("\nGenerating predictions for the common test set...\n")

pred_original <- predict_gp(
  gp_original,
  X_test_scaled
)

pred_deduplicated <- predict_gp(
  gp_deduplicated,
  X_test_scaled
)

pred_aggregated <- predict_gp(
  gp_aggregated,
  X_test_scaled
)


# 14. COLLECT PREDICTIONS
# ============================================================

prediction_matrix <- cbind(
  
  Original_records = pred_original$mean,
  
  Exact_duplicates_removed =
    pred_deduplicated$mean,
  
  Unique_inputs_averaged =
    pred_aggregated$mean
)

colnames(prediction_matrix) <- c(
  "Original records",
  "Exact duplicates removed",
  "Unique inputs averaged"
)


# 15. CALCULATE EVALUATION METRICS
# ============================================================

calculate_metrics <- function(
    observed,
    predicted,
    formulation_id,
    record_key
) {
  
  residual <- observed - predicted
  
  rmse <- sqrt(
    mean(residual^2)
  )
  
  mae <- mean(
    abs(residual)
  )
  
  r_squared <- 1 -
    sum(residual^2) /
    sum((observed - mean(observed))^2)
  
  
  # Evaluation after removing exact copies
  keep_unique_test <- !duplicated(
    record_key
  )
  
  unique_test_residual <- residual[
    keep_unique_test
  ]
  
  unique_test_rmse <- sqrt(
    mean(unique_test_residual^2)
  )
  
  unique_test_mae <- mean(
    abs(unique_test_residual)
  )
  
  
  # Formulation-weighted RMSE
  formulation_groups <- split(
    seq_along(residual),
    formulation_id
  )
  
  formulation_mse <- vapply(
    
    formulation_groups,
    
    function(idx) {
      mean(residual[idx]^2)
    },
    
    numeric(1)
  )
  
  formulation_weighted_rmse <- sqrt(
    mean(formulation_mse)
  )
  
  
  c(
    RMSE = rmse,
    
    MAE = mae,
    
    R_squared = r_squared,
    
    Unique_record_RMSE = unique_test_rmse,
    
    Unique_record_MAE = unique_test_mae,
    
    Formulation_weighted_RMSE =
      formulation_weighted_rmse,
    
    Mean_residual = mean(residual)
  )
}


metric_original <- calculate_metrics(
  y_test,
  pred_original$mean,
  test$formulation_id,
  test_record_key
)

metric_deduplicated <- calculate_metrics(
  y_test,
  pred_deduplicated$mean,
  test$formulation_id,
  test_record_key
)

metric_aggregated <- calculate_metrics(
  y_test,
  pred_aggregated$mean,
  test$formulation_id,
  test_record_key
)


# 16. BUILD METRIC SUMMARY
# ============================================================

metric_matrix <- rbind(
  
  "Original records" = metric_original,
  
  "Exact duplicates removed" =
    metric_deduplicated,
  
  "Unique inputs averaged" =
    metric_aggregated
)

metrics_df <- data.frame(
  treatment = rownames(metric_matrix),
  metric_matrix,
  row.names = NULL,
  check.names = FALSE
)


# 17. PREDICTION DIFFERENCES
# ============================================================

delta_deduplicated <- (
  pred_deduplicated$mean -
    pred_original$mean
)

delta_aggregated <- (
  pred_aggregated$mean -
    pred_original$mean
)

prediction_differences <- data.frame(
  
  original_row_index =
    test$original_row_index,
  
  formulation_id =
    test$formulation_id,
  
  observed_strength =
    y_test,
  
  original_prediction =
    pred_original$mean,
  
  deduplicated_prediction =
    pred_deduplicated$mean,
  
  aggregated_prediction =
    pred_aggregated$mean,
  
  deduplicated_minus_original =
    delta_deduplicated,
  
  aggregated_minus_original =
    delta_aggregated
)


# 18. TRAINING REPRESENTATION SUMMARY
# ============================================================

training_summary <- data.frame(
  
  treatment = c(
    "Original records",
    "Exact duplicates removed",
    "Unique inputs averaged"
  ),
  
  training_records = c(
    nrow(train_original),
    nrow(train_deduplicated),
    nrow(train_aggregated)
  ),
  
  unique_input_vectors = c(
    n_unique_inputs,
    n_unique_inputs,
    nrow(train_aggregated)
  ),
  
  exact_duplicate_copies = c(
    0,
    n_exact_duplicates_removed,
    n_exact_duplicates_removed
  ),
  
  distinct_response_averaging = c(
    FALSE,
    FALSE,
    TRUE
  )
)


# 19. COLORS
# ============================================================

navy <- "#13294B"
blue <- "#245E91"
orange <- "#C17A36"

bar_fill <- "#A9CBE3"
bar_fill_test <- "#E7B77F"

dark_gray <- "#333333"
black <- "#000000"


# 20. FIGURE DRAWING FUNCTION
# ============================================================


draw_figure_D9 <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  layout(
    matrix(c(1, 2), nrow = 1),
    widths = c(1.0, 1.05)
  )
  
  par(
    family = "serif",
    ps = 12,
    oma = c(0, 0, 3.2, 0),
    bg = "white",
    fg = black
  )
  
  
  # ==========================================================
  # PANEL (a): HELD-OUT PREDICTIVE PERFORMANCE
  # ==========================================================
  
  par(
    mar = c(7.2, 4.3, 3.0, 1.0),
    mgp = c(2.15, 0.65, 0),
    tcl = -0.28
  )
  
  performance_matrix <- rbind(
    
    RMSE = c(
      metric_original["RMSE"],
      metric_deduplicated["RMSE"],
      metric_aggregated["RMSE"]
    ),
    
    MAE = c(
      metric_original["MAE"],
      metric_deduplicated["MAE"],
      metric_aggregated["MAE"]
    )
  )
  
  centers <- 1:3
  
  y_top <- ceiling(
    max(performance_matrix) * 1.30
  )
  
  plot(
    NA,
    
    xlim = c(0.5, 3.5),
    ylim = c(0, y_top),
    
    type = "n",
    axes = FALSE,
    
    xlab = "",
    ylab = "",
    main = "",
    
    xaxs = "i",
    yaxs = "i"
  )
  
  
  # Draw grouped bars manually
  bar_width <- 0.27
  bar_offset <- 0.16
  
  for (j in seq_len(3)) {
    
    # RMSE
    rect(
      centers[j] - bar_offset - bar_width / 2,
      0,
      
      centers[j] - bar_offset + bar_width / 2,
      performance_matrix[1, j],
      
      col = bar_fill,
      border = blue,
      lwd = 1.0
    )
    
    # MAE
    rect(
      centers[j] + bar_offset - bar_width / 2,
      0,
      
      centers[j] + bar_offset + bar_width / 2,
      performance_matrix[2, j],
      
      col = bar_fill_test,
      border = orange,
      lwd = 1.0
    )
    
    # RMSE value
    text(
      centers[j] - bar_offset,
      performance_matrix[1, j] + 0.025 * y_top,
      
      labels = sprintf(
        "%.2f",
        performance_matrix[1, j]
      ),
      
      cex = 0.75,
      font = 2
    )
    
    # MAE value
    text(
      centers[j] + bar_offset,
      performance_matrix[2, j] + 0.025 * y_top,
      
      labels = sprintf(
        "%.2f",
        performance_matrix[2, j]
      ),
      
      cex = 0.75,
      font = 2
    )
  }
  
  
  # X-axis ticks without automatic category labels
  axis(
    1,
    at = centers,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  axis(
    3,
    at = centers,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  
  # Y-axis
  y_ticks <- pretty(
    c(0, y_top),
    n = 5
  )
  
  axis(
    2,
    at = y_ticks,
    labels = sprintf("%.1f", y_ticks),
    
    las = 1,
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.80,
    font = 2
  )
  
  axis(
    4,
    at = y_ticks,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  
  box(
    col = black,
    lwd = 1.2
  )
  
  
  # Category labels positioned independently
  par(xpd = NA)
  
  text(
    centers,
    y = -0.42,
    
    labels = c(
      "Original records\n(n = 814)",
      "Exact duplicates\nremoved (n = 803)",
      "Unique inputs\naveraged (n = 795)"
    ),
    
    cex = 0.69,
    font = 2
  )
  
  par(xpd = FALSE)
  
  
  # Panel title
  mtext(
    "(a) Held-out predictive performance",
    
    side = 3,
    line = 0.9,
    
    font = 2,
    cex = 0.88
  )
  
  
  # Axis label
  mtext(
    "Training representation",
    
    side = 1,
    line = 5.3,
    
    font = 2,
    cex = 0.82
  )
  
  
  # Legend
  legend(
    "topright",
    
    legend = c(
      "RMSE",
      "MAE"
    ),
    
    fill = c(
      bar_fill,
      bar_fill_test
    ),
    
    border = c(
      blue,
      orange
    ),
    
    bty = "n",
    horiz = TRUE,
    
    cex = 0.73,
    inset = 0.02
  )
  
  
  # ==========================================================
  # PANEL (b): PREDICTION SENSITIVITY
  # ==========================================================
  
  par(
    mar = c(6.5, 4.5, 3.0, 1.0),
    mgp = c(2.15, 0.65, 0),
    tcl = -0.28
  )
  
  
  delta_list <- list(
    
    "Exact duplicates removed" =
      delta_deduplicated,
    
    "Unique inputs averaged" =
      delta_aggregated
  )
  
  delta_max <- max(
    abs(unlist(delta_list)),
    na.rm = TRUE
  )
  
  if (
    !is.finite(delta_max) ||
    delta_max == 0
  ) {
    delta_max <- 0.1
  }
  
  delta_ticks <- pretty(
    c(-delta_max * 1.15, delta_max * 1.15),
    n = 5
  )
  
  delta_limit <- max(
    abs(delta_ticks)
  )
  
  
  # Boxplot
  boxplot(
    delta_list,
    
    ylim = c(
      -delta_limit,
      delta_limit
    ),
    
    axes = FALSE,
    
    xlab = "",
    ylab = "",
    
    col = c(
      bar_fill,
      bar_fill_test
    ),
    
    border = c(
      blue,
      orange
    ),
    
    medcol = navy,
    
    boxlwd = 1.3,
    whisklwd = 1.1,
    
    staplewex = 0.4,
    
    outline = FALSE
  )
  
  
  # Zero-reference line
  abline(
    h = 0,
    
    col = dark_gray,
    lty = 2,
    lwd = 1.4
  )
  
  
  # Individual paired prediction differences
  set.seed(431)
  
  stripchart(
    delta_list,
    
    vertical = TRUE,
    method = "jitter",
    jitter = 0.12,
    
    add = TRUE,
    
    pch = 16,
    
    col = c(
      adjustcolor(blue, alpha.f = 0.25),
      adjustcolor(orange, alpha.f = 0.25)
    ),
    
    cex = 0.48
  )
  
  
  # X-axis
  axis(
    1,
    
    at = 1:2,
    
    labels = c(
      "Exact duplicates\nremoved",
      "Unique inputs\naveraged"
    ),
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.76,
    font = 2
  )
  
  axis(
    3,
    at = 1:2,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  
  # Y-axis
  axis(
    2,
    
    at = delta_ticks,
    labels = sprintf("%.2f", delta_ticks),
    
    las = 1,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.78,
    font = 2
  )
  
  axis(
    4,
    at = delta_ticks,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  
  box(
    col = black,
    lwd = 1.2
  )
  
  
  # Panel title
  mtext(
    "(b) Prediction sensitivity",
    
    side = 3,
    line = 0.9,
    
    font = 2,
    cex = 0.88
  )
  
  
  # Axis label
  mtext(
    "Prediction difference relative to original model (MPa)",
    
    side = 1,
    line = 4.5,
    
    font = 2,
    cex = 0.75
  )
  
  
  # ==========================================================
  # OVERALL TITLE
  # ==========================================================
  
  mtext(
    "Sensitivity of GP predictions to repeated-input treatment",
    
    side = 3,
    outer = TRUE,
    line = 1.65,
    
    font = 2,
    cex = 0.97
  )
  
  mtext(
    sprintf(
      "All models evaluated on the same %d original test observations",
      n_test
    ),
    
    side = 3,
    outer = TRUE,
    line = 0.45,
    
    cex = 0.74,
    col = dark_gray
  )
}


# ============================================================
# DISPLAY AND EXPORT
# ============================================================

draw_figure_D9()

pdf(
  "figures/figureD9_repeated_input_sensitivity.pdf",
  
  width = 8.5,
  height = 5.8,
  
  family = "serif",
  useDingbats = FALSE
)

draw_figure_D9()

dev.off()



# 23. EXPORT SUPPORTING COMPUTATIONAL RESULTS
# ============================================================

dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "results/models",
  recursive = TRUE,
  showWarnings = FALSE
)


write.csv(
  metrics_df,
  
  "results/tables/C9_sensitivity_metrics.csv",
  
  row.names = FALSE
)

write.csv(
  prediction_differences,
  
  "results/tables/C9_prediction_differences.csv",
  
  row.names = FALSE
)

write.csv(
  training_summary,
  
  "results/tables/C9_training_representation_counts.csv",
  
  row.names = FALSE
)


# Save fitted models
saveRDS(
  
  list(
    
    original = gp_original,
    
    deduplicated = gp_deduplicated,
    
    aggregated = gp_aggregated,
    
    x_center = x_center,
    
    x_scale = x_scale,
    
    predictor_vars = predictor_vars
    
  ),
  
  "results/models/C9_sensitivity_models.rds"
)


# 24. PRINT FINAL RESULTS
# ============================================================

cat("\n========================================\n")
cat("APPENDIX FIGURE D9: SENSITIVITY RESULTS\n")
cat("========================================\n\n")


cat("TRAINING REPRESENTATIONS\n")

print(
  training_summary,
  row.names = FALSE
)


cat("\nHELD-OUT PREDICTIVE METRICS\n")

print(
  transform(
    metrics_df,
    
    RMSE = round(RMSE, 4),
    
    MAE = round(MAE, 4),
    
    R_squared = round(R_squared, 4),
    
    Unique_record_RMSE =
      round(Unique_record_RMSE, 4),
    
    Unique_record_MAE =
      round(Unique_record_MAE, 4),
    
    Formulation_weighted_RMSE =
      round(Formulation_weighted_RMSE, 4),
    
    Mean_residual =
      round(Mean_residual, 4)
  ),
  
  row.names = FALSE
)


cat("\nPREDICTION DIFFERENCES RELATIVE TO ORIGINAL MODEL\n")

cat(
  "Deduplicated mean absolute difference:",
  round(mean(abs(delta_deduplicated)), 4),
  "MPa\n"
)

cat(
  "Aggregated mean absolute difference:",
  round(mean(abs(delta_aggregated)), 4),
  "MPa\n"
)

cat(
  "Deduplicated maximum absolute difference:",
  round(max(abs(delta_deduplicated)), 4),
  "MPa\n"
)

cat(
  "Aggregated maximum absolute difference:",
  round(max(abs(delta_aggregated)), 4),
  "MPa\n"
)


cat("\nMODEL FITTING TIMES\n")

cat(
  "Treatment 1: Reused D6 model\n"
)

cat(
  "Treatment 2:",
  round(fit_deduplicated$elapsed / 60, 2),
  "minutes\n"
)

cat(
  "Treatment 3:",
  round(fit_aggregated$elapsed / 60, 2),
  "minutes\n"
)


# 25. INTEGRITY CHECKS
# ============================================================

stopifnot(
  
  nrow(prediction_matrix) == n_test,
  
  all(is.finite(prediction_matrix)),
  
  nrow(metrics_df) == 3,
  
  nrow(prediction_differences) == n_test,
  
  nrow(train_aggregated) ==
    length(unique(dedup_input_key)),
  
  length(shared_formulations) == 0,
  
  all(
    prediction_differences$original_row_index ==
      test$original_row_index
  )
)


cat("\n========================================\n")
cat("D9 COMPLETED SUCCESSFULLY\n")
cat("========================================\n")

cat("Same D4 partition retained.\n")
cat("Same original test observations retained.\n")
cat("No test responses used for model fitting.\n")
cat("Original D6 model reused.\n")
cat("Two alternative GP models fitted.\n")
cat("No original data modified.\n")

cat("\nFigure D9 exported successfully.\n")


# ============================================================
