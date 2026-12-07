# STAT 431 Figure 6: repeated grouped-CV model selection and held-out case study
# Run from the STAT 431 project root after Appendix D4 creates the
# formulation-grouped development/test datasets.
#
# Fits three GP specifications using 3 repeats x 5 grouped folds,
# applies the stated one-SE selection rule, evaluates three response-blind
# held-out formulations, and saves CSV/RDS outputs.
#
# This analysis script does not draw the final figures; use the three
# individual Figure 6 scripts after it completes.
# Package: DiceKriging
# ============================================================
# STAT 431 FINAL PROJECT
# FIGURE 6: MODEL SELECTION AND PHYSICAL INTERPRETATION
#
# Uses the SAME UCI Concrete Compressive Strength dataset and
# the existing C4 formulation-grouped development/test split.
#
# Figure 6(a): repeated formulation-grouped CV model comparison
# Figure 6(b): selected-model predictions for three held-out mixtures
# Figure 6(c): descriptive physical relationships in development data
#
# Models compared on identical folds:
#   M1: Original-scale GP; 8 original predictors; constant trend
#   M2: Log-strength GP; 7 mixture inputs + log(1+age); log-age trend
#   M3: Physics-informed log-strength GP; binder-normalized descriptors
#       and age-by-SCM terms in the mean trend
#
# Model selection:
#   Primary metric: macro-averaged formulation RMSE on original MPa scale.
#   One-SE rule: if the simple log-response model is within one SE of
#   the best model, prefer it for positive predictions and a parsimonious
#   age trend. Otherwise select the lowest-CV-RMSE model.
#
# Repeated CV: 3 repeats x 5 formulation-grouped folds.
# CV predictions use predictive mean for RMSE and predictive median
# for MAE. For log-response models, the predictive mean uses the
# lognormal correction exp(mu + 0.5 * sd^2).
#
# All scaling is estimated within each training fold. The held-out test
# set is not used for CV, model selection, or formulation selection.
#
# Package: DiceKriging
# Graphics: Base R
# ============================================================


# ============================================================
# 0. CONFIGURATION
# ============================================================

if (!requireNamespace("DiceKriging", quietly = TRUE)) {
  stop("Package 'DiceKriging' is required. Install it before running this script.")
}

# Clear stale graphics devices left by an interrupted/failed prior plot.
# This does not affect data, model fitting, or saved results.
try(grDevices::graphics.off(), silent = TRUE)

DEV_PATH <- "results/data/concrete_development_provisional.csv"
TEST_PATH <- "results/data/concrete_test_provisional.csv"

MIXTURE_VARS <- c(
  "cement", "slag", "fly_ash", "water", "superplasticizer",
  "coarse_aggregate", "fine_aggregate"
)
PREDICTOR_VARS <- c(MIXTURE_VARS, "age_days")
RESPONSE_VAR <- "strength_mpa"

N_REPEATS <- 3L
N_FOLDS <- 5L
CV_SEED <- 43160L
CV_MLE_STARTS <- 2L
FINAL_MLE_STARTS <- 5L

MIN_AGES_PRIMARY <- 4L
MIN_SPAN_PRIMARY <- 90
MIN_AGES_FALLBACK <- 3L
MIN_SPAN_FALLBACK <- 60

OUTPUT_DIR <- "figures"
TABLE_DIR <- "results/tables"
MODEL_DIR <- "results/models"


# ============================================================
# 1. DIRECTORIES AND DATA VALIDATION
# ============================================================

dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(MODEL_DIR, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(DEV_PATH) || !file.exists(TEST_PATH)) {
  stop(paste0(
    "Required C4 data files not found:\n",
    DEV_PATH, "\n", TEST_PATH,
    "\nSet the working directory to the STAT 431 project root."
  ))
}

dev_raw <- read.csv(DEV_PATH, stringsAsFactors = FALSE)
test_raw <- read.csv(TEST_PATH, stringsAsFactors = FALSE)

required_vars <- c(PREDICTOR_VARS, RESPONSE_VAR)
if (!all(required_vars %in% names(dev_raw))) {
  stop("Development CSV is missing one or more required columns.")
}
if (!all(required_vars %in% names(test_raw))) {
  stop("Test CSV is missing one or more required columns.")
}
if (anyNA(dev_raw[required_vars]) || anyNA(test_raw[required_vars])) {
  stop("Missing values detected in required predictor/response columns.")
}
if (any(!vapply(dev_raw[required_vars], is.numeric, logical(1))) ||
    any(!vapply(test_raw[required_vars], is.numeric, logical(1)))) {
  stop("All predictor and response columns must be numeric.")
}
if (any(!is.finite(as.matrix(dev_raw[required_vars]))) ||
    any(!is.finite(as.matrix(test_raw[required_vars])))) {
  stop("Non-finite values detected in required columns.")
}
if (any(dev_raw[[RESPONSE_VAR]] <= 0) || any(test_raw[[RESPONSE_VAR]] <= 0)) {
  stop("Log-response candidates require strictly positive compressive strengths.")
}
if (any(dev_raw$age_days < 0) || any(test_raw$age_days < 0)) {
  stop("Curing age cannot be negative.")
}

cat("\n==============================================\n")
cat("FIGURE 6 FINAL ANALYSIS\n")
cat("==============================================\n")
cat("Development observations:", nrow(dev_raw), "\n")
cat("Held-out test observations:", nrow(test_raw), "\n")


# ============================================================
# 2. KEYS, DUPLICATE AUDIT, AND INPUT-LOCATION AGGREGATION
# ============================================================

make_key <- function(data, variables) {
  pieces <- lapply(data[variables], function(z) sprintf("%.17g", as.numeric(z)))
  do.call(paste, c(pieces, list(sep = "\r")))
}

dev_raw$formulation_key <- make_key(dev_raw, MIXTURE_VARS)
test_raw$formulation_key <- make_key(test_raw, MIXTURE_VARS)

shared_formulations <- intersect(
  unique(dev_raw$formulation_key),
  unique(test_raw$formulation_key)
)
if (length(shared_formulations) > 0L) {
  stop("C4 partition leakage: mixture formulations occur in both development and test data.")
}

record_key_dev <- make_key(dev_raw, c(PREDICTOR_VARS, RESPONSE_VAR))
record_key_test <- make_key(test_raw, c(PREDICTOR_VARS, RESPONSE_VAR))

dev_keep <- !duplicated(record_key_dev)
test_keep <- !duplicated(record_key_test)

dev <- dev_raw[dev_keep, , drop = FALSE]
test <- test_raw[test_keep, , drop = FALSE]

cat("Exact duplicate development rows removed:", sum(!dev_keep), "\n")
cat("Exact duplicate test rows removed for display:", sum(!test_keep), "\n")

# Aggregate distinct responses only when all eight predictors are identical.
# The mean response is the modeling target; within-input variation is retained
# in an audit table and is not silently treated as additional unique inputs.
input_key <- make_key(dev, PREDICTOR_VARS)
input_groups <- split(seq_len(nrow(dev)), input_key)

unit_data <- do.call(rbind, lapply(input_groups, function(idx) {
  z <- dev[idx[1], PREDICTOR_VARS, drop = FALSE]
  yy <- dev[[RESPONSE_VAR]][idx]
  z$formulation_key <- dev$formulation_key[idx[1]]
  z$target <- mean(yy)
  z$n_records <- length(idx)
  z$within_input_sd <- if (length(idx) > 1L) stats::sd(yy) else NA_real_
  z$within_input_range <- diff(range(yy))
  z
}))
rownames(unit_data) <- NULL
unit_data$unit_id <- seq_len(nrow(unit_data))

if (anyDuplicated(make_key(unit_data, PREDICTOR_VARS))) {
  stop("Repeated-input aggregation failed: duplicate input vectors remain.")
}

repeated_input_audit <- unit_data[unit_data$n_records > 1L, , drop = FALSE]
if (nrow(repeated_input_audit) > 0L) {
  repeated_input_audit <- repeated_input_audit[
    order(-repeated_input_audit$within_input_range), , drop = FALSE
  ]
}

write.csv(
  repeated_input_audit,
  file.path(TABLE_DIR, "Figure6_repeated_input_audit.csv"),
  row.names = FALSE
)

cat("Distinct development input locations:", nrow(unit_data), "\n")
cat("Development formulations:", length(unique(unit_data$formulation_key)), "\n")
cat("Repeated input vectors:", nrow(repeated_input_audit), "\n")
if (nrow(repeated_input_audit) > 0L) {
  cat("Maximum within-input strength range:",
      round(max(repeated_input_audit$within_input_range), 3), "MPa\n")
}


# ============================================================
# 3. PHYSICS-DESCRIPTOR FUNCTIONS
# ============================================================

make_physics_summary <- function(data) {
  binder <- data$cement + data$slag + data$fly_ash
  aggregate <- data$coarse_aggregate + data$fine_aggregate

  if (any(!is.finite(binder)) || any(binder <= 0)) {
    stop("Total binder must be positive for W/B descriptors.")
  }
  if (any(!is.finite(aggregate)) || any(aggregate <= 0)) {
    stop("Total aggregate must be positive.")
  }

  data.frame(
    total_binder_kg_m3 = binder,
    water_binder_ratio = data$water / binder,
    slag_replacement_pct = 100 * data$slag / binder,
    fly_ash_replacement_pct = 100 * data$fly_ash / binder,
    total_SCM_replacement_pct = 100 * (data$slag + data$fly_ash) / binder,
    superplasticizer_binder_ratio = data$superplasticizer / binder,
    aggregate_binder_ratio = aggregate / binder,
    fine_aggregate_fraction = data$fine_aggregate / aggregate
  )
}

make_raw_features <- function(data) {
  out <- data[, PREDICTOR_VARS, drop = FALSE]
  rownames(out) <- NULL
  out
}

make_log_features <- function(data) {
  out <- data[, MIXTURE_VARS, drop = FALSE]
  out$log_age <- log1p(data$age_days)
  rownames(out) <- NULL
  out
}

make_physics_features <- function(data) {
  binder <- data$cement + data$slag + data$fly_ash
  aggregate <- data$coarse_aggregate + data$fine_aggregate

  if (any(!is.finite(binder)) || any(binder <= 0)) {
    stop("Total binder must be positive.")
  }
  if (any(!is.finite(aggregate)) || any(aggregate <= 0)) {
    stop("Total aggregate must be positive.")
  }

  log_age <- log1p(data$age_days)
  slag_fraction <- data$slag / binder
  fly_ash_fraction <- data$fly_ash / binder

  out <- data.frame(
    log_age = log_age,
    log_binder = log(binder),
    water_binder_ratio = data$water / binder,
    slag_fraction = slag_fraction,
    fly_ash_fraction = fly_ash_fraction,
    superplasticizer_binder_ratio = data$superplasticizer / binder,
    aggregate_binder_ratio = aggregate / binder,
    fine_aggregate_fraction = data$fine_aggregate / aggregate
  )
  rownames(out) <- NULL
  out
}


# ============================================================
# 4. MODEL SPECIFICATIONS
# ============================================================

MODEL_ORDER <- c(
  "raw_baseline",
  "log_age_log_strength",
  "physics_log_strength"
)

MODEL_LABELS <- c(
  raw_baseline = "Original-scale GP",
  log_age_log_strength = "Log-response GP",
  physics_log_strength = "Physics-informed GP"
)

MODEL_COLORS <- c(
  raw_baseline = "#777777",
  log_age_log_strength = "#245E91",
  physics_log_strength = "#C17A36"
)

MODEL_SPECS <- list(
  raw_baseline = list(
    feature_fun = make_raw_features,
    trend = ~ 1,
    response_scale = "raw"
  ),
  log_age_log_strength = list(
    feature_fun = make_log_features,
    trend = ~ log_age,
    response_scale = "log"
  ),
  physics_log_strength = list(
    feature_fun = make_physics_features,
    trend = ~ log_age + water_binder_ratio + slag_fraction + fly_ash_fraction +
      log_age:slag_fraction + log_age:fly_ash_fraction,
    response_scale = "log"
  )
)


# ============================================================
# 5. TRAINING-FOLD STANDARDIZATION AND GP FITTING
# ============================================================

standardize_train_new <- function(X_train_raw, X_new_raw) {
  center <- vapply(X_train_raw, mean, numeric(1))
  scale <- vapply(X_train_raw, stats::sd, numeric(1))

  if (any(!is.finite(scale)) || any(scale <= 1e-10)) {
    bad <- names(scale)[!is.finite(scale) | scale <= 1e-10]
    stop(paste(
      "Constant/invalid feature in training fold:",
      paste(bad, collapse = ", ")
    ))
  }

  transform <- function(X) {
    M <- as.matrix(X)
    M <- sweep(M, 2, center, "-")
    M <- sweep(M, 2, scale, "/")
    out <- as.data.frame(M)
    names(out) <- names(X_train_raw)
    out
  }

  list(
    train = transform(X_train_raw),
    new = transform(X_new_raw),
    center = center,
    scale = scale
  )
}

fit_gp <- function(model_id, X, y, multistart, seed) {
  spec <- MODEL_SPECS[[model_id]]
  if (is.null(spec)) stop("Unknown model specification: ", model_id)

  # Detect aliased trend columns before calling DiceKriging.
  trend_matrix <- model.matrix(spec$trend, data = X)
  if (qr(trend_matrix)$rank < ncol(trend_matrix)) {
    stop(paste0(
      "Rank-deficient trend matrix for ", model_id,
      ". Inspect the derived features or simplify its trend formula."
    ))
  }

  set.seed(seed)
  captured_warnings <- character()

  response <- if (spec$response_scale == "log") log(y) else y

  model <- withCallingHandlers(
    DiceKriging::km(
      formula = spec$trend,
      design = X,
      response = response,
      covtype = "gauss",
      iso = FALSE,
      scaling = FALSE,
      nugget.estim = TRUE,
      estim.method = "MLE",
      multistart = multistart,
      control = list(trace = 0, maxit = 1000)
    ),
    warning = function(w) {
      captured_warnings <<- c(captured_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  if (!methods::is(model, "km")) {
    stop("DiceKriging failed to return a valid km model for ", model_id)
  }

  list(
    model = model,
    warnings = unique(captured_warnings)
  )
}

predict_original_scale <- function(model, model_id, X_new) {
  spec <- MODEL_SPECS[[model_id]]

  pred <- predict(
    model,
    newdata = X_new,
    type = "UK",
    se.compute = TRUE,
    light.return = TRUE,
    bias.correct = FALSE
  )

  mu <- as.numeric(pred$mean)
  sd <- as.numeric(pred$sd)
  lower_native <- as.numeric(pred$lower95)
  upper_native <- as.numeric(pred$upper95)

  if (any(!is.finite(mu)) || any(!is.finite(sd)) ||
      any(!is.finite(lower_native)) || any(!is.finite(upper_native))) {
    stop("Non-finite predictive output for model ", model_id)
  }

  if (spec$response_scale == "raw") {
    pred_mean <- mu
    pred_median <- mu
    lower <- lower_native
    upper <- upper_native
  } else {
    # DiceKriging's predictive variance includes the fitted nugget.
    # Under the conditional lognormal predictive approximation:
    # E[Y|D] = exp(mu + 0.5 * sd^2), median = exp(mu).
    pred_mean <- exp(mu + 0.5 * sd^2)
    pred_median <- exp(mu)
    lower <- exp(lower_native)
    upper <- exp(upper_native)
  }

  if (any(!is.finite(pred_mean)) || any(!is.finite(pred_median)) ||
      any(!is.finite(lower)) || any(!is.finite(upper)) || any(upper <= lower)) {
    stop("Invalid original-scale prediction or interval for model ", model_id)
  }

  list(
    mean = pred_mean,
    median = pred_median,
    lower = lower,
    upper = upper,
    model_scale_mean = mu,
    model_scale_sd = sd
  )
}


# ============================================================
# 6. REPEATED, GROUP-BALANCED FORMULATION CV FOLDS
# ============================================================

make_balanced_group_folds <- function(data, k, seed) {
  group_sizes <- table(data$formulation_key)
  groups <- names(group_sizes)

  if (length(groups) < k) {
    stop("Fewer formulation groups than CV folds.")
  }

  set.seed(seed)
  groups <- sample(groups, length(groups), replace = FALSE)
  sizes <- as.integer(group_sizes[groups])
  groups <- groups[order(-sizes, seq_along(sizes))]

  fold_load <- rep(0L, k)
  assignment <- setNames(integer(length(groups)), groups)

  for (g in groups) {
    fold_id <- which.min(fold_load)
    assignment[g] <- fold_id
    fold_load[fold_id] <- fold_load[fold_id] + as.integer(group_sizes[g])
  }

  if (any(!(assignment %in% seq_len(k)))) {
    stop("Invalid grouped fold assignment.")
  }

  assignment
}

fold_assignments <- lapply(
  seq_len(N_REPEATS),
  function(r) make_balanced_group_folds(
    unit_data,
    k = N_FOLDS,
    seed = CV_SEED + r
  )
)

# Verify every formulation appears in exactly one validation fold per repeat.
for (r in seq_len(N_REPEATS)) {
  a <- fold_assignments[[r]]
  if (!setequal(names(a), unique(unit_data$formulation_key))) {
    stop("A formulation is missing from a repeated-CV fold assignment.")
  }
}


# ============================================================
# 7. RUN IDENTICAL GROUPED CV FOR ALL THREE MODELS
# ============================================================

cv_prediction_list <- list()
cv_prediction_counter <- 0L
cv_warning_list <- list()
cv_warning_counter <- 0L

for (model_id in MODEL_ORDER) {
  cat("\n==============================================\n")
  cat("GROUPED CV MODEL:", MODEL_LABELS[model_id], "\n")
  cat("==============================================\n")

  spec <- MODEL_SPECS[[model_id]]

  for (r in seq_len(N_REPEATS)) {
    fold_assignment <- fold_assignments[[r]]

    for (fold_id in seq_len(N_FOLDS)) {
      validation_groups <- names(fold_assignment)[fold_assignment == fold_id]

      train_fold <- unit_data[
        !unit_data$formulation_key %in% validation_groups,
        , drop = FALSE
      ]
      valid_fold <- unit_data[
        unit_data$formulation_key %in% validation_groups,
        , drop = FALSE
      ]

      if (nrow(train_fold) < 30L || nrow(valid_fold) == 0L) {
        stop("Invalid training/validation size in repeated grouped CV.")
      }

      X_train_raw <- spec$feature_fun(train_fold)
      X_valid_raw <- spec$feature_fun(valid_fold)
      scaled <- standardize_train_new(X_train_raw, X_valid_raw)

      fitted <- fit_gp(
        model_id = model_id,
        X = scaled$train,
        y = train_fold$target,
        multistart = CV_MLE_STARTS,
        seed = CV_SEED + 10000L * r + 100L * fold_id + match(model_id, MODEL_ORDER)
      )

      pred <- predict_original_scale(
        fitted$model,
        model_id,
        scaled$new
      )

      cv_prediction_counter <- cv_prediction_counter + 1L
      cv_prediction_list[[cv_prediction_counter]] <- data.frame(
        model = model_id,
        repeat_id = r,
        fold = fold_id,
        formulation_key = valid_fold$formulation_key,
        unit_id = valid_fold$unit_id,
        observed = valid_fold$target,
        predicted_mean = pred$mean,
        predicted_median = pred$median,
        lower95 = pred$lower,
        upper95 = pred$upper,
        stringsAsFactors = FALSE
      )

      if (length(fitted$warnings) > 0L) {
        cv_warning_counter <- cv_warning_counter + 1L
        cv_warning_list[[cv_warning_counter]] <- data.frame(
          model = model_id,
          repeat_id = r,
          fold = fold_id,
          warning = paste(fitted$warnings, collapse = " | "),
          stringsAsFactors = FALSE
        )
      }

      cat(sprintf(
        "Repeat %d/%d | Fold %d/%d | train=%d | validation=%d | warnings=%d\n",
        r, N_REPEATS, fold_id, N_FOLDS,
        nrow(train_fold), nrow(valid_fold), length(fitted$warnings)
      ))
    }
  }
}

cv_predictions <- do.call(rbind, cv_prediction_list)
rownames(cv_predictions) <- NULL

if (nrow(cv_predictions) != nrow(unit_data) * N_REPEATS * length(MODEL_ORDER)) {
  stop("CV prediction count does not match the expected repeated grouped-CV design.")
}

# Each unique development input must be validated exactly once per repeat/model.
for (model_id in MODEL_ORDER) {
  for (r in seq_len(N_REPEATS)) {
    z <- cv_predictions[cv_predictions$model == model_id & cv_predictions$repeat_id == r, ]
    if (nrow(z) != nrow(unit_data) || anyDuplicated(z$unit_id) != 0L ||
        !setequal(z$unit_id, unit_data$unit_id)) {
      stop("Unexpected CV prediction count or missing/duplicated input IDs.")
    }
  }
}


# ============================================================
# 8. ORIGINAL-SCALE CV METRICS AND MODEL SELECTION
# ============================================================

metric_rows <- list()
metric_counter <- 0L

for (model_id in MODEL_ORDER) {
  for (r in seq_len(N_REPEATS)) {
    z <- cv_predictions[
      cv_predictions$model == model_id & cv_predictions$repeat_id == r,
      , drop = FALSE
    ]

    residual_mean <- z$observed - z$predicted_mean
    residual_median <- z$observed - z$predicted_median

    group_indices <- split(seq_len(nrow(z)), z$formulation_key)

    group_rmse <- vapply(group_indices, function(idx) {
      sqrt(mean(residual_mean[idx]^2))
    }, numeric(1))

    group_mae <- vapply(group_indices, function(idx) {
      mean(abs(residual_median[idx]))
    }, numeric(1))

    metric_counter <- metric_counter + 1L
    metric_rows[[metric_counter]] <- data.frame(
      model = model_id,
      repeat_id = r,
      pooled_RMSE_MPa = sqrt(mean(residual_mean^2)),
      pooled_MAE_MPa = mean(abs(residual_median)),
      macro_formulation_RMSE_MPa = mean(group_rmse),
      macro_formulation_MAE_MPa = mean(group_mae),
      n_unique_inputs = nrow(z),
      n_formulations = length(group_indices)
    )
  }
}

cv_repeat_metrics <- do.call(rbind, metric_rows)
rownames(cv_repeat_metrics) <- NULL

cv_summary <- do.call(rbind, lapply(MODEL_ORDER, function(model_id) {
  z <- cv_repeat_metrics[cv_repeat_metrics$model == model_id, , drop = FALSE]
  data.frame(
    model = model_id,
    model_label = unname(MODEL_LABELS[model_id]),
    mean_macro_RMSE = mean(z$macro_formulation_RMSE_MPa),
    sd_macro_RMSE = sd(z$macro_formulation_RMSE_MPa),
    se_macro_RMSE = sd(z$macro_formulation_RMSE_MPa) / sqrt(N_REPEATS),
    mean_macro_MAE = mean(z$macro_formulation_MAE_MPa),
    sd_macro_MAE = sd(z$macro_formulation_MAE_MPa),
    mean_pooled_RMSE = mean(z$pooled_RMSE_MPa),
    sd_pooled_RMSE = sd(z$pooled_RMSE_MPa),
    mean_pooled_MAE = mean(z$pooled_MAE_MPa),
    sd_pooled_MAE = sd(z$pooled_MAE_MPa),
    stringsAsFactors = FALSE
  )
}))
rownames(cv_summary) <- NULL

best_row <- which.min(cv_summary$mean_macro_RMSE)
best_model <- cv_summary$model[best_row]
best_rmse <- cv_summary$mean_macro_RMSE[best_row]
best_se <- cv_summary$se_macro_RMSE[best_row]
one_se_threshold <- best_rmse + best_se
one_se_models <- cv_summary$model[
  cv_summary$mean_macro_RMSE <= one_se_threshold
]

# Engineering preference: if the simpler log-response model is within
# one SE of the best formulation-level RMSE, choose it because it preserves
# positive strength predictions and models the decelerating age trend without
# the larger physics-informed trend. Otherwise choose the CV-best model.
if ("log_age_log_strength" %in% one_se_models) {
  selected_model_id <- "log_age_log_strength"
  selection_rule <- paste0(
    "Log-response GP selected by the one-SE rule: its macro formulation RMSE is within one SE of the best model;",
    " it also guarantees positive back-transformed strength predictions."
  )
} else {
  selected_model_id <- best_model
  selection_rule <- paste0(
    "Selected the model with the lowest mean repeated-CV macro formulation RMSE;",
    " the log-response GP was not within one SE of the minimum."
  )
}

cv_summary$within_one_SE <- cv_summary$model %in% one_se_models
cv_summary$selected <- cv_summary$model == selected_model_id

cat("\n==============================================\n")
cat("REPEATED FORMULATION-GROUPED CV SUMMARY\n")
cat("==============================================\n")
print(cv_summary, row.names = FALSE)
cat("\nSelected model:", MODEL_LABELS[selected_model_id], "\n")
cat("Selection rule:", selection_rule, "\n")

write.csv(
  cv_predictions,
  file.path(TABLE_DIR, "Figure6_CV_predictions.csv"),
  row.names = FALSE
)
write.csv(
  cv_repeat_metrics,
  file.path(TABLE_DIR, "Figure6_CV_repeat_metrics.csv"),
  row.names = FALSE
)
write.csv(
  cv_summary,
  file.path(TABLE_DIR, "Figure6_model_comparison_summary.csv"),
  row.names = FALSE
)

if (length(cv_warning_list) > 0L) {
  cv_warnings <- do.call(rbind, cv_warning_list)
} else {
  cv_warnings <- data.frame(
    model = character(), repeat_id = integer(), fold = integer(), warning = character()
  )
}
write.csv(
  cv_warnings,
  file.path(TABLE_DIR, "Figure6_CV_warnings.csv"),
  row.names = FALSE
)


# ============================================================
# 9. SUPPORT-AWARE, RESPONSE-BLIND SELECTION OF THREE TEST FORMULATIONS
# ============================================================

# Selection uses only mixture composition and curing-age coverage.
# Test compressive-strength values are never used to rank formulations.

test_groups <- split(seq_len(nrow(test)), test$formulation_key)

test_group_info <- do.call(rbind, lapply(names(test_groups), function(key) {
  idx <- test_groups[[key]]
  z <- test[idx[1], MIXTURE_VARS, drop = FALSE]
  ages <- sort(unique(test$age_days[idx]))
  z$formulation_key <- key
  z$n_observations <- length(idx)
  z$n_distinct_ages <- length(ages)
  z$min_age <- min(ages)
  z$max_age <- max(ages)
  z$age_span <- diff(range(ages))
  z
}))
rownames(test_group_info) <- NULL

# Nearest development-formulation support in standardized engineering
# descriptor space. Scaling parameters are estimated from development groups.
dev_formulations <- dev[
  !duplicated(dev$formulation_key),
  c("formulation_key", MIXTURE_VARS),
  drop = FALSE
]
test_formulations <- test_group_info[
  , c("formulation_key", MIXTURE_VARS),
  drop = FALSE
]

support_vars <- c(
  "total_binder_kg_m3",
  "water_binder_ratio",
  "slag_replacement_pct",
  "fly_ash_replacement_pct",
  "superplasticizer_binder_ratio",
  "aggregate_binder_ratio",
  "fine_aggregate_fraction"
)
D_dev_raw <- make_physics_summary(dev_formulations)[, support_vars, drop = FALSE]
D_test_raw <- make_physics_summary(test_formulations)[, support_vars, drop = FALSE]
support_center <- vapply(D_dev_raw, mean, numeric(1))
support_scale <- vapply(D_dev_raw, sd, numeric(1))
if (any(!is.finite(support_scale)) || any(support_scale <= 1e-10)) {
  stop("Invalid development scaling for formulation-support descriptors.")
}

scale_support <- function(X) {
  M <- as.matrix(X)
  M <- sweep(M, 2, support_center, "-")
  M <- sweep(M, 2, support_scale, "/")
  M
}

D_dev <- scale_support(D_dev_raw)
D_test <- scale_support(D_test_raw)

nearest_distance <- vapply(seq_len(nrow(D_test)), function(i) {
  delta <- sweep(D_dev, 2, D_test[i, ], "-")
  min(sqrt(rowSums(delta^2)))
}, numeric(1))
test_group_info$nearest_dev_physics_distance <- nearest_distance[
  match(test_group_info$formulation_key, test_formulations$formulation_key)
]

eligible <- test_group_info[
  test_group_info$n_distinct_ages >= MIN_AGES_PRIMARY &
    test_group_info$age_span >= MIN_SPAN_PRIMARY,
  , drop = FALSE
]
selection_rule_formulations <- paste0(
  "at least ", MIN_AGES_PRIMARY, " distinct ages and age span >= ",
  MIN_SPAN_PRIMARY, " days"
)

if (nrow(eligible) < 3L) {
  eligible <- test_group_info[
    test_group_info$n_distinct_ages >= MIN_AGES_FALLBACK &
      test_group_info$age_span >= MIN_SPAN_FALLBACK,
    , drop = FALSE
  ]
  selection_rule_formulations <- paste0(
    "fallback: at least ", MIN_AGES_FALLBACK,
    " distinct ages and age span >= ", MIN_SPAN_FALLBACK, " days"
  )
}
if (nrow(eligible) < 3L) {
  stop("Fewer than three held-out formulations meet the age-coverage criteria.")
}

# Restrict to the best-supported quarter (at least 12 where available),
# then use farthest-point selection to avoid choosing three nearly identical
# mixtures. All selection variables are predictors, not held-out responses.
eligible_order <- order(
  eligible$nearest_dev_physics_distance,
  -eligible$n_distinct_ages,
  -eligible$age_span
)
eligible <- eligible[eligible_order, , drop = FALSE]
pool_n <- min(
  nrow(eligible),
  max(12L, ceiling(0.25 * nrow(eligible)))
)
pool <- eligible[seq_len(pool_n), , drop = FALSE]
pool_rows <- match(pool$formulation_key, test_formulations$formulation_key)
D_pool <- D_test[pool_rows, , drop = FALSE]

selected_pool_idx <- integer(3L)
selected_pool_idx[1] <- 1L


if (nrow(pool) > 1L) {
  for (s in 2:3) {
    remaining <- setdiff(seq_len(nrow(pool)), selected_pool_idx[seq_len(s - 1L)])
    min_dist <- vapply(remaining, function(i) {
      min(vapply(selected_pool_idx[seq_len(s - 1L)], function(j) {
        sqrt(sum((D_pool[i, ] - D_pool[j, ])^2))
      }, numeric(1)))
    }, numeric(1))
    best_candidates <- remaining[min_dist == max(min_dist)]
    if (length(best_candidates) > 1L) {
      tie_order <- order(
        -pool$age_span[best_candidates],
        pool$nearest_dev_physics_distance[best_candidates]
      )
      selected_pool_idx[s] <- best_candidates[tie_order[1]]
    } else {
      selected_pool_idx[s] <- best_candidates[1]
    }
  }
}

selected_formulations <- pool[selected_pool_idx, , drop = FALSE]
selected_formulations$panel <- c("A", "B", "C")
selected_formulations$selection_rule <- selection_rule_formulations
selected_formulations <- cbind(
  selected_formulations,
  make_physics_summary(selected_formulations)
)

write.csv(
  test_group_info[order(test_group_info$nearest_dev_physics_distance), ],
  file.path(TABLE_DIR, "Figure6_all_test_formulation_support.csv"),
  row.names = FALSE
)
write.csv(
  selected_formulations,
  file.path(TABLE_DIR, "Figure6_selected_formulations.csv"),
  row.names = FALSE
)

cat("\nSelected held-out formulations (response-blind):\n")
print(
  selected_formulations[, c(
    "panel", "n_observations", "n_distinct_ages", "min_age", "max_age",
    "age_span", "nearest_dev_physics_distance", "water_binder_ratio",
    "total_SCM_replacement_pct", MIXTURE_VARS
  )],
  row.names = FALSE
)


# ============================================================
# 10. FIT SELECTED MODEL ON ALL DEVELOPMENT INPUT LOCATIONS
# ============================================================

selected_spec <- MODEL_SPECS[[selected_model_id]]
X_final_raw <- selected_spec$feature_fun(unit_data)

final_center <- vapply(X_final_raw, mean, numeric(1))
final_scale <- vapply(X_final_raw, sd, numeric(1))
if (any(!is.finite(final_scale)) || any(final_scale <= 1e-10)) {
  stop("Invalid final feature scaling for selected model.")
}

scale_with_final <- function(X) {
  M <- as.matrix(X)
  M <- sweep(M, 2, final_center, "-")
  M <- sweep(M, 2, final_scale, "/")
  out <- as.data.frame(M)
  names(out) <- names(X_final_raw)
  out
}

X_final <- scale_with_final(X_final_raw)
final_fit <- fit_gp(
  model_id = selected_model_id,
  X = X_final,
  y = unit_data$target,
  multistart = FINAL_MLE_STARTS,
  seed = 43170L
)
final_model <- final_fit$model

cat("\nFinal selected model fitted:", MODEL_LABELS[selected_model_id], "\n")
cat("Final-model warnings:", length(final_fit$warnings), "\n")
if (length(final_fit$warnings) > 0L) print(final_fit$warnings)


# ============================================================
# 11. PREDICT THREE HELD-OUT FORMULATIONS
# ============================================================

selected_test <- test[
  test$formulation_key %in% selected_formulations$formulation_key,
  , drop = FALSE
]

prediction_list <- vector("list", 3L)
observation_summary_list <- vector("list", 3L)
selected_metric_list <- vector("list", 3L)

for (j in seq_len(3L)) {
  key <- selected_formulations$formulation_key[j]
  observed <- selected_test[
    selected_test$formulation_key == key,
    , drop = FALSE
  ]
  observed <- observed[order(observed$age_days), , drop = FALSE]

  age_grid <- seq(
    min(observed$age_days),
    max(observed$age_days),
    length.out = 180L
  )
  newdata <- observed[rep(1L, length(age_grid)), MIXTURE_VARS, drop = FALSE]
  newdata$age_days <- age_grid

  X_grid_raw <- selected_spec$feature_fun(newdata)
  X_grid <- scale_with_final(X_grid_raw)
  pred_grid <- predict_original_scale(final_model, selected_model_id, X_grid)

  prediction_list[[j]] <- data.frame(
    panel = LETTERS[j],
    formulation_key = key,
    age_days = age_grid,
    predicted_mean_mpa = pred_grid$mean,
    predicted_median_mpa = pred_grid$median,
    lower95_mpa = pred_grid$lower,
    upper95_mpa = pred_grid$upper
  )

  age_groups <- split(observed, observed$age_days)
  age_summary <- do.call(rbind, lapply(age_groups, function(z) {
    data.frame(
      panel = LETTERS[j],
      formulation_key = key,
      age_days = z$age_days[1],
      n = nrow(z),
      mean_strength = mean(z[[RESPONSE_VAR]]),
      sd_strength = if (nrow(z) > 1L) stats::sd(z[[RESPONSE_VAR]]) else NA_real_,
      min_strength = min(z[[RESPONSE_VAR]]),
      max_strength = max(z[[RESPONSE_VAR]])
    )
  }))
  observation_summary_list[[j]] <- age_summary

  X_obs <- scale_with_final(selected_spec$feature_fun(observed))
  pred_obs <- predict_original_scale(final_model, selected_model_id, X_obs)
  observed_y <- observed[[RESPONSE_VAR]]

  selected_metric_list[[j]] <- data.frame(
    panel = LETTERS[j],
    formulation_key = key,
    n_test_observations = nrow(observed),
    RMSE_MPa = sqrt(mean((observed_y - pred_obs$mean)^2)),
    MAE_MPa = mean(abs(observed_y - pred_obs$median)),
    row_coverage_pct = 100 * mean(
      observed_y >= pred_obs$lower & observed_y <= pred_obs$upper
    ),
    mean_pointwise_interval_width_MPa = mean(pred_obs$upper - pred_obs$lower)
  )
}

predictions_all <- do.call(rbind, prediction_list)
observation_summary <- do.call(rbind, observation_summary_list)
selected_metrics <- do.call(rbind, selected_metric_list)

write.csv(
  predictions_all,
  file.path(TABLE_DIR, "Figure6_selected_model_predictions.csv"),
  row.names = FALSE
)
write.csv(
  observation_summary,
  file.path(TABLE_DIR, "Figure6_age_specific_observation_summary.csv"),
  row.names = FALSE
)
write.csv(
  selected_metrics,
  file.path(TABLE_DIR, "Figure6_selected_formulation_metrics.csv"),
  row.names = FALSE
)


# ============================================================
# 12. PHYSICAL DESCRIPTORS FOR EXPLORATORY PLOT
# ============================================================

physics_dev <- cbind(
  dev,
  make_physics_summary(dev)
)
physics_dev$age_group <- cut(
  physics_dev$age_days,
  breaks = c(-Inf, 7, 28, 90, Inf),
  labels = c("<= 7 days", "8-28 days", "29-90 days", "> 90 days"),
  include.lowest = TRUE
)
physics_dev$scm_group <- cut(
  physics_dev$total_SCM_replacement_pct,
  breaks = c(-Inf, 0, 20, 40, Inf),
  labels = c("0%", ">0-20%", "20-40%", ">40%"),
  include.lowest = TRUE,
  right = TRUE
)

write.csv(
  physics_dev,
  file.path(TABLE_DIR, "Figure6_development_physics_descriptors.csv"),
  row.names = FALSE
)


# ============================================================


# 17. SAVE FINAL MODEL, SELECTION, AND DIAGNOSTICS
# ============================================================

saveRDS(
  list(
    selected_model_id = selected_model_id,
    selected_model_label = unname(MODEL_LABELS[selected_model_id]),
    selection_rule = selection_rule,
    model_comparison = cv_summary,
    repeated_cv_metrics = cv_repeat_metrics,
    cv_predictions = cv_predictions,
    selected_formulations = selected_formulations,
    selected_model = final_model,
    selected_model_specification = MODEL_SPECS[[selected_model_id]],
    feature_center = final_center,
    feature_scale = final_scale,
    predictions = predictions_all,
    age_specific_observation_summary = observation_summary,
    selected_formulation_metrics = selected_metrics,
    repeated_input_audit = repeated_input_audit,
    interval_description = paste(
      "DiceKriging pointwise 95% intervals conditional on plug-in MLE parameters;",
      "predictive variance includes the fitted nugget."
    )
  ),
  file.path(MODEL_DIR, "Figure6_final_selected_GP.rds")
)


# ============================================================
# 18. DISPLAY FIGURE 6(a) FIRST; DISPLAY OTHERS ON REQUEST
# ============================================================

cat("\n==============================================\n")
cat("FIGURE 6 ANALYSIS COMPLETED\n")
cat("==============================================\n")
cat("Selected model:", MODEL_LABELS[selected_model_id], "\n")
cat("Selection rule:", selection_rule, "\n")
cat("\nModel comparison:\n")
print(cv_summary, row.names = FALSE)
cat("\nSelected formulation metrics (descriptive held-out subset only):\n")
print(selected_metrics, row.names = FALSE)
cat("\nIndividual figure scripts:\n")
cat("  scripts/figures/figure6a_model_comparison.R\n")
cat("  scripts/figures/figure6b_strength_development.R\n")
cat("  scripts/figures/figure6c_physical_descriptors.R\n")
cat("\nSaved tables:\n")
cat("  results/tables/Figure6_model_comparison_summary.csv\n")
cat("  results/tables/Figure6_CV_repeat_metrics.csv\n")
cat("  results/tables/Figure6_CV_predictions.csv\n")
cat("  results/tables/Figure6_selected_formulations.csv\n")
cat("  results/tables/Figure6_selected_model_predictions.csv\n")
cat("  results/tables/Figure6_selected_formulation_metrics.csv\n")
cat("  results/tables/Figure6_development_physics_descriptors.csv\n")
cat("\nAnalysis complete. Run the three Figure 6 panel scripts separately to export and display the figures.\n")

