# Shared Figure 5 model/data setup used by Appendix D8.
# Defines the same data preparation, GP fitting, IVR scoring, and update
# functions as Figure 5, but stops before running the Figure 5 experiment.
# Sourced only by scripts/figures/figureD8_ivr_acquisition.R.
# ============================================================
# STAT 431 FINAL PROJECT
# FINAL FIGURE 5: BAYESIAN ACTIVE LEARNING
#
# (a) Held-out RMSE
# (b) Held-out MAE
# (c) Formulation-level empirical 95% coverage
# (d) Mean 95% predictive interval width
#
# Acquisition: Integrated Variance Reduction (IVR)
# Comparator: Random sampling
# Design: 20 paired runs; same initial set within each pair
# Initial labeled inputs: 159 unique 8-dimensional inputs
# Acquisition budget: 30 inputs per strategy
# Calibration: 20% of development formulations, held out
# Covariance refitting: every 5 acquisitions
#
# All four panels use the same run-level results.
# Test responses are never used for fitting, acquisition,
# calibration, or model selection.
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

N_RUNS <- 20L
INITIAL_N <- 159L
BUDGET <- 30L
CALIBRATION_FRACTION <- 0.20
ALPHA <- 0.05
INITIAL_MULTISTART <- 3L
REFIT_EVERY <- 5L
REFIT_MULTISTART <- 1L

CALIBRATION_SEED <- 43100L
INITIAL_SEED <- 50000L
RANDOM_SEED <- 60000L
REFIT_SEED <- 70000L

PREDICTOR_VARS <- c(
  "cement",
  "slag",
  "fly_ash",
  "water",
  "superplasticizer",
  "coarse_aggregate",
  "fine_aggregate",
  "age_days"
)

FORMULATION_VARS <- c(
  "cement",
  "slag",
  "fly_ash",
  "water",
  "superplasticizer",
  "coarse_aggregate",
  "fine_aggregate"
)

RESPONSE_VAR <- "strength_mpa"

DEV_PATH <- "results/data/concrete_development_provisional.csv"
TEST_PATH <- "results/data/concrete_test_provisional.csv"

PROGRESS_PATH <- "results/cache/Figure5_final_IVR_v2_progress.rds"
FIGURE_PATH <- "figures/figure5_final.pdf"


# ============================================================
# 1. PREPARE OUTPUT DIRECTORIES AND LOAD DATA
# ============================================================

dir.create("results/cache", recursive = TRUE, showWarnings = FALSE)
dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("results/models", recursive = TRUE, showWarnings = FALSE)
dir.create("figures", recursive = TRUE, showWarnings = FALSE)

if (!file.exists(DEV_PATH) || !file.exists(TEST_PATH)) {
  stop(paste0(
    "Required data files not found. Expected:\n",
    DEV_PATH, "\n", TEST_PATH
  ))
}

dev <- read.csv(DEV_PATH, stringsAsFactors = FALSE)
test <- read.csv(TEST_PATH, stringsAsFactors = FALSE)

required_vars <- c(PREDICTOR_VARS, RESPONSE_VAR)
if (!all(required_vars %in% names(dev))) {
  stop("Development data are missing required predictor/response columns.")
}
if (!all(required_vars %in% names(test))) {
  stop("Test data are missing required predictor/response columns.")
}
if (anyNA(dev[required_vars]) || anyNA(test[required_vars])) {
  stop("Missing values detected in predictors or response.")
}

if (nrow(dev) != 814L || nrow(test) != 216L) {
  stop(sprintf(
    "Unexpected C4 partition dimensions: development=%d, test=%d; expected 814 and 216.",
    nrow(dev), nrow(test)
  ))
}

cat("\n========================================\n")
cat("FINAL FIGURE 5 EXPERIMENT\n")
cat("========================================\n")
cat("Development observations:", nrow(dev), "\n")
cat("Held-out test observations:", nrow(test), "\n")


# ============================================================
# 2. FORMULATION KEYS AND C4 PARTITION CHECK
# ============================================================

make_key <- function(data, variables) {
  pieces <- lapply(data[variables], function(z) {
    if (is.numeric(z)) sprintf("%.17g", as.numeric(z)) else as.character(z)
  })
  do.call(paste, c(pieces, list(sep = "\r")))
}

dev$formulation_key <- make_key(dev, FORMULATION_VARS)
test$formulation_key <- make_key(test, FORMULATION_VARS)

dev_formulations <- unique(dev$formulation_key)
test_formulations <- unique(test$formulation_key)
shared_formulations <- intersect(dev_formulations, test_formulations)

if (length(shared_formulations) != 0L) {
  stop("C4 partition failure: formulation groups overlap between development and test sets.")
}

cat("Development formulations:", length(dev_formulations), "\n")
cat("Test formulations:", length(test_formulations), "\n")


# ============================================================
# 3. REMOVE EXACT DUPLICATE RECORDS
# ============================================================

record_vars <- c(PREDICTOR_VARS, RESPONSE_VAR)
dev_record_key <- make_key(dev, record_vars)
keep_unique_record <- !duplicated(dev_record_key)

dev_deduplicated <- dev[keep_unique_record, , drop = FALSE]
n_exact_duplicates <- sum(!keep_unique_record)

cat("Exact duplicate copies excluded:", n_exact_duplicates, "\n")
cat("Distinct predictor-response records:", nrow(dev_deduplicated), "\n")


# ============================================================
# 4. AGGREGATE DISTINCT RESPONSES AT IDENTICAL INPUTS
# ============================================================

input_key <- make_key(dev_deduplicated, PREDICTOR_VARS)
unique_input_keys <- unique(input_key)
input_id <- match(input_key, unique_input_keys)
input_groups <- split(
  seq_len(nrow(dev_deduplicated)),
  factor(input_id, levels = seq_along(unique_input_keys))
)

unit_data <- do.call(rbind, lapply(seq_along(input_groups), function(g) {
  idx <- input_groups[[g]]
  out <- data.frame(
    global_unit_id = g,
    formulation_key = dev_deduplicated$formulation_key[idx[1]],
    dev_deduplicated[idx[1], PREDICTOR_VARS, drop = FALSE],
    target = mean(dev_deduplicated[[RESPONSE_VAR]][idx]),
    n_distinct_response_records = length(idx),
    stringsAsFactors = FALSE
  )
  out
}))

rownames(unit_data) <- NULL
n_unique_inputs <- nrow(unit_data)

if (anyDuplicated(make_key(unit_data, PREDICTOR_VARS))) {
  stop("Aggregation failure: duplicate 8-dimensional input vectors remain.")
}

cat("Unique 8-dimensional input locations:", n_unique_inputs, "\n")


# ============================================================
# 5. FIXED FORMULATION-LEVEL CALIBRATION HOLDOUT
# ============================================================

set.seed(CALIBRATION_SEED)
n_cal_groups <- ceiling(CALIBRATION_FRACTION * length(dev_formulations))

if (n_cal_groups < 20L) {
  stop("Too few calibration formulations for 95% group-level conformal calibration.")
}

calibration_formulations <- sample(
  dev_formulations,
  size = n_cal_groups,
  replace = FALSE
)

cal_rows <- dev[
  dev$formulation_key %in% calibration_formulations,
  ,
  drop = FALSE
]

model_units <- unit_data[
  !unit_data$formulation_key %in% calibration_formulations,
  ,
  drop = FALSE
]

rownames(model_units) <- NULL
model_units$local_id <- seq_len(nrow(model_units))

n_model_units <- nrow(model_units)
n_cal_rows <- nrow(cal_rows)
n_cal_groups_actual <- length(unique(cal_rows$formulation_key))

if (n_model_units < INITIAL_N + BUDGET) {
  stop("Insufficient eligible training-pool inputs after reserving calibration formulations.")
}

if (n_cal_groups_actual != n_cal_groups) {
  stop("Calibration formulation allocation check failed.")
}

if (length(intersect(
  unique(model_units$formulation_key),
  unique(cal_rows$formulation_key)
)) != 0L) {
  stop("Calibration and model-development formulations overlap.")
}

if (length(intersect(
  unique(cal_rows$formulation_key),
  test_formulations
)) != 0L) {
  stop("Calibration and test formulations overlap.")
}

cat("Calibration formulations:", n_cal_groups_actual, "\n")
cat("Calibration observations:", n_cal_rows, "\n")
cat("Eligible model-development inputs:", n_model_units, "\n")


# ============================================================
# 6. RESPONSE AND GROUP VECTORS
# ============================================================

y_model <- as.numeric(model_units$target)
y_cal <- as.numeric(cal_rows[[RESPONSE_VAR]])
y_test <- as.numeric(test[[RESPONSE_VAR]])
cal_group <- as.character(cal_rows$formulation_key)
test_group <- as.character(test$formulation_key)
n_test_groups <- length(unique(test_group))

if (length(y_test) != 216L) stop("Unexpected held-out test response length.")


# ============================================================
# 7. STANDARDIZATION
# ============================================================

scale_design <- function(data, center, scale) {
  X <- as.matrix(data[, PREDICTOR_VARS, drop = FALSE])
  storage.mode(X) <- "double"
  X <- sweep(X, 2, center, "-")
  X <- sweep(X, 2, scale, "/")
  out <- as.data.frame(X)
  names(out) <- PREDICTOR_VARS
  if (any(!is.finite(as.matrix(out)))) {
    stop("Non-finite standardized predictor values.")
  }
  out
}


# ============================================================
# 8. EXTRACT GP COVARIANCE PARAMETERS
# ============================================================

extract_gp_parameters <- function(model) {
  cov_obj <- methods::slot(model, "covariance")

  theta <- as.numeric(methods::slot(cov_obj, "range.val"))
  signal_var <- as.numeric(methods::slot(cov_obj, "sd2"))
  nugget_flag <- isTRUE(methods::slot(cov_obj, "nugget.flag"))

  nugget <- if (nugget_flag) {
    as.numeric(methods::slot(cov_obj, "nugget"))[1]
  } else {
    0
  }

  if (length(theta) != length(PREDICTOR_VARS) ||
      any(!is.finite(theta)) || any(theta <= 0)) {
    stop("Invalid ARD range parameters in fitted GP.")
  }
  if (length(signal_var) != 1L || !is.finite(signal_var) || signal_var <= 0) {
    stop("Invalid GP process variance.")
  }
  if (length(nugget) != 1L || !is.finite(nugget) || nugget < 0) {
    stop("Invalid GP nugget variance.")
  }

  list(
    theta = theta,
    signal_var = signal_var,
    nugget = nugget
  )
}


# ============================================================
# 9. INITIAL GP MLE FIT
# ============================================================

fit_gp_mle <- function(X, y, multistart, seed) {
  set.seed(seed)
  captured_warnings <- character()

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
      multistart = multistart,
      control = list(trace = 0, maxit = 1000)
    ),
    warning = function(w) {
      captured_warnings <<- c(captured_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  if (!methods::is(model, "km")) {
    stop("DiceKriging did not return a valid km object.")
  }

  params <- extract_gp_parameters(model)

  list(
    model = model,
    params = params,
    warnings = unique(captured_warnings)
  )
}


# ============================================================
# 10. GP FIT WITH FIXED COVARIANCE PARAMETERS
# ============================================================

# coef.cov, coef.var and nugget are fixed. With coef.trend
# omitted, DiceKriging estimates the constant trend by GLS.

fit_gp_fixed <- function(X, y, params) {
  model <- DiceKriging::km(
    formula = ~1,
    design = X,
    response = y,
    covtype = "gauss",
    coef.cov = params$theta,
    coef.var = params$signal_var,
    nugget = params$nugget,
    nugget.estim = FALSE,
    iso = FALSE,
    scaling = FALSE
  )

  if (!methods::is(model, "km")) {
    stop("Fixed-covariance GP reconstruction failed.")
  }

  model
}


# ============================================================
# 11. UPDATE MODEL STATE; REFIT COVARIANCE EVERY 5 STEPS
# ============================================================

fit_next_state <- function(
  X_train,
  y_train,
  current_params,
  refit_requested,
  seed
) {
  if (refit_requested) {
    refit_result <- tryCatch(
      fit_gp_mle(
        X = X_train,
        y = y_train,
        multistart = REFIT_MULTISTART,
        seed = seed
      ),
      error = function(e) e
    )

    if (!inherits(refit_result, "error")) {
      return(list(
        model = refit_result$model,
        params = refit_result$params,
        refit_success = TRUE,
        error_message = "",
        warnings = paste(refit_result$warnings, collapse = " | ")
      ))
    }

    # If MLE refitting fails, retain the last valid covariance
    # parameters and continue with a fixed-covariance GP.
    fallback_model <- fit_gp_fixed(
      X = X_train,
      y = y_train,
      params = current_params
    )

    return(list(
      model = fallback_model,
      params = current_params,
      refit_success = FALSE,
      error_message = conditionMessage(refit_result),
      warnings = "MLE refit failed; previous covariance parameters retained."
    ))
  }

  fixed_model <- fit_gp_fixed(
    X = X_train,
    y = y_train,
    params = current_params
  )

  list(
    model = fixed_model,
    params = current_params,
    refit_success = NA,
    error_message = "",
    warnings = ""
  )
}


# ============================================================
# 12. INTEGRATED VARIANCE REDUCTION ACQUISITION
# ============================================================

# DiceKriging's conditional covariance matrix includes the
# homogeneous nugget on its diagonal. For IVR:
#   numerator: latent posterior covariance squared
#   denominator: future-observation variance (latent + nugget)
# Thus the nugget is removed from the covariance diagonal
# used in the numerator, but retained in the denominator.

calculate_ivr_scores <- function(model, X_reference, pool_idx) {
  if (length(pool_idx) < 1L) {
    stop("The candidate pool is empty.")
  }

  X_pool <- X_reference[pool_idx, , drop = FALSE]

  pred <- predict(
    model,
    newdata = X_pool,
    type = "UK",
    se.compute = FALSE,
    cov.compute = TRUE,
    light.return = TRUE,
    bias.correct = FALSE
  )

  C <- as.matrix(pred$cov)

  if (nrow(C) != length(pool_idx) || ncol(C) != length(pool_idx)) {
    stop("DiceKriging returned an unexpected conditional covariance dimension.")
  }

  C <- (C + t(C)) / 2

  params <- extract_gp_parameters(model)
  nugget <- params$nugget

  total_observation_variance <- diag(C)

  latent_covariance <- C
  diag(latent_covariance) <- pmax(
    total_observation_variance - nugget,
    0
  )

  denominator <- pmax(
    total_observation_variance,
    1e-12
  )

  scores <- colSums(latent_covariance^2) / denominator

  if (length(scores) != length(pool_idx) || any(!is.finite(scores))) {
    stop("Invalid IVR acquisition scores.")
  }

  scores
}


# ============================================================
# 13. FORMULATION-LEVEL SPLIT-CONFORMAL QUANTILE
# ============================================================

conformal_quantile <- function(model, X_cal, y_cal, cal_group) {
  pred <- predict(
    model,
    newdata = X_cal,
    type = "UK",
    se.compute = TRUE,
    light.return = TRUE,
    bias.correct = FALSE
  )

  mu <- as.numeric(pred$mean)
  sd <- pmax(as.numeric(pred$sd), 1e-8)

  if (length(mu) != length(y_cal) || any(!is.finite(mu)) || any(!is.finite(sd))) {
    stop("Invalid calibration predictions.")
  }

  row_scores <- abs(y_cal - mu) / sd

  # One nonconformity score per entire formulation.
  # This targets simultaneous coverage of all observations
  # belonging to a new formulation.
  group_scores <- as.numeric(tapply(row_scores, cal_group, max))
  G <- length(group_scores)

  rank <- ceiling((G + 1) * (1 - ALPHA))

  if (rank > G) {
    stop("Too few calibration formulations for a finite 95% conformal quantile.")
  }

  q <- sort(group_scores)[rank]

  if (!is.finite(q) || q <= 0) {
    stop("Invalid formulation-level conformal multiplier.")
  }

  list(
    q = q,
    n_groups = G,
    group_scores = group_scores
  )
}


# ============================================================
# 14. EVALUATE ONE MODEL STATE
# ============================================================

evaluate_state <- function(
  model,
  X_cal,
  y_cal,
  cal_group,
  X_test,
  y_test,
  test_group,
  run_id,
  strategy,
  iteration,
  labeled_n
) {
  cal <- conformal_quantile(
    model,
    X_cal,
    y_cal,
    cal_group
  )

  pred <- predict(
    model,
    newdata = X_test,
    type = "UK",
    se.compute = TRUE,
    light.return = TRUE,
    bias.correct = FALSE
  )

  mu <- as.numeric(pred$mean)
  sd <- pmax(as.numeric(pred$sd), 1e-8)

  if (length(mu) != length(y_test) || any(!is.finite(mu)) || any(!is.finite(sd))) {
    stop("Invalid held-out predictions.")
  }

  lower <- mu - cal$q * sd
  upper <- mu + cal$q * sd
  covered <- (y_test >= lower) & (y_test <= upper)

  group_covered <- tapply(
    covered,
    test_group,
    all
  )

  residual <- y_test - mu

  data.frame(
    run = run_id,
    strategy = strategy,
    iteration = iteration,
    labeled_input_locations = labeled_n,
    RMSE = sqrt(mean(residual^2)),
    MAE = mean(abs(residual)),
    formulation_coverage_pct = 100 * mean(group_covered),
    row_coverage_pct = 100 * mean(covered),
    mean_interval_width = mean(upper - lower),
    conformal_multiplier = cal$q,
    mean_predictive_sd = mean(sd),
    calibration_formulations = cal$n_groups,
    test_formulations = length(group_covered)
  )
}


# ============================================================
# 15. RUN ONE COMPLETE ACQUISITION STRATEGY
# ============================================================

run_strategy <- function(
  strategy,
  initial_model,
  initial_params,
  initial_idx,
  X_reference,
  y_model,
  X_cal,
  y_cal,
  cal_group,
  X_test,
  y_test,
  test_group,
  run_id
) {
  model <- initial_model
  params <- initial_params

  train_idx <- initial_idx
  pool_idx <- setdiff(seq_len(nrow(X_reference)), initial_idx)

  if (length(pool_idx) < BUDGET) {
    stop("Insufficient candidate locations for acquisition budget.")
  }

  # Pre-generate the random permutation before any model refits.
  # This keeps random selection independent of optimizer RNG calls.
  random_order <- NULL
  if (strategy == "Random sampling") {
    set.seed(RANDOM_SEED + run_id)
    random_order <- sample(pool_idx, length(pool_idx), replace = FALSE)
  }

  metrics <- vector("list", BUDGET + 1L)
  selected_local_ids <- integer(BUDGET)
  refit_records <- vector("list", BUDGET)

  # Initial state is identical for the paired strategies.
  metrics[[1]] <- evaluate_state(
    model,
    X_cal, y_cal, cal_group,
    X_test, y_test, test_group,
    run_id, strategy,
    iteration = 0L,
    labeled_n = length(initial_idx)
  )

  for (k in seq_len(BUDGET)) {
    if (strategy == "Bayesian IVR") {
      scores <- calculate_ivr_scores(
        model,
        X_reference,
        pool_idx
      )
      selected_position <- which.max(scores)
    } else if (strategy == "Random sampling") {
      selected_id_from_permutation <- random_order[k]
      selected_position <- match(selected_id_from_permutation, pool_idx)
      if (is.na(selected_position)) {
        stop("Random permutation selected an input that is no longer in the candidate pool.")
      }
    } else {
      stop("Unknown acquisition strategy.")
    }

    selected_id <- pool_idx[selected_position]
    selected_local_ids[k] <- selected_id

    train_idx <- c(train_idx, selected_id)
    pool_idx <- pool_idx[-selected_position]

    refit_requested <- (k %% REFIT_EVERY == 0L)

    # Matched optimizer seed at the same run/iteration for both methods.
    state_fit <- fit_next_state(
      X_train = X_reference[train_idx, , drop = FALSE],
      y_train = y_model[train_idx],
      current_params = params,
      refit_requested = refit_requested,
      seed = REFIT_SEED + run_id * 1000L + k
    )

    model <- state_fit$model
    params <- state_fit$params

    metrics[[k + 1L]] <- evaluate_state(
      model,
      X_cal, y_cal, cal_group,
      X_test, y_test, test_group,
      run_id, strategy,
      iteration = k,
      labeled_n = length(initial_idx) + k
    )

    current_nugget <- extract_gp_parameters(model)$nugget
    current_loglik <- tryCatch(
      as.numeric(logLik(model)),
      error = function(e) NA_real_
    )

    refit_records[[k]] <- data.frame(
      run = run_id,
      strategy = strategy,
      iteration = k,
      refit_requested = refit_requested,
      refit_success = if (refit_requested) state_fit$refit_success else NA,
      process_variance = params$signal_var,
      nugget_variance = current_nugget,
      log_likelihood = current_loglik,
      error_message = state_fit$error_message,
      warnings = state_fit$warnings,
      stringsAsFactors = FALSE
    )

    if (k %% 5L == 0L || k == BUDGET) {
      z <- metrics[[k + 1L]]
      cat(sprintf(
        "%s | Run %02d | %02d/%02d | RMSE %.3f | MAE %.3f | Formulation coverage %.1f%% | Width %.2f MPa\n",
        strategy,
        run_id,
        k,
        BUDGET,
        z$RMSE,
        z$MAE,
        z$formulation_coverage_pct,
        z$mean_interval_width
      ))
    }
  }

  list(
    metrics = do.call(rbind, metrics),
    selected_local_ids = selected_local_ids,
    selected_global_ids = model_units$global_unit_id[selected_local_ids],
    refit_log = do.call(rbind, refit_records)
  )
}


# ============================================================
