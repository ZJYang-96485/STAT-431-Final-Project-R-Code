# STAT 431 Figure 5: full IVR-versus-random computational experiment
# Run from the STAT 431 project root after scripts/00_prepare_dataset.R
# and Appendix D4 have generated the provisional development/test split.
#
# This script performs the 20 paired runs (159 initial locations, 30
# acquisitions per strategy), writes the RDS archive and result tables,
# and does NOT draw the final individual panels. Run figure5a-d scripts
# separately after this analysis completes.
#
# Package: DiceKriging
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
# 16. EXPERIMENT CONFIGURATION AND RESUMABLE CHECKPOINT
# ============================================================

input_hashes <- unname(tools::md5sum(c(DEV_PATH, TEST_PATH)))
names(input_hashes) <- basename(c(DEV_PATH, TEST_PATH))

experiment_config <- list(
  version = "Figure5_final_IVR_group_conformal_v2",
  input_hashes = input_hashes,
  DiceKriging_version = as.character(utils::packageVersion("DiceKriging")),
  n_runs = N_RUNS,
  initial_n = INITIAL_N,
  budget = BUDGET,
  calibration_fraction = CALIBRATION_FRACTION,
  alpha = ALPHA,
  initial_multistart = INITIAL_MULTISTART,
  refit_every = REFIT_EVERY,
  refit_multistart = REFIT_MULTISTART,
  calibration_seed = CALIBRATION_SEED,
  initial_seed = INITIAL_SEED,
  random_seed = RANDOM_SEED,
  refit_seed = REFIT_SEED,
  predictors = PREDICTOR_VARS,
  calibration_formulations = sort(calibration_formulations),
  n_model_units = n_model_units,
  n_test = nrow(test)
)

run_results <- vector("list", N_RUNS)

if (file.exists(PROGRESS_PATH)) {
  old_progress <- tryCatch(
    readRDS(PROGRESS_PATH),
    error = function(e) NULL
  )

  if (
    !is.null(old_progress) &&
    identical(old_progress$config, experiment_config) &&
    length(old_progress$run_results) == N_RUNS
  ) {
    run_results <- old_progress$run_results
    cat("\nCompatible progress checkpoint recovered.\n")
    cat(
      "Previously completed paired runs:",
      sum(!vapply(run_results, is.null, logical(1))),
      "\n"
    )
  } else {
    cat("\nExisting checkpoint does not match this experiment; starting fresh.\n")
  }
}


# ============================================================
# 17. RUN 20 PAIRED EXPERIMENTS
# ============================================================

for (r in seq_len(N_RUNS)) {
  if (!is.null(run_results[[r]])) {
    cat("\nSkipping completed run", r, "\n")
    next
  }

  cat("\n========================================\n")
  cat("PAIRED RUN", r, "OF", N_RUNS, "\n")
  cat("========================================\n")

  # Draw one initial subset; both strategies share it.
  set.seed(INITIAL_SEED + r)
  valid_initial <- FALSE

  for (attempt in seq_len(100L)) {
    initial_idx <- sample.int(
      n_model_units,
      size = INITIAL_N,
      replace = FALSE
    )

    X_initial_raw <- as.matrix(
      model_units[initial_idx, PREDICTOR_VARS, drop = FALSE]
    )

    x_center <- colMeans(X_initial_raw)
    x_scale <- apply(X_initial_raw, 2, sd)

    if (all(is.finite(x_scale)) && all(x_scale > 1e-10)) {
      valid_initial <- TRUE
      break
    }
  }

  if (!valid_initial) {
    stop("Unable to draw an initial subset with nonzero predictor scales.")
  }

  # Standardize using the initial labeled subset only.
  X_reference <- scale_design(model_units, x_center, x_scale)
  X_cal <- scale_design(cal_rows, x_center, x_scale)
  X_test <- scale_design(test, x_center, x_scale)

  # One initial MLE fit shared by both strategies.
  initial_fit <- fit_gp_mle(
    X = X_reference[initial_idx, , drop = FALSE],
    y = y_model[initial_idx],
    multistart = INITIAL_MULTISTART,
    seed = INITIAL_SEED + r
  )

  gp_initial <- initial_fit$model
  initial_params <- initial_fit$params

  cat(
    "Initial GP nugget:",
    round(initial_params$nugget, 4),
    "MPa^2\n"
  )

  if (length(initial_fit$warnings) > 0L) {
    cat("Initial-fit warnings:", paste(initial_fit$warnings, collapse = " | "), "\n")
  }

  # Bayesian IVR strategy.
  ivr_result <- run_strategy(
    strategy = "Bayesian IVR",
    initial_model = gp_initial,
    initial_params = initial_params,
    initial_idx = initial_idx,
    X_reference = X_reference,
    y_model = y_model,
    X_cal = X_cal,
    y_cal = y_cal,
    cal_group = cal_group,
    X_test = X_test,
    y_test = y_test,
    test_group = test_group,
    run_id = r
  )

  # Paired random-sampling strategy.
  random_result <- run_strategy(
    strategy = "Random sampling",
    initial_model = gp_initial,
    initial_params = initial_params,
    initial_idx = initial_idx,
    X_reference = X_reference,
    y_model = y_model,
    X_cal = X_cal,
    y_cal = y_cal,
    cal_group = cal_group,
    X_test = X_test,
    y_test = y_test,
    test_group = test_group,
    run_id = r
  )

  run_results[[r]] <- list(
    run = r,
    initial_local_ids = initial_idx,
    initial_global_ids = model_units$global_unit_id[initial_idx],
    x_center = x_center,
    x_scale = x_scale,
    initial_parameters = initial_params,
    initial_fit_warnings = initial_fit$warnings,
    IVR = ivr_result,
    Random = random_result
  )

  saveRDS(
    list(
      config = experiment_config,
      run_results = run_results
    ),
    PROGRESS_PATH,
    compress = FALSE
  )

  cat("Paired run", r, "completed and checkpointed.\n")
}

if (any(vapply(run_results, is.null, logical(1)))) {
  stop("Not all paired runs completed.")
}


# ============================================================
# 18. COMBINE RUN-LEVEL METRICS AND ACQUISITION PATHS
# ============================================================

metrics_all <- do.call(rbind, lapply(run_results, function(z) {
  rbind(z$IVR$metrics, z$Random$metrics)
}))
rownames(metrics_all) <- NULL

selection_paths <- do.call(rbind, lapply(run_results, function(z) {
  rbind(
    data.frame(
      run = z$run,
      strategy = "Bayesian IVR",
      iteration = seq_len(BUDGET),
      global_unit_id = z$IVR$selected_global_ids
    ),
    data.frame(
      run = z$run,
      strategy = "Random sampling",
      iteration = seq_len(BUDGET),
      global_unit_id = z$Random$selected_global_ids
    )
  )
}))

refit_logs <- do.call(rbind, lapply(run_results, function(z) {
  rbind(z$IVR$refit_log, z$Random$refit_log)
}))

if (nrow(metrics_all) != N_RUNS * 2L * (BUDGET + 1L)) {
  stop("Unexpected number of run-level metric rows.")
}
if (nrow(selection_paths) != N_RUNS * 2L * BUDGET) {
  stop("Unexpected number of acquisition-path rows.")
}


# ============================================================
# 19. SUMMARIZE LEARNING CURVES ACROSS PAIRED RUNS
# ============================================================

STRATEGIES <- c("Bayesian IVR", "Random sampling")
METRICS <- c(
  "RMSE",
  "MAE",
  "formulation_coverage_pct",
  "row_coverage_pct",
  "mean_interval_width"
)

summary_rows <- list()
idx <- 0L

for (metric_name in METRICS) {
  for (strategy_name in STRATEGIES) {
    for (k in 0:BUDGET) {
      values <- metrics_all[[metric_name]][
        metrics_all$strategy == strategy_name &
          metrics_all$iteration == k
      ]

      idx <- idx + 1L
      summary_rows[[idx]] <- data.frame(
        metric = metric_name,
        strategy = strategy_name,
        iteration = k,
        labeled_input_locations = INITIAL_N + k,
        mean = mean(values),
        sd = sd(values),
        n_runs = length(values)
      )
    }
  }
}

summary_df <- do.call(rbind, summary_rows)
rownames(summary_df) <- NULL

# Set the coverage-axis lower limit from the observed run-to-run
# variability so that no coverage trajectories are clipped.
coverage_summary <- summary_df[
  summary_df$metric == "formulation_coverage_pct",
  ,
  drop = FALSE
]
coverage_lowest_band <- min(
  coverage_summary$mean - coverage_summary$sd,
  na.rm = TRUE
)
coverage_ymin <- max(
  0,
  floor((coverage_lowest_band - 2) / 5) * 5
)
coverage_ylim <- c(coverage_ymin, 100)


# ============================================================
# 20. FINAL PAIRED COMPARISON -- CORRECTED INDEXING
# ============================================================

final_metrics <- metrics_all[
  metrics_all$iteration == BUDGET,
  ,
  drop = FALSE
]

final_ivr <- final_metrics[
  final_metrics$strategy == "Bayesian IVR",
  ,
  drop = FALSE
]

final_random <- final_metrics[
  final_metrics$strategy == "Random sampling",
  ,
  drop = FALSE
]

paired_final <- merge(
  final_ivr,
  final_random,
  by = "run",
  suffixes = c("_IVR", "_Random")
)

if (nrow(paired_final) != N_RUNS) {
  stop("Final paired comparison did not produce one row per run.")
}

comparison_metrics <- c(
  "RMSE",
  "MAE",
  "formulation_coverage_pct",
  "mean_interval_width"
)

paired_comparison_rows <- list()

for (j in seq_along(comparison_metrics)) {
  metric_name <- comparison_metrics[j]
  ivr_values <- paired_final[[paste0(metric_name, "_IVR")]]
  random_values <- paired_final[[paste0(metric_name, "_Random")]]

  if (metric_name == "formulation_coverage_pct") {
    difference <- abs(ivr_values - 95) - abs(random_values - 95)
    difference_label <- "IVR minus random absolute deviation from 95%"
  } else {
    difference <- ivr_values - random_values
    difference_label <- "IVR minus random"
  }

  test_result <- tryCatch(
    t.test(difference, mu = 0),
    error = function(e) NULL
  )

  paired_comparison_rows[[j]] <- data.frame(
    metric = metric_name,
    IVR_mean = mean(ivr_values),
    IVR_sd = sd(ivr_values),
    Random_mean = mean(random_values),
    Random_sd = sd(random_values),
    paired_difference_definition = difference_label,
    paired_difference_mean = mean(difference),
    paired_difference_sd = sd(difference),
    paired_CI_lower = if (is.null(test_result)) NA_real_ else test_result$conf.int[1],
    paired_CI_upper = if (is.null(test_result)) NA_real_ else test_result$conf.int[2],
    paired_p_value = if (is.null(test_result)) NA_real_ else test_result$p.value
  )
}

paired_comparison <- do.call(rbind, paired_comparison_rows)
rownames(paired_comparison) <- NULL


# ============================================================
# 21. SAVE NUMERICAL RESULTS
# ============================================================

write.csv(
  metrics_all,
  "results/tables/Figure5_final_run_metrics.csv",
  row.names = FALSE
)

write.csv(
  summary_df,
  "results/tables/Figure5_final_learning_curve_summary.csv",
  row.names = FALSE
)

write.csv(
  selection_paths,
  "results/tables/Figure5_final_acquisition_paths.csv",
  row.names = FALSE
)

write.csv(
  refit_logs,
  "results/tables/Figure5_final_hyperparameter_refits.csv",
  row.names = FALSE
)

write.csv(
  paired_final,
  "results/tables/Figure5_final_paired_endpoints.csv",
  row.names = FALSE
)

write.csv(
  paired_comparison,
  "results/tables/Figure5_final_paired_comparison.csv",
  row.names = FALSE
)

saveRDS(
  list(
    config = experiment_config,
    metrics = metrics_all,
    summary = summary_df,
    selection_paths = selection_paths,
    refit_logs = refit_logs,
    paired_final = paired_final,
    paired_comparison = paired_comparison,
    run_results = run_results
  ),
  "results/models/Figure5_final_experiment.rds",
  compress = FALSE
)


# ============================================================


# 26. FINAL PAIRED ENDPOINT SUMMARY
# ============================================================

final_summary <- summary_df[
  summary_df$iteration == BUDGET,
  ,
  drop = FALSE
]

write.csv(
  final_summary,
  "results/tables/Figure5_final_endpoint_summary.csv",
  row.names = FALSE
)


# ============================================================
# 27. FINAL INTEGRITY CHECKS
# ============================================================

stopifnot(
  nrow(metrics_all) == N_RUNS * 2L * (BUDGET + 1L),
  nrow(selection_paths) == N_RUNS * 2L * BUDGET,
  nrow(final_summary) == length(METRICS) * 2L,
  nrow(paired_final) == N_RUNS,
  all(is.finite(metrics_all$RMSE)),
  all(is.finite(metrics_all$MAE)),
  all(is.finite(metrics_all$formulation_coverage_pct)),
  all(is.finite(metrics_all$row_coverage_pct)),
  all(is.finite(metrics_all$mean_interval_width)),
  all(metrics_all$formulation_coverage_pct >= 0 &
        metrics_all$formulation_coverage_pct <= 100),
  all(metrics_all$row_coverage_pct >= 0 &
        metrics_all$row_coverage_pct <= 100),
  all(metrics_all$mean_interval_width > 0),
  length(intersect(calibration_formulations, test_formulations)) == 0L,
  length(intersect(calibration_formulations, unique(model_units$formulation_key))) == 0L
)


# ============================================================
# 28. FINAL REPORT
# ============================================================

cat("\n========================================\n")
cat("FINAL FIGURE 5 EXPERIMENT COMPLETED\n")
cat("========================================\n\n")

cat("Paired runs:", N_RUNS, "\n")
cat("Initial labeled inputs:", INITIAL_N, "\n")
cat("Final labeled inputs:", INITIAL_N + BUDGET, "\n")
cat("Acquisition iterations:", BUDGET, "\n")
cat("Calibration formulations:", n_cal_groups_actual, "\n")
cat("Calibration observations:", n_cal_rows, "\n")
cat("Test observations:", nrow(test), "\n")
cat("Test formulations:", n_test_groups, "\n")

cat("\nFINAL ENDPOINT MEANS +/- SD\n")

for (metric_name in c(
  "RMSE",
  "MAE",
  "formulation_coverage_pct",
  "row_coverage_pct",
  "mean_interval_width"
)) {
  cat("\n", metric_name, "\n", sep = "")

  for (strategy_name in c("Bayesian IVR", "Random sampling")) {
    values <- final_metrics[[metric_name]][
      final_metrics$strategy == strategy_name
    ]

    cat(
      strategy_name,
      ": ",
      sprintf("%.4f +/- %.4f", mean(values), sd(values)),
      "\n",
      sep = ""
    )
  }
}

cat("\nPAIRED COMPARISON\n")
print(paired_comparison, row.names = FALSE)

refit_failures <- sum(
  refit_logs$refit_requested & !refit_logs$refit_success,
  na.rm = TRUE
)

cat("\nPeriodic MLE refit failures:", refit_failures, "\n")
cat("\nOutput files:\n")
cat("Run metrics: results/tables/Figure5_final_run_metrics.csv\n")
cat("Learning curves: results/tables/Figure5_final_learning_curve_summary.csv\n")
cat("Acquisition paths: results/tables/Figure5_final_acquisition_paths.csv\n")
cat("Paired comparison: results/tables/Figure5_final_paired_comparison.csv\n")
cat("Experiment archive: results/models/Figure5_final_experiment.rds\n")
cat("Individual panel scripts: scripts/figures/figure5a_*.R through figure5d_*.R\n")

cat("\nAll final integrity checks passed.\n")
cat("Test set was not used for acquisition, fitting, or calibration.\n")
cat("Run the four individual panel scripts to export Figure 5(a)-(d).\n")
