# ============================================================
# STAT 431 APPENDIX D8
# Integrated Variance Reduction acquisition diagnostics
#
# This is the final IVR version, not the earlier maximum-posterior-
# variance experiment. It reconstructs the 20 acquisition paths from
# the saved Figure 5 archive and verifies each selected-ID sequence.
#
# Prerequisites:
#   1. Run scripts/00_prepare_dataset.R
#   2. Run Appendix D4 to create the provisional grouped split
#   3. Run scripts/analysis/figure5_ivr_analysis.R
#
# Package: DiceKriging
# Run from the STAT 431 project root.
# ============================================================

if (!file.exists("R/figure5_core_for_D8.R")) {
  stop("Missing R/figure5_core_for_D8.R. Run this script from the project root.")
}
source("R/figure5_core_for_D8.R")

ARCHIVE_PATH <- "results/models/Figure5_final_experiment.rds"
if (!file.exists(ARCHIVE_PATH)) {
  stop("Figure 5 experiment archive not found. Run figure5_ivr_analysis.R first.")
}

archive <- readRDS(ARCHIVE_PATH)
saved_runs <- archive$run_results

if (length(saved_runs) != N_RUNS ||
    any(vapply(saved_runs, is.null, logical(1)))) {
  stop("The Figure 5 archive does not contain all paired runs.")
}

if (is.null(archive$config$input_hashes)) {
  stop("The Figure 5 archive does not contain input-file hashes.")
}
current_hashes <- unname(tools::md5sum(c(DEV_PATH, TEST_PATH)))
archive_hashes <- unname(archive$config$input_hashes)
if (!identical(current_hashes, archive_hashes)) {
  stop("Current development/test data do not match the archived Figure 5 inputs.")
}

if (!identical(as.integer(archive$config$n_runs), as.integer(N_RUNS)) ||
    !identical(as.integer(archive$config$initial_n), as.integer(INITIAL_N)) ||
    !identical(as.integer(archive$config$budget), as.integer(BUDGET))) {
  stop("Figure 5 archive settings do not match the IVR reconstruction setup.")
}

archive_dk_version <- as.character(archive$config$DiceKriging_version)
current_dk_version <- as.character(utils::packageVersion("DiceKriging"))
if (!identical(archive_dk_version, current_dk_version)) {
  warning(
    "DiceKriging version differs from the archived experiment (archive: ",
    archive_dk_version, "; current: ", current_dk_version,
    "). Exact path reproduction may fail."
  )
}

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)

initial_scores_all <- vector("list", N_RUNS)
sequential_scores_all <- vector("list", N_RUNS)

# Reconstruct the actual IVR acquisition path for every original run.
for (r in seq_len(N_RUNS)) {
  cat(sprintf("\nReconstructing IVR run %02d/%02d\n", r, N_RUNS))

  old <- saved_runs[[r]]
  initial_idx <- old$initial_local_ids

  X_reference <- scale_design(
    model_units,
    old$x_center,
    old$x_scale
  )

  # Refit the initial GP with the exact original run-specific seed.
  initial_fit <- fit_gp_mle(
    X = X_reference[initial_idx, , drop = FALSE],
    y = y_model[initial_idx],
    multistart = INITIAL_MULTISTART,
    seed = INITIAL_SEED + r
  )

  model <- initial_fit$model
  params <- initial_fit$params

  train_idx <- initial_idx
  pool_idx <- setdiff(seq_len(nrow(X_reference)), initial_idx)
  reconstructed_ids <- integer(BUDGET)
  run_trace <- vector("list", BUDGET)

  for (k in seq_len(BUDGET)) {
    scores <- calculate_ivr_scores(
      model,
      X_reference,
      pool_idx
    )

    if (any(!is.finite(scores)) || any(scores <= 0)) {
      stop(sprintf("Invalid IVR scores in run %d, iteration %d.", r, k))
    }

    if (k == 1L) {
      initial_scores_all[[r]] <- data.frame(
        run = r,
        global_unit_id = model_units$global_unit_id[pool_idx],
        ivr_score = scores
      )
    }

    selected_position <- which.max(scores)
    selected_id <- pool_idx[selected_position]

    reconstructed_ids[k] <- model_units$global_unit_id[selected_id]
    run_trace[[k]] <- data.frame(
      run = r,
      iteration = k,
      selected_global_unit_id = model_units$global_unit_id[selected_id],
      selected_ivr_score = scores[selected_position],
      candidate_pool_size = length(pool_idx)
    )

    train_idx <- c(train_idx, selected_id)
    pool_idx <- pool_idx[-selected_position]

    state_fit <- fit_next_state(
      X_train = X_reference[train_idx, , drop = FALSE],
      y_train = y_model[train_idx],
      current_params = params,
      refit_requested = (k %% REFIT_EVERY == 0L),
      seed = REFIT_SEED + r * 1000L + k
    )

    model <- state_fit$model
    params <- state_fit$params
  }

  if (!identical(
    as.integer(reconstructed_ids),
    as.integer(old$IVR$selected_global_ids)
  )) {
    stop(sprintf(
      "IVR acquisition path mismatch in run %d; reconstruction stopped.",
      r
    ))
  }

  sequential_scores_all[[r]] <- do.call(rbind, run_trace)
  cat("Acquisition path verified.\n")
}

initial_scores <- do.call(rbind, initial_scores_all)
sequential_scores <- do.call(rbind, sequential_scores_all)
rownames(initial_scores) <- NULL
rownames(sequential_scores) <- NULL

stopifnot(
  nrow(sequential_scores) == N_RUNS * BUDGET,
  length(unique(sequential_scores$run)) == N_RUNS,
  all(is.finite(initial_scores$ivr_score)),
  all(initial_scores$ivr_score > 0),
  all(is.finite(sequential_scores$selected_ivr_score)),
  all(sequential_scores$selected_ivr_score > 0)
)

write.csv(
  initial_scores,
  "results/tables/FigureD8_IVR_initial_pool_scores.csv",
  row.names = FALSE
)
write.csv(
  sequential_scores,
  "results/tables/FigureD8_IVR_sequential_trace.csv",
  row.names = FALSE
)

initial_log <- log10(initial_scores$ivr_score)
sequential_scores$log10_score <- log10(sequential_scores$selected_ivr_score)

summary_d8 <- do.call(
  rbind,
  lapply(seq_len(BUDGET), function(k) {
    z <- sequential_scores$log10_score[sequential_scores$iteration == k]
    data.frame(
      iteration = k,
      mean = mean(z),
      sd = sd(z),
      n_runs = length(z)
    )
  })
)

stopifnot(
  nrow(summary_d8) == BUDGET,
  all(summary_d8$n_runs == N_RUNS),
  all(is.finite(summary_d8$mean)),
  all(is.finite(summary_d8$sd))
)

write.csv(
  summary_d8,
  "results/tables/FigureD8_IVR_sequential_summary.csv",
  row.names = FALSE
)

# Draw the final D8 figure.
draw_figure_D8 <- function() {
  BLUE <- "#245E91"
  NAVY <- "#13294B"
  ORANGE <- "#C17A36"
  FILL <- adjustcolor("#A9CBE6", alpha.f = 0.30)

  old_par <- par(no.readonly = TRUE)
  on.exit({
    layout(1)
    par(old_par)
  }, add = TRUE)

  layout(matrix(c(1, 2), nrow = 1))
  par(oma = c(0, 0, 2, 0), family = "serif", bg = "white")

  # (a) Initial candidate-pool IVR score distribution.
  par(mar = c(4.2, 4.5, 3, 1))
  hist(
    initial_log,
    breaks = 35,
    probability = TRUE,
    col = adjustcolor("#A9CBE6", 0.75),
    border = "white",
    main = "(a) Initial candidate-pool IVR scores",
    xlab = expression(log[10] ~ "IVR score (MPa"^2*")"),
    ylab = "Density"
  )
  lines(density(initial_log), col = BLUE, lwd = 2)
  abline(v = median(initial_log), col = NAVY, lty = 2, lwd = 1.5)
  abline(v = quantile(initial_log, 0.95), col = ORANGE, lty = 3, lwd = 1.5)
  legend(
    "topright",
    legend = c("IVR density", "Median", "95th percentile"),
    col = c(BLUE, NAVY, ORANGE),
    lty = c(1, 2, 3),
    lwd = c(2, 1.5, 1.5),
    bty = "n",
    cex = 0.8
  )

  # (b) Sequential IVR acquisition score across the 20 runs.
  par(mar = c(4.2, 4.5, 3, 1))
  k <- summary_d8$iteration
  m <- summary_d8$mean
  s <- summary_d8$sd

  plot(
    k, m,
    type = "n",
    xlim = c(1, BUDGET),
    ylim = range(m - s, m + s),
    xaxt = "n",
    main = "(b) Sequential IVR acquisition",
    xlab = "Acquisition iteration",
    ylab = expression(log[10] ~ "Selected IVR score (MPa"^2*")")
  )
  axis(1, at = c(1, 5, 10, 15, 20, 25, 30))
  polygon(
    c(k, rev(k)),
    c(m - s, rev(m + s)),
    col = FILL,
    border = NA
  )
  lines(k, m, col = BLUE, lwd = 2)
  points(k, m, col = BLUE, pch = 16, cex = 0.65)
  legend(
    "topright",
    legend = c("Mean across 20 runs", "+/- 1 SD"),
    col = c(BLUE, FILL),
    lty = c(1, NA),
    lwd = 2,
    pch = c(NA, 15),
    bty = "n",
    cex = 0.8
  )

  mtext(
    "20 paired runs | 159 initial labeled inputs | 30 acquisitions",
    side = 3,
    outer = TRUE,
    line = 0.3,
    cex = 0.9
  )
}

grDevices::pdf(
  "figures/figureD8_ivr_acquisition.pdf",
  width = 11,
  height = 4.8,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(draw_figure_D8(), finally = grDevices::dev.off())

# Display in RStudio.
draw_figure_D8()

cat("\nAppendix D8 IVR diagnostics completed.\n")
cat("Figure: figures/figureD8_ivr_acquisition.pdf\n")
cat("Initial scores: results/tables/FigureD8_IVR_initial_pool_scores.csv\n")
cat("Sequential trace: results/tables/FigureD8_IVR_sequential_trace.csv\n")
cat("Sequential summary: results/tables/FigureD8_IVR_sequential_summary.csv\n")
cat("All 20 original IVR acquisition paths were reproduced and verified.\n")
