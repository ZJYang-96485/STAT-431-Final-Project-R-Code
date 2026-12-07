# Shared plotting functions for Figure 6 individual panels.
# Sourced by the three Figure 6 panel scripts; this file does not fit models.
# ============================================================
# STAT 431 — FIGURE 6 PLOT-ONLY REDRAW
#
# Recreates Figure 6(a), Figure 6(b), and Figure 6(c)
# in a clean, publication-style layout similar to the
# two-panel reference figure supplied by the user.
#
# IMPORTANT:
#   - Does NOT refit any Gaussian process.
#   - Does NOT rerun cross-validation.
#   - Does NOT rerun model selection.
#   - Reads the CSV outputs created by scripts/analysis/figure6_model_selection.R.
#
# Run from the STAT 431 project root:
#   source("scripts/figures/figure6a_model_comparison.R")
#
# The script displays Figure 6(a) first.
# Then run one at a time:
#   show_figure6b()
#   show_figure6c()
#
# PDFs are saved separately in figures/.
# ============================================================


# ------------------------------------------------------------
# 0. SETTINGS AND OUTPUT DIRECTORIES
# ------------------------------------------------------------

TABLE_DIR <- "results/tables"
DATA_DIR <- "results/data"
OUTPUT_DIR <- "figures"

dir.create(
  OUTPUT_DIR,
  recursive = TRUE,
  showWarnings = FALSE
)

required_files <- c(
  file.path(TABLE_DIR, "Figure6_model_comparison_summary.csv"),
  file.path(TABLE_DIR, "Figure6_CV_repeat_metrics.csv"),
  file.path(TABLE_DIR, "Figure6_selected_formulations.csv"),
  file.path(TABLE_DIR, "Figure6_selected_model_predictions.csv"),
  file.path(TABLE_DIR, "Figure6_age_specific_observation_summary.csv"),
  file.path(TABLE_DIR, "Figure6_development_physics_descriptors.csv"),
  file.path(DATA_DIR, "concrete_test_provisional.csv")
)

missing_files <- required_files[!file.exists(required_files)]

if (length(missing_files) > 0L) {
  stop(
    "Missing Figure 6 result files:\n",
    paste(missing_files, collapse = "\n"),
    "\nRun scripts/analysis/figure6_model_selection.R successfully first."
  )
}


# ------------------------------------------------------------
# 1. LOAD SAVED RESULTS ONLY
# ------------------------------------------------------------

cv_summary <- read.csv(
  file.path(TABLE_DIR, "Figure6_model_comparison_summary.csv"),
  stringsAsFactors = FALSE
)

cv_repeat_metrics <- read.csv(
  file.path(TABLE_DIR, "Figure6_CV_repeat_metrics.csv"),
  stringsAsFactors = FALSE
)

selected_formulations <- read.csv(
  file.path(TABLE_DIR, "Figure6_selected_formulations.csv"),
  stringsAsFactors = FALSE
)

predictions_all <- read.csv(
  file.path(TABLE_DIR, "Figure6_selected_model_predictions.csv"),
  stringsAsFactors = FALSE
)

observation_summary <- read.csv(
  file.path(TABLE_DIR, "Figure6_age_specific_observation_summary.csv"),
  stringsAsFactors = FALSE
)

physics_dev <- read.csv(
  file.path(TABLE_DIR, "Figure6_development_physics_descriptors.csv"),
  stringsAsFactors = FALSE
)

test <- read.csv(
  file.path(DATA_DIR, "concrete_test_provisional.csv"),
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 2. VALIDATE AND RECONSTRUCT THE SELECTED MODEL
# ------------------------------------------------------------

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

if (!all(MODEL_ORDER %in% cv_summary$model)) {
  stop("Model comparison CSV does not contain all three GP specifications.")
}

if (!"selected" %in% names(cv_summary)) {
  stop("The model comparison CSV does not contain the selected-model flag.")
}

selected_rows <- which(
  as.logical(cv_summary$selected)
)

if (length(selected_rows) != 1L) {
  stop("Expected exactly one selected GP model in the CV summary.")
}

selected_model_id <- cv_summary$model[selected_rows]

if (!selected_model_id %in% MODEL_ORDER) {
  stop("Unknown selected model identifier.")
}

selected_model_label <- unname(
  MODEL_LABELS[selected_model_id]
)

response_scale <- if (selected_model_id == "raw_baseline") {
  "raw"
} else {
  "log"
}

cat("\nSaved Figure 6 results loaded.\n")
cat("Selected model:", selected_model_label, "\n")


# ------------------------------------------------------------
# 3. RECONSTRUCT HELD-OUT OBSERVATIONS
# ------------------------------------------------------------

MIXTURE_VARS <- c(
  "cement",
  "slag",
  "fly_ash",
  "water",
  "superplasticizer",
  "coarse_aggregate",
  "fine_aggregate"
)

PREDICTOR_VARS <- c(
  MIXTURE_VARS,
  "age_days"
)

RESPONSE_VAR <- "strength_mpa"

needed_test_columns <- c(
  PREDICTOR_VARS,
  RESPONSE_VAR
)

if (!all(needed_test_columns %in% names(test))) {
  stop("The held-out test CSV is missing required columns.")
}

make_key <- function(data, variables) {
  pieces <- lapply(
    data[variables],
    function(z) sprintf("%.17g", as.numeric(z))
  )
  do.call(
    paste,
    c(pieces, list(sep = "\r"))
  )
}

test$formulation_key <- make_key(
  test,
  MIXTURE_VARS
)

test_record_key <- make_key(
  test,
  c(PREDICTOR_VARS, RESPONSE_VAR)
)

test <- test[
  !duplicated(test_record_key),
  ,
  drop = FALSE
]

selected_test <- test[
  test$formulation_key %in% selected_formulations$formulation_key,
  ,
  drop = FALSE
]

if (nrow(selected_test) == 0L) {
  stop("No held-out test observations match the saved selected formulations.")
}

if (!all(c(
  "panel",
  "formulation_key",
  "n_distinct_ages",
  "water_binder_ratio",
  "total_SCM_replacement_pct"
) %in% names(selected_formulations))) {
  stop("Selected formulation CSV is missing annotation fields.")
}

if (!all(c(
  "panel",
  "age_days",
  "predicted_mean_mpa",
  "predicted_median_mpa",
  "lower95_mpa",
  "upper95_mpa"
) %in% names(predictions_all))) {
  stop("Prediction CSV is missing required plotting columns.")
}


# ------------------------------------------------------------
# 4. GLOBAL VISUAL STYLE
# ------------------------------------------------------------

COLORS <- list(
  navy = "#17324D",
  blue = "#245E91",
  blue_light = "#A9CBE6",
  orange = "#C17A36",
  orange_light = "#E7B98F",
  gray = "#777777",
  dark = "#333333",
  pale_blue = adjustcolor("#A9CBE6", alpha.f = 0.30),
  pale_orange = adjustcolor("#E7B98F", alpha.f = 0.34)
)

BASE_FONT <- "serif"


# ------------------------------------------------------------
# 5. FIGURE 6(a): REPEATED GROUPED-CV MODEL COMPARISON
# ------------------------------------------------------------

draw_figure6a <- function() {

  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)

  par(
    mfrow = c(1, 2),
    family = BASE_FONT,
    ps = 12,
    oma = c(2.0, 0.2, 4.0, 0.2),
    bg = "white",
    fg = "black"
  )

  plot_metric <- function(
    metric_col,
    sd_col,
    panel_title,
    y_label
  ) {

    z <- cv_summary[
      match(MODEL_ORDER, cv_summary$model),
      ,
      drop = FALSE
    ]

    means <- z[[metric_col]]
    sds <- z[[sd_col]]

    if (
      any(!is.finite(means)) ||
      any(!is.finite(sds))
    ) {
      stop("Non-finite CV summary values in Figure 6(a).")
    }

    x <- seq_along(MODEL_ORDER)

    labels <- c(
      "Original-scale\nGP",
      "Log-response\nGP",
      "Physics-informed\nGP"
    )

    y_low <- max(
      0,
      min(means - sds, na.rm = TRUE) -
        0.12 * diff(range(c(means - sds, means + sds)))
    )

    y_high <- max(
      means + sds,
      na.rm = TRUE
    ) + 0.20 * max(
      diff(range(c(means - sds, means + sds))),
      0.2
    )

    if (!is.finite(y_low) || !is.finite(y_high) || y_high <= y_low) {
      stop("Invalid y-axis limits in Figure 6(a).")
    }

    par(
      mar = c(5.0, 4.7, 3.0, 0.8),
      mgp = c(2.35, 0.72, 0),
      tcl = -0.24
    )

    # Disable automatic axes; draw each axis exactly once below.
    plot(
      x,
      means,
      type = "n",
      axes = FALSE,
      xlim = c(0.55, 3.45),
      ylim = c(y_low, y_high),
      xlab = "",
      ylab = "",
      xaxs = "i",
      yaxs = "i"
    )

    axis(
      1,
      at = x,
      labels = labels,
      tick = FALSE,
      line = 0.35,
      cex.axis = 0.80,
      font = 2
    )

    y_ticks <- pretty(
      c(y_low, y_high),
      n = 5
    )

    axis(
      2,
      at = y_ticks,
      labels = sprintf("%.1f", y_ticks),
      las = 1,
      cex.axis = 0.82,
      font = 2
    )

    box(lwd = 1.1)

    # Repeat-level points, mean diamond, and +/- 1 SD whiskers.
    for (i in seq_along(MODEL_ORDER)) {

      model_id <- MODEL_ORDER[i]
      col_i <- unname(MODEL_COLORS[model_id])

      repeat_col <- if ("repeat_id" %in% names(cv_repeat_metrics)) {
        "repeat_id"
      } else {
        "repeat"
      }

      rz <- cv_repeat_metrics[
        cv_repeat_metrics$model == model_id,
        ,
        drop = FALSE
      ]

      metric_repeat_col <- if (metric_col == "mean_macro_RMSE") {
        "macro_formulation_RMSE_MPa"
      } else {
        "macro_formulation_MAE_MPa"
      }

      vals <- rz[[metric_repeat_col]]

      if (length(vals) == 0L || any(!is.finite(vals))) {
        stop("Missing repeat-level CV values for ", model_id)
      }

      # Jitter repeat-level points slightly, only horizontally.
      offsets <- if (length(vals) == 1L) {
        0
      } else {
        seq(-0.10, 0.10, length.out = length(vals))
      }

      points(
        rep(x[i], length(vals)) + offsets,
        vals,
        pch = 21,
        bg = adjustcolor(col_i, alpha.f = 0.28),
        col = col_i,
        cex = 1.0,
        lwd = 1.0
      )

      arrows(
        x0 = x[i],
        y0 = means[i] - sds[i],
        x1 = x[i],
        y1 = means[i] + sds[i],
        angle = 90,
        code = 3,
        length = 0.075,
        col = col_i,
        lwd = 1.6
      )

      points(
        x[i],
        means[i],
        pch = 23,
        bg = if (model_id == selected_model_id) col_i else "white",
        col = col_i,
        cex = 1.35,
        lwd = 1.35
      )

      label_y <- means[i] + sds[i] +
        0.055 * (y_high - y_low)

      text(
        x[i],
        label_y,
        labels = sprintf("%.2f", means[i]),
        col = col_i,
        cex = 0.82,
        font = 2
      )
    }

    mtext(
      panel_title,
      side = 3,
      line = 0.85,
      font = 2,
      cex = 0.96
    )

    mtext(
      y_label,
      side = 2,
      line = 2.95,
      font = 2,
      cex = 0.84
    )
  }


  plot_metric(
    metric_col = "mean_macro_RMSE",
    sd_col = "sd_macro_RMSE",
    panel_title = "(a) Formulation-level RMSE",
    y_label = "Macro-averaged RMSE (MPa)"
  )

  plot_metric(
    metric_col = "mean_macro_MAE",
    sd_col = "sd_macro_MAE",
    panel_title = "(b) Formulation-level MAE",
    y_label = "Macro-averaged MAE (MPa)"
  )

  mtext(
    "Three GP specifications evaluated using identical formulation-grouped folds",
    side = 3,
    outer = TRUE,
    line = 2.35,
    font = 2,
    cex = 1.04
  )

  mtext(
    paste0(
      "Selected model: ", selected_model_label,
      " | ", max(cv_repeat_metrics$repeat_id, na.rm = TRUE),
      " repeated CV runs"
    ),
    side = 3,
    outer = TRUE,
    line = 0.95,
    cex = 0.82,
    col = COLORS$dark
  )

  mtext(
    "Points = repeat-level metrics; diamond = mean; whiskers = +/- 1 SD",
    side = 1,
    outer = TRUE,
    line = 0.40,
    cex = 0.75,
    col = COLORS$dark
  )
}

show_figure6a <- function() {
  draw_figure6a()
}


# ------------------------------------------------------------
# 6. FIGURE 6(b): HELD-OUT STRENGTH DEVELOPMENT
# ------------------------------------------------------------

draw_figure6b <- function() {

  old_par <- par(no.readonly = TRUE)
  on.exit({
    layout(1)
    par(old_par)
  }, add = TRUE)

  # Three aligned formulation panels plus one shared legend row.
  layout(
    matrix(
      c(1, 2, 3, 4, 4, 4),
      nrow = 2,
      byrow = TRUE
    ),
    heights = c(0.88, 0.12)
  )

  y_min <- 0

  y_max <- max(
    80,
    ceiling(max(predictions_all$upper95_mpa, na.rm = TRUE) / 10) * 10
  )

  par(
    family = BASE_FONT,
    ps = 12,
    oma = c(1.7, 0.1, 4.0, 0.1),
    bg = "white",
    fg = "black"
  )

  fitted_line_label <- if (response_scale == "log") {
    "GP conditional median"
  } else {
    "GP predictive mean"
  }

  replicate_rows_exist <- any(
    observation_summary$n > 1L,
    na.rm = TRUE
  )

  for (j in seq_len(3L)) {

    panel_id <- LETTERS[j]

    formulation <- selected_formulations[
      selected_formulations$panel == panel_id,
      ,
      drop = FALSE
    ]

    if (nrow(formulation) != 1L) {
      stop("Could not uniquely identify formulation panel ", panel_id)
    }

    key <- formulation$formulation_key

    observed <- selected_test[
      selected_test$formulation_key == key,
      ,
      drop = FALSE
    ]

    observed <- observed[
      order(observed$age_days),
      ,
      drop = FALSE
    ]

    pred_df <- predictions_all[
      predictions_all$panel == panel_id,
      ,
      drop = FALSE
    ]

    age_df <- observation_summary[
      observation_summary$panel == panel_id,
      ,
      drop = FALSE
    ]

    if (nrow(observed) == 0L || nrow(pred_df) == 0L) {
      stop("Missing observations or predictions for panel ", panel_id)
    }

    x_range <- range(observed$age_days)

    x_padding <- max(
      5,
      0.035 * diff(x_range)
    )

    x_limits <- c(
      max(0, x_range[1] - x_padding),
      x_range[2] + x_padding
    )

    par(
      mar = c(4.0, 4.2, 3.55, 0.55),
      mgp = c(2.15, 0.64, 0),
      tcl = -0.23
    )

    plot(
      NA,
      xlim = x_limits,
      ylim = c(y_min, y_max),
      axes = FALSE,
      xlab = "",
      ylab = "",
      xaxs = "i",
      yaxs = "i"
    )

    # Pointwise 95% GP predictive interval.
    polygon(
      c(
        pred_df$age_days,
        rev(pred_df$age_days)
      ),
      c(
        pred_df$upper95_mpa,
        rev(pred_df$lower95_mpa)
      ),
      col = COLORS$pale_blue,
      border = NA
    )

    central_prediction <- if (response_scale == "log") {
      pred_df$predicted_median_mpa
    } else {
      pred_df$predicted_mean_mpa
    }

    lines(
      pred_df$age_days,
      central_prediction,
      col = COLORS$blue,
      lwd = 2.5
    )

    # Show individual held-out observations.
    set.seed(43100L + j)

    points(
      jitter(observed$age_days, amount = 0.7),
      observed[[RESPONSE_VAR]],
      pch = 21,
      bg = COLORS$orange_light,
      col = COLORS$orange,
      cex = 0.88,
      lwd = 0.9
    )

    # Only display replicate SD if actual replicate measurements exist.
    has_replicates <- age_df$n > 1L &
      is.finite(age_df$sd_strength)

    if (any(has_replicates)) {

      arrows(
        age_df$age_days[has_replicates],
        age_df$mean_strength[has_replicates] -
          age_df$sd_strength[has_replicates],
        age_df$age_days[has_replicates],
        age_df$mean_strength[has_replicates] +
          age_df$sd_strength[has_replicates],
        angle = 90,
        code = 3,
        length = 0.045,
        col = COLORS$orange,
        lwd = 1.1
      )

      points(
        age_df$age_days[has_replicates],
        age_df$mean_strength[has_replicates],
        pch = 23,
        bg = "white",
        col = COLORS$orange,
        cex = 1.0,
        lwd = 1.1
      )
    }

    # Axes are drawn manually once; no duplicate tick labels.
    x_ticks <- pretty(
      x_limits,
      n = 5
    )
    x_ticks <- x_ticks[
      x_ticks >= x_limits[1] &
        x_ticks <= x_limits[2]
    ]

    y_ticks <- seq(
      0,
      y_max,
      by = 20
    )

    axis(
      1,
      at = x_ticks,
      labels = x_ticks,
      cex.axis = 0.79,
      font = 2
    )

    axis(
      2,
      at = y_ticks,
      labels = y_ticks,
      las = 1,
      cex.axis = 0.79,
      font = 2
    )

    box(lwd = 1.1)

    mtext(
      paste0("(", letters[j], ") Formulation ", panel_id),
      side = 3,
      line = 1.15,
      font = 2,
      cex = 0.98
    )

    mtext(
      sprintf(
        "%d curing ages | W/B = %.2f | SCM = %.1f%%",
        formulation$n_distinct_ages,
        formulation$water_binder_ratio,
        formulation$total_SCM_replacement_pct
      ),
      side = 3,
      line = 0.15,
      cex = 0.70,
      col = COLORS$dark
    )

    mtext(
      "Curing age (days)",
      side = 1,
      line = 2.65,
      font = 2,
      cex = 0.84
    )

    if (j == 1L) {
      mtext(
        "Compressive strength (MPa)",
        side = 2,
        line = 2.8,
        font = 2,
        cex = 0.82
      )
    }
  }

  # Shared legend in a dedicated row beneath all three panels.
  par(mar = c(0, 0, 0, 0))
  plot.new()

  legend_labels <- c(
    "Measured observations",
    fitted_line_label,
    "Pointwise 95% predictive interval"
  )

  legend_pch <- c(21, NA, 15)
  legend_lty <- c(NA, 1, NA)
  legend_lwd <- c(NA, 2.5, NA)
  legend_col <- c(
    COLORS$orange,
    COLORS$blue,
    COLORS$blue_light
  )
  legend_bg <- c(
    COLORS$orange_light,
    NA,
    COLORS$blue_light
  )

  if (replicate_rows_exist) {
    legend_labels <- c(
      legend_labels,
      "Replicate mean +/- SD (n > 1)"
    )
    legend_pch <- c(legend_pch, 23)
    legend_lty <- c(legend_lty, NA)
    legend_lwd <- c(legend_lwd, NA)
    legend_col <- c(legend_col, COLORS$orange)
    legend_bg <- c(legend_bg, "white")
  }

  legend(
    "center",
    legend = legend_labels,
    horiz = TRUE,
    pch = legend_pch,
    lty = legend_lty,
    lwd = legend_lwd,
    col = legend_col,
    pt.bg = legend_bg,
    bty = "n",
    cex = 0.76,
    x.intersp = 0.85
  )

  mtext(
    paste0(
      "Concrete strength development: ",
      selected_model_label
    ),
    side = 3,
    outer = TRUE,
    line = 2.25,
    font = 2,
    cex = 1.04
  )

  mtext(
    "Three held-out formulations selected without using their measured strengths",
    side = 3,
    outer = TRUE,
    line = 0.85,
    cex = 0.78,
    col = COLORS$dark
  )

  mtext(
    "Pointwise intervals are conditional on plug-in MLE hyperparameters; x-axis ranges differ by formulation",
    side = 1,
    outer = TRUE,
    line = 0.30,
    cex = 0.69,
    col = COLORS$dark
  )
}

show_figure6b <- function() {
  draw_figure6b()
}


# ------------------------------------------------------------
# 7. FIGURE 6(c): PHYSICAL DESCRIPTOR RELATIONSHIPS
# ------------------------------------------------------------

draw_figure6c <- function() {

  old_par <- par(no.readonly = TRUE)
  on.exit({
    layout(1)
    par(old_par)
  }, add = TRUE)

  # Two descriptive scatterplots, each with a separate legend row.
  layout(
    matrix(
      c(1, 2, 3, 4),
      nrow = 2,
      byrow = TRUE
    ),
    heights = c(0.87, 0.13)
  )

  required_physics <- c(
    "water_binder_ratio",
    "age_days",
    "strength_mpa",
    "age_group",
    "scm_group"
  )

  if (!all(required_physics %in% names(physics_dev))) {
    stop("Physical-descriptor CSV is missing required columns.")
  }

  physics_dev$age_group <- droplevels(
    factor(physics_dev$age_group)
  )

  physics_dev$scm_group <- droplevels(
    factor(physics_dev$scm_group)
  )

  age_levels <- levels(physics_dev$age_group)
  scm_levels <- levels(physics_dev$scm_group)

  age_cols <- grDevices::hcl.colors(
    length(age_levels),
    palette = "YlOrRd"
  )

  scm_cols <- grDevices::hcl.colors(
    length(scm_levels),
    palette = "Dark 3"
  )

  age_idx <- as.integer(physics_dev$age_group)
  scm_idx <- as.integer(physics_dev$scm_group)

  common_y <- c(
    0,
    ceiling(max(physics_dev$strength_mpa, na.rm = TRUE) / 10) * 10
  )

  par(
    family = BASE_FONT,
    ps = 12,
    oma = c(1.7, 0.1, 3.8, 0.1),
    bg = "white",
    fg = "black"
  )

  # (a) Water-to-binder ratio.
  par(
    mar = c(4.1, 4.5, 3.2, 0.8),
    mgp = c(2.15, 0.68, 0),
    tcl = -0.23
  )

  plot(
    physics_dev$water_binder_ratio,
    physics_dev$strength_mpa,
    xlim = range(physics_dev$water_binder_ratio, na.rm = TRUE),
    ylim = common_y,
    pch = 21,
    bg = age_cols[age_idx],
    col = COLORS$dark,
    cex = 0.76,
    xlab = "Water-to-binder ratio, W/B",
    ylab = "Compressive strength (MPa)",
    main = "(a) Water-to-binder ratio",
    font.main = 2,
    cex.main = 0.96
  )

  # (b) Curing age and SCM replacement.
  par(
    mar = c(4.1, 4.5, 3.2, 0.8),
    mgp = c(2.15, 0.68, 0),
    tcl = -0.23
  )

  plot(
    physics_dev$age_days,
    physics_dev$strength_mpa,
    xlim = range(physics_dev$age_days, na.rm = TRUE),
    ylim = common_y,
    pch = 21,
    bg = scm_cols[scm_idx],
    col = COLORS$dark,
    cex = 0.76,
    xlab = "Curing age (days)",
    ylab = "Compressive strength (MPa)",
    main = "(b) Curing age and SCM replacement",
    font.main = 2,
    cex.main = 0.96
  )

  # Dedicated legend for panel (a).
  par(mar = c(0, 0, 0, 0))
  plot.new()

  legend(
    "center",
    legend = age_levels,
    horiz = TRUE,
    pch = 21,
    pt.bg = age_cols,
    col = COLORS$dark,
    title = "Curing-age group",
    bty = "n",
    cex = 0.74,
    x.intersp = 0.8
  )

  # Dedicated legend for panel (b).
  plot.new()

  legend(
    "center",
    legend = scm_levels,
    horiz = TRUE,
    pch = 21,
    pt.bg = scm_cols,
    col = COLORS$dark,
    title = "SCM replacement",
    bty = "n",
    cex = 0.74,
    x.intersp = 0.8
  )

  mtext(
    "Physical descriptor relationships in the development dataset",
    side = 3,
    outer = TRUE,
    line = 2.2,
    font = 2,
    cex = 1.03
  )

  mtext(
    sprintf(
      "Development observations only (n = %d)",
      nrow(physics_dev)
    ),
    side = 3,
    outer = TRUE,
    line = 0.85,
    cex = 0.78,
    col = COLORS$dark
  )

  mtext(
    "Descriptive associations only; mixture proportions covary and these plots do not establish causal effects",
    side = 1,
    outer = TRUE,
    line = 0.35,
    cex = 0.70,
    col = COLORS$dark
  )
}

show_figure6c <- function() {
  draw_figure6c()
}


# ------------------------------------------------------------
