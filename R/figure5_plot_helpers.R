# Shared plotting functions for Figure 5 individual panels.
# Sourced by scripts/figures/figure5a-d_*.R; do not run as a standalone figure.
# ============================================================
# STAT 431 FINAL PROJECT
# FIGURE 5: INDIVIDUAL, FULL-SIZE PANELS
#
# This is a plotting-only script. It does NOT refit models or
# change any experimental results.
#
# Panels:
#   5(a) Held-out RMSE
#   5(b) Held-out MAE
#   5(c) Formulation-level 95% coverage
#   5(d) Mean 95% predictive interval width
#
# Each panel is displayed separately in the RStudio Plots pane
# and exported as its own PDF in figures/.
# ============================================================


# 1. LOAD THE SAVED FINAL EXPERIMENT
# ============================================================

RESULT_PATH <- "results/models/Figure5_final_experiment.rds"

if (file.exists(RESULT_PATH)) {
  fig5_archive <- readRDS(RESULT_PATH)
  summary_df <- fig5_archive$summary
  fig5_config <- fig5_archive$config
} else if (!exists("summary_df", envir = .GlobalEnv)) {
  stop(
    "Cannot find results/models/Figure5_final_experiment.rds or summary_df.\n",
    "Run the final Figure 5 experiment first, with the project root as working directory."
  )
} else {
  fig5_archive <- NULL
  fig5_config <- list()
}

if (!all(c(
  "metric", "strategy", "iteration", "labeled_input_locations", "mean", "sd"
) %in% names(summary_df))) {
  stop("The saved summary table does not contain the required learning-curve columns.")
}

INITIAL_N <- if (!is.null(fig5_config$initial_n)) {
  as.integer(fig5_config$initial_n)
} else {
  min(summary_df$labeled_input_locations, na.rm = TRUE)
}

BUDGET <- if (!is.null(fig5_config$budget)) {
  as.integer(fig5_config$budget)
} else {
  max(summary_df$iteration, na.rm = TRUE)
}

N_RUNS <- if (!is.null(fig5_config$n_runs)) {
  as.integer(fig5_config$n_runs)
} else {
  max(summary_df$n_runs, na.rm = TRUE)
}

if (!is.finite(INITIAL_N) || !is.finite(BUDGET) || !is.finite(N_RUNS)) {
  stop("Could not recover experiment settings from the saved results.")
}

if (!all(c("Bayesian IVR", "Random sampling") %in% unique(summary_df$strategy))) {
  stop("The saved results must contain Bayesian IVR and Random sampling.")
}


# 2. STYLE
# ============================================================

FIG5_COLORS <- list(
  navy = "#13294B",
  blue = "#245E91",
  orange = "#C17A36",
  blue_fill = adjustcolor("#A9CBE6", alpha.f = 0.13),
  orange_fill = adjustcolor("#E7B77F", alpha.f = 0.15),
  dark_gray = "#333333",
  black = "#000000"
)


# 3. RECOVER EACH LEARNING CURVE
# ============================================================

get_fig5_series <- function(metric_name, strategy_name) {
  z <- summary_df[
    summary_df$metric == metric_name &
      summary_df$strategy == strategy_name,
    ,
    drop = FALSE
  ]

  z <- z[order(z$iteration), , drop = FALSE]

  if (nrow(z) != BUDGET + 1L) {
    stop(paste(
      "Expected", BUDGET + 1L,
      "points for", metric_name, "and", strategy_name,
      "but found", nrow(z)
    ))
  }

  if (any(!is.finite(z$mean)) || any(!is.finite(z$sd))) {
    stop(paste("Non-finite summary values for", metric_name, strategy_name))
  }

  z
}


# 4. DRAW ONE FULL-SIZE PANEL
# ============================================================

draw_fig5_single <- function(
  metric_name,
  panel_title,
  y_label,
  reference = NULL,
  coverage_axis = FALSE,
  output_file = NULL
) {
  ivr <- get_fig5_series(metric_name, "Bayesian IVR")
  random <- get_fig5_series(metric_name, "Random sampling")

  x <- ivr$labeled_input_locations

  if (!identical(x, random$labeled_input_locations)) {
    stop("Bayesian and random curves do not share the same x-axis.")
  }

  if (!identical(as.integer(ivr$iteration), 0:BUDGET) ||
      !identical(as.integer(random$iteration), 0:BUDGET)) {
    stop("Learning-curve iterations are incomplete or out of order.")
  }

  # Determine y-axis limits so that the mean +/- 1 SD bands are not clipped.
  if (coverage_axis) {
    band_min <- min(
      ivr$mean - ivr$sd,
      random$mean - random$sd,
      reference,
      na.rm = TRUE
    )

    y_min <- max(0, min(90, floor(band_min / 5) * 5))
    ylim <- c(y_min, 100)
    y_ticks <- seq(y_min, 100, by = 5)
  } else {
    band_min <- min(
      ivr$mean - ivr$sd,
      random$mean - random$sd,
      na.rm = TRUE
    )

    band_max <- max(
      ivr$mean + ivr$sd,
      random$mean + random$sd,
      na.rm = TRUE
    )

    pad <- max(0.07 * (band_max - band_min), 0.08)
    raw_limits <- c(max(0, band_min - pad), band_max + pad)
    y_ticks <- pretty(raw_limits, n = 5)
    y_ticks <- y_ticks[y_ticks >= 0]
    ylim <- range(y_ticks)
  }

  # Draw to the active device. The upper strip holds the title and legend,
  # keeping both completely outside the data region.
  old_par <- par(no.readonly = TRUE)
  on.exit({
    layout(1)
    par(old_par)
  }, add = TRUE)

  layout(
    matrix(c(1, 2), nrow = 2, byrow = TRUE),
    heights = c(0.17, 0.83)
  )

  # Header strip: title and legend.
  par(
    mar = c(0, 0, 0, 0),
    family = "serif",
    ps = 13,
    xpd = NA
  )

  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1))

  text(
    0.5, 0.80,
    labels = panel_title,
    family = "serif",
    font = 2,
    cex = 1.12
  )

  if (coverage_axis) {
    legend(
      x = 0.5,
      y = 0.27,
      xjust = 0.5,
      yjust = 0.5,
      horiz = TRUE,
      legend = c(
        "Bayesian IVR",
        "Random sampling",
        "Nominal 95%"
      ),
      col = c(
        FIG5_COLORS$blue,
        FIG5_COLORS$orange,
        FIG5_COLORS$dark_gray
      ),
      lty = c(1, 2, 3),
      lwd = c(2.5, 2.2, 1.4),
      pch = c(21, 22, NA),
      pt.bg = c("#A9CBE6", "white", NA),
      pt.cex = c(0.9, 0.9, 1),
      bty = "n",
      cex = 0.88,
      x.intersp = 0.8,
      seg.len = 2.0
    )
  } else {
    legend(
      x = 0.5,
      y = 0.27,
      xjust = 0.5,
      yjust = 0.5,
      horiz = TRUE,
      legend = c(
        "Bayesian IVR",
        "Random sampling"
      ),
      col = c(
        FIG5_COLORS$blue,
        FIG5_COLORS$orange
      ),
      lty = c(1, 2),
      lwd = c(2.5, 2.2),
      pch = c(21, 22),
      pt.bg = c("#A9CBE6", "white"),
      pt.cex = c(0.9, 0.9),
      bty = "n",
      cex = 0.90,
      x.intersp = 1.0,
      seg.len = 2.2
    )
  }

  # Main plotting region.
  par(
    mar = c(5.1, 5.3, 0.7, 1.4),
    mgp = c(2.75, 0.82, 0),
    tcl = -0.25,
    family = "serif",
    ps = 13,
    xpd = FALSE,
    bg = "white",
    fg = FIG5_COLORS$black
  )

  plot(
    NA,
    xlim = range(x),
    ylim = ylim,
    type = "n",
    axes = FALSE,
    xlab = "",
    ylab = "",
    main = "",
    xaxs = "i",
    yaxs = "i"
  )

  # Random-sampling mean +/- 1 SD band.
  random_lower <- pmax(random$mean - random$sd, ylim[1])
  random_upper <- pmin(random$mean + random$sd, ylim[2])

  polygon(
    x = c(x, rev(x)),
    y = c(random_upper, rev(random_lower)),
    col = FIG5_COLORS$orange_fill,
    border = NA
  )

  # Bayesian-IVR mean +/- 1 SD band.
  ivr_lower <- pmax(ivr$mean - ivr$sd, ylim[1])
  ivr_upper <- pmin(ivr$mean + ivr$sd, ylim[2])

  polygon(
    x = c(x, rev(x)),
    y = c(ivr_upper, rev(ivr_lower)),
    col = FIG5_COLORS$blue_fill,
    border = NA
  )

  if (!is.null(reference)) {
    abline(
      h = reference,
      col = FIG5_COLORS$dark_gray,
      lty = 3,
      lwd = 1.5
    )
  }

  # Mean trajectories.
  lines(
    x,
    random$mean,
    col = FIG5_COLORS$orange,
    lty = 2,
    lwd = 2.3
  )

  lines(
    x,
    ivr$mean,
    col = FIG5_COLORS$blue,
    lty = 1,
    lwd = 2.6
  )

  # Sparse markers avoid visual clutter while retaining the full lines.
  marker_idx <- unique(c(seq(1, length(x), by = 5), length(x)))

  points(
    x[marker_idx],
    random$mean[marker_idx],
    pch = 22,
    bg = "white",
    col = FIG5_COLORS$orange,
    cex = 0.90,
    lwd = 1.2
  )

  points(
    x[marker_idx],
    ivr$mean[marker_idx],
    pch = 21,
    bg = "#A9CBE6",
    col = FIG5_COLORS$navy,
    cex = 0.95,
    lwd = 1.2
  )

  # Axes.
  x_ticks <- seq(min(x), max(x), by = 6)
  if (tail(x_ticks, 1) != max(x)) {
    x_ticks <- c(x_ticks, max(x))
  }

  axis(
    1,
    at = x_ticks,
    labels = x_ticks,
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.25,
    cex.axis = 0.92,
    font = 2
  )

  axis(
    3,
    at = x_ticks,
    labels = FALSE,
    lwd = 0,
    lwd.ticks = 1.0,
    tcl = -0.22
  )

  if (coverage_axis) {
    y_labels <- paste0(y_ticks, "%")
  } else {
    y_labels <- sprintf("%.1f", y_ticks)
  }

  axis(
    2,
    at = y_ticks,
    labels = y_labels,
    las = 1,
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.25,
    cex.axis = 0.92,
    font = 2
  )

  axis(
    4,
    at = y_ticks,
    labels = FALSE,
    lwd = 0,
    lwd.ticks = 1.0,
    tcl = -0.22
  )

  box(
    col = FIG5_COLORS$black,
    lwd = 1.25
  )

  # Axis labels. No run-count annotations inside the data region;
  # those belong in the LaTeX caption.
  mtext(
    "Number of labeled input locations",
    side = 1,
    line = 3.15,
    font = 2,
    cex = 0.98
  )

  mtext(
    y_label,
    side = 2,
    line = 3.55,
    font = 2,
    cex = 0.98
  )

  invisible(NULL)
}


# 5. FOUR INDIVIDUAL DISPLAY FUNCTIONS
# ============================================================

show_figure5a <- function() {
  draw_fig5_single(
    metric_name = "RMSE",
    panel_title = "(a) Held-out RMSE",
    y_label = "Held-out RMSE (MPa)"
  )
}

show_figure5b <- function() {
  draw_fig5_single(
    metric_name = "MAE",
    panel_title = "(b) Held-out MAE",
    y_label = "Held-out MAE (MPa)"
  )
}

show_figure5c <- function() {
  draw_fig5_single(
    metric_name = "formulation_coverage_pct",
    panel_title = "(c) Formulation-level 95% predictive coverage",
    y_label = "Empirical formulation-level coverage (%)",
    reference = 95,
    coverage_axis = TRUE
  )
}

show_figure5d <- function() {
  draw_fig5_single(
    metric_name = "mean_interval_width",
    panel_title = "(d) Mean 95% predictive interval width",
    y_label = "Mean predictive interval width (MPa)"
  )
}


# 6. EXPORT FOUR SEPARATE PDF FILES
# ============================================================

export_figure5_panels <- function() {
  dir.create("figures", recursive = TRUE, showWarnings = FALSE)

  panel_specs <- list(
    list(
      draw = show_figure5a,
      file = "figures/figure5a_rmse.pdf"
    ),
    list(
      draw = show_figure5b,
      file = "figures/figure5b_mae.pdf"
    ),
    list(
      draw = show_figure5c,
      file = "figures/figure5c_coverage.pdf"
    ),
    list(
      draw = show_figure5d,
      file = "figures/figure5d_interval_width.pdf"
    )
  )

  for (spec in panel_specs) {
    grDevices::pdf(
      spec$file,
      width = 7.6,
      height = 6.2,
      family = "serif",
      useDingbats = FALSE
    )

    tryCatch(
      spec$draw(),
      finally = grDevices::dev.off()
    )
  }

  cat("Four individual panel PDFs exported to figures/.\n")
  invisible(vapply(panel_specs, function(z) z$file, character(1)))
}
