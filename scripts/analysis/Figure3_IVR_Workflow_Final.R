# ============================================================
# STAT 431 FINAL PROJECT
# Figure 3: Pool-Based Bayesian Active Learning Workflow
# Final IVR version
# Base R graphics only; no model fitting is performed.
# Run this script from the project root.
# ============================================================

draw_figure3 <- function() {
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)

  # ----------------------------------------------------------
  # 1. COLORS
  # ----------------------------------------------------------
  navy   <- "#13294B"
  blue   <- "#245E91"
  orange <- "#C17A36"
  green  <- "#6E8A69"
  gray   <- "#3C3C3C"

  blue_fill   <- "#EEF5FB"
  orange_fill <- "#FCF3E8"
  green_fill  <- "#EEF5EA"
  neutral_fill <- "#F7F7F7"

  # ----------------------------------------------------------
  # 2. CANVAS
  # ----------------------------------------------------------
  par(
    family = "serif",
    mar = rep(0.25, 4),
    xaxs = "i",
    yaxs = "i",
    xpd = FALSE
  )

  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1))

  # ----------------------------------------------------------
  # 3. DRAWING HELPERS
  # ----------------------------------------------------------
  draw_box <- function(
    x, y, w, h, title, body = list(),
    border = gray, fill = neutral_fill,
    title_cex = 0.95, body_cex = 0.76
  ) {
    rect(
      x - w / 2, y - h / 2,
      x + w / 2, y + h / 2,
      col = fill, border = border, lwd = 1.5
    )

    text(
      x,
      if (length(body) > 0) y + 0.28 * h else y,
      labels = title,
      font = 2, cex = title_cex, col = border
    )

    if (length(body) > 0) {
      body_y <- if (length(body) == 1) {
        y - 0.14 * h
      } else {
        seq(
          y + 0.02 * h,
          y - 0.31 * h,
          length.out = length(body)
        )
      }

      for (i in seq_along(body)) {
        text(
          x, body_y[i], labels = body[[i]],
          cex = body_cex, col = gray
        )
      }
    }
  }

  link <- function(x0, y0, x1, y1, col = gray) {
    arrows(
      x0, y0, x1, y1,
      col = col, lwd = 1.5,
      length = 0.10, angle = 23
    )
  }

  # ----------------------------------------------------------
  # 4. TITLE
  # ----------------------------------------------------------
  text(
    0.5, 0.975,
    "Pool-Based Bayesian Active Learning Workflow",
    font = 2, cex = 1.25, col = navy
  )

  # ----------------------------------------------------------
  # 5. DATASET
  # ----------------------------------------------------------
  draw_box(
    0.5, 0.92, 0.86, 0.055,
    "UCI Concrete Compressive Strength Dataset",
    border = navy
  )

  # ----------------------------------------------------------
  # 6. FORMULATION-LEVEL PARTITION
  # ----------------------------------------------------------
  draw_box(
    0.5, 0.80, 0.86, 0.10,
    "Formulation-level data partition",
    list(
      "Development data: model pool and reserved calibration set",
      "Independent held-out test formulations"
    )
  )

  # ----------------------------------------------------------
  # 7. COMMON INITIALIZATION
  # ----------------------------------------------------------
  draw_box(
    0.5, 0.66, 0.86, 0.105,
    "Common initialization",
    list(
      expression(paste(
        "159 labeled inputs in ", italic(D)[0],
        " and remaining pool ", italic(U)[0]
      )),
      "Same initial GP for both strategies; pool responses hidden"
    ),
    fill = "white",
    body_cex = 0.74
  )

  # ----------------------------------------------------------
  # 8. BAYESIAN IVR ACQUISITION
  # ----------------------------------------------------------
  draw_box(
    0.28, 0.46, 0.40, 0.15,
    "Bayesian IVR",
    list(
      "Fit GP using current labeled data",
      "Calculate IVR from posterior covariance",
      expression(paste(
        "Select candidate maximizing ",
        italic(a)[n], "(", italic(x)[j], ")"
      ))
    ),
    border = blue,
    fill = blue_fill,
    title_cex = 0.98,
    body_cex = 0.70
  )

  # ----------------------------------------------------------
  # 9. RANDOM-SAMPLING BASELINE
  # ----------------------------------------------------------
  draw_box(
    0.72, 0.46, 0.40, 0.15,
    "Random sampling",
    list(
      "Select uniformly from remaining candidates",
      "No posterior uncertainty criterion",
      "Same acquisition budget"
    ),
    border = orange,
    fill = orange_fill,
    title_cex = 0.98,
    body_cex = 0.70
  )

  # ----------------------------------------------------------
  # 10. STRATEGY-SPECIFIC RESPONSE AND GP UPDATES
  # ----------------------------------------------------------
  draw_box(
    0.28, 0.27, 0.40, 0.13,
    "Reveal response and update",
    list(
      "Update IVR-specific GP with new response",
      "Remove selected input from remaining pool",
      "Refit covariance every five acquisitions"
    ),
    border = blue,
    fill = blue_fill,
    title_cex = 0.88,
    body_cex = 0.60
  )

  draw_box(
    0.72, 0.27, 0.40, 0.13,
    "Reveal response and update",
    list(
      "Update random-strategy GP with new response",
      "Remove selected input from remaining pool",
      "Refit covariance every five acquisitions"
    ),
    border = orange,
    fill = orange_fill,
    title_cex = 0.88,
    body_cex = 0.60
  )

  # ----------------------------------------------------------
  # 11. COMMON EVALUATION
  # ----------------------------------------------------------
  draw_box(
    0.5, 0.125, 0.86, 0.11,
    "Common model evaluation",
    list(
      "Calibrate intervals using reserved formulations",
      "Evaluate both strategies on the same independent test set",
      "Record performance at each acquisition state"
    ),
    border = green,
    fill = green_fill,
    title_cex = 0.94,
    body_cex = 0.66
  )

  # ----------------------------------------------------------
  # 12. PERFORMANCE METRICS
  # ----------------------------------------------------------
  draw_box(
    0.5, 0.025, 0.86, 0.045,
    "RMSE, MAE, formulation-level coverage, and mean interval width",
    border = green,
    fill = green_fill,
    title_cex = 0.78
  )

  # ----------------------------------------------------------
  # 13. DATASET -> PARTITION -> INITIALIZATION
  # ----------------------------------------------------------
  link(0.5, 0.8925, 0.5, 0.85, gray)
  link(0.5, 0.75, 0.5, 0.7125, gray)

  # ----------------------------------------------------------
  # 14. INITIALIZATION -> TWO ACQUISITION STRATEGIES
  # ----------------------------------------------------------
  segments(0.5, 0.6075, 0.5, 0.59, col = gray, lwd = 1.5)
  segments(0.28, 0.59, 0.72, 0.59, col = gray, lwd = 1.5)
  link(0.28, 0.59, 0.28, 0.535, gray)
  link(0.72, 0.59, 0.72, 0.535, gray)

  # ----------------------------------------------------------
  # 15. ACQUISITION -> RESPONSE UPDATE
  # ----------------------------------------------------------
  link(0.28, 0.385, 0.28, 0.335, blue)
  link(0.72, 0.385, 0.72, 0.335, orange)

  # ----------------------------------------------------------
  # 16. IVR FEEDBACK LOOP
  # ----------------------------------------------------------
  segments(0.08, 0.27, 0.035, 0.27, col = blue, lwd = 1.5)
  segments(0.035, 0.27, 0.035, 0.46, col = blue, lwd = 1.5)
  link(0.035, 0.46, 0.08, 0.46, blue)
  text(0.052, 0.365, "Repeat", srt = 90, cex = 0.72, col = blue)

  # ----------------------------------------------------------
  # 17. RANDOM-SAMPLING FEEDBACK LOOP
  # ----------------------------------------------------------
  segments(0.92, 0.27, 0.965, 0.27, col = orange, lwd = 1.5)
  segments(0.965, 0.27, 0.965, 0.46, col = orange, lwd = 1.5)
  link(0.965, 0.46, 0.92, 0.46, orange)
  text(0.948, 0.365, "Repeat", srt = 270, cex = 0.72, col = orange)

  # ----------------------------------------------------------
  # 18. STRATEGY-SPECIFIC UPDATES -> COMMON EVALUATION
  # ----------------------------------------------------------
  link(0.28, 0.205, 0.40, 0.18, blue)
  link(0.72, 0.205, 0.60, 0.18, orange)

  # ----------------------------------------------------------
  # 19. COMMON EVALUATION -> PERFORMANCE METRICS
  # ----------------------------------------------------------
  link(0.5, 0.07, 0.5, 0.0475, green)
}

# ============================================================
# 20. EXPORT VECTOR PDF
# ============================================================
dir.create("figures", recursive = TRUE, showWarnings = FALSE)

pdf(
  "figures/figure3_active_learning_workflow.pdf",
  width = 11,
  height = 8,
  family = "serif",
  useDingbats = FALSE
)

tryCatch(
  draw_figure3(),
  finally = dev.off()
)

# Display the figure in the RStudio Plots pane as well.
if (interactive()) {
  draw_figure3()
}

cat("\nFigure 3 successfully generated:\n")
cat("figures/figure3_active_learning_workflow.pdf\n")
