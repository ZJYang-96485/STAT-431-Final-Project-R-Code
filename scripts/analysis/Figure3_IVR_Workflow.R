# STAT 431 Final Project -- Figure 3: Bayesian IVR workflow
# Base R only. Run from the project root.

draw_figure3 <- function() {
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par), add = TRUE)

  navy <- "#13294B"
  blue <- "#245E91"
  orange <- "#C17A36"
  green <- "#6E8A69"
  gray <- "#3C3C3C"

  par(family = "serif", mar = rep(0.25, 4),
      xaxs = "i", yaxs = "i", xpd = FALSE)
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1))

  draw_box <- function(x, y, w, h, title, body = list(),
                       border = gray, fill = "#F7F7F7",
                       title_cex = 0.95, body_cex = 0.78) {
    rect(x-w/2, y-h/2, x+w/2, y+h/2,
         col = fill, border = border, lwd = 1.5)
    text(x, if (length(body)) y + 0.28*h else y,
         title, font = 2, cex = title_cex, col = border)
    if (length(body)) {
      yy <- if (length(body) == 1) y - 0.14*h else
        seq(y + 0.02*h, y - 0.31*h, length.out = length(body))
      for (i in seq_along(body))
        text(x, yy[i], body[[i]], cex = body_cex, col = gray)
    }
  }

  link <- function(x0, y0, x1, y1, col = gray) {
    arrows(x0, y0, x1, y1, col = col,
           lwd = 1.5, length = 0.10, angle = 23)
  }

  text(0.5, 0.975, "Pool-Based Bayesian Active Learning Workflow",
       font = 2, cex = 1.25, col = navy)

  draw_box(0.5, 0.92, 0.86, 0.055,
           "UCI Concrete Compressive Strength Dataset",
           border = navy)

  draw_box(0.5, 0.80, 0.86, 0.10, "Formulation-level data partition",
           list("Development data: model pool and reserved calibration set",
                "Independent held-out test formulations"))

  draw_box(0.5, 0.66, 0.86, 0.105, "Common initialization",
           list(expression(paste("159 labeled inputs in ", italic(D)[0],
                                 " and remaining pool ", italic(U)[0])),
                "Same initial GP for both strategies; pool responses hidden"),
           fill = "white")

  draw_box(0.28, 0.46, 0.40, 0.15, "Bayesian IVR",
           list("Fit GP using current labeled data",
                "Calculate IVR from posterior covariance",
                expression(paste("Select candidate maximizing ",
                                 italic(a)[n], "(", italic(x)[j], ")"))),
           border = blue, fill = "#EEF5FB")

  draw_box(0.72, 0.46, 0.40, 0.15, "Random sampling",
           list("Select uniformly from remaining candidates",
                "No posterior uncertainty criterion",
                "Same acquisition budget"),
           border = orange, fill = "#FCF3E8")

  for (i in 1:2) {
    x <- c(0.28, 0.72)[i]
    col <- c(blue, orange)[i]
    draw_box(x, 0.265, 0.40, 0.105, "Reveal response and update",
             list(expression(paste("Add observation to ", italic(D)[n+1])),
                  expression(paste("Remove selected input; form ", italic(U)[n+1]))),
             border = col, fill = c("#EEF5FB", "#FCF3E8")[i])
  }

  draw_box(0.5, 0.14, 0.86, 0.085, "Common model evaluation",
           list("Update GP; refit covariance every five acquisitions",
                "Calibrate intervals; evaluate on independent test set"),
           border = green, fill = "#EEF5EA")

  draw_box(0.5, 0.04, 0.86, 0.05,
           "RMSE, MAE, formulation coverage, and interval width",
           border = green, fill = "#EEF5EA", title_cex = 0.90)

  # Shared initialization and branching
  link(0.5, 0.8925, 0.5, 0.85)
  link(0.5, 0.75, 0.5, 0.7125)
  segments(0.5, 0.6075, 0.5, 0.59, col = gray, lwd = 1.5)
  segments(0.28, 0.59, 0.72, 0.59, col = gray, lwd = 1.5)
  link(0.28, 0.59, 0.28, 0.535)
  link(0.72, 0.59, 0.72, 0.535)

  # Sequential updates and feedback loops
  link(0.28, 0.385, 0.28, 0.3175, blue)
  link(0.72, 0.385, 0.72, 0.3175, orange)

  segments(0.08, 0.265, 0.035, 0.265, col = blue, lwd = 1.5)
  segments(0.035, 0.265, 0.035, 0.46, col = blue, lwd = 1.5)
  link(0.035, 0.46, 0.08, 0.46, blue)
  text(0.052, 0.363, "Repeat", srt = 90, cex = 0.72, col = blue)

  segments(0.92, 0.265, 0.965, 0.265, col = orange, lwd = 1.5)
  segments(0.965, 0.265, 0.965, 0.46, col = orange, lwd = 1.5)
  link(0.965, 0.46, 0.92, 0.46, orange)
  text(0.948, 0.363, "Repeat", srt = 270, cex = 0.72, col = orange)

  # Common evaluation
  link(0.28, 0.2125, 0.40, 0.1825, blue)
  link(0.72, 0.2125, 0.60, 0.1825, orange)
  link(0.5, 0.0975, 0.5, 0.065, green)
}

# Export a vector PDF for Overleaf.
dir.create("figures", recursive = TRUE, showWarnings = FALSE)
pdf("figures/figure3_active_learning_workflow.pdf",
    width = 11, height = 8, family = "serif", useDingbats = FALSE)
tryCatch(draw_figure3(), finally = dev.off())

# Display in the RStudio Plots pane when running interactively.
if (interactive()) draw_figure3()
cat("Saved: figures/figure3_active_learning_workflow.pdf\n")
