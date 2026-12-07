# ============================================================
# Figure 2(d): Prior versus Posterior Uncertainty
# Standalone, reproducible figure script.
# Run from the STAT 431 project root.
# Output: figures/figure2d_prior_posterior_uncertainty.pdf
# ============================================================


draw_figure_2d <- function() {
# ============================================================
# STAT 431 FINAL PROJECT
# Figure 2(d): Prior versus Posterior Uncertainty
#
# Gaussian Process Regression
#
# Output: RStudio Plots pane and a standalone PDF in figures/
# ============================================================


# 1. MODEL PARAMETERS
# ============================================================

n_grid <- 400

x <- seq(0, 1, length.out = n_grid)

beta_0 <- 0
sigma_f <- 1
ell <- 0.20
sigma_n <- 0.15

# Same observation locations as Figure 2(c)
x_obs <- c(
  0.08, 0.25, 0.43,
  0.61, 0.79, 0.94
)


# 2. SQUARED-EXPONENTIAL KERNEL
# ============================================================

kernel_function <- function(x1, x2, sigma_f, ell) {
  
  sigma_f^2 * exp(
    -0.5 * (outer(x1, x2, "-") / ell)^2
  )
}


# 3. PRIOR COVARIANCE MATRIX
# ============================================================

K_obs <- kernel_function(
  x_obs,
  x_obs,
  sigma_f,
  ell
)

# Include independent observation noise
C_obs <- K_obs +
  sigma_n^2 * diag(length(x_obs)) +
  diag(1e-10, length(x_obs))


# 4. POSTERIOR STANDARD DEVIATION
# ============================================================

K_star <- kernel_function(
  x,
  x_obs,
  sigma_f,
  ell
)

# Cholesky decomposition
R <- chol(C_obs)

# Efficient calculation of posterior variance
V <- forwardsolve(
  t(R),
  t(K_star)
)

posterior_variance <- pmax(
  sigma_f^2 - colSums(V^2),
  0
)

posterior_sd <- sqrt(posterior_variance)

# Prior standard deviation
prior_sd <- rep(sigma_f, n_grid)


# 5. PLOT CONFIGURATION
# ============================================================

old_par <- par(no.readonly = TRUE)

par(
  family = "serif",
  cex = 1,
  mar = c(3.9, 4.0, 2.5, 0.8),
  mgp = c(2.1, 0.65, 0),
  xaxs = "i",
  yaxs = "i"
)


# 6. INITIALIZE PLOT
# ============================================================

plot(
  NA,
  xlim = c(0, 1),
  ylim = c(0, 1.08),
  type = "n",
  axes = FALSE,
  ann = FALSE,
  frame.plot = FALSE
)


# 7. DRAW PRIOR STANDARD DEVIATION
# ============================================================

lines(
  x,
  prior_sd,
  col = "#245E91",
  lwd = 2.2,
  lty = 2
)


# 8. DRAW POSTERIOR STANDARD DEVIATION
# ============================================================

lines(
  x,
  posterior_sd,
  col = "#C17A36",
  lwd = 2.4,
  lty = 1
)


# 9. FULL BLACK FRAME
# ============================================================

box(
  col = "black",
  lwd = 2.2
)


# 10. MAJOR TICKS
# ============================================================

x_major <- seq(0, 1, by = 0.2)

x_minor <- setdiff(
  seq(0.1, 0.9, by = 0.1),
  x_major
)

y_major <- seq(0, 1, by = 0.2)

y_minor <- setdiff(
  seq(0.1, 0.9, by = 0.1),
  y_major
)

axis(
  1,
  at = x_major,
  labels = sprintf("%.1f", x_major),
  lwd = 0,
  lwd.ticks = 1.4,
  tcl = 0.35
)

axis(
  2,
  at = y_major,
  labels = sprintf("%.1f", y_major),
  las = 1,
  lwd = 0,
  lwd.ticks = 1.4,
  tcl = 0.35
)

axis(
  3,
  at = x_major,
  labels = FALSE,
  lwd = 0,
  lwd.ticks = 1.4,
  tcl = 0.35
)

axis(
  4,
  at = y_major,
  labels = FALSE,
  lwd = 0,
  lwd.ticks = 1.4,
  tcl = 0.35
)


# 11. MINOR TICKS
# ============================================================

for (side in 1:4) {
  
  axis(
    side,
    at = if (side %in% c(1, 3)) {
      x_minor
    } else {
      y_minor
    },
    labels = FALSE,
    lwd = 0,
    lwd.ticks = 1.0,
    tcl = 0.18
  )
}


# 12. TITLE
# ============================================================

title(
  main = "Prior and Posterior Uncertainty",
  line = 1.0,
  cex.main = 1.0,
  font.main = 2
)


# 13. AXIS ANNOTATIONS
# ============================================================

mtext(
  expression(paste("Input, ", italic(x))),
  side = 1,
  line = 2.0,
  cex = 1.0,
  font = 2
)

mtext(
  expression(paste(
    "Standard deviation, ",
    italic(s)(x)
  )),
  side = 2,
  line = 2.2,
  cex = 1.0,
  font = 2
)


# 14. LEGEND
# ============================================================

legend(
  x = 0.52,
  y = 0.96,
  legend = c(
    "Prior standard deviation",
    "Posterior standard deviation"
  ),
  col = c(
    "#245E91",
    "#C17A36"
  ),
  lty = c(2, 1),
  lwd = c(2.2, 2.4),
  bty = "n",
  cex = 0.85,
  y.intersp = 1.2
)


# 15. RESTORE GRAPHICAL PARAMETERS
# ============================================================

par(old_par)

cat(
  "STAT 431 Final Project: Figure 2(d) displayed.\n"
)

}

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
grDevices::pdf(
  file = file.path("figures", "figure2d_prior_posterior_uncertainty.pdf"),
  width = 7.5,
  height = 5.0,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(
  draw_figure_2d(),
  finally = grDevices::dev.off()
)

# Also display the figure in the active RStudio graphics device.
draw_figure_2d()
cat("Exported figures/figure2d_prior_posterior_uncertainty.pdf\n")
