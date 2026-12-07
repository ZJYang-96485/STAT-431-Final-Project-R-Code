# ============================================================
# Figure 2(c): Gaussian Process Posterior
# Standalone, reproducible figure script.
# Run from the STAT 431 project root.
# Output: figures/figure2c_gp_posterior.pdf
# ============================================================


draw_figure_2c <- function() {
# ============================================================
# STAT 431 FINAL PROJECT
# Figure 2(c): Gaussian Process Posterior
#
# Gaussian Process Regression
# Posterior mean and 95% pointwise credible interval
#
# Output: RStudio Plots pane and a standalone PDF in figures/
# ============================================================


# 1. MODEL PARAMETERS
# ============================================================

set.seed(432)

n_grid <- 400

x <- seq(0, 1, length.out = n_grid)

beta_0 <- 0
sigma_f <- 1
ell <- 0.20
sigma_n <- 0.15


# 2. ILLUSTRATIVE OBSERVATIONS
# ============================================================

# Six observation locations
x_obs <- c(
  0.08, 0.25, 0.43,
  0.61, 0.79, 0.94
)

# Smooth reference function used only to generate
# illustrative noisy observations.
# These are NOT observations from the UCI dataset.

reference_function <- function(x) {
  0.9 * sin(2 * pi * x) +
    0.2 * cos(4 * pi * x)
}

y_obs <- reference_function(x_obs) +
  rnorm(
    length(x_obs),
    mean = 0,
    sd = sigma_n
  )


# 3. SQUARED-EXPONENTIAL KERNEL
# ============================================================

kernel_function <- function(x1, x2, sigma_f, ell) {
  
  sigma_f^2 * exp(
    -0.5 * (outer(x1, x2, "-") / ell)^2
  )
}


# 4. PRIOR COVARIANCE MATRIX
# ============================================================

K_obs <- kernel_function(
  x_obs,
  x_obs,
  sigma_f,
  ell
)

# Observation covariance includes independent noise
C_obs <- K_obs +
  sigma_n^2 * diag(length(x_obs)) +
  diag(1e-10, length(x_obs))


# 5. POSTERIOR CALCULATION
# ============================================================

# Cholesky decomposition
R <- chol(C_obs)

# Residuals from prior mean
residuals <- y_obs - beta_0

# Solve C_obs %*% alpha = residuals
alpha <- backsolve(
  R,
  forwardsolve(t(R), residuals)
)

# Covariance between prediction locations
# and observed input locations
K_star <- kernel_function(
  x,
  x_obs,
  sigma_f,
  ell
)

# Posterior mean
posterior_mean <- as.numeric(
  beta_0 + K_star %*% alpha
)

# Posterior variance using Cholesky factorization
V <- forwardsolve(
  t(R),
  t(K_star)
)

posterior_variance <- pmax(
  sigma_f^2 - colSums(V^2),
  0
)

posterior_sd <- sqrt(posterior_variance)

# 95% pointwise latent-function credible interval
posterior_lower <- posterior_mean -
  1.96 * posterior_sd

posterior_upper <- posterior_mean +
  1.96 * posterior_sd


# 6. PLOT CONFIGURATION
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


# 7. INITIALIZE PLOT
# ============================================================

plot(
  NA,
  xlim = c(0, 1),
  ylim = c(-2.5, 2.5),
  type = "n",
  axes = FALSE,
  ann = FALSE,
  frame.plot = FALSE
)


# 8. POSTERIOR CREDIBLE BAND
# ============================================================

polygon(
  c(x, rev(x)),
  c(posterior_lower, rev(posterior_upper)),
  col = adjustcolor(
    "#245E91",
    alpha.f = 0.14
  ),
  border = NA
)


# 9. POSTERIOR MEAN
# ============================================================

lines(
  x,
  posterior_mean,
  col = "#C17A36",
  lwd = 2.4,
  lty = 1
)


# 10. OBSERVED DATA
# ============================================================

points(
  x_obs,
  y_obs,
  pch = 21,
  bg = "white",
  col = "#13294B",
  cex = 1.25,
  lwd = 1.5
)


# 11. FULL BLACK FRAME
# ============================================================

box(
  col = "black",
  lwd = 2.2
)


# 12. MAJOR TICKS
# ============================================================

x_major <- seq(0, 1, by = 0.2)
x_minor <- setdiff(
  seq(0.1, 0.9, by = 0.1),
  x_major
)

y_major <- seq(-2, 2, by = 1)
y_minor <- setdiff(
  seq(-2.5, 2.5, by = 0.5),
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


# 13. MINOR TICKS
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


# 14. TITLE
# ============================================================

title(
  main = "Gaussian Process Posterior",
  line = 1.0,
  cex.main = 1.0,
  font.main = 2
)


# 15. AXIS ANNOTATIONS
# ============================================================

mtext(
  expression(paste("Input, ", italic(x))),
  side = 1,
  line = 2.0,
  cex = 1.0,
  font = 2
)

mtext(
  expression(paste("Function value, ", italic(f(x)))),
  side = 2,
  line = 2.2,
  cex = 1.0,
  font = 2
)


# 16. LEGEND
# ============================================================

legend(
  "topright",
  legend = c(
    "Posterior mean",
    "Observed data",
    "95% pointwise credible interval"
  ),
  col = c(
    "#C17A36",
    "#13294B",
    adjustcolor("#245E91", alpha.f = 0.35)
  ),
  lty = c(1, NA, NA),
  lwd = c(2.4, NA, NA),
  pch = c(NA, 21, 15),
  pt.bg = c(NA, "white", NA),
  pt.cex = 1.25,
  bty = "n",
  cex = 0.82,
  inset = 0.025,
  y.intersp = 1.1
)


# 17. RESTORE GRAPHICAL PARAMETERS
# ============================================================

par(old_par)

cat(
  "STAT 431 Final Project: Figure 2(c) displayed.\n"
)

}

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
grDevices::pdf(
  file = file.path("figures", "figure2c_gp_posterior.pdf"),
  width = 7.5,
  height = 5.0,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(
  draw_figure_2c(),
  finally = grDevices::dev.off()
)

# Also display the figure in the active RStudio graphics device.
draw_figure_2c()
cat("Exported figures/figure2c_gp_posterior.pdf\n")
