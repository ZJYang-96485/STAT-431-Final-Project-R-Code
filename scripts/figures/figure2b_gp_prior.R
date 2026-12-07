# ============================================================
# Figure 2(b): Gaussian Process Prior
# Standalone, reproducible figure script.
# Run from the STAT 431 project root.
# Output: figures/figure2b_gp_prior.pdf
# ============================================================


draw_figure_2b <- function() {
# ============================================================
# STAT 431 FINAL PROJECT
# Figure 2(b): Gaussian Process Prior
#
# Gaussian Process Regression
# Six sample functions from a squared-exponential GP prior
#
# Output: RStudio Plots pane and a standalone PDF in figures/
# ============================================================


# 1. MODEL PARAMETERS
# ============================================================

set.seed(431)

n_grid <- 400
n_paths <- 6

x <- seq(0, 1, length.out = n_grid)

beta_0 <- 0
sigma_f <- 1
ell <- 0.20

# Squared-exponential covariance kernel
kernel_function <- function(x1, x2, sigma_f, ell) {
  
  sigma_f^2 * exp(
    -0.5 * ((outer(x1, x2, "-")) / ell)^2
  )
}


# 2. CONSTRUCT PRIOR COVARIANCE MATRIX
# ============================================================

K <- kernel_function(
  x,
  x,
  sigma_f = sigma_f,
  ell = ell
)

# Small numerical jitter for stable Cholesky decomposition
K <- K + diag(1e-10, n_grid)

# Cholesky factorization
L <- t(chol(K))


# 3. GENERATE PRIOR SAMPLE FUNCTIONS
# ============================================================

Z <- matrix(
  rnorm(n_grid * n_paths),
  nrow = n_grid,
  ncol = n_paths
)

# Each column is one sample function
sample_paths <- beta_0 + L %*% Z

# Prior pointwise 95% interval
prior_lower <- beta_0 - 1.96 * sigma_f
prior_upper <- beta_0 + 1.96 * sigma_f

prior_mean <- rep(beta_0, n_grid)


# 4. PLOT CONFIGURATION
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


# 5. INITIALIZE PLOT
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


# 6. DRAW PRIOR CREDIBLE BAND
# ============================================================

polygon(
  c(x, rev(x)),
  c(
    rep(prior_lower, n_grid),
    rep(prior_upper, n_grid)
  ),
  col = adjustcolor(
    "#245E91",
    alpha.f = 0.10
  ),
  border = NA
)


# 7. DRAW PRIOR SAMPLE FUNCTIONS
# ============================================================

for (i in 1:n_paths) {
  
  lines(
    x,
    sample_paths[, i],
    col = adjustcolor(
      "#245E91",
      alpha.f = 0.75
    ),
    lwd = 1.8,
    lty = 1
  )
}


# 8. DRAW PRIOR MEAN
# ============================================================

lines(
  x,
  prior_mean,
  col = "#C17A36",
  lwd = 2.2,
  lty = 2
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
  main = "Gaussian Process Prior",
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
  expression(paste("Function value, ", italic(f(x)))),
  side = 2,
  line = 2.2,
  cex = 1.0,
  font = 2
)


legend(
  x = 0.02,
  y = 2.35,
  legend = c(
    "Prior sample functions",
    "Prior mean",
    "95% pointwise interval"
  ),
  col = c(
    "#245E91",
    "#C17A36",
    adjustcolor("#245E91", alpha.f = 0.35)
  ),
  lty = c(1, 2, NA),
  lwd = c(1.8, 2.2, NA),
  pch = c(NA, NA, 15),
  pt.cex = 1.5,
  bty = "n",
  cex = 0.82,
  xjust = 0,
  yjust = 1,
  y.intersp = 1.1
)


# 15. RESTORE GRAPHICAL PARAMETERS
# ============================================================

par(old_par)

cat(
  "STAT 431 Final Project: Figure 2(b) displayed.\n"
)

}

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
grDevices::pdf(
  file = file.path("figures", "figure2b_gp_prior.pdf"),
  width = 7.5,
  height = 5.0,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(
  draw_figure_2b(),
  finally = grDevices::dev.off()
)

# Also display the figure in the active RStudio graphics device.
draw_figure_2b()
cat("Exported figures/figure2b_gp_prior.pdf\n")
