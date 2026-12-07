# ============================================================
# Figure 4(d): Observations per Mixture Formulation
# Standalone, reproducible figure script.
# Run from the STAT 431 project root.
# Output: figures/figure4d_formulation_frequency.pdf
# ============================================================

dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)
draw_figure_4d <- function() {
# ============================================================
# STAT 431 FINAL PROJECT
# Figure 4(d): Distribution of Observations per Formulation
#
# Base R only
# Publication-style formatting
# ============================================================


# 1. LOAD DATA
# ============================================================

dat <- read.csv(
  file.path("data", "processed", "concrete_cleaned.csv")
)

mixture_vars <- c(
  "cement",
  "slag",
  "fly_ash",
  "water",
  "superplasticizer",
  "coarse_aggregate",
  "fine_aggregate"
)


# 2. IDENTIFY UNIQUE MIXTURE FORMULATIONS
# ============================================================

# Formulation identity uses seven constituents.
# Curing age is intentionally excluded.

mixture_key <- do.call(
  paste,
  c(dat[mixture_vars], sep = "\r")
)

mixture_id <- match(
  mixture_key,
  unique(mixture_key)
)

group_sizes <- as.integer(
  table(mixture_id)
)

n_formulations <- length(group_sizes)

n_singletons <- sum(group_sizes == 1)

n_repeated <- sum(group_sizes > 1)

max_group_size <- max(group_sizes)


# 3. FREQUENCY DISTRIBUTION
# ============================================================

group_counts <- tabulate(
  group_sizes,
  nbins = max_group_size
)

group_frequency <- data.frame(
  observations_per_formulation = seq_len(max_group_size),
  number_of_formulations = group_counts
)

write.csv(
  group_frequency,
  file.path(
    "results",
    "tables",
    "formulation_frequency.csv"
  ),
  row.names = FALSE
)


# 4. COLOR PALETTE
# ============================================================

navy <- "#13294B"
blue <- "#245E91"
orange <- "#C17A36"
dark_gray <- "#333333"
black <- "#000000"

bar_fill <- "#B8D5EA"


# 5. GRAPHICS SETTINGS
# ============================================================

old_par <- par(no.readonly = TRUE)

par(
  family = "serif",
  ps = 12,
  
  mar = c(4.0, 4.2, 2.7, 1.0),
  mgp = c(2.15, 0.65, 0),
  
  xaxs = "i",
  yaxs = "i",
  
  tcl = -0.28,
  
  bg = "white",
  fg = black,
  
  cex = 1
)


# 6. PLOT REGION
# ============================================================

y_max <- max(group_counts) * 1.20

y_major <- pretty(
  c(0, y_max),
  n = 5
)

y_major <- y_major[y_major >= 0]

y_max <- max(y_major) * 1.04

plot(
  NA,
  
  xlim = c(0.5, max_group_size + 0.5),
  ylim = c(0, y_max),
  
  type = "n",
  axes = FALSE,
  
  xlab = "",
  ylab = "",
  main = "",
  
  xaxs = "i",
  yaxs = "i"
)


# 7. DRAW FREQUENCY BARS
# ============================================================

for (i in seq_len(max_group_size)) {
  
  rect(
    xleft = i - 0.36,
    ybottom = 0,
    xright = i + 0.36,
    ytop = group_counts[i],
    
    col = bar_fill,
    border = blue,
    lwd = 1.1
  )
}


# ============================================================
# 8. COUNT ANNOTATIONS
# ============================================================

# Annotate only nonzero frequencies
positive_idx <- which(group_counts > 0)

text(
  x = positive_idx,
  y = group_counts[positive_idx] + 0.025 * y_max,
  
  labels = format(
    group_counts[positive_idx],
    big.mark = ","
  ),
  
  cex = 0.79,
  font = 2,
  col = dark_gray
)


# 9. X-AXIS MAJOR AND MINOR TICKS
# ============================================================

x_major <- seq_len(max_group_size)

x_minor <- seq(
  1.5,
  max_group_size - 0.5,
  by = 1
)

axis(
  1,
  at = x_major,
  labels = x_major,
  
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28,
  
  cex.axis = 0.82,
  font = 2
)

axis(
  1,
  at = x_minor,
  labels = FALSE,
  
  lwd = 0,
  lwd.ticks = 0.9,
  tcl = -0.14
)

axis(
  3,
  at = x_major,
  labels = FALSE,
  
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28
)

axis(
  3,
  at = x_minor,
  labels = FALSE,
  
  lwd = 0,
  lwd.ticks = 0.9,
  tcl = -0.14
)


# 10. Y-AXIS MAJOR AND MINOR TICKS
# ============================================================

axis(
  2,
  at = y_major,
  labels = format(
    y_major,
    big.mark = ",",
    trim = TRUE
  ),
  
  las = 1,
  
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28,
  
  cex.axis = 0.80,
  font = 2
)

# Minor ticks halfway between major ticks
y_step <- if (length(y_major) > 1) {
  diff(y_major)[1]
} else {
  1
}

y_minor <- seq(
  0,
  max(y_major),
  by = y_step / 2
)

y_minor <- y_minor[
  !sapply(
    y_minor,
    function(v) any(abs(v - y_major) < 1e-8)
  )
]

axis(
  2,
  at = y_minor,
  labels = FALSE,
  
  lwd = 0,
  lwd.ticks = 0.9,
  tcl = -0.14
)

axis(
  4,
  at = y_major,
  labels = FALSE,
  
  lwd = 0,
  lwd.ticks = 1.1,
  tcl = -0.28
)

axis(
  4,
  at = y_minor,
  labels = FALSE,
  
  lwd = 0,
  lwd.ticks = 0.9,
  tcl = -0.14
)


# 11. FOUR-SIDED BLACK FRAME
# ============================================================

box(
  col = black,
  lwd = 1.25
)


# 12. TITLE AND AXIS LABELS
# ============================================================

mtext(
  "(d) Observations per mixture formulation",
  side = 3,
  line = 1.0,
  font = 2,
  cex = 1.0,
  col = black
)

mtext(
  "Number of observations per formulation",
  side = 1,
  line = 2.15,
  font = 2,
  cex = 0.92
)

mtext(
  "Number of formulations",
  side = 2,
  line = 2.35,
  font = 2,
  cex = 0.92
)


# 13. RESTORE GRAPHICS PARAMETERS
# ============================================================

par(old_par)


# 14. PRINT RESULTS
# ============================================================

cat("\n========================================\n")
cat("STAT 431 FINAL PROJECT\n")
cat("FIGURE 4(d): FORMULATION FREQUENCY\n")
cat("========================================\n\n")

cat("Total observations:", nrow(dat), "\n")
cat("Unique formulations:", n_formulations, "\n")
cat("Single-observation formulations:", n_singletons, "\n")
cat("Repeated formulations:", n_repeated, "\n")
cat("Maximum observations per formulation:",
    max_group_size, "\n\n")

print(group_frequency)

cat("\nFigure 4(d) displayed successfully.\n")

}

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
grDevices::pdf(
  file = file.path("figures", "figure4d_formulation_frequency.pdf"),
  width = 7.5,
  height = 5.0,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(
  draw_figure_4d(),
  finally = grDevices::dev.off()
)

# Also display the figure in the active RStudio graphics device.
draw_figure_4d()
cat("Exported figures/figure4d_formulation_frequency.pdf\n")
