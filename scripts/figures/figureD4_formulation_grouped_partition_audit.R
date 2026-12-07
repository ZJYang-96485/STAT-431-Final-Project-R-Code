# ============================================================
# STAT 431 FINAL PROJECT
# Appendix Figure D4:
# Formulation-Grouped Development/Test Partition Audit
#
# Panel (a): Formulation allocation by group size
# Panel (b): Observation allocation by group size
#
# 80% development / 20% held-out test
# Grouping: Seven mixture constituents
# Random seed: 431
#
# Base R graphics only
# ============================================================


# 1. LOAD DATA
# ============================================================

dat <- read.csv(
  file.path("data", "processed", "concrete_cleaned.csv"),
  stringsAsFactors = FALSE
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

required_vars <- c(
  mixture_vars,
  "age_days",
  "strength_mpa"
)

stopifnot(all(required_vars %in% names(dat)))

if (anyNA(dat[required_vars])) {
  stop("Missing values detected.")
}

n_obs <- nrow(dat)


# 2. IDENTIFY UNIQUE FORMULATIONS
# ============================================================

# Formulation identity is based on seven constituents.
# Curing age is excluded intentionally.

formulation_key <- do.call(
  paste,
  c(
    lapply(
      dat[mixture_vars],
      function(z) sprintf("%.17g", as.numeric(z))
    ),
    sep = "\r"
  )
)

formulation_id <- match(
  formulation_key,
  unique(formulation_key)
)

n_formulations <- length(
  unique(formulation_id)
)

formulation_size <- tabulate(
  formulation_id,
  nbins = n_formulations
)


# 3. REPRODUCIBLE GROUPED PARTITION
# ============================================================

set.seed(431)

test_fraction <- 0.20

n_test_groups <- round(
  test_fraction * n_formulations
)

test_group_ids <- sample.int(
  n = n_formulations,
  size = n_test_groups,
  replace = FALSE
)

partition_by_group <- rep(
  "Development",
  n_formulations
)

partition_by_group[test_group_ids] <- "Test"

# Assign every observation using its formulation ID
row_partition <- partition_by_group[formulation_id]


# 4. PARTITION INTEGRITY CHECKS
# ============================================================

development_rows <- which(
  row_partition == "Development"
)

test_rows <- which(
  row_partition == "Test"
)

development_groups <- which(
  partition_by_group == "Development"
)

test_groups <- which(
  partition_by_group == "Test"
)

n_dev_groups <- length(development_groups)
n_test_groups_actual <- length(test_groups)

n_dev_obs <- length(development_rows)
n_test_obs <- length(test_rows)

# Check complete observation allocation
stopifnot(
  n_dev_obs + n_test_obs == n_obs
)

# Check complete formulation allocation
stopifnot(
  n_dev_groups + n_test_groups_actual ==
    n_formulations
)

# Check no formulation overlap
shared_formulations <- intersect(
  unique(formulation_key[development_rows]),
  unique(formulation_key[test_rows])
)

stopifnot(
  length(shared_formulations) == 0
)

# Every formulation must belong to exactly one partition
stopifnot(
  all(
    vapply(
      seq_len(n_formulations),
      function(g) {
        length(unique(
          row_partition[formulation_id == g]
        )) == 1
      },
      logical(1)
    )
  )
)


# 5. FORMULATION-SIZE DISTRIBUTION
# ============================================================

size_levels <- sort(
  unique(formulation_size)
)

n_sizes <- length(size_levels)

dev_group_count <- vapply(
  size_levels,
  
  function(s) {
    sum(
      formulation_size == s &
        partition_by_group == "Development"
    )
  },
  
  numeric(1)
)

test_group_count <- vapply(
  size_levels,
  
  function(s) {
    sum(
      formulation_size == s &
        partition_by_group == "Test"
    )
  },
  
  numeric(1)
)


# 6. OBSERVATION COUNTS BY FORMULATION SIZE
# ============================================================

dev_observation_count <- vapply(
  size_levels,
  
  function(s) {
    sum(
      formulation_size[
        formulation_size == s &
          partition_by_group == "Development"
      ]
    )
  },
  
  numeric(1)
)

test_observation_count <- vapply(
  size_levels,
  
  function(s) {
    sum(
      formulation_size[
        formulation_size == s &
          partition_by_group == "Test"
      ]
    )
  },
  
  numeric(1)
)


# 7. SUMMARY STATISTICS
# ============================================================

dev_group_percentage <- (
  100 * n_dev_groups / n_formulations
)

test_group_percentage <- (
  100 * n_test_groups_actual / n_formulations
)

dev_obs_percentage <- (
  100 * n_dev_obs / n_obs
)

test_obs_percentage <- (
  100 * n_test_obs / n_obs
)


# 8. COLORS
# ============================================================

navy <- "#13294B"
blue <- "#245E91"
orange <- "#C17A36"

bar_fill_dev <- "#A9CBE3"
bar_fill_test <- "#E7B77F"

dark_gray <- "#333333"
black <- "#000000"


# 9. FIGURE DRAWING FUNCTION
# ============================================================

draw_figure_D4 <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  par(
    mfrow = c(1, 2),
    
    family = "serif",
    ps = 12,
    
    mar = c(4.5, 4.2, 3.0, 0.8),
    oma = c(2.0, 0, 2.0, 0),
    
    mgp = c(2.15, 0.65, 0),
    tcl = -0.28,
    
    bg = "white",
    fg = black
  )
  
  
  # ----------------------------------------------------------
  # PANEL (a): FORMULATIONS BY GROUP SIZE
  # ----------------------------------------------------------
  
  max_count_a <- max(
    c(dev_group_count, test_group_count)
  )
  
  y_ticks_a <- pretty(
    c(0, max_count_a * 1.20),
    n = 5
  )
  
  y_top_a <- max(y_ticks_a)
  
  plot(
    NA,
    
    xlim = c(0.5, n_sizes + 0.5),
    ylim = c(0, y_top_a),
    
    type = "n",
    axes = FALSE,
    
    xlab = "",
    ylab = "",
    main = "",
    
    xaxs = "i",
    yaxs = "i"
  )
  
  
  # Development and test bars
  for (j in seq_len(n_sizes)) {
    
    rect(
      j - 0.36,
      0,
      j - 0.04,
      dev_group_count[j],
      
      col = bar_fill_dev,
      border = blue,
      lwd = 1.0
    )
    
    rect(
      j + 0.04,
      0,
      j + 0.36,
      test_group_count[j],
      
      col = bar_fill_test,
      border = orange,
      lwd = 1.0
    )
  }
  
  
  # Frequency annotations
  for (j in seq_len(n_sizes)) {
    
    if (dev_group_count[j] > 0) {
      text(
        j - 0.20,
        dev_group_count[j] + 0.025 * y_top_a,
        
        labels = dev_group_count[j],
        
        cex = 0.62,
        font = 2,
        col = dark_gray
      )
    }
    
    if (test_group_count[j] > 0) {
      text(
        j + 0.20,
        test_group_count[j] + 0.025 * y_top_a,
        
        labels = test_group_count[j],
        
        cex = 0.62,
        font = 2,
        col = dark_gray
      )
    }
  }
  
  
  # X-axis
  axis(
    1,
    at = seq_len(n_sizes),
    labels = size_levels,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.76,
    font = 2
  )
  
  axis(
    3,
    at = seq_len(n_sizes),
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  if (n_sizes > 1) {
    
    x_minor <- seq(
      1.5,
      n_sizes - 0.5,
      by = 1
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
      at = x_minor,
      labels = FALSE,
      lwd = 0,
      lwd.ticks = 0.9,
      tcl = -0.14
    )
  }
  
  
  # Y-axis
  axis(
    2,
    at = y_ticks_a,
    labels = format(
      y_ticks_a,
      big.mark = ",",
      trim = TRUE
    ),
    
    las = 1,
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.76,
    font = 2
  )
  
  axis(
    4,
    at = y_ticks_a,
    labels = FALSE,
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  
  # Frame
  box(
    col = black,
    lwd = 1.2
  )
  
  
  # Panel title
  mtext(
    "(a) Formulation allocation",
    side = 3,
    line = 0.9,
    font = 2,
    cex = 0.88
  )
  
  # Axis labels
  mtext(
    "Observations per formulation",
    side = 1,
    line = 2.3,
    font = 2,
    cex = 0.78
  )
  
  mtext(
    "Number of formulations",
    side = 2,
    line = 2.6,
    font = 2,
    cex = 0.78
  )
  
  
  # Legend
  legend(
    "topright",
    
    legend = c(
      "Development",
      "Held-out test"
    ),
    
    fill = c(
      bar_fill_dev,
      bar_fill_test
    ),
    
    border = c(
      blue,
      orange
    ),
    
    bty = "n",
    horiz = TRUE,
    cex = 0.64,
    inset = 0.01
  )
  
  
  # ----------------------------------------------------------
  # PANEL (b): OBSERVATIONS BY GROUP SIZE
  # ----------------------------------------------------------
  
  max_count_b <- max(
    c(
      dev_observation_count,
      test_observation_count
    )
  )
  
  y_ticks_b <- pretty(
    c(0, max_count_b * 1.20),
    n = 5
  )
  
  y_top_b <- max(y_ticks_b)
  
  plot(
    NA,
    
    xlim = c(0.5, n_sizes + 0.5),
    ylim = c(0, y_top_b),
    
    type = "n",
    axes = FALSE,
    
    xlab = "",
    ylab = "",
    main = "",
    
    xaxs = "i",
    yaxs = "i"
  )
  
  
  # Development and test observation bars
  for (j in seq_len(n_sizes)) {
    
    rect(
      j - 0.36,
      0,
      j - 0.04,
      dev_observation_count[j],
      
      col = bar_fill_dev,
      border = blue,
      lwd = 1.0
    )
    
    rect(
      j + 0.04,
      0,
      j + 0.36,
      test_observation_count[j],
      
      col = bar_fill_test,
      border = orange,
      lwd = 1.0
    )
  }
  
  
  # Observation count annotations
  for (j in seq_len(n_sizes)) {
    
    if (dev_observation_count[j] > 0) {
      text(
        j - 0.20,
        dev_observation_count[j] + 0.025 * y_top_b,
        
        labels = dev_observation_count[j],
        
        cex = 0.62,
        font = 2,
        col = dark_gray
      )
    }
    
    if (test_observation_count[j] > 0) {
      text(
        j + 0.20,
        test_observation_count[j] + 0.025 * y_top_b,
        
        labels = test_observation_count[j],
        
        cex = 0.62,
        font = 2,
        col = dark_gray
      )
    }
  }
  
  
  # X-axis
  axis(
    1,
    at = seq_len(n_sizes),
    labels = size_levels,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.76,
    font = 2
  )
  
  axis(
    3,
    at = seq_len(n_sizes),
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  if (n_sizes > 1) {
    
    x_minor <- seq(
      1.5,
      n_sizes - 0.5,
      by = 1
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
      at = x_minor,
      labels = FALSE,
      lwd = 0,
      lwd.ticks = 0.9,
      tcl = -0.14
    )
  }
  
  
  # Y-axis
  axis(
    2,
    at = y_ticks_b,
    labels = format(
      y_ticks_b,
      big.mark = ",",
      trim = TRUE
    ),
    
    las = 1,
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.76,
    font = 2
  )
  
  axis(
    4,
    at = y_ticks_b,
    labels = FALSE,
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  
  # Frame
  box(
    col = black,
    lwd = 1.2
  )
  
  
  # Panel title
  mtext(
    "(b) Observation allocation",
    side = 3,
    line = 0.9,
    font = 2,
    cex = 0.88
  )
  
  # Axis labels
  mtext(
    "Observations per formulation",
    side = 1,
    line = 2.3,
    font = 2,
    cex = 0.78
  )
  
  mtext(
    "Number of observations",
    side = 2,
    line = 2.6,
    font = 2,
    cex = 0.78
  )
  
  # Overall title
  mtext(
    "Formulation-grouped development/test partition audit",
    side = 3,
    outer = TRUE,
    line = 0.55,
    font = 2,
    cex = 0.95
  )
  
  # Partition integrity statement
  mtext(
    sprintf(
      "80/20 split by formulations | Shared formulations = %d",
      length(shared_formulations)
    ),
    
    side = 1,
    outer = TRUE,
    line = 0.35,
    
    font = 2,
    cex = 0.72,
    col = navy
  )
}


# 10. DISPLAY FIGURE
# ============================================================

draw_figure_D4()


# 11. EXPORT PDF
# ============================================================

dir.create(
  "figures",
  recursive = TRUE,
  showWarnings = FALSE
)

pdf(
  "figures/figureD4_grouped_partition_audit.pdf",
  width = 7.5,
  height = 4.8,
  family = "serif",
  useDingbats = FALSE
)

draw_figure_D4()

dev.off()


# 12. EXPORT PROVISIONAL PARTITIONED DATASETS
# ============================================================

dir.create(
  "results/data",
  recursive = TRUE,
  showWarnings = FALSE
)

dat$original_row_index <- seq_len(n_obs)
dat$formulation_id <- formulation_id
dat$partition <- row_partition

write.csv(
  dat[development_rows, ],
  "results/data/concrete_development_provisional.csv",
  row.names = FALSE
)

write.csv(
  dat[test_rows, ],
  "results/data/concrete_test_provisional.csv",
  row.names = FALSE
)


# 13. EXPORT PARTITION ASSIGNMENTS
# ============================================================

dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

group_assignment <- data.frame(
  formulation_id = seq_len(n_formulations),
  observations = formulation_size,
  partition = partition_by_group
)

write.csv(
  group_assignment,
  "results/tables/formulation_partition_assignment.csv",
  row.names = FALSE
)


# 14. PRINT FINAL AUDIT
# ============================================================

cat("\n========================================\n")
cat("APPENDIX FIGURE D4: PARTITION AUDIT\n")
cat("========================================\n\n")

cat("Original observations:", n_obs, "\n")
cat("Unique formulations:", n_formulations, "\n")

cat("\nDevelopment set:\n")
cat("Formulations:", n_dev_groups, "\n")
cat("Observations:", n_dev_obs, "\n")
cat("Formulation percentage:",
    round(dev_group_percentage, 2), "%\n")
cat("Observation percentage:",
    round(dev_obs_percentage, 2), "%\n")

cat("\nHeld-out test set:\n")
cat("Formulations:", n_test_groups_actual, "\n")
cat("Observations:", n_test_obs, "\n")
cat("Formulation percentage:",
    round(test_group_percentage, 2), "%\n")
cat("Observation percentage:",
    round(test_obs_percentage, 2), "%\n")

cat("\nShared formulations:",
    length(shared_formulations), "\n")

cat("\nGroup-size allocation:\n")

print(
  data.frame(
    observations_per_formulation = size_levels,
    development_formulations = dev_group_count,
    test_formulations = test_group_count,
    development_observations = dev_observation_count,
    test_observations = test_observation_count
  )
)

cat("\nPartition integrity checks passed.\n")
cat("All original observations retained.\n")
cat("Random seed: 431\n")
cat("Figure D4 exported successfully.\n")


# ============================================================
# STAT 431 FINAL PROJECT
