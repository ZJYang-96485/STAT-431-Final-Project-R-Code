# ============================================================
# STAT 431 FINAL PROJECT
# Appendix Figure D1: Repeated-input and duplicate audit
#
# Panel (a): Multiplicity of full predictor vectors
# Panel (b): Strength variation at repeated predictor vectors
#
# Base R graphics only
# ============================================================


# 1. LOAD DATA
# ============================================================

dat <- read.csv(
  file.path("data", "processed", "concrete_cleaned.csv"),
  stringsAsFactors = FALSE
)

predictor_vars <- c(
  "cement",
  "slag",
  "fly_ash",
  "water",
  "superplasticizer",
  "coarse_aggregate",
  "fine_aggregate",
  "age_days"
)

response_var <- "strength_mpa"

required_vars <- c(predictor_vars, response_var)

stopifnot(all(required_vars %in% names(dat)))

if (anyNA(dat[required_vars])) {
  stop("Missing values detected. Resolve them before this audit.")
}

X <- dat[predictor_vars]
y <- dat[[response_var]]

n_obs <- nrow(dat)


# 2. IDENTIFY UNIQUE PREDICTOR VECTORS
# ============================================================

input_key <- do.call(
  paste,
  c(
    lapply(
      X,
      function(z) sprintf("%.17g", as.numeric(z))
    ),
    sep = "\r"
  )
)

input_id <- match(input_key, unique(input_key))

group_sizes <- tabulate(
  input_id,
  nbins = length(unique(input_id))
)

n_unique_inputs <- length(group_sizes)

repeated_ids <- which(group_sizes > 1)

n_repeated_groups <- length(repeated_ids)

n_repeated_rows <- sum(group_sizes[group_sizes > 1])

n_extra_input_rows <- sum(duplicated(input_key))


# 3. EXACT DUPLICATE OBSERVATIONS
# ============================================================

n_exact_duplicates <- sum(
  duplicated(dat[required_vars])
)


# 4. WITHIN-GROUP RESPONSE VARIATION
# ============================================================

within_ranges <- vapply(
  repeated_ids,
  function(g) {
    y_group <- y[input_id == g]
    diff(range(y_group))
  },
  numeric(1)
)

ord <- order(within_ranges)

within_ranges <- within_ranges[ord]

median_range <- median(within_ranges)


# 5. FREQUENCY OF INPUT MULTIPLICITY
# ============================================================

max_mult <- max(group_sizes)

multiplicity_frequency <- tabulate(
  group_sizes,
  nbins = max_mult
)

positive_idx <- which(
  multiplicity_frequency > 0
)


# 6. COLORS
# ============================================================

navy <- "#13294B"
blue <- "#245E91"
orange <- "#C17A36"
bar_fill <- "#A9CBE3"
dark_gray <- "#333333"
black <- "#000000"


# 7. FIGURE DRAWING FUNCTION
# ============================================================

draw_audit_figure <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  par(
    mfrow = c(1, 2),
    
    family = "serif",
    ps = 12,
    
    mar = c(4.2, 4.3, 2.7, 0.9),
    oma = c(0, 0, 2.0, 0),
    
    mgp = c(2.15, 0.65, 0),
    tcl = -0.28,
    
    bg = "white",
    fg = black
  )
  
  
  # ----------------------------------------------------------
  # PANEL (a): PREDICTOR-VECTOR MULTIPLICITY
  # ----------------------------------------------------------
  
  y_ticks <- pretty(
    c(0, max(multiplicity_frequency) * 1.18),
    n = 5
  )
  
  y_ticks <- y_ticks[y_ticks >= 0]
  
  if (!any(y_ticks == 0)) {
    y_ticks <- c(0, y_ticks)
  }
  
  y_top <- max(y_ticks)
  
  plot(
    NA,
    
    xlim = c(0.5, max_mult + 0.5),
    ylim = c(0, y_top),
    
    axes = FALSE,
    xlab = "",
    ylab = "",
    main = "",
    
    xaxs = "i",
    yaxs = "i"
  )
  
  # Frequency bars
  for (i in seq_len(max_mult)) {
    
    rect(
      i - 0.34,
      0,
      i + 0.34,
      multiplicity_frequency[i],
      
      col = bar_fill,
      border = blue,
      lwd = 1.0
    )
  }
  
  # Frequency annotations
  text(
    positive_idx,
    multiplicity_frequency[positive_idx] +
      0.025 * y_top,
    
    labels = multiplicity_frequency[positive_idx],
    
    cex = 0.76,
    font = 2,
    col = dark_gray
  )
  
  x_major <- seq_len(max_mult)
  
  axis(
    1,
    at = x_major,
    labels = x_major,
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    cex.axis = 0.78,
    font = 2
  )
  
  axis(
    3,
    at = x_major,
    labels = FALSE,
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  if (max_mult > 1) {
    
    x_minor <- seq(
      1.5,
      max_mult - 0.5,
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
  
  axis(
    2,
    at = y_ticks,
    labels = format(y_ticks, trim = TRUE),
    las = 1,
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    cex.axis = 0.78,
    font = 2
  )
  
  axis(
    4,
    at = y_ticks,
    labels = FALSE,
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  y_minor <- head(y_ticks, -1) +
    diff(y_ticks) / 2
  
  if (length(y_minor) > 0) {
    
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
      at = y_minor,
      labels = FALSE,
      lwd = 0,
      lwd.ticks = 0.9,
      tcl = -0.14
    )
  }
  
  box(
    col = black,
    lwd = 1.2
  )
  
  mtext(
    "(a) Multiplicity of predictor vectors",
    side = 3,
    line = 0.9,
    font = 2,
    cex = 0.86
  )
  
  mtext(
    "Observations per predictor vector",
    side = 1,
    line = 2.3,
    font = 2,
    cex = 0.82
  )
  
  mtext(
    "Number of predictor vectors",
    side = 2,
    line = 2.7,
    font = 2,
    cex = 0.82
  )
  
  text(
    max_mult + 0.38,
    y_top * 0.94,
    
    labels = paste(
      "Exact duplicate rows:",
      format(n_exact_duplicates, big.mark = ",")
    ),
    
    adj = c(1, 1),
    cex = 0.70,
    col = dark_gray
  )
  
  
  # ----------------------------------------------------------
  # PANEL (b): RESPONSE VARIATION AT REPEATED INPUTS
  # ----------------------------------------------------------
  
  n_groups <- length(within_ranges)
  
  if (n_groups > 0) {
    
    range_max <- max(within_ranges)
    
    if (range_max == 0) {
      range_max <- 1
    }
    
    y2_ticks <- pretty(
      c(0, range_max * 1.18),
      n = 5
    )
    
    y2_ticks <- y2_ticks[y2_ticks >= 0]
    
    if (!any(y2_ticks == 0)) {
      y2_ticks <- c(0, y2_ticks)
    }
    
    y2_top <- max(y2_ticks)
    
    group_rank <- seq_len(n_groups)
    
    plot(
      NA,
      
      xlim = c(0.5, n_groups + 0.5),
      ylim = c(0, y2_top),
      
      axes = FALSE,
      xlab = "",
      ylab = "",
      main = "",
      
      xaxs = "i",
      yaxs = "i"
    )
    
    # Vertical stems
    segments(
      group_rank,
      0,
      group_rank,
      within_ranges,
      
      col = adjustcolor(blue, alpha.f = 0.45),
      lwd = 1.2
    )
    
    # Median range line
    abline(
      h = median_range,
      col = orange,
      lty = 2,
      lwd = 1.8
    )
    
    # Repeated-input observations
    points(
      group_rank,
      within_ranges,
      
      pch = 21,
      bg = bar_fill,
      col = navy,
      cex = 0.85,
      lwd = 1.0
    )
    
    
    # 1. MEDIAN RANGE: UPPER LEFT
    # --------------------------------------------------------
    
    text(
      x = 1.2,
      y = y2_top * 0.96,
      
      labels = sprintf(
        "Median range = %.2f MPa",
        median_range
      ),
      
      adj = c(0, 1),
      cex = 0.70,
      col = dark_gray
    )
    
    
    # 2. MAXIMUM RANGE: UPPER MIDDLE
    # --------------------------------------------------------
    
    max_idx <- which.max(within_ranges)
    
    max_x <- group_rank[max_idx]
    max_y <- within_ranges[max_idx]
    
    label_x <- max(1.2, max_x - 7)
    
    label_y <- min(
      y2_top - 2,
      max_y + 4
    )
    
    text(
      x = label_x,
      y = label_y,
      
      labels = sprintf(
        "Maximum range = %.1f MPa",
        max_y
      ),
      
      adj = c(0, 0.5),
      cex = 0.72,
      font = 2,
      col = orange
    )
    
    
    # 3. DIAGONAL LEADER ARROW
    # --------------------------------------------------------
    
    arrows(
      x0 = max_x - 1.5,
      y0 = label_y - 0.8,
      
      x1 = max_x - 0.12,
      y1 = max_y + 0.5,
      
      length = 0.10,
      angle = 25,
      code = 2,
      
      col = orange,
      lwd = 1.3
    )
    
    
    # X-AXIS
    x_ticks <- unique(
      round(
        seq(
          1,
          n_groups,
          length.out = min(5, n_groups)
        )
      )
    )
    
    axis(
      1,
      at = x_ticks,
      labels = x_ticks,
      lwd = 0,
      lwd.ticks = 1.1,
      tcl = -0.28,
      cex.axis = 0.78,
      font = 2
    )
    
    axis(
      3,
      at = x_ticks,
      labels = FALSE,
      lwd = 0,
      lwd.ticks = 1.1,
      tcl = -0.28
    )
    
    
    # Y-AXIS
    axis(
      2,
      at = y2_ticks,
      labels = format(y2_ticks, trim = TRUE),
      las = 1,
      lwd = 0,
      lwd.ticks = 1.1,
      tcl = -0.28,
      cex.axis = 0.78,
      font = 2
    )
    
    axis(
      4,
      at = y2_ticks,
      labels = FALSE,
      lwd = 0,
      lwd.ticks = 1.1,
      tcl = -0.28
    )
    
    y2_minor <- head(y2_ticks, -1) +
      diff(y2_ticks) / 2
    
    if (length(y2_minor) > 0) {
      
      axis(
        2,
        at = y2_minor,
        labels = FALSE,
        lwd = 0,
        lwd.ticks = 0.9,
        tcl = -0.14
      )
      
      axis(
        4,
        at = y2_minor,
        labels = FALSE,
        lwd = 0,
        lwd.ticks = 0.9,
        tcl = -0.14
      )
    }
    
    
    # FRAME
    box(
      col = black,
      lwd = 1.2
    )
    
    
    # PANEL TITLE AND AXIS LABELS
    mtext(
      "(b) Strength variation at repeated inputs",
      side = 3,
      line = 0.9,
      font = 2,
      cex = 0.86
    )
    
    mtext(
      "Repeated input groups (ordered)",
      side = 1,
      line = 2.3,
      font = 2,
      cex = 0.82
    )
    
    mtext(
      "Within-group strength range (MPa)",
      side = 2,
      line = 2.7,
      font = 2,
      cex = 0.82
    )
    
  } else {
    
    plot.new()
    
    text(
      0.5,
      0.5,
      "No repeated predictor vectors detected",
      family = "serif",
      cex = 0.9
    )
  }
  
  
  # OVERALL TITLE
  mtext(
    "Repeated-input audit of the concrete dataset",
    side = 3,
    outer = TRUE,
    line = 0.55,
    font = 2,
    cex = 1.0
  )
}


# 8. DISPLAY FIGURE
# ============================================================

draw_audit_figure()


# 9. EXPORT PDF
# ============================================================

dir.create(
  "figures",
  recursive = TRUE,
  showWarnings = FALSE
)

pdf(
  "figures/figureD1_repeated_input_audit.pdf",
  width = 7.5,
  height = 4.6,
  family = "serif",
  useDingbats = FALSE
)

draw_audit_figure()

dev.off()


# 10. PRINT AUDIT SUMMARY
# ============================================================

multiplicity_table <- data.frame(
  observations_per_input = seq_len(max_mult),
  number_of_unique_inputs = multiplicity_frequency
)

cat("\n========================================\n")
cat("APPENDIX FIGURE D1: INPUT AUDIT\n")
cat("========================================\n\n")

cat("Total observations:", n_obs, "\n")
cat("Unique eight-dimensional inputs:", n_unique_inputs, "\n")
cat("Repeated input groups:", n_repeated_groups, "\n")
cat("Rows belonging to repeated input groups:", n_repeated_rows, "\n")
cat("Excess rows with repeated inputs:", n_extra_input_rows, "\n")
cat("Exact duplicate observations:", n_exact_duplicates, "\n")
cat("Median within-group strength range:",
    round(median_range, 4), "MPa\n")
cat("Maximum within-group strength range:",
    round(max(within_ranges), 4), "MPa\n\n")

cat("Input multiplicity distribution:\n")
print(multiplicity_table)

cat("\nWithin-group strength ranges:\n")

print(
  data.frame(
    group_rank = seq_along(within_ranges),
    strength_range_mpa = round(within_ranges, 4)
  )
)

cat("\nAppendix Figure D1 exported successfully.\n")
