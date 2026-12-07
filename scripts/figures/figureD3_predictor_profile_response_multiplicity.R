# ============================================================
# STAT 431 FINAL PROJECT
# Appendix Figure D3
# Predictor Profile and Response Multiplicity
#
# Panel (a): Standardized eight-dimensional input profile
# Panel (b): Response multiplicity and strength discrepancy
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

required_vars <- c(
  predictor_vars,
  "strength_mpa"
)

stopifnot(all(required_vars %in% names(dat)))

if (anyNA(dat[required_vars])) {
  stop("Missing values detected.")
}

y <- dat$strength_mpa


# 2. IDENTIFY REPEATED INPUT GROUPS
# ============================================================

input_key <- do.call(
  paste,
  c(
    lapply(
      dat[predictor_vars],
      function(z) sprintf("%.17g", as.numeric(z))
    ),
    sep = "\r"
  )
)

input_id <- match(
  input_key,
  unique(input_key)
)

group_sizes <- tabulate(
  input_id,
  nbins = length(unique(input_id))
)

repeated_ids <- which(group_sizes > 1)

within_ranges <- vapply(
  repeated_ids,
  function(g) {
    diff(range(y[input_id == g]))
  },
  numeric(1)
)

ord <- order(within_ranges)

group_order <- repeated_ids[ord]
ordered_ranges <- within_ranges[ord]

# Correct maximum-range group selection
max_rank <- which.max(ordered_ranges)

max_input_id <- group_order[max_rank]

max_rows <- which(
  input_id == max_input_id
)


# 3. IDENTIFY EXACT DUPLICATE RECORDS
# ============================================================

record_key <- do.call(
  paste,
  c(
    lapply(
      dat[required_vars],
      function(z) sprintf("%.17g", as.numeric(z))
    ),
    sep = "\r"
  )
)

duplicate_flag <- duplicated(record_key)


# 4. SUMMARIZE DISTINCT RESPONSE RECORDS
# ============================================================

unique_record_keys <- unique(
  record_key[max_rows]
)

response_summary <- do.call(
  rbind,
  
  lapply(
    unique_record_keys,
    
    function(k) {
      
      idx <- max_rows[
        record_key[max_rows] == k
      ]
      
      data.frame(
        strength = y[idx[1]],
        n_rows = length(idx),
        duplicate_copies = length(idx) - 1,
        original_rows = paste(
          sort(idx),
          collapse = ", "
        )
      )
    }
  )
)

response_summary <- response_summary[
  order(response_summary$strength),
]

rownames(response_summary) <- NULL


# 5. CALCULATE RESPONSE STATISTICS
# ============================================================

n_records <- length(max_rows)

n_distinct <- nrow(response_summary)

n_duplicate_copies <- sum(
  response_summary$duplicate_copies
)

min_strength <- min(response_summary$strength)
max_strength <- max(response_summary$strength)

strength_range <- max_strength - min_strength

unique_mean <- mean(
  response_summary$strength
)


# 6. CALCULATE STANDARDIZED PREDICTOR PROFILE
# ============================================================

raw_values <- vapply(
  predictor_vars,
  function(v) as.numeric(dat[[v]][max_rows[1]]),
  numeric(1)
)

data_means <- vapply(
  predictor_vars,
  function(v) mean(dat[[v]]),
  numeric(1)
)

data_sds <- vapply(
  predictor_vars,
  function(v) sd(dat[[v]]),
  numeric(1)
)

if (any(data_sds == 0)) {
  stop("A predictor has zero standard deviation.")
}

z_values <- (raw_values - data_means) / data_sds

variable_labels <- c(
  "Cement",
  "Blast furnace slag",
  "Fly ash",
  "Water",
  "Superplasticizer",
  "Coarse aggregate",
  "Fine aggregate",
  "Curing age"
)

variable_units <- c(
  "kg/m3",
  "kg/m3",
  "kg/m3",
  "kg/m3",
  "kg/m3",
  "kg/m3",
  "kg/m3",
  "days"
)

raw_labels <- sprintf(
  "%.1f %s",
  raw_values,
  variable_units
)


# 7. COLORS
# ============================================================

navy <- "#13294B"
blue <- "#245E91"
orange <- "#C17A36"
bar_fill <- "#A9CBE3"
dark_gray <- "#333333"
black <- "#000000"


# 8. FIGURE DRAWING FUNCTION
# ============================================================

draw_figure_D3 <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  layout(
    matrix(c(1, 2), nrow = 1),
    widths = c(1.45, 1.0)
  )
  
  par(
    family = "serif",
    ps = 12,
    bg = "white",
    fg = black,
    tcl = -0.28,
    mgp = c(2.1, 0.65, 0),
    oma = c(0, 0, 2.2, 0)
  )
  
  
  # ----------------------------------------------------------
  # PANEL (a): EIGHT-DIMENSIONAL PREDICTOR PROFILE
  # ----------------------------------------------------------
  
  par(
    mar = c(4.5, 5.3, 3.0, 0.5)
  )
  
  z_lim <- max(
    2,
    ceiling(max(abs(z_values)) + 0.5)
  )
  
  raw_col_x <- z_lim + 0.55
  
  plot(
    NA,
    
    xlim = c(
      -z_lim - 0.5,
      z_lim + 4.5
    ),
    
    ylim = c(0.4, 8.9),
    
    type = "n",
    axes = FALSE,
    
    xlab = "",
    ylab = "",
    main = "",
    
    xaxs = "i",
    yaxs = "i"
  )
  
  y_pos <- rev(seq_along(predictor_vars))
  
  
  # Zero-reference line
  segments(
    0, 0.5,
    0, 8.5,
    
    col = dark_gray,
    lty = 2,
    lwd = 1.0
  )
  
  
  # Predictor bars
  for (i in seq_along(z_values)) {
    
    rect(
      xleft = min(0, z_values[i]),
      ybottom = y_pos[i] - 0.28,
      
      xright = max(0, z_values[i]),
      ytop = y_pos[i] + 0.28,
      
      col = if (z_values[i] >= 0) {
        blue
      } else {
        orange
      },
      
      border = NA
    )
  }
  
  
  # Standardized deviation labels
  for (i in seq_along(z_values)) {
    
    text(
      x = z_values[i] +
        ifelse(z_values[i] >= 0, 0.12, -0.12),
      
      y = y_pos[i],
      
      labels = sprintf(
        "%+.2f",
        z_values[i]
      ),
      
      adj = c(
        ifelse(z_values[i] >= 0, 0, 1),
        0.5
      ),
      
      cex = 0.68,
      font = 2,
      col = dark_gray
    )
  }
  
  
  # Original predictor values
  text(
    x = raw_col_x,
    y = y_pos,
    
    labels = raw_labels,
    
    adj = c(0, 0.5),
    cex = 0.66,
    col = dark_gray
  )
  
  text(
    x = raw_col_x,
    y = 8.65,
    
    labels = "Observed value",
    
    adj = c(0, 0.5),
    cex = 0.70,
    font = 2
  )
  
  
  # X-axis
  x_ticks <- seq(
    -z_lim,
    z_lim,
    by = 1
  )
  
  axis(
    1,
    at = x_ticks,
    labels = x_ticks,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.76,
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
  
  
  # Y-axis
  axis(
    2,
    at = y_pos,
    labels = variable_labels,
    
    las = 1,
    
    lwd = 0,
    lwd.ticks = 1.0,
    tcl = -0.28,
    
    cex.axis = 0.69,
    font = 2
  )
  
  axis(
    4,
    at = y_pos,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.0,
    tcl = -0.28
  )
  
  
  box(
    col = black,
    lwd = 1.2
  )
  
  mtext(
    "(a) Predictor profile",
    
    side = 3,
    line = 0.9,
    
    font = 2,
    cex = 0.90
  )
  
  mtext(
    "Deviation from dataset mean (SD)",
    
    side = 1,
    line = 2.7,
    
    font = 2,
    cex = 0.78
  )
  
  
  # ----------------------------------------------------------
  # PANEL (b): RESPONSE MULTIPLICITY
  # ----------------------------------------------------------
  
  par(
    mar = c(4.5, 3.7, 3.0, 0.8)
  )
  
  plot(
    NA,
    
    xlim = c(-1.5, 5.7),
    ylim = c(0, 100),
    
    type = "n",
    axes = FALSE,
    
    xlab = "",
    ylab = "",
    main = "",
    
    xaxs = "i",
    yaxs = "i"
  )
  
  
  # Horizontal stacked bars
  for (i in seq_len(nrow(response_summary))) {
    
    response_y <- response_summary$strength[i]
    
    n_total <- response_summary$n_rows[i]
    
    n_duplicates <- response_summary$duplicate_copies[i]
    
    # One distinct record representative
    rect(
      0,
      response_y - 0.9,
      
      1,
      response_y + 0.9,
      
      col = bar_fill,
      border = blue,
      lwd = 1.0
    )
    
    # Additional exact duplicate copies
    if (n_duplicates > 0) {
      
      rect(
        1,
        response_y - 0.9,
        
        n_total,
        response_y + 0.9,
        
        col = orange,
        border = orange,
        lwd = 1.0
      )
    }
    
    text(
      x = n_total + 0.12,
      y = response_y,
      
      labels = paste0(
        "n = ",
        n_total
      ),
      
      adj = c(0, 0.5),
      cex = 0.72,
      font = 2
    )
  }
  
  
  # Mean of distinct response records
  segments(
    x0 = 0,
    y0 = unique_mean,
    
    x1 = 2.45,
    y1 = unique_mean,
    
    col = navy,
    lty = 2,
    lwd = 1.7
  )
  
  text(
    x = 0.05,
    y = unique_mean + 2.2,
    
    labels = sprintf(
      "Distinct-record mean = %.2f MPa",
      unique_mean
    ),
    
    adj = c(0, 0),
    cex = 0.65,
    col = navy
  )
  
  
  # Full response range arrow
  arrow_x <- 3.05
  
  arrows(
    x0 = arrow_x,
    y0 = min_strength,
    
    x1 = arrow_x,
    y1 = max_strength,
    
    code = 3,
    angle = 25,
    length = 0.09,
    
    col = orange,
    lwd = 1.5
  )
  
  text(
    x = 3.28,
    y = unique_mean,
    
    labels = sprintf(
      "Range = %.1f MPa",
      strength_range
    ),
    
    adj = c(0, 0.5),
    cex = 0.73,
    font = 2,
    col = orange
  )
  
  
  # Y-axis
  y_major <- seq(0, 80, by = 20)
  
  axis(
    2,
    at = y_major,
    labels = y_major,
    
    las = 1,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.78,
    font = 2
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
    2,
    at = seq(10, 70, by = 20),
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 0.9,
    tcl = -0.14
  )
  
  axis(
    4,
    at = seq(10, 70, by = 20),
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 0.9,
    tcl = -0.14
  )
  
  
  # X-axis
  axis(
    1,
    at = 0:3,
    labels = 0:3,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.78,
    font = 2
  )
  
  axis(
    3,
    at = 0:2,
    labels = FALSE,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28
  )
  
  
  box(
    col = black,
    lwd = 1.2
  )
  
  
  # Panel title
  mtext(
    "(b) Response multiplicity",
    
    side = 3,
    line = 0.9,
    
    font = 2,
    cex = 0.90
  )
  
  
  # Compact legend
  legend(
    "topleft",
    
    legend = c(
      "Distinct record",
      "Exact duplicate copy"
    ),
    
    fill = c(
      bar_fill,
      orange
    ),
    
    border = c(
      blue,
      orange
    ),
    
    bty = "n",
    horiz = TRUE,
    
    cex = 0.64,
    inset = 0.015
  )
  
  
  # Original row indices
  text(
    x = -1.35,
    y = 7,
    
    labels = paste(
      "CSV rows:",
      paste(sort(max_rows), collapse = ", ")
    ),
    
    adj = c(0, 0.5),
    cex = 0.60,
    col = dark_gray
  )
  
  
  # Axis labels
  mtext(
    "Number of recorded rows",
    
    side = 1,
    line = 2.7,
    
    font = 2,
    cex = 0.78
  )
  
  mtext(
    "Compressive strength (MPa)",
    
    side = 2,
    line = 2.7,
    
    font = 2,
    cex = 0.78
  )
  
  
  # ----------------------------------------------------------
  # OVERALL TITLE
  # ----------------------------------------------------------
  
  mtext(
    "Predictor profile and response multiplicity of the maximum-range group",
    
    side = 3,
    outer = TRUE,
    line = 0.45,
    
    font = 2,
    cex = 0.94
  )
}


# 9. DISPLAY FIGURE
# ============================================================

draw_figure_D3()


# 10. EXPORT PDF
# ============================================================

dir.create(
  "figures",
  recursive = TRUE,
  showWarnings = FALSE
)

pdf(
  "figures/figureD3_predictor_profile_response_multiplicity.pdf",
  
  width = 7.5,
  height = 5.5,
  
  family = "serif",
  useDingbats = FALSE
)

draw_figure_D3()

dev.off()


# 11. PRINT VERIFICATION
# ============================================================

cat("\n========================================\n")
cat("APPENDIX FIGURE D3: VERIFICATION\n")
cat("========================================\n\n")

cat("Maximum-range group:", max_input_id, "\n")
cat("Original CSV rows:", paste(sort(max_rows), collapse = ", "), "\n")

cat("Total recorded observations:", n_records, "\n")
cat("Distinct response records:", n_distinct, "\n")
cat("Exact duplicate copies:", n_duplicate_copies, "\n")

cat("Minimum strength:", min_strength, "MPa\n")
cat("Maximum strength:", max_strength, "MPa\n")
cat("Strength range:", strength_range, "MPa\n")
cat("Distinct-record mean:", unique_mean, "MPa\n\n")

cat("Eight-dimensional predictor profile:\n")

print(
  data.frame(
    predictor = variable_labels,
    observed_value = raw_values,
    dataset_mean = data_means,
    dataset_sd = data_sds,
    standardized_deviation = z_values
  )
)

stopifnot(
  abs(strength_range - max(ordered_ranges)) < 1e-10
)

cat("\nMaximum-range selection verified.\n")
cat("Original dataset unchanged.\n")
cat("Figure D3 exported successfully.\n")
