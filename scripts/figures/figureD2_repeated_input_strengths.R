# ============================================================
# STAT 431 FINAL PROJECT
# Appendix Figure D2: Individual Responses at Repeated Inputs
#
# Panel: Individual strengths at 19 repeated predictor groups
#
# Blue circles: Unique record representatives
# Orange triangles: Additional exact duplicate copies
# Dark horizontal marks: Mean of unique records
# Vertical segments: Observed strength range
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
  stop("Missing values detected.")
}

y <- dat[[response_var]]


# 2. IDENTIFY REPEATED PREDICTOR VECTORS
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

# Calculate within-group response ranges
within_ranges <- vapply(
  repeated_ids,
  function(g) {
    diff(range(y[input_id == g]))
  },
  numeric(1)
)

# Preserve the ordering used in Figure D1
ord <- order(within_ranges)

group_order <- repeated_ids[ord]

n_groups <- length(group_order)


# 3. IDENTIFY EXACT DUPLICATE RECORDS
# ============================================================

# Exact duplicates are defined using all eight predictors
# and the recorded compressive-strength response.

duplicate_flag <- duplicated(
  dat[required_vars]
)

n_exact_duplicates <- sum(duplicate_flag)


# 4. CONSTRUCT INDIVIDUAL OBSERVATION DATA
# ============================================================

group_data <- do.call(
  rbind,
  
  lapply(
    seq_along(group_order),
    
    function(g) {
      
      idx <- which(
        input_id == group_order[g]
      )
      
      # Sort measurements by strength
      idx <- idx[order(y[idx], idx)]
      
      n <- length(idx)
      
      # Deterministic horizontal offsets
      jitter_x <- if (n == 1) {
        0
      } else {
        seq(-0.16, 0.16, length.out = n)
      }
      
      data.frame(
        group_rank = g,
        row_index = idx,
        x_plot = g + jitter_x,
        strength = y[idx],
        exact_duplicate = duplicate_flag[idx]
      )
    }
  )
)

rownames(group_data) <- NULL


# 5. GROUP-LEVEL SUMMARY
# ============================================================

group_summary <- do.call(
  rbind,
  
  lapply(
    seq_along(group_order),
    
    function(g) {
      
      idx <- which(
        input_id == group_order[g]
      )
      
      y_group <- y[idx]
      
      # Exclude redundant exact copies when calculating mean
      unique_idx <- idx[
        !duplicate_flag[idx]
      ]
      
      y_unique <- y[unique_idx]
      
      data.frame(
        group_rank = g,
        original_group_id = group_order[g],
        n_observations = length(idx),
        n_unique_records = length(y_unique),
        n_exact_duplicate_copies = sum(
          duplicate_flag[idx]
        ),
        strength_min = min(y_group),
        strength_mean = mean(y_unique),
        strength_median = median(y_unique),
        strength_max = max(y_group),
        strength_range = diff(range(y_group)),
        strength_values = paste(
          sprintf("%.2f", y_group),
          collapse = "; "
        )
      )
    }
  )
)

rownames(group_summary) <- NULL


# 6. SAVE AUDIT TABLES
# ============================================================

dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(
  group_summary,
  "results/tables/repeated_input_group_summary.csv",
  row.names = FALSE
)

write.csv(
  group_data,
  "results/tables/repeated_input_individual_records.csv",
  row.names = FALSE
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

draw_figure_D2 <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  par(
    family = "serif",
    ps = 12,
    
    mar = c(4.3, 4.5, 4.0, 1.0),
    mgp = c(2.15, 0.65, 0),
    
    xaxs = "i",
    yaxs = "i",
    
    tcl = -0.28,
    
    bg = "white",
    fg = black
  )
  
  
  # 9. INITIALIZE PLOT
  # ==========================================================
  
  plot(
    NA,
    
    xlim = c(0.5, n_groups + 0.5),
    ylim = c(0, 90),
    
    type = "n",
    axes = FALSE,
    
    xlab = "",
    ylab = "",
    main = "",
    
    xaxs = "i",
    yaxs = "i"
  )
  
  
  # 10. WITHIN-GROUP RESPONSE RANGES
  # ==========================================================
  
  for (g in seq_len(n_groups)) {
    
    s <- group_summary[g, ]
    
    # Vertical range
    segments(
      x0 = g,
      y0 = s$strength_min,
      x1 = g,
      y1 = s$strength_max,
      
      col = adjustcolor(blue, alpha.f = 0.45),
      lwd = 1.5
    )
    
    # Mean calculated from unique records
    segments(
      x0 = g - 0.22,
      y0 = s$strength_mean,
      x1 = g + 0.22,
      y1 = s$strength_mean,
      
      col = navy,
      lwd = 2.0
    )
  }
  
  
  # 11. DISTINCT RECORD REPRESENTATIVES
  # ==========================================================
  
  unique_records <- !group_data$exact_duplicate
  
  points(
    group_data$x_plot[unique_records],
    group_data$strength[unique_records],
    
    pch = 21,
    bg = bar_fill,
    col = navy,
    
    cex = 1.05,
    lwd = 1.0
  )
  
  
  # 12. EXACT DUPLICATE COPIES
  # ==========================================================
  
  duplicate_records <- group_data$exact_duplicate
  
  if (any(duplicate_records)) {
    
    points(
      group_data$x_plot[duplicate_records],
      group_data$strength[duplicate_records],
      
      pch = 24,
      bg = orange,
      col = orange,
      
      cex = 1.05,
      lwd = 1.0
    )
  }
  
  
  # 13. X-AXIS MAJOR AND MINOR TICKS
  # ==========================================================
  
  x_major <- seq_len(n_groups)
  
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
  
  if (n_groups > 1) {
    
    x_minor <- seq(
      1.5,
      n_groups - 0.5,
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
  
  
  # 14. Y-AXIS MAJOR AND MINOR TICKS
  # ==========================================================
  
  y_major <- seq(0, 80, by = 20)
  
  y_minor <- seq(10, 90, by = 10)
  
  y_minor <- setdiff(
    y_minor,
    y_major
  )
  
  axis(
    2,
    
    at = y_major,
    labels = y_major,
    
    las = 1,
    
    lwd = 0,
    lwd.ticks = 1.1,
    tcl = -0.28,
    
    cex.axis = 0.80,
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
  
  
  # 15. FOUR-SIDED FRAME
  # ==========================================================
  
  box(
    col = black,
    lwd = 1.25
  )
  
  
  # 16. FIGURE TITLE
  # ==========================================================
  
  mtext(
    "Individual strengths at repeated predictor vectors",
    
    side = 3,
    line = 2.0,
    
    font = 2,
    cex = 0.95,
    col = black
  )
  
  
  # 17. UPDATED LEGEND
  # ==========================================================
  
  legend(
    "topright",
    
    legend = c(
      "Unique record representatives",
      "Additional exact copies",
      "Mean of unique records"
    ),
    
    pch = c(21, 24, NA),
    pt.bg = c(bar_fill, orange, NA),
    col = c(navy, orange, navy),
    lty = c(NA, NA, 1),
    lwd = c(NA, NA, 2),
    
    bty = "n",
    cex = 0.72,
    horiz = TRUE,
    inset = 0.01
  )
  
  
  # 18. AXIS LABELS
  # ==========================================================
  
  mtext(
    "Repeated-input group (ordered by strength range)",
    
    side = 1,
    line = 2.3,
    
    font = 2,
    cex = 0.85
  )
  
  mtext(
    "Compressive strength (MPa)",
    
    side = 2,
    line = 2.8,
    
    font = 2,
    cex = 0.85
  )
}


# 19. DISPLAY FIGURE
# ============================================================

draw_figure_D2()


# 20. EXPORT PDF
# ============================================================

dir.create(
  "figures",
  recursive = TRUE,
  showWarnings = FALSE
)

pdf(
  "figures/figureD2_repeated_input_strengths.pdf",
  
  width = 7.5,
  height = 4.8,
  
  family = "serif",
  useDingbats = FALSE
)

draw_figure_D2()

dev.off()


# 21. PRINT AUDIT SUMMARY
# ============================================================

cat("\n========================================\n")
cat("APPENDIX FIGURE D2: REPEATED INPUTS\n")
cat("========================================\n\n")

cat("Number of repeated input groups:", n_groups, "\n")

cat(
  "Total observations in repeated groups:",
  nrow(group_data), "\n"
)

cat(
  "Distinct record representatives:",
  sum(!group_data$exact_duplicate), "\n"
)

cat(
  "Exact duplicate copies:",
  sum(group_data$exact_duplicate), "\n"
)

cat(
  "Maximum within-group strength range:",
  round(max(group_summary$strength_range), 2),
  "MPa\n\n"
)

cat("Group-level summary:\n")
print(group_summary)

cat("\nAppendix Figure D2 exported successfully.\n")
