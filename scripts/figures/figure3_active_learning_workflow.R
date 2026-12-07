# ============================================================
# Figure 3: Pool-Based Bayesian Active Learning Workflow
# Standalone, reproducible figure script.
# Run from the STAT 431 project root.
# Output: figures/figure3_active_learning_workflow.pdf
# ============================================================


draw_figure_3 <- function() {
# ============================================================
# STAT 431 FINAL PROJECT
# Figure 3: Pool-Based Bayesian Active Learning Workflow
#
# Base R graphics only
# Output: RStudio Plots pane and a standalone PDF in figures/
# ============================================================


# 1. COLOR PALETTE
# ============================================================

navy        <- "#13294B"
dark_gray   <- "#3C3C3C"

blue_border   <- "#245E91"
blue_fill     <- "#EEF5FB"

orange_border <- "#C17A36"
orange_fill   <- "#FCF3E8"

green_border  <- "#6E8A69"
green_fill    <- "#EEF5EA"

neutral_fill  <- "#F7F7F7"
white_fill    <- "#FFFFFF"


# 2. GRAPHICS SETTINGS
# ============================================================

old_par <- par(no.readonly = TRUE)

par(
  family = "serif",
  mar = c(0.25, 0.25, 0.25, 0.25),
  xaxs = "i",
  yaxs = "i",
  xpd = FALSE
)

plot(
  NA,
  xlim = c(0, 1),
  ylim = c(0, 1),
  type = "n",
  axes = FALSE,
  xlab = "",
  ylab = ""
)


# 3. HELPER FUNCTION: DRAW BOX
# ============================================================

draw_box <- function(
    cx, cy, w, h,
    title,
    body_lines = NULL,
    border = dark_gray,
    fill = white_fill,
    title_col = border,
    body_col = dark_gray,
    title_cex = 0.78,
    body_cex = 0.60,
    lwd = 1.5) {
  
  rect(
    xleft   = cx - w/2,
    ybottom = cy - h/2,
    xright  = cx + w/2,
    ytop    = cy + h/2,
    border  = border,
    col     = fill,
    lwd     = lwd
  )
  
  # Title
  title_y <- if (is.null(body_lines)) {
    cy
  } else {
    cy + 0.28 * h
  }
  
  text(
    cx,
    title_y,
    labels = title,
    cex = title_cex,
    font = 2,
    col = title_col
  )
  
  # Body: supports ordinary text and mathematical expressions
  if (!is.null(body_lines)) {
    
    n_lines <- length(body_lines)
    
    if (n_lines == 1) {
      y_positions <- cy - 0.14 * h
    } else {
      y_positions <- seq(
        cy + 0.02 * h,
        cy - 0.30 * h,
        length.out = n_lines
      )
    }
    
    for (i in seq_len(n_lines)) {
      
      text(
        cx,
        y_positions[i],
        labels = body_lines[[i]],
        cex = body_cex,
        col = body_col
      )
    }
  }
}


# 4. HELPER FUNCTION: DRAW ARROW
# ============================================================

draw_arrow <- function(
    x0, y0, x1, y1,
    col = dark_gray,
    lwd = 1.3,
    len = 0.11) {
  
  arrows(
    x0, y0, x1, y1,
    length = len,
    angle = 22,
    code = 2,
    col = col,
    lwd = lwd
  )
}


# 5. FIGURE TITLE
# ============================================================

text(
  0.5, 0.975,
  "Pool-Based Bayesian Active Learning Workflow",
  cex = 1.08,
  font = 2,
  col = navy
)


# 6. BOX POSITIONS
# ============================================================

center_x <- 0.50

left_x  <- 0.28
right_x <- 0.72

dataset_y   <- 0.92
partition_y <- 0.80
init_y      <- 0.66

active_y <- 0.46
update_y <- 0.265

eval_y   <- 0.14
metric_y <- 0.04


# 7. DATASET BOX
# ============================================================

draw_box(
  cx = center_x,
  cy = dataset_y,
  w = 0.86,
  h = 0.055,
  
  title = "UCI Concrete Compressive Strength Dataset",
  
  border = navy,
  fill = neutral_fill,
  title_col = navy,
  
  title_cex = 0.82
)


# 8. DATA PARTITION BOX
# ============================================================

draw_box(
  cx = center_x,
  cy = partition_y,
  w = 0.86,
  h = 0.075,
  
  title = "Data Partition",
  
  body_lines = list(
    "Training candidate pool and independent held-out test set"
  ),
  
  border = dark_gray,
  fill = neutral_fill,
  title_col = dark_gray,
  
  title_cex = 0.77,
  body_cex = 0.62
)


# 9. COMMON INITIALIZATION BOX
# ============================================================

draw_box(
  cx = center_x,
  cy = init_y,
  w = 0.86,
  h = 0.105,
  
  title = "Common Initialization",
  
  body_lines = list(
    expression(paste(
      "Initial labeled subset ",
      italic(D)[0],
      " and remaining candidate pool ",
      italic(U)[0]
    )),
    "Unselected candidate responses remain hidden"
  ),
  
  border = dark_gray,
  fill = white_fill,
  title_col = dark_gray,
  
  title_cex = 0.78,
  body_cex = 0.61
)


# 10. BAYESIAN ACTIVE LEARNING BOX
# ============================================================

draw_box(
  cx = left_x,
  cy = active_y,
  w = 0.40,
  h = 0.15,
  
  title = "Bayesian active learning",
  
  body_lines = list(
    "Fit Gaussian process using current labeled data",
    "Calculate latent posterior variance over candidates",
    expression(paste(
      "Select candidate maximizing ",
      s[n]^2,
      "(",
      italic(x),
      ")"
    ))
  ),
  
  border = blue_border,
  fill = blue_fill,
  title_col = blue_border,
  
  title_cex = 0.73,
  body_cex = 0.565
)


# 11. RANDOM SAMPLING BOX
# ============================================================

draw_box(
  cx = right_x,
  cy = active_y,
  w = 0.40,
  h = 0.15,
  
  title = "Random sampling",
  
  body_lines = list(
    "Select uniformly from remaining candidates",
    "No posterior uncertainty score is used",
    "Same acquisition budget as Bayesian strategy"
  ),
  
  border = orange_border,
  fill = orange_fill,
  title_col = orange_border,
  
  title_cex = 0.73,
  body_cex = 0.565
)


# 12. BAYESIAN RESPONSE UPDATE BOX
# ============================================================

draw_box(
  cx = left_x,
  cy = update_y,
  w = 0.40,
  h = 0.105,
  
  title = "Reveal response and update",
  
  body_lines = list(
    expression(paste(
      "Add observation to labeled set ",
      italic(D)[n+1]
    )),
    expression(paste(
      "Remove selected input from candidate pool ",
      italic(U)[n+1]
    ))
  ),
  
  border = blue_border,
  fill = blue_fill,
  title_col = blue_border,
  
  title_cex = 0.68,
  body_cex = 0.555
)


# 13. RANDOM RESPONSE UPDATE BOX
# ============================================================

draw_box(
  cx = right_x,
  cy = update_y,
  w = 0.40,
  h = 0.105,
  
  title = "Reveal response and update",
  
  body_lines = list(
    expression(paste(
      "Add observation to labeled set ",
      italic(D)[n+1]
    )),
    expression(paste(
      "Remove selected input from candidate pool ",
      italic(U)[n+1]
    ))
  ),
  
  border = orange_border,
  fill = orange_fill,
  title_col = orange_border,
  
  title_cex = 0.68,
  body_cex = 0.555
)


# 14. COMMON MODEL EVALUATION BOX
# ============================================================

draw_box(
  cx = center_x,
  cy = eval_y,
  w = 0.86,
  h = 0.085,
  
  title = "Common model evaluation",
  
  body_lines = list(
    "Fit the same GP specification to each labeled dataset",
    "Evaluate predictions on the same untouched test set"
  ),
  
  border = green_border,
  fill = green_fill,
  title_col = green_border,
  
  title_cex = 0.76,
  body_cex = 0.60
)


# 15. PERFORMANCE ASSESSMENT BOX
# ============================================================

draw_box(
  cx = center_x,
  cy = metric_y,
  w = 0.86,
  h = 0.05,
  
  title = "Test RMSE versus number of labeled observations",
  
  border = green_border,
  fill = green_fill,
  title_col = green_border,
  
  title_cex = 0.72
)


# 16. MAIN VERTICAL FLOW
# ============================================================

# Dataset -> partition
draw_arrow(
  center_x, dataset_y - 0.028,
  center_x, partition_y + 0.038
)

# Partition -> initialization
draw_arrow(
  center_x, partition_y - 0.038,
  center_x, init_y + 0.053
)


# 17. BRANCHING ARROWS
# ============================================================

# Shared vertical connector
segments(
  center_x, init_y - 0.053,
  center_x, 0.59,
  col = dark_gray,
  lwd = 1.4
)

# Horizontal branching connector
segments(
  left_x, 0.59,
  right_x, 0.59,
  col = dark_gray,
  lwd = 1.4
)

# Enlarged left branching arrow
draw_arrow(
  left_x, 0.59,
  left_x, active_y + 0.075,
  col = dark_gray,
  lwd = 1.6,
  len = 0.17
)

# Enlarged right branching arrow
draw_arrow(
  right_x, 0.59,
  right_x, active_y + 0.075,
  col = dark_gray,
  lwd = 1.6,
  len = 0.17
)


# 18. ACQUISITION -> RESPONSE UPDATE
# ============================================================

draw_arrow(
  left_x, active_y - 0.075,
  left_x, update_y + 0.0525,
  col = blue_border,
  lwd = 1.5
)

draw_arrow(
  right_x, active_y - 0.075,
  right_x, update_y + 0.0525,
  col = orange_border,
  lwd = 1.5
)


# 19. SEQUENTIAL FEEDBACK LOOPS
# ============================================================

# Bayesian feedback loop
segments(
  0.08, update_y,
  0.035, update_y,
  col = blue_border,
  lwd = 1.5
)

segments(
  0.035, update_y,
  0.035, active_y,
  col = blue_border,
  lwd = 1.5
)

draw_arrow(
  0.035, active_y,
  0.08, active_y,
  col = blue_border,
  lwd = 1.5
)


# Random feedback loop
segments(
  0.92, update_y,
  0.965, update_y,
  col = orange_border,
  lwd = 1.5
)

segments(
  0.965, update_y,
  0.965, active_y,
  col = orange_border,
  lwd = 1.5
)

draw_arrow(
  0.965, active_y,
  0.92, active_y,
  col = orange_border,
  lwd = 1.5
)


# 20. FEEDBACK ANNOTATIONS
# ============================================================

text(
  0.055, 0.365,
  "Repeat",
  cex = 0.59,
  font = 2,
  col = blue_border,
  srt = 90
)

text(
  0.945, 0.365,
  "Repeat",
  cex = 0.59,
  font = 2,
  col = orange_border,
  srt = 270
)


# 21. UPDATE -> COMMON EVALUATION
# ============================================================

draw_arrow(
  left_x, update_y - 0.0525,
  0.40, eval_y + 0.0425,
  col = blue_border,
  lwd = 1.5
)

draw_arrow(
  right_x, update_y - 0.0525,
  0.60, eval_y + 0.0425,
  col = orange_border,
  lwd = 1.5
)


# 22. EVALUATION -> PERFORMANCE
# ============================================================

draw_arrow(
  center_x, eval_y - 0.0425,
  center_x, metric_y + 0.025,
  col = green_border,
  lwd = 1.5
)


# 23. RESTORE GRAPHICAL PARAMETERS
# ============================================================

par(old_par)

cat(
  "STAT 431 Final Project: Figure 3 displayed successfully.\n"
)

}

dir.create("figures", recursive = TRUE, showWarnings = FALSE)
grDevices::pdf(
  file = file.path("figures", "figure3_active_learning_workflow.pdf"),
  width = 11.0,
  height = 8.0,
  family = "serif",
  useDingbats = FALSE
)
tryCatch(
  draw_figure_3(),
  finally = grDevices::dev.off()
)

# Also display the figure in the active RStudio graphics device.
draw_figure_3()
cat("Exported figures/figure3_active_learning_workflow.pdf\n")
