# STAT 431 project: UCI concrete dataset acquisition and initial audit
# Run from the STAT 431 project root.
# Downloads the official UCI workbook and creates:
#   data/processed/concrete_cleaned.csv
#   results/tables/* audit outputs
#
# Required package: readxl (installed by this script if absent).

# ============================================================
# STAT 431 FINAL PROJECT
# Stage 1: Dataset Acquisition and Integrity Audit
#
# Dataset: UCI Concrete Compressive Strength
# Methodology: Bayesian Active Learning with Gaussian Processes
#
# Language: R
# ============================================================


# 1. PROJECT DIRECTORIES
# ============================================================

project_dir <- getwd()

raw_dir <- file.path(project_dir, "data", "raw")
processed_dir <- file.path(project_dir, "data", "processed")
table_dir <- file.path(project_dir, "results", "tables")
figure_dir <- file.path(project_dir, "results", "figures")

directories <- c(
  raw_dir,
  processed_dir,
  table_dir,
  figure_dir
)

for (d in directories) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}


# 2. REQUIRED PACKAGE
# ============================================================

if (!requireNamespace("readxl", quietly = TRUE)) {
  install.packages("readxl")
}

library(readxl)


# 3. DOWNLOAD OFFICIAL UCI DATASET
# ============================================================

data_url <- paste0(
  "https://archive.ics.uci.edu/static/public/165/",
  "concrete%2Bcompressive%2Bstrength.zip"
)

zip_path <- file.path(
  raw_dir,
  "uci_concrete_strength.zip"
)

if (!file.exists(zip_path)) {
  
  download.file(
    url = data_url,
    destfile = zip_path,
    mode = "wb",
    method = "libcurl"
  )
  
}

# Extract original files
unzip(
  zip_path,
  exdir = raw_dir
)

xls_files <- list.files(
  raw_dir,
  pattern = "Concrete_Data\\.xls$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

if (length(xls_files) != 1) {
  stop("Could not identify exactly one Concrete_Data.xls file.")
}

# Read original Excel data
raw_data <- readxl::read_xls(
  xls_files[1],
  sheet = 1
)

cat("\nOriginal dataset dimensions:\n")
print(dim(raw_data))


# 4. STANDARDIZE VARIABLE NAMES
# ============================================================

if (ncol(raw_data) != 9) {
  stop("Unexpected number of dataset columns.")
}

dat <- as.data.frame(raw_data)

names(dat) <- c(
  "cement",
  "slag",
  "fly_ash",
  "water",
  "superplasticizer",
  "coarse_aggregate",
  "fine_aggregate",
  "age_days",
  "strength_mpa"
)

# Ensure numeric columns
dat[] <- lapply(
  dat,
  function(x) as.numeric(as.character(x))
)

# Preserve original observation order
dat$source_row <- seq_len(nrow(dat))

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

mixture_vars <- c(
  "cement",
  "slag",
  "fly_ash",
  "water",
  "superplasticizer",
  "coarse_aggregate",
  "fine_aggregate"
)

response_var <- "strength_mpa"


# 5. BASIC DATA INTEGRITY CHECKS
# ============================================================

n_obs <- nrow(dat)
n_predictors <- length(predictor_vars)

missing_by_variable <- data.frame(
  variable = names(dat),
  missing = sapply(dat, function(x) sum(is.na(x))),
  row.names = NULL
)

nonfinite_by_variable <- data.frame(
  variable = names(dat),
  nonfinite = sapply(
    dat,
    function(x) sum(!is.finite(x))
  ),
  row.names = NULL
)

# Exact duplicate observations across all nine variables
n_exact_duplicates <- sum(
  duplicated(dat[c(predictor_vars, response_var)])
)

# Repeated complete predictor vectors
n_repeated_predictor_vectors <-
  n_obs - nrow(unique(dat[predictor_vars]))

# Repeated mixture-age combinations
mixture_age_key <- do.call(
  paste,
  c(dat[c(mixture_vars, "age_days")], sep = "\r")
)

n_unique_mixture_age <- length(unique(mixture_age_key))

n_repeated_mixture_age <-
  n_obs - n_unique_mixture_age


# 6. IDENTIFY CONCRETE MIXTURE GROUPS
# ============================================================

# A mixture is defined by its seven constituent quantities.
# Curing age is intentionally excluded from the group identity.

mixture_key <- do.call(
  paste,
  c(dat[mixture_vars], sep = "\r")
)

dat$mixture_id <- match(
  mixture_key,
  unique(mixture_key)
)

mixture_counts <- table(dat$mixture_id)

n_unique_mixtures <- length(mixture_counts)

n_repeated_mixtures <- sum(
  mixture_counts > 1
)

max_observations_per_mixture <- max(
  mixture_counts
)

mixture_sizes <- data.frame(
  mixture_id = as.integer(names(mixture_counts)),
  n_observations = as.integer(mixture_counts)
)

mixture_size_frequency <- as.data.frame(
  table(mixture_sizes$n_observations)
)

names(mixture_size_frequency) <- c(
  "observations_per_mixture",
  "number_of_mixtures"
)


# 7. DESCRIPTIVE STATISTICS
# ============================================================

numeric_vars <- c(
  predictor_vars,
  response_var
)

descriptive_stats <- do.call(
  rbind,
  lapply(numeric_vars, function(v) {
    
    x <- dat[[v]]
    
    data.frame(
      variable = v,
      n = sum(!is.na(x)),
      mean = mean(x, na.rm = TRUE),
      sd = sd(x, na.rm = TRUE),
      median = median(x, na.rm = TRUE),
      minimum = min(x, na.rm = TRUE),
      q25 = unname(quantile(x, 0.25, na.rm = TRUE)),
      q75 = unname(quantile(x, 0.75, na.rm = TRUE)),
      maximum = max(x, na.rm = TRUE)
    )
    
  })
)


# 8. CORRELATION MATRIX
# ============================================================

correlation_matrix <- cor(
  dat[numeric_vars],
  use = "complete.obs",
  method = "pearson"
)


# 9. SAVE AUDIT OUTPUTS
# ============================================================

write.csv(
  dat,
  file.path(processed_dir, "concrete_cleaned.csv"),
  row.names = FALSE
)

write.csv(
  missing_by_variable,
  file.path(table_dir, "missing_value_audit.csv"),
  row.names = FALSE
)

write.csv(
  nonfinite_by_variable,
  file.path(table_dir, "nonfinite_value_audit.csv"),
  row.names = FALSE
)

write.csv(
  descriptive_stats,
  file.path(table_dir, "descriptive_statistics.csv"),
  row.names = FALSE
)

write.csv(
  correlation_matrix,
  file.path(table_dir, "correlation_matrix.csv")
)

write.csv(
  mixture_sizes,
  file.path(table_dir, "mixture_group_sizes.csv"),
  row.names = FALSE
)

write.csv(
  mixture_size_frequency,
  file.path(table_dir, "mixture_size_frequency.csv"),
  row.names = FALSE
)


# 10. AUDIT SUMMARY
# ============================================================

audit_summary <- c(
  "STAT 431 FINAL PROJECT",
  "UCI Concrete Compressive Strength Dataset",
  "Stage 1: Dataset Integrity Audit",
  "",
  paste("Total observations:", n_obs),
  paste("Number of predictors:", n_predictors),
  paste("Unique mixture formulations:", n_unique_mixtures),
  paste("Mixtures appearing more than once:", n_repeated_mixtures),
  paste("Maximum observations per mixture:",
        max_observations_per_mixture),
  paste("Unique mixture-age combinations:",
        n_unique_mixture_age),
  paste("Repeated mixture-age records:",
        n_repeated_mixture_age),
  paste("Repeated predictor vectors:",
        n_repeated_predictor_vectors),
  paste("Exact duplicate observations:",
        n_exact_duplicates),
  paste("Total missing values:",
        sum(is.na(dat[numeric_vars]))),
  "",
  "Descriptive statistics:",
  capture.output(print(descriptive_stats)),
  "",
  "Missing-value audit:",
  capture.output(print(missing_by_variable))
)

writeLines(
  audit_summary,
  file.path(table_dir, "stage1_audit_summary.txt")
)


# 11. DISPLAY RESULTS
# ============================================================

cat("\n========================================\n")
cat("STAGE 1: DATASET AUDIT COMPLETED\n")
cat("========================================\n\n")

cat("Dataset dimensions:\n")
print(dim(dat))

cat("\nUnique mixture formulations:\n")
print(n_unique_mixtures)

cat("\nMixtures with repeated observations:\n")
print(n_repeated_mixtures)

cat("\nRepeated predictor vectors:\n")
print(n_repeated_predictor_vectors)

cat("\nRepeated mixture-age records:\n")
print(n_repeated_mixture_age)

cat("\nExact duplicate observations:\n")
print(n_exact_duplicates)

cat("\nMissing values:\n")
print(colSums(is.na(dat[numeric_vars])))

cat("\nDescriptive statistics:\n")
print(descriptive_stats)

cat("\nCorrelation matrix:\n")
print(round(correlation_matrix, 3))

cat("\nAll audit outputs saved successfully.\n")
