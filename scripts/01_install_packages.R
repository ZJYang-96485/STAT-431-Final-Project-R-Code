# STAT 431 reproducibility environment
# Run from the project root. All other figures use base R graphics.
required_packages <- c("readxl", "DiceKriging")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  install.packages(missing_packages)
}
still_missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(still_missing) > 0L) {
  stop("Could not install required packages: ", paste(still_missing, collapse = ", "))
}
cat("Required packages are available:\n")
for (pkg in required_packages) {
  cat("  ", pkg, " ", as.character(utils::packageVersion(pkg)), "\n", sep = "")
}
