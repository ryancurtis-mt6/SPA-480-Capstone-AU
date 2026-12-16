library(data.table)
library(fixest)
source("analysis_core.R")

folder <- getwd()
threshold_root <- file.path(folder, "H1_H2_H3_reporting_thresholds")
dir.create(threshold_root, recursive = TRUE, showWarnings = FALSE)

run_one_threshold <- function(threshold) {
  outdir <- file.path(threshold_root, sprintf("min_%02d_each_side", threshold))
  old <- list.files(outdir, pattern = "\\.csv$", full.names = TRUE)
  if (length(old)) file.remove(old)
  run_models(folder, outdir, min_side_months = as.integer(threshold),
             run_strict_24_sensitivity = FALSE,
             run_outlier_sensitivity = FALSE,
             include_threshold = TRUE)
}

threshold_errors <- character()
for (threshold in c(6L, 12L, 24L)) {
  cat("\n===== RUNNING REPORTING THRESHOLD", threshold, "+", threshold, "=====\n")
  tryCatch(
    run_one_threshold(threshold),
    error = function(e) {
      msg <- sprintf("Threshold %d+%d failed: %s", threshold, threshold, conditionMessage(e))
      message(msg)
      threshold_errors <<- c(threshold_errors, msg)
    }
  )
}

if (length(threshold_errors)) stop(paste(threshold_errors, collapse = "\n"))

combined <- list()
for (threshold in c(6L, 12L, 24L)) {
  p <- file.path(threshold_root, sprintf("min_%02d_each_side", threshold),
                 "PRIMARY_COEFFICIENTS_ONLY.csv")
  if (!file.exists(p)) stop("Missing results: ", p)
  x <- fread(p)
  x <- x[grepl("_A_ncsl_agency_cluster$|_B_state_cluster$|_C_ncsl_state_cluster_check$", model) &
         !grepl("PRETREND", model)]
  if (!"threshold" %in% names(x)) x[, threshold := threshold]
  x[, `:=`(ci_95_low = estimate - 1.96 * std_error,
           ci_95_high = estimate + 1.96 * std_error,
           reporting_rule = sprintf("at least %d pre and %d post months", threshold, threshold))]
  combined[[length(combined) + 1L]] <- x
}
if (length(combined)) {
  comparisons <- rbindlist(combined, use.names = TRUE, fill = TRUE)
  setorder(comparisons, hypothesis, model, threshold)
  fwrite(comparisons, file.path(threshold_root, "THRESHOLD_COMPARISON_ALL_MODELS.csv"), na = "")
  fwrite(comparisons[grepl("_A_ncsl_agency_cluster$", model)],
         file.path(threshold_root, "THRESHOLD_COMPARISON_PRIMARY_A.csv"), na = "")
  cat("\nPrimary coefficients across thresholds:\n")
  print(comparisons[grepl("_A_ncsl_agency_cluster$", model),
                    .(hypothesis, threshold, estimate, std_error, p_value, nobs, n_agencies)])
}
cat("\nAll requested reporting-threshold analyses completed.\n")
cat("Results:", threshold_root, "\n")
