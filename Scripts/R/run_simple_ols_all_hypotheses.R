# missing != zero

folder <- getwd()
input_dir <- file.path(folder, "H1_H2_H3_reporting_thresholds", "min_06_each_side")
out_dir <- file.path(folder, "OLS_comparison")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

if (!requireNamespace("sandwich", quietly = TRUE)) {
  install.packages("sandwich", repos = "https://cloud.r-project.org")
}

read_input <- function(name) {
  path <- file.path(input_dir, name)
  if (!file.exists(path)) stop("Missing required file: ", path, call. = FALSE)
  read.csv(path, stringsAsFactors = FALSE,
           na.strings = c("", "NA", "N/A", "NULL"), check.names = FALSE)
}

controls <- c("land_area", "population_density", "population_served",
              "poverty_rate", "median_income", "income_moe")
needed <- c("ori", "state", "ncsl_statute", controls)

check_fields <- function(d, columns, description) {
  missing <- setdiff(columns, names(d))
  if (length(missing)) stop(description, " is missing: ", paste(missing, collapse = ", "))
}

agency_changes <- function(d, value_column, min_months = 6L) {
  check_fields(d, c("ori", "relative_month", value_column), "Monthly input")
  d$relative_month <- as.integer(d$relative_month)
  d[[value_column]] <- as.numeric(d[[value_column]])
  d <- d[!is.na(d$ori) & nzchar(d$ori) &
           !is.na(d$relative_month) & d$relative_month != 0L &
           abs(d$relative_month) <= 24L & is.finite(d[[value_column]]), , drop = FALSE]
  if (!nrow(d)) stop("There are no observed monthly values in ", value_column)
  if (anyDuplicated(d[, c("ori", "relative_month")])) {
    stop("Duplicate ORI/month records in ", value_column)
  }

  agency_parts <- split(d, d$ori)
  out <- lapply(agency_parts, function(a) {
    before <- a[a$relative_month < 0L, value_column]
    after  <- a[a$relative_month > 0L, value_column]
    data.frame(ori = a$ori[1], n_pre = length(before), n_post = length(after),
               pre_mean = if (length(before)) mean(before) else NA_real_,
               post_mean = if (length(after)) mean(after) else NA_real_)
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out$change_pp <- out$post_mean - out$pre_mean
  out <- out[out$n_pre >= min_months & out$n_post >= min_months, , drop = FALSE]
  out
}

add_controls <- function(d) {
  check_fields(d, c(needed), "Agency data")
  for (column in c(controls, "ncsl_statute")) {
    d[[column]] <- suppressWarnings(as.numeric(d[[column]]))
  }
  if (any(!is.na(d$ncsl_statute) & !(d$ncsl_statute %in% c(0, 1)))) {
    stop("ncsl_statute must contain 0, 1, or NA")
  }
  for (column in controls) {
    x <- d[[column]]
    mu <- mean(x, na.rm = TRUE)
    s <- sd(x, na.rm = TRUE)
    if (!is.finite(s) || s == 0) stop("Cannot scale the control ", column)
    d[[paste0("z_", column)]] <- (x - mu) / s
  }
  d$ncsl_centered <- d$ncsl_statute - mean(d$ncsl_statute, na.rm = TRUE)
  d
}

model_tables <- list()
model_summaries <- list()
fit_ols <- function(label, hypothesis, d, rhs, primary_term) {
  formula <- as.formula(paste("change_pp ~", rhs))
  vars <- all.vars(formula)
  d <- d[complete.cases(d[, vars, drop = FALSE]), , drop = FALSE]
  if (nrow(d) < 20L) stop(label, ": fewer than 20 complete agencies")

  fit <- lm(formula, data = d)
  robust_vcov <- sandwich::vcovHC(fit, type = "HC3")
  estimates <- coef(fit)
  se <- sqrt(diag(robust_vcov))
  if (any(!is.finite(se))) stop(label, ": robust SE calculation failed")
  dfs <- df.residual(fit)
  t_values <- estimates / se
  p_values <- 2 * pt(abs(t_values), df = dfs, lower.tail = FALSE)
  critical <- qt(0.975, df = dfs)

  results <- data.frame(
    hypothesis = hypothesis, model = label, term = names(estimates),
    estimate = as.numeric(estimates), std_error_hc3 = as.numeric(se),
    t_value = as.numeric(t_values), p_value_hc3 = as.numeric(p_values),
    ci95_lower = as.numeric(estimates - critical * se),
    ci95_upper = as.numeric(estimates + critical * se),
    n_agencies = nobs(fit), r_squared = summary(fit)$r.squared,
    adjusted_r_squared = summary(fit)$adj.r.squared,
    is_primary = names(estimates) == primary_term,
    stringsAsFactors = FALSE
  )
  if (!any(results$is_primary)) stop("Primary term missing from model: ", label)
  model_tables[[label]] <<- results

  capture <- c(
    paste("MODEL:", label),
    paste("Agencies:", nobs(fit)),
    "Ordinary least squares; HC3 robust standard errors and 95% confidence intervals",
    "", capture.output(summary(fit)), "", "HC3 robust coefficient table:",
    capture.output(print(results[, c("term", "estimate", "std_error_hc3", "p_value_hc3", "ci95_lower", "ci95_upper")],
                         row.names = FALSE, digits = 5)), ""
  )
  model_summaries[[label]] <<- capture
  primary <- results[results$is_primary, , drop = FALSE]
  cat(sprintf("%-21s  agencies=%3d  coefficient=%+10.5f   p(HC3)=%.4f\n",
              label, nobs(fit), primary$estimate, primary$p_value_hc3))
  invisible(fit)
}

panel <- read_input("combined_49_month_rate_panel.csv")
flags <- read_input("h1_h2_sample_audit.csv")
check_fields(panel, c("ori", "metric", "relative_month", "clearance_rate",
                       "camera_saturation", "total_data", needed), "Main panel")
check_fields(flags, c("ori", "main_ncsl_eligible"), "Sample audit")

ids <- flags$ori[!is.na(flags$main_ncsl_eligible) & flags$main_ncsl_eligible]
a <- panel[panel$metric == "all" & panel$ori %in% ids, , drop = FALSE]
agency_info <- a[!duplicated(a$ori), c("ori", "state", "camera_saturation",
                                          "total_data", "ncsl_statute", controls), drop = FALSE]
changes <- agency_changes(a, "clearance_rate", min_months = 6L)
main <- merge(changes, agency_info, by = "ori", all.x = TRUE, sort = FALSE)
main$camera_saturation <- as.numeric(main$camera_saturation)
main$total_data <- as.numeric(main$total_data)
main <- add_controls(main)

model_fields <- c("change_pp", "camera_saturation", "total_data", "ncsl_statute",
                  paste0("z_", controls))
main <- main[complete.cases(main[, model_fields]), , drop = FALSE]
write.csv(main, file.path(out_dir, "OLS_H1_H2_agency_changes.csv"), row.names = FALSE, na = "")

ctl <- paste(paste0("z_", controls), collapse = " + ")
cat("\nSIMPLE OLS RESULTS (outcome: POST - PRE clearance-rate percentage points)\n\n")
fit_ols("H1_camera_saturation", "H1", main,
        paste("camera_saturation +", ctl, "+ ncsl_statute"), "camera_saturation")
fit_ols("H2_data_sharing", "H2", main,
        paste("total_data +", ctl, "+ ncsl_statute"), "total_data")

for (spec in c("theft", "extended")) {
  h3_file <- paste0("H3_", spec, "_paired_monthly_data.csv")
  if (!file.exists(file.path(input_dir, h3_file))) {
    stop("Missing H3 data: ", h3_file, ". Run the reporting-threshold script with the audit file.")
  }
  monthly <- read_input(h3_file)
  check_fields(monthly, c("ori", "relative_month", "rate_difference", needed),
               paste0("H3 ", spec))
  h3_change <- agency_changes(monthly, "rate_difference", min_months = 6L)
  covariates <- monthly[!duplicated(monthly$ori), needed, drop = FALSE]
  h3 <- merge(h3_change, covariates, by = "ori", all.x = TRUE, sort = FALSE)
  h3 <- add_controls(h3)
  h3_fields <- c("change_pp", "ncsl_centered", paste0("z_", controls))
  h3 <- h3[complete.cases(h3[, h3_fields]), , drop = FALSE]
  write.csv(h3, file.path(out_dir, paste0("OLS_H3_", spec, "_agency_changes.csv")),
            row.names = FALSE, na = "")

  fit_ols(paste0("H3_", spec, "_adjusted"), paste0("H3_", spec), h3,
          paste(ctl, "+ ncsl_centered"), "(Intercept)")
  fit_ols(paste0("H3_", spec, "_unadjusted"), paste0("H3_", spec), h3,
          "1", "(Intercept)")
}

all_results <- do.call(rbind, model_tables)
rownames(all_results) <- NULL
write.csv(all_results, file.path(out_dir, "OLS_ALL_COEFFICIENTS.csv"), row.names = FALSE)
primary <- all_results[all_results$is_primary, , drop = FALSE]
write.csv(primary, file.path(out_dir, "OLS_MAIN_RESULTS.csv"), row.names = FALSE)
writeLines(unlist(model_summaries, use.names = FALSE),
           con = file.path(out_dir, "OLS_MODEL_SUMMARIES.txt"))
cat("\nMain results:\n")
print(primary[, c("hypothesis", "model", "estimate", "std_error_hc3",
                  "p_value_hc3", "n_agencies")], row.names = FALSE, digits = 5)
cat("\nResults saved in: ", out_dir, "\n", sep = "")
