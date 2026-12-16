# shared calculations used by the main and reporting-threshold runs
run_models <- function(folder, outdir, min_side_months = 12L,
                       run_strict_24_sensitivity = TRUE,
                       run_outlier_sensitivity = TRUE,
                       include_threshold = FALSE) {
  dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
paths <- c(
  flock = file.path(folder, "flock-data.csv"),
  all = file.path(folder, "nibrs_49_month_clearance_rates.csv"),
  theft = file.path(folder, "nibrs_49_month_vehicle_theft_clearance_rates.csv"),
  extended = file.path(folder, "nibrs_49_month_vehicle_extended_clearance_rates.csv")
)
missing_files <- paths[!file.exists(paths)]
if (length(missing_files)) stop("Missing input file(s):\n", paste(missing_files, collapse="\n"))

# counts for H3
audit_candidates <- c(
  file.path(folder, "nibrs_vehicle_rates_audit.csv"),
  file.path(dirname(folder), "nibrs_vehicle_rates_audit.csv"),
  file.path(folder, "nibrs_master", "nibrs_vehicle_rates_audit.csv")
)
audit_file <- audit_candidates[file.exists(audit_candidates)]
audit_file <- if (length(audit_file)) audit_file[[1]] else NA_character_

write_out <- function(x, name) fwrite(as.data.table(x), file.path(outdir, name), na = "")
stop_check <- function(cond, msg) if (!isTRUE(cond)) stop(msg, call. = FALSE)
clean_ori <- function(x) toupper(trimws(as.character(x)))
num <- function(x) suppressWarnings(as.numeric(gsub("[, %$]", "", as.character(x))))
month_add <- function(d, offset) {
  yy <- as.integer(format(d, "%Y"))
  mm <- as.integer(format(d, "%m"))
  n <- yy * 12L + mm - 1L + offset
  sprintf("%04d-%02d", n %/% 12L, n %% 12L + 1L)
}
check_required <- function(dt, fields, filename) {
  absent <- setdiff(fields, names(dt))
  if (length(absent)) stop(filename, " lacks columns: ", paste(absent, collapse = ", "))
}

flock <- fread(paths[["flock"]], na.strings = c("", "NA", "N/A", "NULL"), colClasses = list(character = "ori"))
controls <- c("land_area", "population_density", "population_served",
              "poverty_rate", "median_income", "income_moe")
check_required(flock, c("ori", "adoption_date", "state", "camera_saturation", "total_data",
                        "ncsl_statute", controls), "flock-data.csv")
flock[, ori := clean_ori(ori)]
flock <- flock[!is.na(ori) & nzchar(ori)]
stop_check(!anyDuplicated(flock$ori), "Duplicate ORIs in flock-data.csv")
flock[, state := toupper(trimws(as.character(state)))]
flock[, adoption_flock := as.Date(adoption_date)]
for (nm in c("camera_saturation", "total_data", "ncsl_statute", controls)) {
  flock[, (nm) := num(get(nm))]
}
stop_check(all(is.na(flock$ncsl_statute) | flock$ncsl_statute %in% c(0, 1)),
           "ncsl_statute must contain only 0/1 among actual agencies (or NA).")
stop_check(all(is.na(flock$camera_saturation) | flock$camera_saturation >= 0), "Negative camera saturation found")
stop_check(all(is.na(flock$total_data) | flock$total_data >= 0), "Negative total_data found")
stop_check(all(is.na(flock$state) | grepl("^[A-Z]{2}$", flock$state)), "Invalid state abbreviation")

prefix <- c(all = "all_clearance_rate", theft = "vehicle_theft_clearance_rate",
            extended = "vehicle_extended_clearance_rate")
offsets <- -24:24
column_for <- function(metric, k) {
  p <- prefix[[metric]]
  if (k < 0) paste0(p, "_minus_", -k, "_months")
  else if (k > 0) paste0(p, "_plus_", k, "_months")
  else paste0(p, "_estimated_treatment_month")
}

read_rates <- function(metric) {
  p <- paths[[metric]]
  d <- fread(p, na.strings = c("", "NA", "N/A", "NULL"), colClasses = list(character = "ori"))
  cols <- vapply(offsets, function(k) column_for(metric, k), character(1))
  check_required(d, c("ori", "adoption_date", cols), basename(p))
  d[, ori := clean_ori(ori)]
  d <- d[!is.na(ori) & nzchar(ori)]
  stop_check(!anyDuplicated(d$ori), paste0("Duplicate ORIs in ", basename(p)))
  d[, adoption_nibrs := as.Date(adoption_date)]
  stop_check(!anyNA(d$adoption_nibrs), paste0("Invalid adoption dates: ", basename(p)))
  mismatch <- merge(d[, .(ori, adoption_nibrs)], flock[, .(ori, adoption_flock)], by = "ori")
  bad <- mismatch[!is.na(adoption_flock) & adoption_nibrs != adoption_flock]
  if (nrow(bad)) {
    write_out(bad, paste0("adoption_date_mismatches_", metric, ".csv"))
    stop("Adoption dates differ between flock and ", basename(p),
         "; see adoption_date_mismatches_", metric, ".csv. Regenerate rates with the updated master list.")
  }
  melted <- melt(d[, c("ori", "adoption_nibrs", cols), with = FALSE],
                 id.vars = c("ori", "adoption_nibrs"), measure.vars = cols,
                 variable.name = "raw_column", value.name = "clearance_rate")
  melted[, relative_month := offsets[match(raw_column, cols)]]
  melted[, clearance_rate := num(clearance_rate)]
  bad_values <- melted[!is.na(clearance_rate) & (clearance_rate < 0 | clearance_rate > 100)]
  stop_check(!nrow(bad_values), paste0("Clearance rates outside 0-100 in ", basename(p)))
  melted[, calendar_month := month_add(adoption_nibrs, relative_month)]
  melted[, post := as.integer(relative_month > 0)]
  melted[, metric := metric]
  melted[, c("raw_column", "adoption_nibrs") := NULL]
  melted
}

all_long <- rbindlist(lapply(names(prefix), read_rates), use.names = TRUE)
stop_check(!anyDuplicated(all_long[, .(ori, metric, relative_month)]), "Duplicate panel keys")
all_long <- merge(all_long, flock[, c("ori", "state", "adoption_flock", "camera_saturation",
                                            "total_data", "ncsl_statute", controls), with = FALSE],
                  by = "ori", all = FALSE, sort = FALSE)
write_out(all_long, "combined_49_month_rate_panel.csv")

counts <- all_long[metric == "all" & relative_month != 0,
                   .(n_pre = sum(!is.na(clearance_rate) & relative_month < 0),
                     n_post = sum(!is.na(clearance_rate) & relative_month > 0)), by = ori]
flags <- merge(flock[, c("ori", "state", "camera_saturation", "total_data", "ncsl_statute", controls), with = FALSE],
               counts, by = "ori", all.x = TRUE)
flags[is.na(n_pre), n_pre := 0L]
flags[is.na(n_post), n_post := 0L]
flags[, complete_covariates := complete.cases(.SD), .SDcols = controls]
flags[, main_eligible := n_pre >= min_side_months & n_post >= min_side_months &
        complete_covariates & !is.na(camera_saturation) & !is.na(total_data) & !is.na(state)]
flags[, main_ncsl_eligible := main_eligible & !is.na(ncsl_statute)]
flags[, strict_24_eligible := main_eligible & n_pre == 24L & n_post == 24L]
if (include_threshold) flags[, threshold := min_side_months]
write_out(flags, "h1_h2_sample_audit.csv")

model_rows <- list()
model_objects <- list()
extract_rows <- function(fit, label, hypothesis, variant, primary_term) {
  tab <- as.data.table(coeftable(fit), keep.rownames = "term")
  setnames(tab, names(tab)[2:5], c("estimate", "std_error", "statistic", "p_value"))
  tab[, `:=`(model = label, hypothesis = hypothesis, variant = variant,
             is_primary = if (identical(primary_term, "post")) term == "post" else grepl(primary_term, term, fixed = TRUE),
             nobs = nobs(fit),
             n_agencies = length(unique(fit$fixef_id[[1]])),
             adjusted_r2 = as.numeric(fitstat(fit, "ar2")))]
  if (include_threshold) tab[, threshold := min_side_months]
  tab
}
record_fit <- function(fit, label, hypothesis, variant, primary_term) {
  model_objects[[label]] <<- fit
  rr <- extract_rows(fit, label, hypothesis, variant, primary_term)
  model_rows[[label]] <<- rr
  capture.output(summary(fit), file = file.path(outdir, paste0(label, "_summary.txt")))
  invisible(fit)
}
scaled_controls <- paste0("z_", controls)
for (j in seq_along(controls)) {
  nm <- controls[[j]]; dest <- scaled_controls[[j]]
  v <- flock[[nm]]
  mu <- mean(v, na.rm = TRUE); ss <- sd(v, na.rm = TRUE)
  if (is.na(ss) || ss == 0) stop("No variation in covariate ", nm)
  all_long[, (dest) := (get(nm) - mu) / ss]
}

fit_h12 <- function(outcome, predictor, add_ncsl = TRUE, cluster = "ori",
                    strict = FALSE, drop_high = FALSE, tag = NULL) {
  eligible <- flags[if (strict) strict_24_eligible else main_eligible, ori]
  dat <- all_long[metric == "all" & relative_month != 0 &
                    ori %in% eligible & !is.na(clearance_rate)]
  if (add_ncsl) dat <- dat[!is.na(ncsl_statute)]
  if (drop_high) {
    upper <- quantile(unique(dat[, c("ori", predictor), with = FALSE])[[predictor]], .99, na.rm = TRUE)
    dat <- dat[get(predictor) <= upper]
  }
  stop_check(uniqueN(dat$ori) >= 10L, "Too few agencies for H1/H2 model")
  terms <- c("post", paste0("post:", predictor), paste0("post:", scaled_controls))
  if (add_ncsl) terms <- c(terms, "post:ncsl_statute")
  form <- as.formula(paste("clearance_rate ~", paste(terms, collapse = " + "),
                           "| ori + calendar_month"))
  vc <- as.formula(paste("~", cluster))
  if (cluster == "state" && uniqueN(dat$state) < 15)
    warning("State clustering has fewer than 15 state clusters; interpret p-values cautiously")
  fit <- feols(form, data = dat, vcov = vc, notes = TRUE, lean = FALSE)
  id <- if (is.null(tag)) paste0(outcome, "_", if (add_ncsl) "ncsl" else "state_cluster") else tag
  record_fit(fit, id, outcome, paste0(if (add_ncsl) "ncsl_yes" else "ncsl_no", "; cluster_", cluster,
                                           if (strict) "; complete_24" else "",
                                           if (drop_high) "; top_1pct_removed" else ""), predictor)
  invisible(fit)
}

for (hyp in c("H1", "H2")) {
  pred <- if (hyp == "H1") "camera_saturation" else "total_data"
  fit_h12(hyp, pred, TRUE, "ori", tag = paste0(hyp, "_A_ncsl_agency_cluster"))
  fit_h12(hyp, pred, FALSE, "state", tag = paste0(hyp, "_B_state_cluster"))
  fit_h12(hyp, pred, TRUE, "state", tag = paste0(hyp, "_C_ncsl_state_cluster_check"))
  if (run_strict_24_sensitivity && sum(flags$strict_24_eligible) >= 10)
    fit_h12(hyp, pred, TRUE, "ori", strict = TRUE, tag = paste0(hyp, "_D_complete_24_months"))
  if (run_outlier_sensitivity)
    fit_h12(hyp, pred, TRUE, "ori", drop_high = TRUE, tag = paste0(hyp, "_E_top_1pct_predictor_removed"))
}

h3_success <- FALSE
if (is.na(audit_file)) {
  warning("H3 requires nibrs_vehicle_rates_audit.csv")
} else {
  a <- fread(audit_file, na.strings = c("", "NA", "N/A", "NULL"), colClasses = list(character = "ori"))
  check_required(a, c("dataset", "ori", "adoption_date", "relative_month",
                       "calendar_month", "status", "reported_offenses", "cleared_offenses"),
                 basename(audit_file))
  a[, ori := clean_ori(ori)]
  a[, dataset := tolower(trimws(dataset))]
  a <- a[dataset %in% c("all", "theft", "extended") & relative_month != 0 &
           ori %in% flock$ori]
  a[, relative_month := as.integer(relative_month)]
  a[, reported_offenses := num(reported_offenses)]
  a[, cleared_offenses := num(cleared_offenses)]
  stop_check(!anyDuplicated(a[, .(ori, dataset, relative_month)]),
             "Duplicate H3 audit keys: check that audit is from a single extractor run")
  valid_a <- a[status == "ok" & reported_offenses > 0 &
                 !is.na(cleared_offenses) & cleared_offenses >= 0 &
                 cleared_offenses <= reported_offenses]
  ratecheck <- merge(valid_a, all_long[, .(ori, metric, relative_month, clearance_rate)],
                     by.x = c("ori", "dataset", "relative_month"),
                     by.y = c("ori", "metric", "relative_month"), all.x = TRUE)
  ratecheck[, implied_rate := 100 * cleared_offenses / reported_offenses]
  badrate <- ratecheck[is.na(clearance_rate) | abs(clearance_rate - implied_rate) > 0.02]
  if (nrow(badrate)) {
    write_out(badrate, "H3_AUDIT_RATE_MISMATCH.csv")
  } else {
    setkey(valid_a, ori, relative_month, dataset)
    for (veh in c("theft", "extended")) {
      comp <- merge(valid_a[dataset == "all", .(ori, relative_month,
                            all_reported = reported_offenses, all_cleared = cleared_offenses)],
                    valid_a[dataset == veh, .(ori, relative_month,
                            veh_reported = reported_offenses, veh_cleared = cleared_offenses)],
                    by = c("ori", "relative_month"))
      comp[, `:=`(other_reported = all_reported - veh_reported,
                  other_cleared = all_cleared - veh_cleared)]
      bad <- comp[other_reported < 0 | other_cleared < 0 | other_cleared > other_reported]
      if (nrow(bad)) {
        write_out(bad, paste0("H3_", veh, "_INVALID_COUNT_SUBTRACTION.csv"))
        next
      }
      comp <- comp[veh_reported > 0 & other_reported > 0]
      comp[, `:=`(vehicle_rate = 100 * veh_cleared / veh_reported,
                  other_rate = 100 * other_cleared / other_reported)]
      comp <- merge(comp, flock[, c("ori", "state", "adoption_flock", "ncsl_statute", controls), with = FALSE],
                    by = "ori", all = FALSE)
      comp[, `:=`(post = as.integer(relative_month > 0),
                  calendar_month = month_add(adoption_flock, relative_month),
                  rate_difference = vehicle_rate - other_rate)]
      h3audit <- comp[, .(paired_pre = sum(relative_month < 0), paired_post = sum(relative_month > 0)), by = ori]
      h3audit <- merge(flock[, .(ori, state, ncsl_statute)], h3audit, by = "ori", all.x = TRUE)
      h3audit[is.na(paired_pre), paired_pre := 0L]
      h3audit[is.na(paired_post), paired_post := 0L]
      h3audit[, eligible := paired_pre >= min_side_months & paired_post >= min_side_months]
      write_out(h3audit, paste0("H3_", veh, "_sample_audit.csv"))
      comp <- comp[ori %in% h3audit[eligible == TRUE, ori]]
      if (uniqueN(comp$ori) < 10) {
        next
      }
      write_out(comp, paste0("H3_", veh, "_paired_monthly_data.csv"))
      for (j in seq_along(controls)) {
        nm <- controls[[j]]; dest <- scaled_controls[[j]]
        v <- flock[[nm]]; mu <- mean(v, na.rm = TRUE); ss <- sd(v, na.rm = TRUE)
        comp[, (dest) := (get(nm) - mu) / ss]
      }
      comp <- comp[complete.cases(comp[, ..scaled_controls])]
      base_terms <- c("post", paste0("post:", scaled_controls))
      for (variant in c("A_ncsl_agency_cluster", "B_state_cluster", "C_ncsl_state_cluster_check")) {
        add_ncsl <- variant != "B_state_cluster"
        cluster <- if (variant == "A_ncsl_agency_cluster") "ori" else "state"
        dd <- if (add_ncsl) comp[!is.na(ncsl_statute)] else copy(comp)
        if (uniqueN(dd$ori) < 10) next
        terms <- c(base_terms, if (add_ncsl) "post:ncsl_statute")
        f <- as.formula(paste("rate_difference ~ ", paste(terms, collapse = " + "),
                              " | ori + calendar_month"))
        fit <- feols(f, data = dd, vcov = as.formula(paste0("~", cluster)))
        record_fit(fit, paste0("H3_", veh, "_", variant),
                   paste0("H3_", veh), variant, "post")
      }
      h3_success <- TRUE
    }
  }
}

pretrend_rows <- list()
for (hyp in c("H1", "H2")) {
  predictor <- if (hyp == "H1") "camera_saturation" else "total_data"
  eligible <- flags[main_ncsl_eligible == TRUE, ori]
  pre <- all_long[metric == "all" & relative_month < 0 & !is.na(clearance_rate) & ori %in% eligible]
  pre[, centered_pre_month := relative_month + 12.5]
  f <- as.formula(paste0("clearance_rate ~ centered_pre_month:", predictor,
                        " + ", paste(paste0("centered_pre_month:", scaled_controls), collapse = " + "),
                        " | ori + calendar_month"))
  tryCatch({
    fm <- feols(f, data = pre, vcov = ~ori)
    record_fit(fm, paste0(hyp, "_PRETREND_DIAGNOSTIC"), hyp, "pretrend_only", predictor)
  }, error = function(e) warning(conditionMessage(e)))
}

if (length(model_rows)) {
  tbl <- rbindlist(model_rows, fill = TRUE)
  if (include_threshold) setcolorder(tbl, c("threshold", "hypothesis", "model", "variant", "term", "is_primary",
                     "estimate", "std_error", "statistic", "p_value", "nobs",
                     "n_agencies", "adjusted_r2"))
  else setcolorder(tbl, c("hypothesis", "model", "variant", "term", "is_primary",
                     "estimate", "std_error", "statistic", "p_value", "nobs",
                     "n_agencies", "adjusted_r2"))
  write_out(tbl, "ALL_MODEL_COEFFICIENTS.csv")
  primary_results <- copy(tbl[is_primary == TRUE])
  primary_results[, p_holm_across_A_tests := NA_real_]
  ix <- which(grepl("_A_ncsl_agency_cluster$", primary_results$model))
  if (length(ix)) primary_results[ix, p_holm_across_A_tests := p.adjust(p_value, method = "holm")]
  write_out(primary_results, "PRIMARY_COEFFICIENTS_ONLY.csv")
  summary_tbl <- tbl[is_primary == TRUE, .(hypothesis, model, term, estimate,
                                           std_error, p_value, nobs, n_agencies)]
  print(summary_tbl)
}


}
