#' Weight QC for standard-level records
#'
#' Perform weight quality control on standard records (standard_data) and flag abnormal records.
#'
#' @details
#' Apply record-level and daily thresholds to a single robust fit:
#' \itemize{
#'   \item Flag a record when its robust weight is at or below \code{weight_threshold} (default 0.25).
#'   \item Flag a day with at least two usable records when all their robust weights are below \code{daily_weight_threshold} (default 0.90).
#' }
#'
#' @param standard_records Standard-level data
#' @param qc_method QC method: "national_standard" (the only supported method since V1.0.0).
#' @param config Configuration list
#' @param logger Optional logger object for detailed logging
#' @param threads Positive integer total CPU budget for weight QC, default 1.
#'   Weight QC uses parallel fits only when at least 50 animals each have
#'   10 or more nonmissing weight records after the absolute weight limits are applied.
#'   This count is taken before the final test weight range filter.
#' @return QC'd data with flags (is_outlier_wt)
#' @keywords internal
ZhenM_qc_weight_standard <- function(standard_records, qc_method = "national_standard", config = NULL, logger = NULL, threads = 1L) {
  cfg <- ZhenM_merge_config(config, qc_method)
  .qc_weight_standard_national(standard_records, cfg, logger, threads)
}

# Apply start/end test-weight-range filtering after weight QC.
# Keep behavior consistent with historical overall QC: remove whole animals when range fails.
#
# Apply whole-animal admission separately from selection of the phenotype window.
.apply_test_weight_range_filter <- function(dt, cfg, log_detail, method_label = "", daily_weight_col = NULL) {
  test_weight_range <- cfg$national_standard$test_weight_range %||% c(45, 110)

  removed_weight_range_records <- 0L
  removed_weight_range_animals <- 0L
  removed_ids_weight <- character()

  source_col <- if (is.null(daily_weight_col)) "weight_g" else daily_weight_col

  if (identical(cfg$national_standard$require_full_weight_range, FALSE)) {
    log_detail("Whole-animal test weight range requirement disabled")
  } else if (nrow(dt) > 0 && source_col %in% names(dt)) {
    n_before_animals <- data.table::uniqueN(dt$animal_id)
    data.table::setorder(dt, animal_id, record_date)

    weight_stats <- dt[!is.na(get(source_col)), .(first_date = min(record_date), last_date = max(record_date)), by = animal_id]
    daily_weight <- dt[!is.na(get(source_col)), .(daily_weight_g = stats::median(get(source_col), na.rm = TRUE)), by = .(animal_id, record_date)]

    animal_weight_range <- merge(weight_stats, daily_weight,
      by.x = c("animal_id", "first_date"),
      by.y = c("animal_id", "record_date"),
      all.x = TRUE
    )
    data.table::setnames(animal_weight_range, "daily_weight_g", "start_weight_kg")
    animal_weight_range[, start_weight_kg := start_weight_kg / 1000]

    animal_weight_range <- merge(animal_weight_range, daily_weight,
      by.x = c("animal_id", "last_date"),
      by.y = c("animal_id", "record_date"),
      all.x = TRUE
    )
    data.table::setnames(animal_weight_range, "daily_weight_g", "end_weight_kg")
    animal_weight_range[, end_weight_kg := end_weight_kg / 1000]

    animal_weight_range[, is_valid_range := !is.na(start_weight_kg) & !is.na(end_weight_kg) &
      start_weight_kg <= test_weight_range[1] & end_weight_kg >= test_weight_range[2]]
    invalid_animals <- animal_weight_range[is_valid_range == FALSE, animal_id]
    removed_ids_weight <- invalid_animals

    log_detail(paste0(
      "Post-weight-QC test range check [", method_label,
      "] using ", source_col,
      ": start <= ", test_weight_range[1], "kg, end >= ", test_weight_range[2], "kg"
    ))

    if (length(invalid_animals) > 0) {
      n_before <- nrow(dt)
      dt <- dt[!animal_id %in% invalid_animals]
      removed_weight_range_records <- n_before - nrow(dt)
      removed_weight_range_animals <- n_before_animals - data.table::uniqueN(dt$animal_id)

      log_detail(paste0(
        "Post-weight-QC test range removed animals: ", length(invalid_animals),
        " (Removed records: ", removed_weight_range_records, ")"
      ))
      if (length(invalid_animals) <= 20) {
        log_detail(paste0("Filtered IDs: ", paste(invalid_animals, collapse = ", ")))
      } else {
        log_detail(paste0("Filtered IDs (first 20): ", paste(head(invalid_animals, 20), collapse = ", "), ", ..."))
      }
    } else {
      log_detail("All animals meet post-weight-QC test weight range requirements")
    }
  } else {
    log_detail(paste0("Skipping post-weight-QC test range check: data is empty or missing ", source_col, " column"))
  }

  list(
    dt = dt,
    removed_records = removed_weight_range_records,
    removed_animals = removed_weight_range_animals,
    removed_ids = removed_ids_weight
  )
}

# Count only animals that can reach the existing fit, without building a
# second table of visits. The count is only needed up to the dispatch boundary.
.weight_fit_min_records <- 10L

.has_parallel_weight_cohort <- function(ids, rows_by_id, weight_g, out_of_range) {
  eligible <- 0L
  for (id in ids) {
    rows <- .row_index_of(rows_by_id, id)
    if (length(rows) < .weight_fit_min_records) next
    usable <- !is.na(weight_g[rows]) & !(out_of_range[rows] %in% TRUE)
    if (sum(usable) >= .weight_fit_min_records) {
      eligible <- eligible + 1L
      if (eligible == 50L) return(TRUE)
    }
  }
  FALSE
}

# Fit a single animal using only the original position, date, and usable weight.
.fit_weight_animal <- function(weight_records, cfg) {
  data.table::setorder(weight_records, record_date)
  # Require at least 10 weight records
  if (sum(!is.na(weight_records$weight_g)) < .weight_fit_min_records) {
    return(NULL)
  }

  # ===== Step 1: Perform RLM fitting on all weight data of each animal to get weight values =====
  # Measurement days: counting from 1
  axis <- cfg$national_standard$weight_rlm_axis
  if (is.null(axis)) axis <- "row"
  if (!axis %in% c("row", "elapsed_days")) stop("Invalid weight_rlm_axis", call.=FALSE)
  day <- if (axis == "elapsed_days") as.numeric(weight_records$record_date - min(weight_records$record_date)) else seq_len(nrow(weight_records))
  y <- weight_records$weight_g

  # Perform robust regression on all weight records
  # Model: weight ~ day + day^2
  rlm_fit_1 <- .safe_rlm_fit(y, day, formula_type = "polynomial", maxit = 60)

  if (is.null(rlm_fit_1)) {
    return(NULL)
  }

  # Calculate weight values (0-1) for each weight record
  valid <- !is.na(y) & !is.na(day)
  rlm_weights_1 <- rep(NA_real_, length(y))
  rlm_weights_1[valid] <- rlm_fit_1$w

  # Classify individual records and days separately using the fitted robust weights.
  wt_threshold <- cfg$national_standard$weight_threshold
  wt_threshold_daily <- if (!is.null(cfg$national_standard$daily_weight_threshold)) {
    as.numeric(cfg$national_standard$daily_weight_threshold)
  } else 0.90
  # A missing robust weight alone does not set a low-weight flag.
  weight_records[, flag_outlier_single := !is.na(rlm_weights_1) & rlm_weights_1 <= wt_threshold]
  weight_records[, flag_low_daily := !is.na(rlm_weights_1) & rlm_weights_1 < wt_threshold_daily]

  day_consensus <- weight_records[!is.na(rlm_weights_1),
    .(n_valid = .N, n_low = sum(flag_low_daily)), by = record_date]
  bad_dates <- day_consensus[n_valid >= 2 & n_low == n_valid, record_date]

  # Create cleaned weight column (rule 1 + rule 2 set to NA)
  weight_records[, cleaned_weight := weight_g]
  weight_records[flag_outlier_single == TRUE, cleaned_weight := NA_real_]
  weight_records[record_date %in% bad_dates, cleaned_weight := NA_real_]
  weight_records[, flag_daily_weight_low := record_date %in% bad_dates]

  # ===== Step 4: Calculate daily weight after handling abnormal data =====
  # Merge the rlm weight of each record into the table to ensure alignment with cleaned_weight
  weight_records[, rlm_weight := rlm_weights_1]

  # Weighted average: sum(cleaned_weight * rlm_weight) / sum(w)
  daily_weight_data <- weight_records[, {
    valid <- !is.na(cleaned_weight) & !is.na(rlm_weight)
    sw <- sum(cleaned_weight[valid] * rlm_weight[valid])
    sw_w <- sum(rlm_weight[valid])
    list(
      daily_weight = if (sw_w == 0) NA_real_ else sw / sw_w,
      n_records = sum(valid)
    )
  }, by = record_date]

  data.table::setorder(daily_weight_data, record_date)

  # Move the daily means from date order back to the animal's original row order.
  daily_values <- numeric(nrow(weight_records))
  daily_values[weight_records$row_idx] <- daily_weight_data$daily_weight[
    match(weight_records$record_date, daily_weight_data$record_date)
  ]
  result <- list(daily_values = daily_values, poor = nrow(daily_weight_data) < 10L ||
                   sum(!is.na(daily_weight_data$daily_weight)) < 10L)
  if (result$poor) return(result)
  result$rows <- weight_records$row_idx
  result$values <- list(rlm_weights_1, weight_records$flag_outlier_single, weight_records$flag_daily_weight_low)

  # Optional Gompertz growth-curve check.
  if (isTRUE(cfg$national_standard$use_gompertz) &&
      "gompertz_min_obs" %in% names(cfg$national_standard) &&
      nrow(daily_weight_data) >= cfg$national_standard$gompertz_min_obs) {

    x_gomp <- seq_len(nrow(daily_weight_data))
    y_gomp <- daily_weight_data$daily_weight / 1000  # Fit weights in kilograms.
    valid_gomp <- !is.na(y_gomp)

    if (sum(valid_gomp) >= cfg$national_standard$gompertz_min_obs) {
      # Use named model variables so prediction on new dates respects newdata and missing rows remain aligned.
      gomp_data <- data.frame(x = x_gomp[valid_gomp], y = y_gomp[valid_gomp])

      gompertz_fit <- tryCatch({
        A_init <- max(gomp_data$y, na.rm = TRUE) * 1.1
        B_init <- 2
        C_init <- 0.05

        stats::nls(y ~ A * exp(-B * exp(-C * x)),
                   data = gomp_data,
                   start = list(A = A_init, B = B_init, C = C_init),
                   control = stats::nls.control(
                     maxiter = cfg$national_standard$gompertz_maxiter,
                     warnOnly = TRUE))
      }, error = function(e) NULL)

      if (!is.null(gompertz_fit)) {
        pred <- stats::predict(gompertz_fit, newdata = data.frame(x = gomp_data$x))
        resid <- gomp_data$y - pred
        mad_val <- stats::mad(resid, na.rm = TRUE)

        if (mad_val > 0) {
          outliers_logical <- abs(resid) >
            cfg$national_standard$gompertz_mad_multiplier * mad_val
          outlier_dates <- daily_weight_data$record_date[valid_gomp][outliers_logical]

          result$gompertz_dates <- outlier_dates
        }
      }
    }
  }
  result
}

# Limit the work sent to a child by both animal count and record count. A single
# animal whose input exceeds the usual limit remains intact in its own group.
.weight_batch_indices <- function(row_counts, workers) {
  per_batch <- min(96L, max(1L, floor(length(row_counts) / workers)))
  group <- integer(length(row_counts))
  batch <- 1L
  records <- pigs <- 0L
  for (i in seq_along(row_counts)) {
    if (pigs > 0L && (pigs >= per_batch || records + row_counts[[i]] > 64000L)) {
      batch <- batch + 1L
      records <- pigs <- 0L
    }
    group[[i]] <- batch
    records <- records + row_counts[[i]]
    pigs <- pigs + 1L
  }
  split(seq_along(row_counts), group)
}

.fit_weight_batch <- function(label, cfg, pigs) {
  lapply(pigs, .fit_weight_animal, cfg = cfg)
}

#' National standard weight QC for standard records
#' @param standard_records Standardized measurement records.
#' @param cfg Merged quality-control configuration.
#' @param logger Optional logger for detailed messages.
#' @param threads Positive integer total CPU budget for weight QC, default 1.
#'   Weight QC uses parallel fits only when at least 50 animals each have
#'   10 or more nonmissing weight records after the absolute weight limits are applied.
#'   This count is taken before the final test weight range filter.
#' @keywords internal
.qc_weight_standard_national <- function(standard_records, cfg, logger = NULL, threads = 1L) {
  threads <- .validate_reader_threads(threads)
  restore_threads <- .single_thread_scope()
  on.exit(restore_threads(), add = TRUE)
  dt <- data.table::as.data.table(data.table::copy(standard_records))

  if ("weight_time" %in% names(dt) && !"is_weight_only" %in% names(dt)) {
    dt <- .yx_event_rows(ZhenM_validate_standard_records(dt, strict = FALSE))
  }
  # Create logger helpers
  loggers <- .create_logger_helpers(logger)
  log_info <- loggers$log_info
  log_detail <- loggers$log_detail
  log_subsection <- loggers$log_subsection

  log_subsection("Phase 2: Weight QC (National Standard) - Standard Records")

  n_total <- nrow(dt)
  n_animals <- data.table::uniqueN(dt$animal_id)

  log_detail(paste0("Weight QC input records: ", n_total, ", animals: ", n_animals))

  # Initialize QC flag columns
  dt <- .init_qc_flags(dt, method = "national_standard")
  dt[, flag_Gompertz_WT := FALSE]

  # Range check (Task 2.3)
  weight_range <- .normalize_weight_range(cfg$national_standard$weight_range)
  dt[!is.na(weight_g), flag_weight_out_of_range :=
       weight_g < weight_range[1] | weight_g > weight_range[2]]

  log_detail(paste0("Weight range threshold: [", weight_range[1], ", ", weight_range[2], "] g"))
  log_detail(paste0("RLM weight threshold (single record): ", cfg$national_standard$weight_threshold))
  log_detail(paste0("Minimum growth curve R\u00b2: ", cfg$national_standard$growth_curve_r2_min))

  # No need to pre-compute daily average weight, this will be calculated dynamically in the loop

  # Robust regression weight-based QC (Task 2.6)
  ids <- unique(dt$animal_id)
  pb <- .zhenm_progress(length(ids), "Weight QC (Standard)") # Progress bar

  # Index records by animal without changing their order.
  rows_by_id <- .build_row_index(dt)

  rlm_processed_count <- 0L
  rlm_skipped_count <- 0L
  growth_poor <- logical(length(ids))
  fit_config <- list(national_standard = cfg$national_standard[intersect(names(cfg$national_standard),
    c("weight_rlm_axis", "weight_threshold", "daily_weight_threshold", "use_gompertz", "gompertz_min_obs",
      "gompertz_maxiter", "gompertz_mad_multiplier"))])
  rows_for <- function(i) .row_index_of(rows_by_id, ids[[i]])
  pig_input <- function(i) {
    rows <- rows_for(i)
    data.table::setDT(list(row_idx = seq_along(rows), record_date = dt$record_date[rows],
      weight_g = replace(dt$weight_g[rows], dt$flag_weight_out_of_range[rows] %in% TRUE, NA_real_)))
  }
  apply_fit <- function(fit, i) {
    .zhenm_progress_tick(pb)
    if (is.null(fit)) {
      rlm_skipped_count <<- rlm_skipped_count + 1L
      return(invisible(NULL))
    }
    rlm_processed_count <<- rlm_processed_count + 1L
    idx <- rows_for(i)
    data.table::set(dt, i = idx, j = "weighted_avg_weight_per_day", value = fit$daily_values)
    if (fit$poor) {
      growth_poor[[i]] <<- TRUE
      return(invisible(NULL))
    }
    data.table::set(dt, i = idx[fit$rows],
      j = c("rlm_weight", "flag_weight_low", "flag_daily_weight_low"), value = fit$values)
    if (length(fit$gompertz_dates)) {
      affected <- idx[dt$record_date[idx] %in% fit$gompertz_dates]
      data.table::set(dt, i = affected, j = "flag_Gompertz_WT", value = TRUE)
    }
    invisible(NULL)
  }

  warnings_are_errors <- isTRUE(getOption("warn", 0L) >= 2)
  workers <- 1L
  if (threads > 1L && length(ids) >= 50L && !warnings_are_errors) {
    budget <- as.integer(min(threads, length(ids), .reader_cpu_budget()))
    if (budget > 1L && .has_parallel_weight_cohort(ids, rows_by_id, dt$weight_g,
                                                   dt$flag_weight_out_of_range)) {
      workers <- budget
    }
  }
  if (workers == 1L) {
    for (i in seq_along(ids)) apply_fit(.fit_weight_animal(pig_input(i), fit_config), i)
  } else {
    row_counts <- lengths(rows_by_id[as.character(ids)])
    groups <- .weight_batch_indices(row_counts, workers)
    labels <- paste("weight QC batch", seq_along(groups))
    .read_ordered_files(labels, workers, .fit_weight_batch,
      collect = function(results, label, index) {
        for (i in seq_along(results)) apply_fit(results[[i]], groups[[index]][[i]])
      }, args = function() list(fit_config),
      prepare = function(index) list(lapply(groups[[index]], pig_input)))
  }
  animals_to_delete <- ids[growth_poor]

  # If data is completely insufficient or RLM fails severely, mark all original data of the animal
  if (length(animals_to_delete) > 0) {
    dt[animal_id %in% animals_to_delete, flag_growth_curve_poor := TRUE]
  }

  dt[, is_outlier_wt := flag_weight_out_of_range | flag_weight_low | flag_daily_weight_low | flag_growth_curve_poor | flag_Gompertz_WT]

  range_filter <- .apply_test_weight_range_filter(
    dt,
    cfg,
    log_detail,
    method_label = "national_standard",
    daily_weight_col = "weighted_avg_weight_per_day"
  )
  dt <- range_filter$dt

  # Detailed statistics logs
  n_out_of_range <- sum(dt$flag_weight_out_of_range, na.rm = TRUE)
  n_weight_low <- sum(dt$flag_weight_low, na.rm = TRUE)
  n_daily_wt_low <- sum(dt$flag_daily_weight_low, na.rm = TRUE)
  n_growth_poor <- sum(dt$flag_growth_curve_poor, na.rm = TRUE)
  n_gompertz_wt <- sum(dt$flag_Gompertz_WT, na.rm = TRUE)
  n_total_outlier <- sum(dt$is_outlier_wt, na.rm = TRUE)

  log_detail(paste0("Animals successfully fitted with RLM model: ", rlm_processed_count))
  log_detail(paste0("Animals skipped for RLM model (insufficient data): ", rlm_skipped_count))
  log_detail(paste0("Animals deleted due to insufficient growth curve R\u00b2: ", length(animals_to_delete)))
  log_detail(paste0("flag_weight_out_of_range: ", n_out_of_range))
  log_detail(paste0("flag_weight_low (RLM weight too low): ", n_weight_low))
  log_detail(paste0("flag_daily_weight_low (all valid records of day below daily threshold): ", n_daily_wt_low))
  log_detail(paste0("flag_growth_curve_poor: ", n_growth_poor))
  log_detail(paste0("flag_Gompertz_WT: ", n_gompertz_wt))
  n_total_after_filter <- nrow(dt)
  outlier_pct <- if (n_total_after_filter == 0) 0 else round(n_total_outlier / n_total_after_filter * 100, 2)
  log_detail(paste0("post_weight_qc_test_range_removed_records: ", range_filter$removed_records,
                    ", removed_animals: ", range_filter$removed_animals))
  log_info(paste0("Weight QC complete: Total abnormal records flagged ", n_total_outlier, " (", outlier_pct, "%)"))

  loggers$log_summary(sprintf("Weight QC (National-Standard): out_of_range=%d, weight_low=%d, daily_wt_low=%d, growth_curve_poor=%d, Gompertz=%d, test_range_removed=%d. Total outliers=%d",
                  n_out_of_range, n_weight_low, n_daily_wt_low,
                  n_growth_poor, n_gompertz_wt, range_filter$removed_records, n_total_outlier))

  dt
}

