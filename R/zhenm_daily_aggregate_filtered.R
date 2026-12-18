#' Aggregate standard records to daily records with QC filtering
#'
#' Calculates daily aggregated data from quality-controlled standard records,
#' excluding weight and feed records flagged as anomalous.
#' Supports two input formats:
#' 1. Original format (from ZhenM_read_data): ID, AGE, DFI, Visit_time, Feed_intake, Weight, Duration, Location
#' 2. New format (from ZhenM_validate_standard_records): animal_id, record_date, feed_g, weight_g, etc.
#'
#' V0.2.2 Updates:
#' - Weight inheritance: Prioritizes pre-calculated daily weight metrics from Step 3 
#'   (weighted_avg_weight_per_day or median_weight_per_day), outputting as daily_weight_g
#' - Feed QC: If any record on a given day has flag_feed_out_of_range as TRUE, 
#'   the daily_feed_g for that day is set to NA.
#'
#' @param standard_records Standard-record-level data with QC flags
#' @param config Optional configuration list (merged via ZhenM_merge_config). Controls the
#'   optional FCR anchor correction (`national_standard$use_fcr_anchor`), the correction
#'   mechanism switches (`use_record_feed_correction`, `use_lmm_feed_correction`) and the
#'   LMM covariate truncation bounds (`lmm_trim_dfie_g`, `lmm_trim_otde_s`).
#'   NULL keeps default behaviour.
#' By default the daily intake comes from corrected visits. Enabling the mixed model attempts to replace eligible daily values with its estimates.
#' @return A daily-level table aggregated by animal and date with daily_weight_g and enhanced feed QC
#' @export
ZhenM_standard_to_daily_filtered <- function(standard_records, config = NULL) {
  .aggregate_records_with_qc(standard_records, config)
}

.aggregate_records_with_qc <- function(standard_records, config, visit_export = NULL) {
  if (!data.table::is.data.table(standard_records)) {
    standard_records <- data.table::as.data.table(standard_records)
  }
  
  dt <- data.table::copy(standard_records)
  if ("weight_time" %in% names(dt) && !"is_weight_only" %in% names(dt)) {
    if (!is.null(visit_export)) stop("Visit export requires already separated measurement rows.", call. = FALSE)
    dt <- .yx_event_rows(ZhenM_validate_standard_records(dt, strict = FALSE))
  }
  
  # Detect input format and unify column names
  # Original format column mapping
  col_mapping <- list(
    animal_id = c("animal_id", "ID"),
    record_date = c("record_date"),  # Fall back to the visit date if no record date is supplied.
    weight = c("weight_g", "Weight"),
    feed = c("feed_g", "Feed_intake"),
    duration = c("duration_sec", "Duration"),
    age = c("age_day", "AGE"),
    daily_feed = c("daily_feed_g", "DFI"),
    location = c("location", "Location"),
    visit_time = c("start_time", "Visit_time"),
    end_time = c("end_time", "End_time")
  )
  
  # Find actually existing column names
  find_col <- function(candidates) {
    for (col_name in candidates) {
      if (col_name %in% names(dt)) return(col_name)
    }
    return(NULL)
  }
  
  id_col <- find_col(col_mapping$animal_id)
  wt_col <- find_col(col_mapping$weight)
  feed_col <- find_col(col_mapping$feed)
  dur_col <- find_col(col_mapping$duration)
  age_col <- find_col(col_mapping$age)
  dfi_col <- find_col(col_mapping$daily_feed)
  loc_col <- find_col(col_mapping$location)
  visit_col <- find_col(col_mapping$visit_time)
  
  if (is.null(id_col)) {
    stop("Cannot find animal ID column (animal_id or ID)", call. = FALSE)
  }
  
  # Create record_date (if it does not exist)
  if (!"record_date" %in% names(dt)) {
    if (!is.null(visit_col)) {
      dt[, record_date := ZhenM_safe_to_idate(get(visit_col))]
    } else {
      stop("Cannot determine record_date: no Visit_time or record_date column", call. = FALSE)
    }
  }
  
  # Check if pre-calculated daily weight metrics exist (computed in Step 3)
  has_national_weight <- "weighted_avg_weight_per_day" %in% names(dt)

  # Check if feed intake QC flags exist
  has_feed_out_of_range <- "flag_feed_out_of_range" %in% names(dt)

  # If no feed range flag exists, create default (all FALSE)
  if (!has_feed_out_of_range) {
    dt[, flag_feed_out_of_range := FALSE]
  }

  # Check if QC flag columns exist
  has_wt_qc <- "is_outlier_wt" %in% names(dt)
  has_feed_qc <- "is_outlier_feed" %in% names(dt)
  
  # If no QC flags exist, create defaults (all FALSE)
  if (!has_wt_qc) {
    dt[, is_outlier_wt := FALSE]
  }
  if (!has_feed_qc) {
    dt[, is_outlier_feed := FALSE]
  }

  # Check if weighted_avg_weight_per_day exists and if so, filter it directly before aggregation
  if (has_national_weight) {
      dt[is_outlier_wt == TRUE, weighted_avg_weight_per_day := NA_real_]
  }

  # Create filtered weight and feed columns
  if (!is.null(wt_col)) {
    dt[, weight_filtered := ifelse(is_outlier_wt == TRUE, NA_real_, get(wt_col))]
  } else {
    dt[, weight_filtered := NA_real_]
  }
  
  # Resolve the record and daily correction switches independently.
  ns_cfg <- if (!is.null(config)) config$national_standard else NULL
  use_record_fix <- if (!is.null(ns_cfg$use_record_feed_correction)) {
    isTRUE(ns_cfg$use_record_feed_correction)
  } else TRUE
  # A missing mixed-model switch has the same meaning as the package default.
  use_lmm_fix <- if (!is.null(ns_cfg$use_lmm_feed_correction)) {
    isTRUE(ns_cfg$use_lmm_feed_correction)
  } else FALSE

  # Correct flagged visits before summing intake. If record correction is disabled or unavailable, zero the flagged amounts.
  # The optional mixed model reads the original visit values; an unsuccessful fit leaves the daily aggregate intact.
  audit_visits <- !is.null(visit_export)
  record_action <- NULL
  if (!is.null(feed_col) && use_record_fix) {
    corrected <- .correct_feed_records(
      dt, speed_max = if (!is.null(ns_cfg$speed_max)) as.numeric(ns_cfg$speed_max) else 170, audit = audit_visits)
    if (corrected$success) {
      record_action <- corrected$record_action
      dt[, feed_filtered := corrected$feed_corrected]
    } else {
      dt[, feed_filtered := ifelse(is_outlier_feed == TRUE, 0, get(feed_col))]
    }
  } else if (!is.null(feed_col)) {
    # Use zero for flagged visits when record correction is disabled.
    dt[, feed_filtered := ifelse(is_outlier_feed == TRUE, 0, get(feed_col))]
  } else {
    dt[, feed_filtered := 0]
  }
  
  # Distinguish a measured zero from a zero synthesized by record correction.
  raw_feed <- if (is.null(feed_col)) rep(NA_real_, nrow(dt)) else dt[[feed_col]]
  valid_zero <- is.finite(raw_feed) & raw_feed == 0 & !(dt$is_outlier_feed %in% TRUE)
  if ("flag_speed_too_slow" %in% names(dt)) {
    # Zero intake necessarily implies zero speed. Other equipment/QC faults still apply.
    slow_only <- dt$flag_speed_too_slow %in% TRUE
    for (f in intersect(c("flag_duration_negative", "flag_duration_too_long",
                          "flag_speed_zero_long_duration", "flag_STL_FI",
                          "flag_feed_negative", "flag_feed_too_high", "flag_duration_zero_with_feed",
                          "flag_speed_too_fast", "flag_speed_extreme_low_feed"), names(dt))) {
      slow_only <- slow_only & !(dt[[f]] %in% TRUE)
    }
    valid_zero <- valid_zero | (is.finite(raw_feed) & raw_feed == 0 & slow_only)
  }
  dt[, .feed_zero := valid_zero]
  dt[, .feed_positive := is.finite(raw_feed) & raw_feed > 0 & is.finite(feed_filtered) & feed_filtered > 0]
  dt[, .feed_nonzero := is.finite(raw_feed) & raw_feed != 0]
  unchanged_positive <- is.finite(raw_feed) & raw_feed > 0 & is.finite(dt$feed_filtered) &
    abs(raw_feed - dt$feed_filtered) <= 1e-6 & dt$is_outlier_feed %in% FALSE
  dt[, .feed_anchor_visit_g := ifelse(valid_zero | unchanged_positive, raw_feed, NA_real_)]

  # Get age column values
  get_age <- if (!is.null(age_col)) dt[[age_col]] else rep(NA_real_, nrow(dt))
  
  # Get duration column values
  get_dur <- if (!is.null(dur_col)) dt[[dur_col]] else rep(NA_real_, nrow(dt))
  
  # Get location column values
  get_loc <- if (!is.null(loc_col)) dt[[loc_col]] else rep(NA_character_, nrow(dt))
  
  # Store these values in dt for usage during aggregation
  dt[, .age_val := get_age]
  dt[, .dur_val := get_dur]
  dt[, .loc_val := get_loc]
  
  # Aggregate to daily level
  dt[, .feeding_visit := if ("is_weight_only" %in% names(dt)) !is_weight_only else TRUE]
  result <- dt[
    ,
    .(
      # Daily feed intake: Smart QC filtering logic
      daily_feed_g = if (any(flag_feed_out_of_range == TRUE, na.rm = TRUE)) {
        # Scenario 1: Has out-of-range records, set the whole day to NA (equipment failure)
        NA_real_
      } else {
        # Scenario 2: No out-of-range records, check for valid feed intakes
        valid_feed <- feed_filtered[feed_filtered > 0 & !is.na(feed_filtered)]
        if (length(valid_feed) == 0) {
          # All records for the day were flagged as anomalies (e.g., duration/speed issues), set to NA and wait for imputation
          NA_real_
        } else {
          # Has normal feed records, sum valid values
          sum(valid_feed, na.rm = TRUE)
        }
      },

      feed_was_observed = !any(flag_feed_out_of_range %in% TRUE) &&
        (any(.feed_positive) || (any(.feed_zero) && !any(.feed_nonzero))),
      .measured_zero_day = !any(flag_feed_out_of_range %in% TRUE) &&
        any(.feed_zero) && !any(.feed_nonzero),
      .feed_anchor_raw_g = {
        visit_feed <- .feed_anchor_visit_g[.feeding_visit %in% TRUE]
        if (length(visit_feed) && all(is.finite(visit_feed))) sum(visit_feed) else NA_real_
      },

      # Weight: Use pre-calculated weighted average weight from national standard method
      daily_weight_g = if (has_national_weight) {
        # National method: use pre-calculated weighted average weight
        # Exclude records where the weight is explicitly flagged as an outlier
        # A visit without a measured weight cannot establish support for a daily weight.
        valid_ww <- weighted_avg_weight_per_day[
          !is.na(weight_filtered) & is_outlier_wt == FALSE]
        if (length(valid_ww) > 0 && any(!is.na(valid_ww))) {
          data.table::first(stats::na.omit(valid_ww))
        } else {
          NA_real_
        }
      } else {
        # Fallback: recalculate from raw weight column
        if (all(is.na(weight_filtered))) {
          NA_real_
        } else {
          stats::median(weight_filtered, na.rm = TRUE)
        }
      },
      
      # Age: Take the first non-NA value of the day
      age_day = if (all(is.na(.age_val))) NA_real_ else data.table::first(stats::na.omit(.age_val)),
      
      # Visit count statistics
      visits_n = sum(.feeding_visit),
      visits_n_valid = sum(.feeding_visit & is_outlier_feed == FALSE, na.rm = TRUE),
      
      # Total duration: Filtered valid duration
      total_duration_sec = sum(ifelse(is_outlier_feed == FALSE, .dur_val, 0), na.rm = TRUE),
      
      # Location: Aggregation
      location = paste(unique(stats::na.omit(.loc_val)), collapse = ";"),

      # QC statistics
      n_outlier_wt = sum(is_outlier_wt == TRUE, na.rm = TRUE),
      n_outlier_feed = sum(is_outlier_feed == TRUE, na.rm = TRUE),
      has_feed_out_of_range_today = any(flag_feed_out_of_range == TRUE, na.rm = TRUE)
    ),
    by = c(id_col, "record_date")
  ]
  
  # Rename ID column to standard name
  if (id_col != "animal_id") {
    data.table::setnames(result, id_col, "animal_id")
  }
  
  if (audit_visits) {
    .write_visit_feed_fields(visit_export, dt, result, id_col, raw_feed, valid_zero, record_action)
  }
  data.table::setorder(result, animal_id, record_date)

  if (.partial_feed_method(config) == "kalman_pooled") {
    result <- .partial_feed_evidence(dt, id_col, feed_col, result)
  }

  # ==== LMM Daily Feed Intake Correction Module ====
  # Reserve breed interface (if breed column exists)
  has_breed <- "breed" %in% names(dt)
  if (has_breed) {
    breed_map <- unique(dt[!is.na(breed), .(animal_id, breed)])
    if (nrow(breed_map) > 0) {
      result <- merge(result, breed_map, by = "animal_id", all.x = TRUE)
    }
  }

  # Attempt the daily mixed model whenever requested, independently of record-level correction.
  if (use_lmm_fix) {
    result <- .apply_feed_lmm_correction(result, dt[.feeding_visit == TRUE], ns_cfg)
  } else {
    # Apply the daily limits to the record-corrected totals.
    result <- .finalize_daily_feed(result, .feed_daily_max_g(ns_cfg))
  }
  # =================================================

  # Optionally cap daily feed against the weight-stage FCR range.
  if (!is.null(config) && isTRUE(config$national_standard$use_fcr_anchor)) {
    result <- .correct_feed_with_fcr_anchor(result, config)
  }

  result[flag_daily_feed_over_limit %in% TRUE, feed_was_observed := FALSE]
  result[.measured_zero_day %in% TRUE,
         c("daily_feed_g", "flag_daily_feed_nonpositive") := .(0, FALSE)]
  result[, feed_anchor_reliable := feed_was_observed %in% TRUE & is.finite(daily_feed_g) &
           is.finite(.feed_anchor_raw_g) & abs(daily_feed_g - .feed_anchor_raw_g) <= 1e-6]
  result[, c(".measured_zero_day", ".feed_anchor_raw_g") := NULL]

  # Add attributes
  attr(result, "qc_filtered") <- TRUE
  attr(result, "source_format") <- if (id_col == "ID") "original" else "new"
  
  result
}

#' Validate corrected daily intake
#'
#' Flag amounts above the configured upper limit and nonpositive amounts, then set invalid daily values to missing.
#' Apply this check after correction. Training-set limits operate separately on error-specific covariates.
#'
#' @param dt Daily data.table containing daily_feed_g.
#' @param feed_max_g Upper limit in grams; the default is 6000 g.
#' @return The table updated by reference with upper-limit and nonpositive flags.
#' @keywords internal
.finalize_daily_feed <- function(dt, feed_max_g = 6000) {
  dt[, flag_daily_feed_over_limit := !is.na(daily_feed_g) & daily_feed_g > feed_max_g]
  # Track nonpositive corrections separately from upper-limit violations.
  dt[, flag_daily_feed_nonpositive := !is.na(daily_feed_g) & daily_feed_g <= 0]
  dt[!is.na(daily_feed_g) & (daily_feed_g <= 0 | flag_daily_feed_over_limit == TRUE),
     daily_feed_g := NA_real_]
  dt[]
}

#' Get the daily feed limit in grams
#'
#' Convert the upper bound of the configured feed range to grams. Fall back to 6000 g when the range is unavailable.
#'
#' @param ns_cfg National-standard configuration or NULL.
#' @return A single upper bound in grams.
#' @keywords internal
.feed_daily_max_g <- function(ns_cfg) {
  if (is.null(ns_cfg) || is.null(ns_cfg$feed_intake_range)) return(6000)
  rng <- .normalize_feed_range(ns_cfg$feed_intake_range)
  if (length(rng) < 2 || !is.finite(rng[2])) 6000 else as.numeric(rng[2])
}

#' Record-level feed intake correction by flag type (physics caps)
#'
#' Corrects the feed intake of flagged records using flag-specific physical
#' rules instead of zeroing them out or predicting from a regression. A flagged
#' record still represents a real feeding event whose recorded amount is at
#' most some physiological upper bound.
#'
#' @param dt Standard-record-level data.table with feed QC flags
#' @param speed_max Physiological feeding-rate cap in g/min, used to cap
#'   speed_too_fast records (feed \u2264 speed_max \u00d7 duration/60). Defaults to 170;
#'   callers should thread `ns_cfg$speed_max` so the record-level cap and the
#'   LMM add-back cap (issue #12) stay on the same config value.
#' @param audit Logical. When TRUE, include row-aligned codes for applied record actions.
#' @return A list with success and the row-aligned numeric feed_corrected vector.
#'   A successful call also returns integer record_action codes when audit is TRUE.
#' @keywords internal
.correct_feed_records <- function(dt, speed_max = 170, audit = FALSE) {
  feed_col <- if ("feed_g" %in% names(dt)) "feed_g"
              else if ("Feed_intake" %in% names(dt)) "Feed_intake" else NULL
  if (is.null(feed_col) || !"is_outlier_feed" %in% names(dt)) {
    return(list(success = FALSE, feed_corrected = NULL))
  }

  dur_col <- if ("duration_sec" %in% names(dt)) "duration_sec"
             else if ("Duration" %in% names(dt)) "Duration" else NULL

  # Work on the feed vector so record correction leaves the caller's table intact.
  #
  fc <- as.numeric(dt[[feed_col]])
  action <- if (audit) rep.int(0L, length(fc)) else NULL

  # The caller supplies the configured maximum intake rate in grams per minute.

  # Remove amounts attributed to noise.
  if ("flag_feed_negative" %in% names(dt)) {
    if (audit) {
      zeroed <- dt[["flag_feed_negative"]] %in% TRUE & !is.na(fc) & fc != 0
      action[zeroed] <- 1L
    }
    fc[dt[["flag_feed_negative"]] %in% TRUE] <- 0
  }
  if ("flag_speed_extreme_low_feed" %in% names(dt)) {
    if (audit) {
      zeroed <- dt[["flag_speed_extreme_low_feed"]] %in% TRUE & !is.na(fc) & fc != 0
      action[zeroed] <- 2L
    }
    fc[dt[["flag_speed_extreme_low_feed"]] %in% TRUE] <- 0
  }
  if ("flag_speed_zero_long_duration" %in% names(dt)) {
    if (audit) {
      zeroed <- dt[["flag_speed_zero_long_duration"]] %in% TRUE & !is.na(fc) & fc != 0
      action[zeroed] <- 3L
    }
    fc[dt[["flag_speed_zero_long_duration"]] %in% TRUE] <- 0
  }

  # Cap fast visits at the maximum rate times their duration in minutes.
  if ("flag_speed_too_fast" %in% names(dt) && !is.null(dur_col)) {
    .cap <- speed_max * as.numeric(dt[[dur_col]]) / 60
    hit <- which(dt[["flag_speed_too_fast"]] %in% TRUE & !is.na(.cap) & .cap > 0)
    if (audit) action[hit[which(fc[hit] > .cap[hit])]] <- 4L
    if (length(hit) > 0) fc[hit] <- pmin(fc[hit], .cap[hit])
  }

  # Cap unusually large visits at the animal's 99th percentile.
  if ("flag_feed_too_high" %in% names(dt)) {
    # Estimate the percentile from positive, unflagged amounts after the preceding corrections.
    keep <- !is.na(dt[["is_outlier_feed"]]) &
            dt[["is_outlier_feed"]] == FALSE &
            !is.na(fc) & fc > 0
    idx_hi <- which(dt[["flag_feed_too_high"]] %in% TRUE)
    if (any(keep) && length(idx_hi) > 0) {
      # Group only the animal ID and feed columns.
      pool <- data.table::setDT(list(animal_id = dt[["animal_id"]][keep], .fc = fc[keep]))
      p99 <- pool[, .(.p99 = stats::quantile(.fc, 0.99, na.rm = TRUE)), by = animal_id]
      p99v <- p99$.p99[match(as.character(dt[["animal_id"]][idx_hi]),
                             as.character(p99$animal_id))]
      ok <- !is.na(p99v)
      if (any(ok)) {
        j <- idx_hi[ok]
        if (audit) {
          lowered <- j[which(fc[j] > p99v[ok])]
          action[lowered] <- ifelse(action[lowered] == 4L, 6L, 5L)
        }
        fc[j] <- pmin(fc[j], p99v[ok])
      }
    }
  }

  # Duration, slow-rate and STL flags alone do not establish how much intake to remove.

  n_corrected <- sum(dt$is_outlier_feed == TRUE, na.rm = TRUE)
  message(sprintf("Record-level feed correction: corrected %d flagged records via physics rules.", n_corrected))

  result <- list(success = TRUE, feed_corrected = fc)
  if (audit) result$record_action <- action
  result
}

#' FCR anchor correction: cap daily feed intake by national FCR ranges
#'
#' Expected intake is daily gain times the weight-stage FCR. Cap large deviations at the adjusted bounds.
#'
#' @param daily_dt Daily-level data.table with daily_weight_g and daily_feed_g
#' @param config Configuration list with national_standard$fcr_ranges
#' @return daily_dt with corrected daily_feed_g and flag_feed_fcr_corrected
#' @keywords internal
.correct_feed_with_fcr_anchor <- function(daily_dt, config) {
  dt <- data.table::copy(daily_dt)
  fcr_ranges <- data.table::as.data.table(data.table::copy(
    config$national_standard$fcr_ranges))
  th <- config$national_standard$fcr_anchor_threshold
  if (is.null(th)) th <- 0.5

  dt[, flag_feed_fcr_corrected := FALSE]
  data.table::setorder(dt, animal_id, record_date)

  ids <- unique(dt$animal_id)
  # Index animals once for row-aligned updates.
  rows_by_id <- .build_row_index(dt)
  for (id in ids) {
    idx <- .row_index_of(rows_by_id, id)
    w <- dt$daily_weight_g[idx] / 1000            # kg
    f <- dt$daily_feed_g[idx]
    d <- as.numeric(dt$record_date[idx] - min(dt$record_date[idx]))

    # Daily gain in grams is undefined on the first day.
    adg <- c(NA_real_, diff(dt$daily_weight_g[idx]) / as.numeric(diff(d)))

    for (i in seq_along(idx)) {
      if (i == 1 || is.na(adg[i]) || adg[i] <= 0) next
      if (is.na(f[i]) || is.na(w[i]) || w[i] < 30 || w[i] > 120) next

      stage <- fcr_ranges[w[i] >= weight_min & w[i] < weight_max]
      if (nrow(stage) == 0) next
      fcr_min <- stage$fcr_min[1]
      fcr_max <- stage$fcr_max[1]

      upper <- adg[i] * fcr_max
      lower <- adg[i] * fcr_min

      if (f[i] > upper * (1 + th)) {
        data.table::set(dt, idx[i], "daily_feed_g", upper * (1 + th))
        data.table::set(dt, idx[i], "flag_feed_fcr_corrected", TRUE)
      } else if (f[i] < lower * (1 - th)) {
        data.table::set(dt, idx[i], "daily_feed_g", lower * (1 - th))
        data.table::set(dt, idx[i], "flag_feed_fcr_corrected", TRUE)
      }
    }
  }
  dt
}

#' Specify error-specific predictors for the daily feed mixed model
#'
#' Jiao et al. (2014) assign ETP to all 16 error types, OTD to types 1, 2 and 6-14, and FID to types 4, 5, 15 and 16.
#' The published specification has 31 terms before restricting the model to measured events.
#'
#' Types 11-14 require separate entry and exit weights. Type 7 requires a paired subsequent visit. These types are unavailable here.
#'
#' The additional daily STL flag contributes ETP only.
#'
#' @return One row per modeled term, with error type, label, source flag, predictor kind and term name.
#' The implemented specification includes ten ETP, six OTD and two FID terms.
#' @keywords internal
.lmm_covariate_spec <- function() {
  types <- data.table::data.table(
    err_type = 1:16,
    label = c("FIV-low", "FIV-high", "FIV-0", "OTV-low", "OTV-high",
              "FRV-high-FIV-low", "FRV-high-strict", "FRV-high", "FRV-0",
              "FRV-low", "LWD-low", "LWD-high", "FWD-low", "FWD-high",
              "LTD-low", "FTD-high"),
    flag = c("flag_feed_negative", "flag_feed_too_high",
             "flag_duration_zero_with_feed", "flag_duration_negative",
             "flag_duration_too_long", "flag_speed_extreme_low_feed",
             NA_character_, "flag_speed_too_fast",
             "flag_speed_zero_long_duration", "flag_speed_too_slow",
             NA_character_, NA_character_, NA_character_, NA_character_,
             NA_character_, NA_character_)
  )

  # Assign predictors using the published error-type ranges.
  otp_types <- c(1:2, 6:14)
  fid_types <- c(4:5, 15:16)

  spec <- data.table::data.table(
    err_type = rep(types$err_type, 3L),
    kind     = rep(c("etp", "otd", "fid"), each = nrow(types))
  )
  spec <- spec[
    (kind == "etp") |
      (kind == "otd" & err_type %in% otp_types) |
      (kind == "fid" & err_type %in% fid_types)
  ]
  spec <- merge(spec, types, by = "err_type", all.x = TRUE, sort = FALSE)
  # Omit error types for which no flag is recorded.
  spec <- spec[!is.na(flag)]
  spec[, term := paste0(kind, "_", flag)]

  # Add the daily STL flag as an ETP-only term.
  spec <- data.table::rbindlist(list(
    spec[, .(err_type, label, flag, kind, term)],
    data.table::data.table(
      err_type = NA_integer_, label = "STL (extension)",
      flag = "flag_STL_FI", kind = "etp", term = "etp_flag_STL_FI"
    )
  ))
  data.table::setorder(spec, err_type, kind, na.last = TRUE)
  spec[]
}

#' Estimate the whole-period average daily gain of each animal
#'
#' Estimate gain as the least-squares slope of daily weight on elapsed days. All rows of an animal share this estimate.
#'
#' Fewer than two usable weights or a zero date span yields NA. The animal cannot train the model, but corrections can still be applied.
#'
#' @param dt Daily table containing animal_id, record_date and daily_weight_g.
#' @return Numeric vector of gains in g/day aligned to the input rows.
#' @keywords internal
.lmm_adg_per_animal <- function(dt) {
  res <- rep(NA_real_, nrow(dt))
  if (nrow(dt) == 0L) return(res)

  tmp <- data.table::data.table(
    .id = dt[["animal_id"]],
    .d  = dt[["record_date"]],
    .w  = dt[["daily_weight_g"]]
  )

  slopes <- tmp[!is.na(.w), {
    if (.N < 2L) {
      NA_real_
    } else {
      x <- as.numeric(.d - min(.d))
      xc <- x - mean(x)
      den <- sum(xc * xc)
      # A zero date span cannot define a slope.
      if (den <= 0) NA_real_ else sum(xc * (.w - mean(.w))) / den
    }
  }, by = .id]

  if (nrow(slopes) == 0L) return(res)

  # Copy each animal's slope to all its rows, including days without a weight.
  res[] <- slopes[[2L]][match(tmp$.id, slopes[[1L]])]
  res
}

#' Build daily mixed-model responses and error covariates
#'
#' Sum clean visits to obtain the response (ef_dfi_g); ef_n_visit identifies days with no clean visits.
#'
#' ETP is the flagged-visit fraction of all visits that day. OTD sums occupancy seconds; FID sums the original flagged amounts in grams.
#'
#' Exclude out-of-range and other flagged visits from the response. Missing flags contribute zero; the daily STL flag contributes only ETP.
#'
#' @param raw_dt Visit-level data with animal_id, record_date and feed_g.
#' @param spec Error-term mapping from .lmm_covariate_spec().
#' @return A daily data.table with one row per animal and date.
#' @keywords internal
.lmm_daily_covariates <- function(raw_dt, spec = .lmm_covariate_spec()) {
  err_flags <- sort(unique(spec$flag))

  normal_rec <- rep(TRUE, nrow(raw_dt))
  if ("is_outlier_feed" %in% names(raw_dt)) {
    normal_rec <- normal_rec & !(raw_dt[["is_outlier_feed"]] %in% TRUE)
  }
  if ("flag_feed_out_of_range" %in% names(raw_dt)) {
    normal_rec <- normal_rec & !(raw_dt[["flag_feed_out_of_range"]] %in% TRUE)
  }
  for (flg in err_flags) {
    if (flg %in% names(raw_dt)) {
      normal_rec <- normal_rec & !(raw_dt[[flg]] %in% TRUE)
    }
  }

  feed_col <- if ("feed_g" %in% names(raw_dt)) "feed_g"
              else if ("Feed_intake" %in% names(raw_dt)) "Feed_intake" else NULL
  if (is.null(feed_col)) stop("no feed column in raw_dt", call. = FALSE)
  # Only visit-level errors with measured duration contribute occupancy.
  dur_col <- if ("duration_sec" %in% names(raw_dt)) "duration_sec"
             else if ("Duration" %in% names(raw_dt)) "Duration" else NULL

  feats <- data.table::setDT(list(
    animal_id   = raw_dt[["animal_id"]],
    record_date = raw_dt[["record_date"]],
    .feed       = raw_dt[[feed_col]],
    .normal     = normal_rec
  ))[, .(
    ef_dfi_g     = sum(.feed[.normal], na.rm = TRUE),
    ef_n_visit   = sum(.normal),
    visits_total = .N
  ), by = .(animal_id, record_date)]

  for (flg in err_flags) {
    if (flg %in% names(raw_dt)) {
      if (!is.null(dur_col) && flg != "flag_STL_FI") {
        agg <- raw_dt[get(flg) %in% TRUE, .(
          n    = .N,
          # Negative durations provide no usable occupancy time.
          dur  = sum(pmax(as.numeric(get(dur_col)), 0), na.rm = TRUE),
          feed = sum(get(feed_col), na.rm = TRUE)
        ), by = .(animal_id, record_date)]
      } else {
        agg <- raw_dt[get(flg) %in% TRUE, .(
          n = .N, dur = 0, feed = sum(get(feed_col), na.rm = TRUE)
        ), by = .(animal_id, record_date)]
      }
      data.table::setnames(
        agg, c("n", "dur", "feed"),
        c(paste0("n_", flg), paste0("dur_", flg), paste0("feed_", flg))
      )
      feats <- merge(feats, agg, by = c("animal_id", "record_date"), all.x = TRUE)
      for (nm in c(paste0("n_", flg), paste0("dur_", flg), paste0("feed_", flg))) {
        feats[is.na(get(nm)), (nm) := 0]
      }
    } else {
      for (nm in c(paste0("n_", flg), paste0("dur_", flg), paste0("feed_", flg))) {
        feats[, (nm) := 0]
      }
    }
  }

  # Use all daily visits as the denominator for error proportions.
  denom <- feats[["visits_total"]]
  for (flg in spec[kind == "etp", flag]) {
    n_hit <- feats[[paste0("n_", flg)]]
    feats[, (paste0("etp_", flg)) := data.table::fifelse(denom > 0, n_hit / denom, 0)]
  }
  for (flg in spec[kind == "otd", flag]) {
    feats[, (paste0("otd_", flg)) := feats[[paste0("dur_", flg)]]]
  }
  for (flg in spec[kind == "fid", flag]) {
    feats[, (paste0("fid_", flg)) := feats[[paste0("feed_", flg)]]]
  }

  feats[, visits_total := NULL]
  feats[]
}

#' Correct daily intake with an error-covariate mixed model
#'
#' Based on Jiao et al. (2014), Journal of Animal Science 92:2377-2386.
#'
#'   Y = B_i + b1\u00b7BW + b2\u00b7ADG + \u03a3_p(b3p\u00b7ETP_p + b4p\u00b7OTD_p + b5p\u00b7FID_p) + P_m + e
#'
#' The response is error-free daily intake. The model uses location, weight, whole-period ADG, error covariates and a random animal intercept.
#'
#' See .lmm_covariate_spec() for the available ETP, OTD and FID terms.
#'
#' Apply the signed error-term contributions to the error-free intake. Both positive and negative coefficients contribute.
#'
#' Trim error-specific FID and OTD totals only during training; use the configured gram and second limits.
#'
#' When fitting is unavailable, retain upstream daily intake. On success, record the error-free sum and estimated correction before final validation.
#'
#' @param daily_dt Daily-level data.table (aggregated output of Step 5)
#' @param raw_dt Standard-record-level data.table with QC flags
#' @param ns_cfg Optional national_standard config list (read for the two
#'   covariate truncation bounds)
#' @return Daily-level data.table with corrected `daily_feed_g` and ledger
#'   columns `lmm_ef_g` / `lmm_correction_g`
#' @keywords internal
.apply_feed_lmm_correction <- function(daily_dt, raw_dt, ns_cfg = NULL) {
  dt <- data.table::copy(daily_dt)
  # Build a clean-visit mask without modifying the input table.

  # Select the predefined predictors for each recorded error type.
  spec      <- .lmm_covariate_spec()
  err_flags <- sort(unique(spec$flag))
  etp_flags <- spec[kind == "etp", flag]
  otd_flags <- spec[kind == "otd", flag]
  fid_flags <- spec[kind == "fid", flag]
  
  # Aggregate clean visits and error predictors by animal and day.
  # Apply daily validation even when the feed column is unavailable.
  feed_col <- if ("feed_g" %in% names(raw_dt)) "feed_g"
              else if ("Feed_intake" %in% names(raw_dt)) "Feed_intake" else NULL

  if (is.null(feed_col)) {
    dt[, lmm_ef_g := NA_real_]
    dt[, lmm_correction_g := NA_real_]
    return(.finalize_daily_feed(dt, .feed_daily_max_g(ns_cfg)))
  }

  # Build the response and covariates from the same raw visits.
  daily_features <- .lmm_daily_covariates(raw_dt, spec)
  dt <- merge(dt, daily_features, by = c("animal_id", "record_date"), all.x = TRUE)

  term_cols <- spec$term
  for (nm in term_cols) {
    # Days without matching visits cannot train the model; initialize their predictors before applying corrections.
    dt[is.na(get(nm)), (nm) := 0]
  }

  # Estimate one whole-period gain per animal.
  data.table::setorder(dt, animal_id, record_date)
  adg_const <- .lmm_adg_per_animal(dt)
  dt[, adg_const_g := adg_const]
  
  # Train the mixed model.
  if (requireNamespace("lme4", quietly = TRUE)) {
    trim_dfie <- if (!is.null(ns_cfg$lmm_trim_dfie_g)) as.numeric(ns_cfg$lmm_trim_dfie_g) else c(0, 3500)
    trim_otde <- if (!is.null(ns_cfg$lmm_trim_otde_s)) as.numeric(ns_cfg$lmm_trim_otde_s) else c(0, 5000)

    # Trim extreme error-specific covariates in training only; leave application rows available.
    trim_ok <- rep(TRUE, nrow(dt))
    for (nm in c(paste0("fid_", fid_flags), paste0("otd_", otd_flags))) {
      vals <- dt[[nm]]
      lim  <- if (startsWith(nm, "fid_")) trim_dfie else trim_otde
      trim_ok <- trim_ok & (is.na(vals) | (vals >= lim[1L] & vals <= lim[2L]))
    }

    # Training requires clean response data, weight, ADG and in-range predictors.
    train_idx <- !is.na(dt$ef_dfi_g) & !is.na(dt$daily_weight_g) &
      !is.na(dt$adg_const_g) & !is.na(dt$ef_n_visit) & dt$ef_n_visit >= 1 & trim_ok

    has_loc   <- "location" %in% names(dt) && length(unique(stats::na.omit(dt$location))) > 1
    has_breed <- "breed" %in% names(dt) && length(unique(stats::na.omit(dt$breed))) > 1

    # Report and omit predictors that are constant in the training set.
    active_terms  <- character()
    dropped_terms <- character()
    for (tm in spec$term) {
      vals <- dt[[tm]][train_idx]
      if (length(unique(vals[!is.na(vals)])) > 1L) {
        active_terms <- c(active_terms, tm)
      } else {
        dropped_terms <- c(dropped_terms, tm)
      }
    }

    # Scale the minimum training sample to the number of model terms.
    n_animal_train <- data.table::uniqueN(dt$animal_id[train_idx])
    min_train <- max(30L, 10L * length(active_terms))

    # Rescale large covariates (grams to kg) to avoid lme4 optimizer warning:
    # "Some predictor variables are on very different scales"
    formula_str <- "ef_dfi_g ~ I(daily_weight_g / 1000) + I(adg_const_g / 1000)"
    if (has_loc)   formula_str <- paste(formula_str, "+ location")
    if (has_breed) formula_str <- paste(formula_str, "+ breed")
    if (length(active_terms) > 0L) {
      formula_str <- paste(formula_str, "+", paste(active_terms, collapse = " + "))
    }
    formula_str <- paste0(formula_str, " + (1 | animal_id)")

    if (sum(train_idx) >= min_train && n_animal_train >= 10L) {
      lmm_fit <- tryCatch({
        lme4::lmer(as.formula(formula_str), data = dt[train_idx],
                   control = lme4::lmerControl(optimizer = "bobyqa"))
      }, error = function(e) {
        warning("LMM Feed Correction: model fitting failed; daily_feed_g left unchanged. Details: ",
                e$message, call. = FALSE)
        NULL
      })
    } else {
      message(sprintf(paste0(
        "LMM Feed Correction: insufficient training samples (%d rows < %d required, ",
        "or %d animals < 10 needed for the random intercept); daily_feed_g left unchanged."),
        sum(train_idx), min_train, n_animal_train))
      lmm_fit <- NULL
    }

    if (!is.null(lmm_fit)) {
      fixed_eff <- lme4::fixef(lmm_fit)

      # Add signed error-term contributions to the error-free daily intake.
      dt[, lmm_correction_g := 0]
      for (tm in active_terms) {
        if (tm %in% names(fixed_eff)) {
          dt[, lmm_correction_g := lmm_correction_g + fixed_eff[[tm]] * get(tm)]
        }
      }

      # Retain both components for audit.
      dt[, lmm_ef_g := ef_dfi_g]
      dt[, daily_feed_g := ef_dfi_g + lmm_correction_g]

      # Preserve days invalidated by equipment errors.
      if ("has_feed_out_of_range_today" %in% names(dt)) {
        dt[has_feed_out_of_range_today %in% TRUE, daily_feed_g := NA_real_]
      }

      n_corrected <- sum(abs(dt$lmm_correction_g) > 0.001, na.rm = TRUE)
      mean_abs_corr <- if (n_corrected > 0) {
        mean(abs(dt$lmm_correction_g[abs(dt$lmm_correction_g) > 0.001]), na.rm = TRUE)
      } else 0
      singular_fit <- isTRUE(lme4::isSingular(lmm_fit, tol = 1e-4))
      message(sprintf(paste0(
        "LMM Feed Correction: corrected %d daily records, mean |correction| = %.1f g ",
        "(train %d rows / %d animals, %d terms, %d dropped%s)."),
        n_corrected, mean_abs_corr, sum(train_idx), n_animal_train,
        length(active_terms), length(dropped_terms),
        if (singular_fit) ", SINGULAR FIT" else ""))
      if (length(dropped_terms) > 0L) {
        message("LMM Feed Correction: zero-variance terms dropped: ",
                paste(dropped_terms, collapse = ", "))
      }
      if (singular_fit) {
        warning(paste0(
          "LMM Feed Correction: singular fit (random-intercept variance at the boundary); ",
          "fixed-effect SEs may be anticonservative. Model specification left unchanged to ",
          "stay faithful to the paper."), call. = FALSE)
      }
    } else {
      # If fitting fails or data are insufficient, retain upstream intake.
      dt[, lmm_ef_g := NA_real_]
      dt[, lmm_correction_g := NA_real_]
    }
  } else {
    warning("Package 'lme4' is not installed. Ignoring LMM feed correction.")
    dt[, lmm_ef_g := NA_real_]
    dt[, lmm_correction_g := NA_real_]
  }

  # Validate daily values on every exit path.
  dt <- .finalize_daily_feed(dt, .feed_daily_max_g(ns_cfg))

  # Clean temporary feature columns used in the process
  # Keep the correction ledger while removing temporary predictors.
  cols_to_remove <- c("ef_dfi_g", "ef_n_visit", "adg_const_g", "visits_total",
                      paste0("n_", err_flags), paste0("dur_", err_flags),
                      paste0("feed_", err_flags),
                      paste0("etp_", etp_flags), paste0("otd_", otd_flags),
                      paste0("fid_", fid_flags),
                      "daily_feed_g_corrected")
  cols_to_remove <- intersect(cols_to_remove, names(dt))
  dt[, (cols_to_remove) := NULL]

  dt[]
}


#' Build raw daily data from original standard records (no QC filtering)
#'
#' Aggregates original standard-level records to daily-level without any QC
#' filtering, for later comparison with quality-controlled daily data.
#'
#' @param records Standard-level data (output of ZhenM_read_data, before QC)
#' @return data.table with animal_id, record_date, daily_feed_g, daily_weight_g, visits_n
#' @keywords internal
.build_raw_daily <- function(records) {
  dt <- data.table::copy(records)

  id_col <- if ("animal_id" %in% names(dt)) "animal_id"
            else if ("ID" %in% names(dt)) "ID"
            else stop("No ID column found", call. = FALSE)
  wt_col  <- if ("weight_g" %in% names(dt)) "weight_g"
             else if ("Weight" %in% names(dt)) "Weight" else NULL
  feed_col <- if ("feed_g" %in% names(dt)) "feed_g"
              else if ("Feed_intake" %in% names(dt)) "Feed_intake" else NULL
  visit_col <- if ("start_time" %in% names(dt)) "start_time"
               else if ("Visit_time" %in% names(dt)) "Visit_time" else NULL

  if (!"record_date" %in% names(dt)) {
    if (!is.null(visit_col)) {
      dt[, record_date := ZhenM_safe_to_idate(get(visit_col))]
    } else {
      stop("Cannot determine record_date", call. = FALSE)
    }
  }

  dt[, `:=`(
    .tmp_feed = if (!is.null(feed_col)) suppressWarnings(as.numeric(get(feed_col))) else NA_real_,
    .tmp_wt   = if (!is.null(wt_col)) suppressWarnings(as.numeric(get(wt_col))) else NA_real_
  )]

  result <- dt[, .(
    daily_feed_g   = .sum_known_feed(.tmp_feed),
    daily_weight_g = stats::median(.tmp_wt, na.rm = TRUE),
    visits_n       = if ("is_weight_only" %in% names(dt)) sum(!is_weight_only) else .N
  ), by = c(id_col, "record_date")]

  if (id_col != "animal_id") data.table::setnames(result, id_col, "animal_id")
  data.table::setorder(result, animal_id, record_date)
  result
}

#' Annotate raw daily data with QC and imputation flags
#'
#' Marks each day in raw daily data with flags indicating whether any original
#' record on that day was flagged as an outlier, and whether the daily value
#' was later imputed in the processed pipeline.
#'
#' @param raw_daily Raw daily data from .build_raw_daily
#' @param qc_standard Standard-level data with QC flags (is_outlier_wt, is_outlier_feed)
#' @param daily_imputed Daily-level data with imputation flags (is_imputed_wt, is_imputed_feed)
#' @return raw_daily with added flag columns
#' @keywords internal
.annotate_raw_daily_flags <- function(raw_daily, qc_standard, daily_imputed) {
  raw <- data.table::copy(raw_daily)

  raw[, `:=`(
    day_has_outlier_wt   = FALSE,
    day_has_outlier_feed = FALSE,
    day_is_imputed_wt    = FALSE,
    day_is_imputed_feed  = FALSE
  )]

  if ("is_outlier_wt" %in% names(qc_standard)) {
    outlier_wt <- unique(qc_standard[is_outlier_wt == TRUE, .(animal_id, record_date)])
    if (nrow(outlier_wt) > 0) {
      raw[outlier_wt, on = .(animal_id, record_date), day_has_outlier_wt := TRUE]
    }
  }

  if ("is_outlier_feed" %in% names(qc_standard)) {
    outlier_feed <- unique(qc_standard[is_outlier_feed == TRUE, .(animal_id, record_date)])
    if (nrow(outlier_feed) > 0) {
      raw[outlier_feed, on = .(animal_id, record_date), day_has_outlier_feed := TRUE]
    }
  }

  if ("is_imputed_wt" %in% names(daily_imputed)) {
    imp_wt <- daily_imputed[is_imputed_wt == TRUE, .(animal_id, record_date)]
    if (nrow(imp_wt) > 0) {
      raw[imp_wt, on = .(animal_id, record_date), day_is_imputed_wt := TRUE]
    }
  }

  if ("is_imputed_feed" %in% names(daily_imputed)) {
    imp_feed <- daily_imputed[is_imputed_feed == TRUE, .(animal_id, record_date)]
    if (nrow(imp_feed) > 0) {
      raw[imp_feed, on = .(animal_id, record_date), day_is_imputed_feed := TRUE]
    }
  }

  raw
}
