#' Overall Quality Control
#'
#' Performs overall quality control on standard feeding records, including removing missing
#' or duplicate records, checking data completeness, continuity, and logical validity.
#'
#' @param standard_records A data.table containing the standard feeding records.
#' @param inactive_days_threshold Maximum allowed consecutive inactive days. Default is 5.
#' @param min_segment_days Minimum required continuous segment days. Default is 30.
#' @param config Optional custom configuration list to override default thresholds.
#' @param qc_method QC method: "national_standard" (the only supported method since V1.0.0).
#' @param logger Optional logger object for recording QC step details.
#' @param keep_ids Path to a text file containing a list of animal_ids to keep (similar to PLINK's --keep). Default is NULL (keep all individuals).
#' @return A list containing the valid `records` and a `summary` of removed records.
#' @export
ZhenM_qc_overall <- function(
    standard_records,
    inactive_days_threshold = 5,
    min_segment_days = 30,
    config = NULL,
    qc_method = "national_standard",
    logger = NULL,
    keep_ids = NULL) {

  qc_method <- match.arg(qc_method)
  if (qc_method != "national_standard") {
    stop("legacy method was removed in V1.0.0. Use national_standard.", call. = FALSE)
  }
  cfg <- ZhenM_merge_config(config, qc_method = qc_method)

  # Create logger helpers
  loggers <- .create_logger_helpers(logger)
  log_info <- loggers$log_info
  log_detail <- loggers$log_detail
  log_subsection <- loggers$log_subsection

  log_subsection("Phase 1: Overall QC Start")

  standard_events <- isTRUE(attr(standard_records, "zhenm_standard_events", exact = TRUE))
  dt <- ZhenM_validate_standard_records(data.table::copy(standard_records), strict = FALSE)

  n_initial <- nrow(dt)
  n_initial_animals <- data.table::uniqueN(dt$animal_id)
  n_before_animals <- n_initial_animals  # Track previous step animals
  log_detail(paste0("Initial input records: ", n_initial, ", Initial animals: ", n_initial_animals))

  # Track removed animal IDs for each step
  removed_ids_keep <- character()
  removed_ids_missing <- character()
  removed_ids_duplicate <- character()
  removed_ids_incomplete <- character()
  removed_ids_continuity <- character()
  removed_ids_logic <- character()

  # Step 1: Keep specified IDs (like PLINK --keep)
  n_before <- nrow(dt)
  if (!is.null(keep_ids)) {
    if (!file.exists(keep_ids)) stop("keep_ids file not found: ", keep_ids, call. = FALSE)
    ids_to_keep <- data.table::fread(keep_ids, header = FALSE, colClasses = "character")[[1]]
    ids_to_keep <- base::trimws(as.character(ids_to_keep))
    
    keep <- dt$animal_id %in% ids_to_keep
    removed_keep_records <- sum(!keep)
    if (removed_keep_records > 0L) {
      all_ids <- unique(dt$animal_id)
      removed_ids_keep <- all_ids[!all_ids %in% ids_to_keep]
      dt <- dt[keep]
    }
    n_after_animals <- n_before_animals - length(removed_ids_keep)
    removed_keep_animals <- n_before_animals - n_after_animals
    n_before_animals <- n_after_animals
    
    log_detail(paste0("Kept only specified IDs. Removed records: ", removed_keep_records, " (Animals removed: ", removed_keep_animals, ")"))
  } else {
    removed_keep_records <- 0L
    removed_keep_animals <- 0L
    log_detail("Skipping keep_ids filter: keep_ids is NULL")
  }

  # Step 2: Remove NA records and invalid IDs
  n_before <- nrow(dt)
  
  # Check if ID consists of identical repeated digits (e.g., "1111111111", "0000")
  # Require at least three repeated digits so a valid short ID is retained.
  ids <- unique(dt$animal_id)
  trimmed_ids <- trimws(ids)
  repeated_digits <- if (standard_events) FALSE else grepl("^(\\d)\\1{2,}$", trimmed_ids)
  invalid_ids <- ids[is.na(ids) | trimmed_ids == "" | repeated_digits]
  is_valid_id <- !dt$animal_id %in% invalid_ids

  has_date <- !is.na(dt$record_date)
  if ("weight_time" %in% names(dt)) has_date <- has_date | (!is.na(dt$weight_time) & is.finite(dt$weight_g))
  missing_rows <- which(!is_valid_id | !has_date)
  removed_missing <- length(missing_rows)
  n_after_animals <- n_before_animals
  if (removed_missing > 0L) {
    missing_ids <- unique(dt$animal_id[missing_rows])
    removed_ids_missing <- missing_ids[!is.na(missing_ids)]
    dt <- dt[-missing_rows]
    n_after_animals <- data.table::uniqueN(dt$animal_id)
  }
  rm(ids, trimmed_ids, invalid_ids, is_valid_id, has_date, missing_rows)
  removed_missing_animals <- n_before_animals - n_after_animals
  n_before_animals <- n_after_animals
  log_detail(paste0("Removed records with missing/invalid animal_id or missing record_date: ", removed_missing))

  # Step 3: Deduplication
  
  dedup_fields <- setdiff(names(dt), c("input_workbook", "input_sheet", "input_data_row"))
  # STANDARD has already resolved duplicates using visit identity.
  duplicate_rows <- if (standard_events) integer() else which(duplicated(dt, by = dedup_fields))
  removed_duplicate <- length(duplicate_rows)
  if (removed_duplicate > 0L) {
    removed_ids_duplicate <- unique(dt$animal_id[duplicate_rows])
    dt <- dt[-duplicate_rows]
  }
  # Deduplication includes the ID and keeps the first occurrence of every row.
  removed_duplicate_animals <- 0L
  rm(duplicate_rows)
  log_detail(paste0("Removed duplicated records: ", removed_duplicate))

  if ("weight_time" %in% names(dt) && !"is_weight_only" %in% names(dt)) {
    dt <- .yx_event_rows(dt, unique_feeds = TRUE)
    log_detail(paste0("Dated Yangxiang event rows after separating feed and weight: ", nrow(dt)))
  }

  # Step 4: Data completeness check
  min_test_days <- cfg[[qc_method]]$min_test_days %||% cfg$national_standard$min_test_days
  max_missing_rate <- cfg[[qc_method]]$max_missing_rate %||% cfg$national_standard$max_missing_rate

  completeness <- dt[, .(
    n_test_days = as.numeric(max(record_date) - min(record_date)) + 1,
    n_valid_days = data.table::uniqueN(record_date)
  ), by = animal_id]

  completeness[, missing_rate := 1 - n_valid_days / n_test_days]
  if (identical(cfg[[qc_method]][["missing_rate_mode"]], "integer_days")) {
    # Compare observed missing days with the largest permitted whole-day count.
    # The ratio check corrects products such as 100 * 0.29 just below 29.
    if (!is.numeric(max_missing_rate) || length(max_missing_rate) != 1L ||
        !is.finite(max_missing_rate) || max_missing_rate < 0 || max_missing_rate > 1) {
      stop("max_missing_rate must be a finite number between 0 and 1", call. = FALSE)
    }
    total <- completeness$n_test_days
    allowed <- floor(total * max_missing_rate)
    allowed <- allowed + ((allowed + 1) / total <= max_missing_rate) -
      (allowed / total > max_missing_rate)
    completeness$is_incomplete <- total < min_test_days |
      (total - completeness$n_valid_days) > allowed
    log_detail("Completeness mode: integer_days")
  } else {
    # Preserve the original floating-point boundary for reproducibility.
    completeness[, is_incomplete := n_test_days < min_test_days | missing_rate > max_missing_rate]
  }

  incomplete_ids <- completeness[is_incomplete == TRUE, animal_id]
  removed_ids_incomplete <- incomplete_ids
  
  n_before <- nrow(dt)
  if (length(incomplete_ids)) dt <- dt[!(animal_id %in% incomplete_ids)]
  removed_incomplete_records <- n_before - nrow(dt)
  ids_after_incomplete <- unique(dt$animal_id)
  n_after_animals <- length(ids_after_incomplete)
  removed_incomplete_animals <- n_before_animals - n_after_animals
  n_before_animals <- n_after_animals

  log_detail(paste0("Data completeness check: min_test_days = ", min_test_days, ", max_missing_rate = ", max_missing_rate))
  log_detail(paste0("Unqualified animals for completeness: ", length(incomplete_ids), " (Removed records: ", removed_incomplete_records, ")"))


  if (nrow(dt) == 0) {
    log_info("Warning: All data has been filtered out. QC process is terminated.")
    # Keep the summary schema consistent on early returns.
    return(list(
      records = dt,
      summary = data.table::data.table(
        step = c("keep_specified_ids", "missing_id_or_date", "duplicate_records", "incomplete_data", "continuity_removed_records", "logic_invalid"),
        n_removed = c(removed_keep_records, removed_missing, removed_duplicate, removed_incomplete_records, 0L, 0L),
        n_removed_animals = c(removed_keep_animals, removed_missing_animals, removed_duplicate_animals, removed_incomplete_animals, 0L, 0L),
        associated_animal_ids = c(
          paste(removed_ids_keep, collapse = ";"),
          paste(removed_ids_missing, collapse = ";"),
          paste(removed_ids_duplicate, collapse = ";"),
          paste(removed_ids_incomplete, collapse = ";"),
          "",
          ""
        )
      )
    ))
  }

  # Step 5: Continuity check
  # Continuity describes device attendance. A dated visit remains evidence
  # of attendance when the feed sensor reports zero or its value is missing.
  has_feed <- !is.na(dt$start_time) | !is.na(dt$end_time) |
    is.finite(dt$duration_sec) | is.finite(dt$feed_g) | is.finite(dt$daily_feed_g)
  status <- .qc_visit_logic(dt)
  if (standard_events) {
    has_feed <- !dt$is_weight_only
    status$invalid_both <- status$invalid_both & !(dt$feed_g %in% 0 & dt$duration_sec %in% 0)
  }
  has_feed[status$invalid_time | status$invalid_both] <- FALSE
  if ("is_weight_only" %in% names(dt)) has_feed[dt$is_weight_only %in% TRUE] <- FALSE
  attends <- has_feed | (!is.na(dt$weight_g) & dt$weight_g > 0)
  attendance <- data.table::setDT(list(animal_id = dt$animal_id, record_date = dt$record_date,
                                       attends = attends))
  valid_days <- attendance[, .(is_valid_day = max(attends)), by = .(animal_id, record_date)][is_valid_day == TRUE]
  data.table::setorder(valid_days, animal_id, record_date)
  rm(has_feed, attends, attendance)

  continuity_removed_records <- 0L
  continuity_removed_animals <- 0L
  all_ids_before_continuity <- ids_after_incomplete
  all_ids_after_continuity <- all_ids_before_continuity

  if (nrow(valid_days) > 0) {
    valid_days[, date_diff := c(1, diff(record_date)), by = animal_id]
    valid_days[, segment_id := cumsum(date_diff > inactive_days_threshold), by = animal_id]
    segment_stats <- valid_days[, .(
      start_date = min(record_date),
      end_date = max(record_date),
      n_valid_days = .N
    ), by = .(animal_id, segment_id)]
    segment_stats[, duration := as.numeric(end_date - start_date) + 1]

    qualified_segments <- segment_stats[n_valid_days >= min_segment_days]

    # =========================
    # Keep only the longest qualified segment per animal
    # =========================
    if (nrow(qualified_segments) > 0) {
      qualified_segments <- qualified_segments[
        qualified_segments[, .I[which.max(duration)], by = animal_id]$V1
      ]
    }

    n_before <- nrow(dt)
    # Match qualifying intervals but filter in input row order.
    keep_segment <- rep(FALSE, n_before)
    if (nrow(qualified_segments) > 0) {
      seg_hit <- dt[qualified_segments,
                    on = .(animal_id, record_date >= start_date, record_date <= end_date),
                    which = TRUE, nomatch = NULL]
      keep_segment[seg_hit] <- TRUE
    }
    continuity_removed_records <- sum(!keep_segment)
    if (continuity_removed_records > 0L) {
      dt <- dt[keep_segment]
      status <- lapply(status, `[`, keep_segment)
      all_ids_after_continuity <- unique(dt$animal_id)
    }
    if ("keep_segment" %in% names(dt)) data.table::set(dt, j = "keep_segment", value = NULL)
    n_after_animals <- length(all_ids_after_continuity)
    continuity_removed_animals <- n_before_animals - n_after_animals
    n_before_animals <- n_after_animals
    removed_ids_continuity <- setdiff(all_ids_before_continuity, all_ids_after_continuity)

    log_detail(paste0("Continuity check criteria: max_inactive_days = ", inactive_days_threshold, 
                      ", min_segment_days = ", min_segment_days,
                      "; kept only the longest segment per animal"))
    log_detail(paste0("Continuity check filtered records: ", continuity_removed_records))
  } else {
    removed_ids_continuity <- all_ids_before_continuity
  }

  old_attendance_columns <- intersect(c("has_feed", "has_wt"), names(dt))
  if (length(old_attendance_columns)) data.table::set(dt, j = old_attendance_columns, value = NULL)

  # Step 6: Data logical validity check
  removed_logic_records <- 0L
  removed_logic_animals <- 0L
  all_ids_before_logic <- all_ids_after_continuity
  all_ids_after_logic <- all_ids_before_logic

  if (nrow(dt) > 0) {
    invalid_rows <- which(status$invalid_time | status$invalid_both)
    if (any(status$invalid_time)) {
      log_detail(paste0("Detected invalid records with end_time < start_time: ", sum(status$invalid_time)))
    }
    if (any(status$invalid_both)) {
      log_detail(paste0("Detected invalid records with duration_sec and feed_g <= 0: ", sum(status$invalid_both)))
    }

    # Remove logically invalid records
    # A faulty feeding visit can still carry a valid scale measurement.
    weights <- dt$weight_g[invalid_rows]
    independent_weight <- is.finite(weights) & weights > 0
    keep_weight <- invalid_rows[independent_weight]
    if (length(keep_weight)) {
      if (!"is_weight_only" %in% names(dt)) dt[, is_weight_only := FALSE]
      dt[keep_weight, `:=`(is_weight_only = TRUE, feed_g = NA_real_,
          daily_feed_g = NA_real_, duration_sec = NA_real_,
          start_time = as.POSIXct(NA, tz = "UTC"), end_time = as.POSIXct(NA, tz = "UTC"))]
      log_detail(paste("Retained independent scale readings from invalid visits:", length(keep_weight)))
    }
    removed_logic_rows <- invalid_rows[!independent_weight]
    removed_logic_records <- length(removed_logic_rows)
    if (removed_logic_records > 0L) {
      dt <- dt[-removed_logic_rows]
      all_ids_after_logic <- unique(dt$animal_id)
    }
    if ("logic_invalid" %in% names(dt)) data.table::set(dt, j = "logic_invalid", value = NULL)
    n_after_animals <- length(all_ids_after_logic)
    removed_logic_animals <- n_before_animals - n_after_animals
    n_before_animals <- n_after_animals
    removed_ids_logic <- setdiff(all_ids_before_logic, all_ids_after_logic)

    if (removed_logic_records > 0) {
      log_detail(paste0("Logically invalid records removed: ", removed_logic_records))
    } else {
      log_detail("All records passed logical validity check")
    }
  } else {
    removed_ids_logic <- all_ids_before_logic
    log_detail("Skipping logical check: data is empty")
  }

  # Summary statistics
  n_final <- nrow(dt)
  n_final_animals <- length(all_ids_after_logic)
  total_removed <- n_initial - n_final
  total_removed_animals <- n_initial_animals - n_final_animals
  log_info(paste0("Overall QC Completed: removed records ", total_removed, ", remaining records ", n_final))
  log_info(paste0("Remaining animals: ", n_final_animals))

  loggers$log_summary(sprintf(
    "Overall QC: keep=%d, missing=%d, duplicate=%d, incomplete=%d, continuity=%d, logic_invalid=%d",
    removed_keep_records, removed_missing, removed_duplicate, removed_incomplete_records,
    continuity_removed_records, removed_logic_records))

  list(
    records = dt,
    summary = data.table::data.table(
      step = c("keep_specified_ids", "missing_id_or_date", "duplicate_records", "incomplete_data", "continuity_removed_records", "logic_invalid"),
      n_removed = c(removed_keep_records, removed_missing, removed_duplicate, removed_incomplete_records, continuity_removed_records, removed_logic_records),
      n_removed_animals = c(removed_keep_animals, removed_missing_animals, removed_duplicate_animals, removed_incomplete_animals, continuity_removed_animals, removed_logic_animals),
      associated_animal_ids = c(
        paste(removed_ids_keep, collapse = ";"),
        paste(removed_ids_missing, collapse = ";"),
        paste(removed_ids_duplicate, collapse = ";"),
        paste(removed_ids_incomplete, collapse = ";"),
        paste(removed_ids_continuity, collapse = ";"),
        paste(removed_ids_logic, collapse = ";")
      )
    )
  )
}

# A record that fails existing visit-logic rules cannot establish attendance.
# Independent positive weights remain evidence and are retained by Step 6.
.qc_visit_logic <- function(dt) {
  invalid_time <- !is.na(dt$start_time) & !is.na(dt$end_time) & dt$end_time < dt$start_time
  invalid_both <- !is.na(dt$duration_sec) & dt$duration_sec <= 0 &
    !is.na(dt$feed_g) & dt$feed_g <= 0
  list(invalid_time = invalid_time, invalid_both = invalid_both)
}
