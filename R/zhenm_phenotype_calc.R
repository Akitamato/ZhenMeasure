#' Calculate phenotypes with stage-aware support
#'
#' Calculates pig growth phenotypes (ADG, ADFI, FCR) using different calculation methods.
#' Feed totals and feed-derived phenotypes are missing in windows with no measured intake.
#' Daily tables from the native pipeline carry feed_was_observed through imputation.
#' Supports optional stage-based data partitioning by weight, age, or date.
#'
#' @param daily_records Daily-level data.table with columns: animal_id, record_date,
#'   daily_weight_g, daily_feed_g, age_day or age_days (required if stage_mode="age"). Use \code{result$daily_records} from \code{run_zhen_measure()}.
#' @param phenotype_method Calculation method:
#'   \itemize{
#'     \item "standard_fcr": In whole-window mode, in-range weight rows (default 45-110 kg) establish the endpoint dates. Eligible feed between those dates includes days without usable weights. The standardized FCR divides total feed in kilograms by 90 kg.
#'     \item "report": Whole-window or stage summary using representative endpoint weights.
#'     \item "monitor": Per-animal summary including rolling intake and gain.
#'     \item "research": Linear regression method (with R\u00b2 and p-values)
#'   }
#' @param config Optional configuration list. If NULL, uses default config.
#' @param stage_mode Data partitioning mode (optional):
#'   \itemize{
#'     \item NULL: No partitioning, calculate on full dataset
#'     \item "weight": Partition by weight ranges (requires target_weight_stages)
#'     \item "age": Partition by age ranges (requires target_age_stages)
#'     \item "date": Partition by date ranges (requires target_date_stages)
#'   }
#' @param target_weight_stages For stage_mode="weight": weight ranges in kg.
#'   Can be "YANGXIANG" (preset: 30-100, 30-115, 30-120kg) or a numeric vector of boundaries, for example c(30, 60, 90) in kg.
#'   Independent windows use lower-inclusive, upper-exclusive weight bands. Adjacent additive stages assign daily feed to a single owner.
#' @param target_age_stages For stage_mode="age": age ranges in days.
#'   Shared boundaries of consecutive stages belong to the later stage. A
#'   single stage and the last stage include their upper boundary.
#'   Numeric vector defining stage boundaries (e.g., c(70, 100, 130, 160))
#' @param target_date_stages For stage_mode="date": date ranges.
#'   Shared boundaries of consecutive stages belong to the later stage. A
#'   single stage and the last stage include their upper boundary.
#'   Character vector or Date vector defining stage boundaries
#'   (e.g., c("2024-01-01", "2024-02-01", "2024-03-01"))
#' @return Data.table with calculated phenotypes. Output structure:
#'   \itemize{
#'     \item Without stage_mode: One row per animal
#'     \item With stage_mode: One row per animal per stage (adds stage_label column)
#'   }
#' @export
#' @examples
#' \dontrun{
#' # Standard FCR on full dataset
#' result <- ZhenM_calc_phenotypes(daily_data, "standard_fcr")
#'
#' # Standard FCR by weight stages
#' result <- ZhenM_calc_phenotypes(daily_data, "standard_fcr", 
#'                                stage_mode = "weight",
#'                                target_weight_stages = c(30, 60, 90, 120))
#'
#' # Report mode by age stages
#' result <- ZhenM_calc_phenotypes(daily_data, "report",
#'                                stage_mode = "age",
#'                                target_age_stages = c(70, 100, 130, 160))
#'
#' # Research mode by date stages
#' result <- ZhenM_calc_phenotypes(daily_data, "research",
#'                                stage_mode = "date",
#'                                target_date_stages = c("2024-01-01", "2024-02-01", "2024-03-01"))
#' }
ZhenM_calc_phenotypes <- function(daily_records, 
                                 phenotype_method = "standard_fcr", 
                                 config = NULL,
                                 stage_mode = NULL,
                                 target_weight_stages = NULL,
                                 target_age_stages = NULL,
                                 target_date_stages = NULL) {

  # A raw daily summary lacks QC and imputation; renaming its weight column is insufficient.
  if (!"daily_weight_g" %in% names(daily_records) && "median_weight_g" %in% names(daily_records)) {
    stop("\u8f93\u5165\u542b\u539f\u59cb\u65e5\u6c47\u603b\u7684 median_weight_g\uff0c\u7f3a\u5c11\u6b63\u5f0f\u65e5\u4f53\u91cd daily_weight_g\u3002",
         "\u8ba1\u7b97\u6b63\u5f0f\u8868\u578b\u8bf7\u4f7f\u7528 run_zhen_measure() \u8fd4\u56de\u7684 result$daily_records\u3002", call. = FALSE)
  }

  # Validate inputs
  phenotype_method <- match.arg(phenotype_method, c("standard_fcr", "report", "monitor", "research"))
  
  if (!is.null(stage_mode)) {
    stage_mode <- match.arg(stage_mode, c("weight", "age", "date"))
  }

  cfg <- ZhenM_merge_config(config, qc_method = "national_standard")

  # Case 1: No stage partitioning - calculate on full dataset
  if (is.null(stage_mode)) {
    return(.dispatch_phenotype_calc(.canonical_stage_daily_keys(daily_records), phenotype_method, cfg))
  }

  # Case 2: Stage-based partitioning
  dt <- data.table::as.data.table(data.table::copy(daily_records))
  
  # Partition data by stages
  if (stage_mode == "weight") {
    stage_results <- .calc_phenotypes_by_weight_stages(dt, phenotype_method, cfg, target_weight_stages)
  } else if (stage_mode == "age") {
    stage_results <- .calc_phenotypes_by_age_stages(dt, phenotype_method, cfg, target_age_stages)
  } else if (stage_mode == "date") {
    stage_results <- .calc_phenotypes_by_date_stages(dt, phenotype_method, cfg, target_date_stages)
  }

  return(stage_results)
}

.sum_known_feed <- function(x) {
  if (all(is.na(x))) NA_real_ else as.numeric(sum(x, na.rm = TRUE))
}

.feed_observation_rows <- function(dt) {
  if ("feed_was_observed" %in% names(dt)) return(dt$feed_was_observed %in% TRUE)
  seen <- is.finite(dt$daily_feed_g)
  if (!"is_imputed_feed" %in% names(dt)) return(seen)
  measured <- !(dt$is_imputed_feed %in% TRUE)
  if (all(c("partial_normal_visits", "partial_retained_g") %in% names(dt))) {
    measured <- measured | (dt$partial_normal_visits > 0 & is.finite(dt$partial_retained_g))
  }
  seen & measured %in% TRUE
}

# Called after selecting the actual animal/stage window. A mixed window keeps its existing values.
.mask_unobserved_feed <- function(dt) {
  if (!nrow(dt)) return(dt)
  observed <- .feed_observation_rows(dt)
  absent <- setdiff(unique(dt$animal_id), dt$animal_id[observed])
  if (length(absent)) dt[animal_id %in% absent, daily_feed_g := NA_real_]
  dt
}


# Retain every feed day inside independently established weight/date boundaries.
.feed_days_in_windows <- function(daily_records, windows, mask = TRUE) {
  owned <- attr(daily_records, "owned_stage_feed", exact = TRUE)
  source <- if (is.null(owned)) attr(daily_records, "feed_source", exact = TRUE) else owned
  if (is.null(source)) source <- daily_records
  source <- data.table::as.data.table(data.table::copy(source))
  limits <- windows[, .(animal_id, .feed_start = start_date, .feed_end = end_date)]
  source <- merge(source, limits, by = "animal_id", sort = FALSE)
  source <- source[record_date >= .feed_start & record_date <= .feed_end]
  source[, c(".feed_start", ".feed_end") := NULL]
  if (mask && is.null(owned)) .mask_unobserved_feed(source) else source
}

# Additive ranges use exclusive day ownership. Overlapping observation
# windows retain the existing per-window calculation.
.is_weight_partition <- function(ranges) {
  if (!length(ranges) || is.null(names(ranges)) || anyNA(names(ranges)) ||
      any(!nzchar(names(ranges))) || anyDuplicated(names(ranges)) ||
      !all(vapply(ranges, function(x)
        is.numeric(x) && length(x) == 2L && all(is.finite(x)) && x[1] < x[2], logical(1)))) {
    return(FALSE)
  }
  lower <- vapply(ranges, "[[", numeric(1), 1L)
  upper <- vapply(ranges, "[[", numeric(1), 2L)
  order <- order(lower)
  all(head(upper[order], -1L) <= tail(lower[order], -1L))
}

.weight_stage_windows <- function(daily_records) {
  if (!nrow(daily_records)) {
    return(daily_records[, .(animal_id, start_date = record_date, end_date = record_date)])
  }
  daily_records[, .(start_date = min(record_date), end_date = max(record_date)), by = animal_id]
}

.stage_measured_weight <- function(daily_records, weight_g) {
  imputation_known <- "is_imputed_wt" %in% names(daily_records)
  source_known <- "weight_source" %in% names(daily_records)
  if (!imputation_known && !source_known) return(rep(FALSE, nrow(daily_records)))
  measured <- is.finite(daily_records[[weight_g]])
  if (imputation_known) measured <- measured & daily_records$is_imputed_wt %in% FALSE
  if (source_known) measured <- measured & daily_records$weight_source %in% "observed"
  measured
}

.canonical_stage_daily_keys <- function(daily_records, strict = TRUE) {
  keys <- c("animal_id", "record_date")
  if (!all(keys %in% names(daily_records))) return(daily_records)
  days <- if (data.table::is.data.table(daily_records)) daily_records else data.table::as.data.table(daily_records)
  if (!anyDuplicated(days, by = keys)) return(days)
  days <- unique(days)
  if (anyDuplicated(days, by = keys)) {
    if (strict) stop("Phenotypes require one daily record per animal and date", call. = FALSE)
    # Keep existing whole-window phenotypes callable for conflicting legacy inputs.
    # No stage ownership is published when the daily amount is ambiguous.
    return(NULL)
  }
  days
}

.partition_weight_feed <- function(daily_records, windows, ranges, weight_g,
                                   include_upper = FALSE, strict = TRUE) {
  days <- .canonical_stage_daily_keys(.feed_days_in_windows(daily_records, windows, mask = FALSE), strict)
  if (is.null(days)) return(NULL)
  if (is.null(attr(daily_records, "owned_stage_feed", exact = TRUE))) {
    days <- .mask_unobserved_feed(days)
  }
  if (!".stage_row_exists" %in% names(days)) days[, .stage_row_exists := TRUE]
  if (is.null(attr(daily_records, "owned_stage_feed", exact = TRUE)) && nrow(windows)) {
    days[, record_date := as.Date(record_date)]
    calendar <- windows[, .(record_date = seq(as.Date(start_date[1]), as.Date(end_date[1]), by = "day")),
                        by = animal_id]
    days <- merge(calendar, days, by = c("animal_id", "record_date"), all.x = TRUE, sort = FALSE)
    days[, .stage_row_exists := .stage_row_exists %in% TRUE]
  }
  bins <- names(ranges)
  weights <- days[[weight_g]]
  measured <- .stage_measured_weight(days, weight_g)
  anchors <- rep(NA_integer_, nrow(days))
  anchors[measured] <- 0L  # Measured out-of-band weights are barriers.
  last <- which.max(vapply(ranges, "[[", numeric(1), 2L))
  for (i in seq_along(ranges)) {
    bound <- ranges[[i]]
    hit <- measured & weights >= bound[1] &
      (weights < bound[2] | (include_upper && i == last & weights == bound[2]))
    anchors[hit] <- i
  }
  days[, .stage_anchor := anchors]
  data.table::setorder(days, animal_id, record_date)
  blocked <- if ("weight_gap_status" %in% names(days))
    days$weight_gap_status %in% c("offset", "insufficient") else rep(FALSE, nrow(days))
  if ("weight_source" %in% names(days)) blocked <- blocked | days$weight_source %in% "blocked"
  days[, .stage_barrier := blocked]
  days[, .stage_owner := {
    known <- .stage_anchor
    known[is.na(known) & .stage_barrier] <- 0L
    left <- data.table::nafill(known, type = "locf")
    right <- data.table::nafill(known, type = "nocb")
    assigned <- !is.na(left) & !is.na(right) & left > 0L & left == right
    idx <- rep(NA_integer_, .N)
    idx[assigned] <- left[assigned]
    bins[idx]
  }, by = animal_id]
  days[, .stage_reason := data.table::fcase(
    !is.na(.stage_owner) & !is.na(.stage_anchor), "measured",
    !is.na(.stage_owner), "same_band_bracket",
    !is.na(.stage_anchor), "outside_requested_ranges",
    .stage_barrier, "weight_gap_blocked",
    default = "unresolved_weight_band"
  )]
  days
}

.attach_weight_feed_account <- function(result, ledger) {
  whole <- ledger[, .(whole_feed_g = .sum_known_feed(daily_feed_g)), by = animal_id]
  by_stage <- ledger[, .(feed_g = .sum_known_feed(daily_feed_g), days = .N,
    missing_feed_days = sum(is.na(daily_feed_g)), zero_feed_days = sum(daily_feed_g == 0, na.rm = TRUE)),
    by = .(animal_id, stage_label = .stage_owner)]
  by_stage[, unassigned := is.na(stage_label)]
  data.table::setattr(result, "stage_feed_account",
    merge(by_stage, whole, by = "animal_id", all.x = TRUE, sort = FALSE))
  data.table::setattr(result, "stage_feed_ledger",
    ledger[, .(animal_id, record_date, stage_label = .stage_owner, reason = .stage_reason,
                daily_feed_g, row_exists = .stage_row_exists)])
  result
}

#' Dispatch phenotype calculation to specific method
#' @keywords internal
.dispatch_phenotype_calc <- function(daily_records, phenotype_method, cfg) {
  daily_records <- data.table::as.data.table(data.table::copy(daily_records))
  if (phenotype_method != "standard_fcr") daily_records <- .mask_unobserved_feed(daily_records)
  result <- switch(phenotype_method,
    "standard_fcr" = .calc_phenotypes_standard_fcr(daily_records, cfg),
    "report" = .calc_phenotypes_report(daily_records, cfg),
    "monitor" = .calc_phenotypes_monitor(daily_records, cfg),
    "research" = .calc_phenotypes_research(daily_records, cfg)
  )
  .annotate_weight_support(result,daily_records,phenotype_method,cfg)
}

#' Calculate phenotypes by weight stages
#' @param daily_records Daily table, keyed by animal and date.
#' @param phenotype_method Selected phenotype method.
#' @param cfg Merged national standard configuration.
#' @param target_weight_stages Requested weight stage boundaries.
#' @param calculate Function applied to each stage. The optional partial-day
#'   check uses the same rows to identify protected dates.
#' @keywords internal
.calc_phenotypes_by_weight_stages <- function(daily_records, phenotype_method, cfg, target_weight_stages,
                                            calculate = .dispatch_phenotype_calc) {
  dt <- data.table::as.data.table(data.table::copy(daily_records))
  
  # Parse weight stages
  if (is.character(target_weight_stages) && target_weight_stages == "YANGXIANG") {
    stage_ranges <- list(
      "30-100kg" = c(30, 100),
      "30-115kg" = c(30, 115),
      "30-120kg" = c(30, 120)
    )
  } else if (is.numeric(target_weight_stages)) {
    # Convert numeric vector to stage ranges
    stage_ranges <- list()
    for (i in 1:(length(target_weight_stages) - 1)) {
      stage_name <- paste0(target_weight_stages[i], "-", target_weight_stages[i+1], "kg")
      stage_ranges[[stage_name]] <- c(target_weight_stages[i], target_weight_stages[i+1])
    }
  } else {
    stop("target_weight_stages must be 'YANGXIANG' or numeric vector")
  }
  
  additive <- .is_weight_partition(stage_ranges) && identical(calculate, .dispatch_phenotype_calc)
  if (additive) {
    window_rows <- if (phenotype_method == "standard_fcr") .standard_fcr_days(dt, cfg) else dt
    ledger <- .partition_weight_feed(dt, .weight_stage_windows(window_rows),
                                     lapply(stage_ranges, "*", 1000), "daily_weight_g")
  }

  dt[, weight_kg := daily_weight_g / 1000]
  
  # Calculate phenotypes for each stage
  # Use the ownership ledger for adjacent stages; independent windows use half-open weight intervals.
  stage_results <- lapply(names(stage_ranges), function(stage_name) {
    range_kg <- stage_ranges[[stage_name]]
    if (additive) {
      feed <- ledger[.stage_owner == stage_name]
      dt_stage <- feed[!is.na(.stage_anchor)]
      data.table::setattr(dt_stage, "owned_stage_feed", feed)
    } else {
      dt_stage <- dt[weight_kg >= range_kg[1] & weight_kg < range_kg[2]]
      data.table::setattr(dt_stage, "feed_source", dt)
    }

    if (nrow(dt_stage) == 0) return(NULL)
    result <- calculate(dt_stage, phenotype_method, cfg)
    # Apply the minimum stage duration in report mode.
    if (nrow(result) > 0 && identical(phenotype_method, "report") &&
        "test_days" %in% names(result)) {
      min_stage_days <- cfg$national_standard$min_stage_days
      if (!is.null(min_stage_days)) {
        result <- result[test_days >= min_stage_days]
      }
    }
    if (nrow(result) > 0) {
      result[, stage_label := stage_name]
      result[, stage_min := range_kg[1]]
      result[, stage_max := range_kg[2]]
    }
    result
  })
  
  result <- data.table::rbindlist(stage_results, fill = TRUE)
  if (additive) result <- .attach_weight_feed_account(result, ledger)
  result
}

# A set of non-overlapping intervals can share endpoints, even when some
# intervals are separated by gaps or listed out of order. Overlapping observation
# windows keep their inclusive ends.
.time_stage_open_upper <- function(ranges) {
  numeric_ranges <- lapply(ranges, function(x) if (inherits(x, "Date")) as.numeric(x) else x)
  open_upper <- stats::setNames(rep(FALSE, length(ranges)), names(ranges))
  if (!.is_weight_partition(numeric_ranges)) return(open_upper)
  lower <- vapply(numeric_ranges, "[[", numeric(1), 1L)
  upper <- vapply(numeric_ranges, "[[", numeric(1), 2L)
  open_upper[] <- upper %in% lower
  open_upper
}

.time_stage_contains <- function(values, bounds, open_upper) {
  if (open_upper) values >= bounds[1L] & values < bounds[2L]
  else values >= bounds[1L] & values <= bounds[2L]
}

#' Calculate phenotypes by age stages
#' @param daily_records Daily table, keyed by animal and date.
#' @param phenotype_method Selected phenotype method.
#' @param cfg Merged national standard configuration.
#' @param target_age_stages Requested age stage boundaries.
#' @param calculate Function applied to each stage. The optional partial-day
#'   check uses the same rows to identify protected dates.
#' @keywords internal
.calc_phenotypes_by_age_stages <- function(daily_records, phenotype_method, cfg, target_age_stages,
                                            calculate = .dispatch_phenotype_calc) {
  dt <- data.table::as.data.table(data.table::copy(daily_records))
  
  # Validate age column exists
  if (!"age_days" %in% names(dt) && "age_day" %in% names(dt)) {
    dt[, age_days := age_day]
  }
  if (!"age_days" %in% names(dt)) {
    stop("age_day or age_days column required for stage_mode='age'")
  }
  
  # Parse age stages
  if (is.null(target_age_stages) || length(target_age_stages) < 2) {
    stop("target_age_stages must be numeric vector with at least 2 values")
  }
  
  # Create stage ranges
  stage_ranges <- list()
  for (i in 1:(length(target_age_stages) - 1)) {
    stage_name <- paste0(target_age_stages[i], "-", target_age_stages[i+1], "d")
    stage_ranges[[stage_name]] <- c(target_age_stages[i], target_age_stages[i+1])
  }
  
  open_upper <- .time_stage_open_upper(stage_ranges)
  stage_results <- lapply(names(stage_ranges), function(stage_name) {
    range_days <- stage_ranges[[stage_name]]
    dt_stage <- dt[.time_stage_contains(age_days, range_days, open_upper[[stage_name]])]
    
    if (nrow(dt_stage) == 0) return(NULL)
    
    result <- calculate(dt_stage, phenotype_method, cfg)
    if (nrow(result) > 0) {
      result[, stage_label := stage_name]
      result[, stage_min := range_days[1]]
      result[, stage_max := range_days[2]]
    }
    result
  })
  
  data.table::rbindlist(stage_results, fill = TRUE)
}

#' Calculate phenotypes by date stages
#' @param daily_records Daily table, keyed by animal and date.
#' @param phenotype_method Selected phenotype method.
#' @param cfg Merged national standard configuration.
#' @param target_date_stages Requested date stage boundaries.
#' @param calculate Function applied to each stage. The optional partial-day
#'   check uses the same rows to identify protected dates.
#' @keywords internal
.calc_phenotypes_by_date_stages <- function(daily_records, phenotype_method, cfg, target_date_stages,
                                            calculate = .dispatch_phenotype_calc) {
  dt <- data.table::as.data.table(data.table::copy(daily_records))
  
  # Validate date column exists
  if (!"record_date" %in% names(dt)) {
    stop("record_date column required for stage_mode='date'")
  }
  
  # Parse date stages
  if (is.null(target_date_stages) || length(target_date_stages) < 2) {
    stop("target_date_stages must be Date or character vector with at least 2 values")
  }
  
  # Convert to Date if character
  if (is.character(target_date_stages)) {
    target_date_stages <- as.Date(target_date_stages)
  }
  
  # Ensure record_date is Date type
  if (!inherits(dt$record_date, "Date")) {
    dt[, record_date := ZhenM_safe_to_idate(record_date)]
  }
  
  # Create stage ranges
  stage_ranges <- list()
  for (i in 1:(length(target_date_stages) - 1)) {
    stage_name <- paste0(target_date_stages[i], "_", target_date_stages[i+1])
    stage_ranges[[stage_name]] <- c(target_date_stages[i], target_date_stages[i+1])
  }
  
  open_upper <- .time_stage_open_upper(stage_ranges)
  stage_results <- lapply(names(stage_ranges), function(stage_name) {
    range_dates <- stage_ranges[[stage_name]]
    dt_stage <- dt[.time_stage_contains(record_date, range_dates, open_upper[[stage_name]])]
    
    if (nrow(dt_stage) == 0) return(NULL)
    
    result <- calculate(dt_stage, phenotype_method, cfg)
    if (nrow(result) > 0) {
      result[, stage_label := stage_name]
      result[, stage_start_date := range_dates[1]]
      result[, stage_end_date := range_dates[2]]
    }
    result
  })
  
  data.table::rbindlist(stage_results, fill = TRUE)
}

#' Calculate base phenotypes (standard Report format)
#' @param daily_records Daily measurements used for weight endpoints.
#' @param feed_records Daily feed records used for window totals. Defaults to daily_records.
#' @keywords internal
.calc_base_phenotypes <- function(daily_records, feed_records = daily_records) {
  dt <- data.table::as.data.table(data.table::copy(daily_records))

  empty_dt <- data.table::data.table(
    animal_id = character(),
    start_date = data.table::as.IDate(character()),
    end_date = data.table::as.IDate(character()),
    test_days = numeric(),
    start_weight_g = numeric(),
    end_weight_g = numeric(),
    total_feed_g = numeric(),
    ADG_g = numeric(),
    ADFI_g = numeric(),
    FCR = numeric(),
    AGE = numeric()
  )

  if (nrow(dt) == 0) return(empty_dt)

  phenotypes <- dt[, {
    data.table::setorder(.SD, record_date)
    start_dt <- min(record_date)
    end_dt <- max(record_date)
    
    sub_st <- .SD[record_date <= start_dt + 6]
    sub_ed <- .SD[record_date >= end_dt - 6]
    
    st_wt_g <- stats::median(sub_st$daily_weight_g, na.rm = TRUE)
    ed_wt_g <- stats::median(sub_ed$daily_weight_g, na.rm = TRUE)
    
    st_dt_mid <- stats::median(as.numeric(sub_st$record_date), na.rm = TRUE)
    ed_dt_mid <- stats::median(as.numeric(sub_ed$record_date), na.rm = TRUE)
    
    # Return the maximum recorded age, accepting either age column name.
    age_val <- NA_real_
    if ("age_days" %in% names(.SD)) {
      age_val <- suppressWarnings(max(.SD$age_days, na.rm = TRUE))
    } else if ("age_day" %in% names(.SD)) {
      age_val <- suppressWarnings(max(.SD$age_day, na.rm = TRUE))
    }
    if (is.infinite(age_val)) age_val <- NA_real_
    
    .(
      start_date = start_dt,
      end_date = end_dt,
      test_days = as.numeric(end_dt - start_dt) + 1,
      adg_days = as.numeric(ed_dt_mid - st_dt_mid),
      start_weight_g = st_wt_g,
      end_weight_g = ed_wt_g,
      total_feed_g = .sum_known_feed(daily_feed_g),
      AGE = age_val
    )
  }, by = animal_id]

  feed_days <- .feed_days_in_windows(feed_records, phenotypes)
  feed_totals <- feed_days[, .(total_feed_g = .sum_known_feed(daily_feed_g), assigned_days = .N), by = animal_id]
  phenotypes[, total_feed_g := NA_real_]
  phenotypes[feed_totals, on = "animal_id", total_feed_g := i.total_feed_g]

  phenotypes[, ADG_g := (end_weight_g - start_weight_g) / adg_days]
  phenotypes[adg_days <= 0, ADG_g := NA_real_]
  phenotypes[, ADFI_g := total_feed_g / test_days]
  phenotypes[, FCR := total_feed_g / as.numeric(end_weight_g - start_weight_g)]
  phenotypes[is.infinite(FCR) | is.nan(FCR), FCR := NA_real_]
  if (!is.null(attr(feed_records, "owned_stage_feed", exact = TRUE))) {
    phenotypes[feed_totals, on = "animal_id", stage_owned_days := i.assigned_days]
    phenotypes[, ADFI_g := total_feed_g / stage_owned_days]
    phenotypes[end_weight_g <= start_weight_g, FCR := NA_real_]
  }
  phenotypes[, adg_days := NULL]

  phenotypes
}

# This row selector is shared with the optional partial-day window check.
.standard_fcr_days <- function(dt, cfg) {
  range_g <- cfg$national_standard$test_weight_range * 1000
  dt[daily_weight_g >= range_g[1] & daily_weight_g <= range_g[2]]
}

#' Standard FCR in the configured test-weight window
#' @keywords internal
.calc_phenotypes_standard_fcr <- function(daily_records, cfg) {
  dt <- data.table::as.data.table(data.table::copy(daily_records))

  # Additive stages already have measured anchors inside the whole test dates.
  # Their explicit weight bands supply both their numerator and endpoints.
  owned <- attr(dt, "owned_stage_feed", exact = TRUE)
  dt_test <- if (is.null(owned)) .standard_fcr_days(dt, cfg) else dt
  dt_test <- .mask_unobserved_feed(dt_test)
  
  phenotypes <- .calc_base_phenotypes(dt_test, dt)
  if (nrow(phenotypes) == 0) {
    phenotypes[, `:=`(FCR_30_120kg = numeric(), n_stages = integer(), n_valid_stages = integer(), invalid_stages = character(), flag_fcr_stage_invalid = logical())]
    return(phenotypes)
  }

  # Standard FCR = total_feed / 90kg (so FCR_30_120kg expects total_feed_kg / 90)
  phenotypes[, FCR_30_120kg := (total_feed_g / 1000) / 90]

  # Weight stage FCR QC (Table 2)
  dt_test[, feed_kg := daily_feed_g / 1000]
  dt_test[, weight_kg := daily_weight_g / 1000]
  data.table::setattr(dt_test, "feed_source", dt)
  phenotypes <- .add_stage_fcr_qc(dt_test, phenotypes, cfg)

  phenotypes
}

#' Add weight stage FCR quality control
#' @keywords internal
.add_stage_fcr_qc <- function(daily_data, phenotypes, cfg) {
  fcr_ranges <- data.table::as.data.table(data.table::copy(cfg$national_standard$fcr_ranges))
  labels <- paste0(fcr_ranges$weight_min, "-", fcr_ranges$weight_max, "kg")
  ranges <- stats::setNames(lapply(seq_len(nrow(fcr_ranges)), function(i)
    1000 * c(fcr_ranges$weight_min[i], fcr_ranges$weight_max[i])), labels)
  if (!.is_weight_partition(ranges)) {
    return(.add_stage_fcr_qc_r13(daily_data, phenotypes, cfg))
  }

  ledger <- .partition_weight_feed(daily_data, phenotypes, ranges, "daily_weight_g",
                                   include_upper = TRUE, strict = FALSE)
  if (is.null(ledger)) {
    phenotypes[, `:=`(n_stages = NA_integer_, n_valid_stages = NA_integer_,
                       invalid_stages = NA_character_, flag_fcr_stage_invalid = NA)]
    data.table::setattr(phenotypes, "stage_qc_status", "conflicting_daily_rows")
    return(phenotypes)
  }
  stage_fcr <- ledger[!is.na(.stage_owner), .(
    stage_feed = .sum_known_feed(daily_feed_g) / 1000,
    stage_gain = if (.N) diff(range(daily_weight_g[!is.na(.stage_anchor)])) / 1000 else NA_real_,
    n_days = .N
  ), by = .(animal_id, weight_stage = .stage_owner)]
  stage_fcr[, stage_fcr := ifelse(stage_gain > 0, stage_feed / stage_gain, NA_real_)]
  # Merge with FCR ranges
  stage_fcr[, stage_label := as.character(weight_stage)]
  fcr_ranges[, stage_label := paste0(weight_min, "-", weight_max, "kg")]

  stage_fcr <- merge(stage_fcr, fcr_ranges, by = "stage_label", all.x = TRUE)

  # Flag out-of-range stages
  stage_fcr[, stage_fcr_valid := stage_fcr >= fcr_min & stage_fcr <= fcr_max]

  # Summarize by animal
  stage_summary <- stage_fcr[, .(
    n_stages = .N,
    n_valid_stages = sum(stage_fcr_valid, na.rm = TRUE),
    invalid_stages = paste(weight_stage[!stage_fcr_valid | is.na(stage_fcr_valid)], collapse = ";")
  ), by = animal_id]

  stage_summary[invalid_stages == "", invalid_stages := NA_character_]

  # Merge back to phenotypes
  phenotypes <- merge(phenotypes, stage_summary, by = "animal_id", all.x = TRUE)
  phenotypes[, flag_fcr_stage_invalid := n_valid_stages < n_stages]
  account <- .attach_weight_feed_account(data.table::data.table(), ledger)
  data.table::setattr(phenotypes, "stage_qc_feed_account", attr(account, "stage_feed_account", exact = TRUE))
  data.table::setattr(phenotypes, "stage_qc_detail", stage_fcr)
  phenotypes
}

.add_stage_fcr_qc_r13 <- function(daily_data, phenotypes, cfg) {
  dt <- data.table::copy(daily_data)
  fcr_ranges <- data.table::as.data.table(
    data.table::copy(cfg$national_standard$fcr_ranges)
  )

  # Prepare kilogram columns for callers that supply daily values in grams.
  if (!"weight_kg" %in% names(dt)) dt[, weight_kg := daily_weight_g / 1000]
  if (!"feed_kg" %in% names(dt)) dt[, feed_kg := daily_feed_g / 1000]

  # Calculate FCR for each 10kg stage
  dt[, weight_stage := cut(
    weight_kg,
    breaks = c(fcr_ranges$weight_min, max(fcr_ranges$weight_max)),
    labels = paste0(fcr_ranges$weight_min, "-", fcr_ranges$weight_max, "kg"),
    include.lowest = TRUE,
    right = FALSE
  )]

  dt[, .observed_for_stage := .feed_observation_rows(dt)]
  stage_fcr <- dt[!is.na(weight_stage), .(
    stage_feed = if (any(.observed_for_stage)) .sum_known_feed(feed_kg) else NA_real_,
    stage_gain = max(weight_kg, na.rm = TRUE) - min(weight_kg, na.rm = TRUE),
    n_days = .N,
    start_date = min(record_date),
    end_date = max(record_date)
  ), by = .(animal_id, weight_stage)]
  for (stage in unique(stage_fcr$weight_stage)) {
    limits <- stage_fcr[weight_stage == stage]
    feed <- .feed_days_in_windows(daily_data, limits)
    sums <- feed[, .(stage_feed = .sum_known_feed(daily_feed_g) / 1000), by = animal_id]
    stage_fcr[weight_stage == stage, stage_feed := sums$stage_feed[match(animal_id, sums$animal_id)]]
  }

  stage_fcr[, stage_fcr := ifelse(stage_gain > 0, stage_feed / stage_gain, NA_real_)]

  # Merge with FCR ranges
  stage_fcr[, stage_label := as.character(weight_stage)]
  fcr_ranges[, stage_label := paste0(weight_min, "-", weight_max, "kg")]

  stage_fcr <- merge(stage_fcr, fcr_ranges, by = "stage_label", all.x = TRUE)

  # Flag out-of-range stages
  stage_fcr[, stage_fcr_valid := stage_fcr >= fcr_min & stage_fcr <= fcr_max]

  # Summarize by animal
  stage_summary <- stage_fcr[, .(
    n_stages = .N,
    n_valid_stages = sum(stage_fcr_valid, na.rm = TRUE),
    invalid_stages = paste(weight_stage[!stage_fcr_valid], collapse = ";")
  ), by = animal_id]

  stage_summary[invalid_stages == "", invalid_stages := NA_character_]

  # Merge back to phenotypes
  phenotypes <- merge(phenotypes, stage_summary, by = "animal_id", all.x = TRUE)
  phenotypes[, flag_fcr_stage_invalid := n_valid_stages < n_stages]

  phenotypes
}

#' Report mode: stage average method
#' @keywords internal
.calc_phenotypes_report <- function(daily_records, cfg) {
  phenotypes <- .calc_base_phenotypes(daily_records)
  if (nrow(phenotypes) == 0) return(phenotypes)
  .add_stage_fcr_qc(daily_records, phenotypes, cfg)
}

#' Monitor mode: rolling window method
#' @keywords internal
.calc_phenotypes_monitor <- function(daily_records, cfg, window = 7) {
  dt <- data.table::as.data.table(data.table::copy(daily_records))
  
  phenotypes <- .calc_base_phenotypes(dt)
  if (nrow(phenotypes) == 0) return(phenotypes)

  dt[, weight_kg := daily_weight_g / 1000]
  dt[, feed_kg := daily_feed_g / 1000]

  data.table::setorder(dt, animal_id, record_date)

  # Rolling ADG
  dt[, weight_diff := {
    days <- as.numeric(diff(as.Date(record_date)), units = "days")
    days[days <= 0] <- NA_real_
    c(NA_real_, diff(weight_kg) / days)
  }, by = animal_id]
  dt[, ADG_rolling := zoo::rollmean(weight_diff, k = window, fill = NA, align = "right"), by = animal_id]

  # Rolling ADFI
  feed_days <- .feed_days_in_windows(daily_records, phenotypes)
  data.table::setorder(feed_days, animal_id, record_date)
  feed_days[, ADFI_rolling := zoo::rollmean(daily_feed_g / 1000, k = window, fill = NA, align = "right"), by = animal_id]
  feed_summary <- feed_days[, .(
    ADFI_rolling_mean_g = if (all(is.na(ADFI_rolling))) NA_real_ else mean(ADFI_rolling, na.rm = TRUE) * 1000
  ), by = animal_id]

  # Summarize to match base format
  monitor_summary <- dt[, .(
    ADG_rolling_mean_g = mean(ADG_rolling, na.rm = TRUE) * 1000
  ), by = animal_id]

  monitor_summary <- merge(monitor_summary, feed_summary, by = "animal_id", all.x = TRUE)

  # Treat near-zero rolling gain as an undefined FCR denominator.
  monitor_summary[, FCR_rolling_mean := data.table::fifelse(
    is.finite(ADG_rolling_mean_g) & abs(ADG_rolling_mean_g) > 1e-6,
    ADFI_rolling_mean_g / ADG_rolling_mean_g, NA_real_)]

  phenotypes <- merge(phenotypes, monitor_summary, by = "animal_id", all.x = TRUE)
  
  # Remove report-duplicated phenotypes to maintain focus
  phenotypes[, `:=`(ADG_g = NULL, ADFI_g = NULL, FCR = NULL)]
  
  phenotypes
}

#' Research mode: linear regression method
#' @keywords internal
.calc_phenotypes_research <- function(daily_records, cfg) {
  dt <- data.table::as.data.table(data.table::copy(daily_records))
  
  phenotypes <- .calc_base_phenotypes(dt)
  if (nrow(phenotypes) == 0) return(phenotypes)

  data.table::setorder(dt, animal_id, record_date)
  dt[, day_num := as.numeric(record_date - min(record_date)), by = animal_id]
  feed_days <- .feed_days_in_windows(daily_records, phenotypes)
  data.table::setorder(feed_days, animal_id, record_date)
  feed_days[, day_num := as.numeric(record_date - min(record_date)), by = animal_id]
  feed_days[, cum_feed_g := cumsum(ifelse(is.na(daily_feed_g), 0, daily_feed_g)), by = animal_id]
  feed_days[is.na(daily_feed_g), cum_feed_g := NA_real_]
  feed_by_id <- .build_row_index(feed_days)

  rows_by_id <- .build_row_index(dt)
  phenotypes_list <- lapply(unique(dt$animal_id), function(id) {
    rows <- .row_index_of(rows_by_id, id)
    sub <- dt[rows]

    # ADG: lm(weight_g ~ day)
    adg_fit <- tryCatch(lm(daily_weight_g ~ day_num, data = sub), error = function(e) NULL)

    # ADFI: lm(cum_feed_g ~ day)
    feed_rows <- .row_index_of(feed_by_id, id)
    sub_feed <- feed_days[feed_rows]
    adfi_fit <- tryCatch(lm(cum_feed_g ~ day_num, data = sub_feed), error = function(e) NULL)

    result <- data.table::data.table(animal_id = id)

    if (!is.null(adg_fit) && length(coef(adg_fit)) > 1 && !is.na(coef(adg_fit)[2])) {
      result[, ADG_g_lm := coef(adg_fit)[2]]
      result[, ADG_r2 := summary(adg_fit)$r.squared]
      
      coeffs <- summary(adg_fit)$coefficients
      if (nrow(coeffs) >= 2 && ncol(coeffs) >= 4) {
        result[, ADG_pval := coeffs[2, 4]]
      } else {
        result[, ADG_pval := NA_real_]
      }
    }

    if (!is.null(adfi_fit) && length(coef(adfi_fit)) > 1 && !is.na(coef(adfi_fit)[2])) {
      result[, ADFI_g_lm := coef(adfi_fit)[2]]
      result[, ADFI_r2 := summary(adfi_fit)$r.squared]
      
      coeffs <- summary(adfi_fit)$coefficients
      if (nrow(coeffs) >= 2 && ncol(coeffs) >= 4) {
        result[, ADFI_pval := coeffs[2, 4]]
      } else {
        result[, ADFI_pval := NA_real_]
      }
    } else {
      result[, ADFI_g_lm := NA_real_]
    }

    result
  })

  res_extra <- data.table::rbindlist(phenotypes_list, fill = TRUE)
  phenotypes <- merge(phenotypes, res_extra, by = "animal_id", all.x = TRUE)
  
  if ("ADFI_g_lm" %in% names(phenotypes) && "ADG_g_lm" %in% names(phenotypes)) {
    # Treat a near-zero regression slope as an undefined FCR denominator.
    phenotypes[, FCR_lm := data.table::fifelse(
      is.finite(ADG_g_lm) & abs(ADG_g_lm) > 1e-6, ADFI_g_lm / ADG_g_lm, NA_real_)]
  } else {
    phenotypes[, FCR_lm := NA_real_]
  }
  
  # Remove report-duplicated phenotypes to maintain focus
  phenotypes[, `:=`(ADG_g = NULL, ADFI_g = NULL, FCR = NULL)]
  
  phenotypes
}
