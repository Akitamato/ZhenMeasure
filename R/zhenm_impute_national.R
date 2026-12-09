#' Fill missing daily feed intake
#'
#' When gaps exist and fewer than ten finite nonnegative intake values are
#' available outside previous imputations, warn and leave the gaps unfilled.
#' Otherwise, choose one method per animal from its longest run of missing rows in date order.
#' Use LOESS if every run has at most three rows; otherwise attempt cumulative feed-on-weight regression for the animal's missing rows, subject to fit and FCR checks.
#' Keep a gap missing if the selected model does not give a positive finite prediction.
#'
#' @param daily_records Daily-level data.table
#' @param config Configuration list
#' @return Data.table with imputed feed values
#' @keywords internal
.impute_feed_national_v2 <- function(daily_records, config) {
  dt <- data.table::as.data.table(data.table::copy(daily_records))

  span <- config$national_standard$loess_span
  if (is.null(span)) span <- ZhenM_default_config()$national_standard$loess_span
  if (!is.numeric(span) || length(span) != 1L || !is.finite(span) || span <= 0) {
    stop("national_standard$loess_span must be one positive finite number", call. = FALSE)
  }

  .feed_impute_tracking(dt)

  # Sort the copy before indexing so feed estimates and flags stay aligned with their dates.
  data.table::setorder(dt, animal_id, record_date)

  ids <- unique(dt$animal_id)
  # Build the row index once.
  rows_by_id <- .build_row_index(dt)

  for (id in ids) {
    idx <- .row_index_of(rows_by_id, id)
    sub <- dt[idx]

    data.table::setorder(sub, record_date)
    y <- sub$daily_feed_g
    missing_idx <- is.na(y)
    valid <- is.finite(y) & y >= 0 & !(sub$is_imputed_feed %in% TRUE)

    if (!any(missing_idx) || sum(valid) < 10) {
      # Leave missing intake unfilled and warn when fewer than ten valid daily values are available.
      if (any(missing_idx)) {
        warning(sprintf(
          paste0("Feed imputation skipped for animal %s: only %d valid day(s) (< 10), ",
                 "%d NA day(s) left unfilled; windows without feed observations report NA"),
          id, sum(valid), sum(missing_idx)
        ), call. = FALSE)
        data.table::set(dt, idx[missing_idx], "feed_impute_source", "insufficient_observations")
      }
      next
    }

    # Identify discrete vs continuous missing
    missing_runs <- rle(missing_idx)
    max_run <- max(missing_runs$lengths[missing_runs$values])

    if (max_run <= 3) {
      # Discrete missing: Loess
      x <- seq_len(nrow(sub))
      loess_fit <- tryCatch(
        stats::loess(y[valid] ~ x[valid], span = span),
        error = function(e) NULL
      )

      prediction <- if (is.null(loess_fit)) rep(NA_real_, sum(missing_idx)) else
        tryCatch(as.numeric(stats::predict(loess_fit, x[missing_idx])),
                 error = function(e) rep(NA_real_, sum(missing_idx)))
      label <- "loess"
    } else {
      # Continuous missing: Linear regression extrapolation with FCR QC
      data.table::set(sub, j = "daily_feed_g", value = ifelse(valid, y, NA_real_))
      prediction <- .extrapolate_feed_with_fcr_v2(sub, config)$daily_feed_g[missing_idx]
      label <- "weight_regression"
    }

    usable <- is.finite(prediction) & prediction > 0
    dest <- idx[missing_idx]
    data.table::set(dt, dest, "feed_impute_source", ifelse(usable, label, "no_valid_model_prediction"))
    if (!any(usable)) next
    data.table::set(dt, dest[usable], "daily_feed_g", prediction[usable])
    data.table::set(dt, dest[usable], "is_imputed_feed", TRUE)
  }

  dt
}

#' Extrapolate daily intake with stage-level FCR checks
#'
#' Classify all rows with missing intake for one animal by their minimum and maximum available weights (kg).
#' If the maximum is at most 45, take rows with nonmissing intake from max(35, minimum missing-row weight) through 45 kg.
#' If the minimum is at least 110, take rows with nonmissing intake from 110 through min(125, maximum missing-row weight) kg.
#' Otherwise use up to five nonmissing intake rows before the first missing row and up to five after the last.
#' Selection uses daily_feed_g without a measured-source filter. The regression requires at least five selected rows and a passing stage FCR check.
#'
#' @param sub_data Sorted daily records for one animal.
#' @param config Merged national-standard configuration.
#' @keywords internal
.extrapolate_feed_with_fcr_v2 <- function(sub_data, config) {
  dt <- data.table::copy(sub_data)

  # Calculate cumulative feed and weight in kg
  dt[, cum_feed := cumsum(ifelse(is.na(daily_feed_g), 0, daily_feed_g))]
  dt[, weight_kg := daily_weight_g / 1000]

  # Identify missing interval
  missing_idx <- is.na(dt$daily_feed_g)

  if (!any(missing_idx)) return(dt)

  # Stage gates use the full set of missing intake rows.
  if (!any(is.finite(dt$weight_kg[missing_idx]))) return(dt)
  missing_weight_range <- range(dt$weight_kg[missing_idx], na.rm = TRUE)

  if (all(is.na(missing_weight_range)) || all(is.infinite(missing_weight_range))) {
    return(dt)
  }

  # Determine fitting strategy based on missing interval weight range
  fit_range <- rep(FALSE, nrow(dt))

  if (missing_weight_range[2] <= 45) {
    # Select rows with nonmissing intake in the lower boundary band.
    fit_start <- max(35, missing_weight_range[1])
    fit_end <- 45
    fit_range <- dt$weight_kg >= fit_start & dt$weight_kg <= fit_end & !is.na(dt$daily_feed_g)

  } else if (missing_weight_range[1] >= 110) {
    # Select rows with nonmissing intake in the upper boundary band.
    fit_start <- 110
    fit_end <- min(125, missing_weight_range[2])
    fit_range <- dt$weight_kg >= fit_start & dt$weight_kg <= fit_end & !is.na(dt$daily_feed_g)

  } else {
    # Middle phase: use adjacent non-missing data
    # Find first and last valid indices
    valid_idx <- which(!is.na(dt$daily_feed_g))
    if (length(valid_idx) < 5) return(dt)

    # Use data before and after missing interval
    first_missing <- min(which(missing_idx))
    last_missing <- max(which(missing_idx))

    before_idx <- valid_idx[valid_idx < first_missing]
    after_idx <- valid_idx[valid_idx > last_missing]

    # Take last 5 before and first 5 after
    fit_idx <- c(
      if (length(before_idx) > 0) tail(before_idx, 5) else integer(0),
      if (length(after_idx) > 0) head(after_idx, 5) else integer(0)
    )

    fit_range[fit_idx] <- TRUE
  }

  fit_data <- dt[fit_range]

  if (nrow(fit_data) < 5) return(dt)

  # Check FCR in weight stages (Table 2)
  fcr_valid <- .check_fcr_stages_v2(fit_data, config)
  if (!fcr_valid) {
    dt[, flag_fcr_stage_invalid := TRUE]
    return(dt)
  }

  # Fit linear regression: cum_feed ~ weight
  lm_fit <- tryCatch(
    stats::lm(cum_feed ~ weight_kg, data = fit_data),
    error = function(e) NULL
  )

  if (is.null(lm_fit)) return(dt)

  # Check R\u00b2 > 0.95
  r2 <- summary(lm_fit)$r.squared
  # A degenerate fit may return an undefined R-squared.
  if (is.na(r2) || r2 < 0.95) {
    dt[, flag_low_r2 := TRUE]
    return(dt)
  }

  # Predict cumulative feed
  dt[, pred_cum_feed := stats::predict(lm_fit, newdata = .SD)]

  # Difference cumulative predictions and retain only positive finite estimates.
  dt[, pred_daily_feed := c(pred_cum_feed[1], diff(pred_cum_feed))]
  take <- which(missing_idx & is.finite(dt$pred_daily_feed) & dt$pred_daily_feed > 0)
  if (length(take)) {
    data.table::set(dt, i = take, j = "daily_feed_g", value = dt$pred_daily_feed[take])
    data.table::set(dt, i = take, j = "is_imputed_feed", value = TRUE)
  }

  dt
}

#' Check FCR in weight stages (Table 2)
#' @keywords internal
.check_fcr_stages_v2 <- function(data, config) {
  dt <- data.table::copy(data)

  # Get FCR ranges from config
  if (!"fcr_ranges" %in% names(config$national_standard)) {
    return(TRUE)  # Skip check if no ranges defined
  }

  fcr_ranges <- data.table::as.data.table(
    data.table::copy(config$national_standard$fcr_ranges)
  )

  # Assign weight stages
  dt[, weight_stage := cut(
    weight_kg,
    breaks = c(fcr_ranges$weight_min, max(fcr_ranges$weight_max)),
    labels = paste0("[", fcr_ranges$weight_min, ",", fcr_ranges$weight_max, ")"),
    include.lowest = TRUE,
    right = FALSE
  )]

  # Calculate FCR for each stage
  stage_fcr <- dt[!is.na(weight_stage), .(
    total_feed = sum(daily_feed_g, na.rm = TRUE),
    weight_gain = max(weight_kg, na.rm = TRUE) - min(weight_kg, na.rm = TRUE)
  ), by = weight_stage]

  stage_fcr[, fcr := total_feed / (weight_gain * 1000)]  # Convert kg to g

  # Merge with ranges
  stage_fcr[, stage_label := as.character(weight_stage)]
  fcr_ranges[, stage_label := paste0("[", weight_min, ",", weight_max, ")")]

  stage_fcr <- merge(stage_fcr, fcr_ranges[, .(stage_label, fcr_min, fcr_max)],
                     by = "stage_label", all.x = TRUE)

  # Reject nonfinite stage FCRs, including zero gain with zero or positive feed.
  if (nrow(stage_fcr) == 0 || any(!is.finite(stage_fcr$fcr)) ||
      anyNA(stage_fcr$fcr_min) || anyNA(stage_fcr$fcr_max)) {
    return(FALSE)
  }

  all(stage_fcr$fcr >= stage_fcr$fcr_min & stage_fcr$fcr <= stage_fcr$fcr_max)
}

#' National standard imputation wrapper
#'
#' @param daily_records Daily-level data.table with weight and feed columns.
#' @param config Optional configuration list. If NULL, uses default national_standard config.
#' @return Data.table with imputed weight and feed values.
#' @export
ZhenM_impute_national <- function(daily_records, config = NULL) {
  config <- ZhenM_merge_config(config, "national_standard")

  # First impute weight if needed
  dt <- ZhenM_impute_weight(daily_records, "national_standard", config)

  # Then impute feed
  dt <- .impute_feed_dispatch(dt, config)

  dt
}
