#' Impute missing data (national standard method)
#'
#' Fills missing weight and feed data using national standard methods
#' (shared-parameter Kalman for weight, nearby measured intake for feed by default).
#'
#' @param daily_records Daily-level data.table with columns: animal_id, record_date,
#'   daily_weight_g, daily_feed_g
#' @param impute_method Imputation method: "national_standard" (the only supported method since V1.0.0)
#' @param config Optional configuration list. If NULL, uses default config.
#' @return Data.table with imputed values and is_imputed_wt, is_imputed_feed flags
#' @export
#' @examples
#' \dontrun{
#' # National standard imputation
#' result <- ZhenM_impute_data(daily_data, impute_method = "national_standard")
#' }
ZhenM_impute_data <- function(daily_records, impute_method = "national_standard", config = NULL) {
  if (!identical(impute_method, "national_standard")) {
    stop("Legacy imputation method was removed in V1.0.0. Use 'national_standard'.", call. = FALSE)
  }

  cfg <- ZhenM_merge_config(config, qc_method = "national_standard")

  dt <- data.table::as.data.table(data.table::copy(daily_records))

  # Impute weight
  dt <- ZhenM_impute_weight(dt, impute_method = "national_standard", cfg)

  # Impute feed
  dt <- ZhenM_impute_feed(dt, impute_method = "national_standard", cfg)

  dt
}

#' Impute weight data
#' @keywords internal
ZhenM_impute_weight <- function(daily_records, impute_method = "national_standard", config = NULL) {
  cfg <- ZhenM_merge_config(config, qc_method = impute_method)
  if (isTRUE(cfg$national_standard$weight_gap_control)) {
    return(.impute_weight_guarded(daily_records, cfg, attr(daily_records,"weight_gap_audit",exact=TRUE)))
  }
  .impute_weight_national(daily_records, cfg)
}

#' Impute feed data
#' @keywords internal
ZhenM_impute_feed <- function(daily_records, impute_method = "national_standard", config = NULL) {
  cfg <- ZhenM_merge_config(config, qc_method = impute_method)
  .impute_feed_dispatch(daily_records, cfg)
}

#' National standard weight imputation (Kalman filter)
#' @keywords internal
.impute_weight_national <- function(daily_records, cfg) {
  dt <- data.table::as.data.table(data.table::copy(daily_records))

  # Sort before indexing so predictions are written to the matching animal and date.
  data.table::setorder(dt, animal_id, record_date)

  if (!identical(cfg$national_standard$weight_imputation_method, "shared_kalman")) {
    stop("weight_imputation_method must be 'shared_kalman'", call. = FALSE)
  }
  tracking <- isTRUE(cfg$national_standard$weight_source_tracking)
  source <- .weight_provenance(dt)
  # Bare daily series are raw inputs. When provenance exists, require confirmed measurements.
  observed <- if (any(c("is_imputed_wt", "weight_source") %in% names(dt))) {
    source == "observed"
  } else {
    is.finite(dt$daily_weight_g)
  }
  observed <- observed & dt$daily_weight_g > 0 & !is.na(dt$record_date)
  if (tracking) {
    data.table::set(dt, j = "weight_source", value = source)
    data.table::set(dt, j = "is_imputed_wt", value = .weight_imputation_flag(source))
  } else if (!"is_imputed_wt" %in% names(dt)) {
    dt[, is_imputed_wt := FALSE]
  }
  ids <- unique(dt$animal_id)
  # Reuse the index while row order is stable.
  rows_by_id <- .build_row_index(dt)
  for (id in ids) {
    idx <- .row_index_of(rows_by_id, id)
    sub <- dt[idx]

    data.table::setorder(sub, record_date)
    x <- as.numeric(sub$record_date - min(sub$record_date))
    y <- sub$daily_weight_g

    missing_idx <- is.na(y)
    if (!any(missing_idx) || sum(!missing_idx) < 4) next

    # Smooth this pig's growth curve with the frozen shared variance parameters.
    value_source <- "linear"
    y_interp <- tryCatch({
      pred <- .shared_weight_smooth(y, x)
      pred[!is.finite(pred)] <- NA_real_
      value_source <- "shared_kalman"
      pred
    }, error = function(e) {
      zoo::na.approx(y, x, na.rm = FALSE, rule = 2)
    })

    # Interpolate residual gaps and use the nearest available value at the edges.
    linear_rows <- which(is.na(y_interp))
    if (any(is.na(y_interp))) {
      y_interp <- zoo::na.approx(y_interp, x, na.rm = FALSE, rule = 2)
    }

    # Bound predicted weights relative to the animal's observed range.
    min_valid_wt <- min(y, na.rm = TRUE)
    max_valid_wt <- max(y, na.rm = TRUE)

    # Clamp and write predictions only at missing positions; leave measured weights unchanged.
    y_imputed <- y_interp[missing_idx]

    # Only dates before this segment's first measured weight have a distance-dependent floor.
    hard_floor <- rep(min_valid_wt * 0.9, length(y_imputed))
    first_measured <- match(TRUE, observed[idx])
    if (!is.na(first_measured)) {
      dates <- as.Date(sub$record_date, origin = "1970-01-01")
      lead_gap_days <- as.integer(dates[first_measured] - dates[missing_idx])
      leading <- which(lead_gap_days > 0L)
      hard_floor[leading] <- pmax(5000, y[first_measured] - 1500 * lead_gap_days[leading])
    }
    below_floor <- which(y_imputed < hard_floor)
    y_imputed[below_floor] <- hard_floor[below_floor]

    # Physical ceiling: can't exceed max recorded weight by more than 20kg (20,000g)
    hard_ceil <- max_valid_wt + 20000
    y_imputed[y_imputed > hard_ceil] <- hard_ceil

    dt[idx[missing_idx], daily_weight_g := y_imputed]
    dt[idx[missing_idx], is_imputed_wt := TRUE]
    if (tracking) {
      data.table::set(dt, idx[missing_idx], "is_imputed_wt", is.finite(y_imputed))
      src <- rep(value_source,sum(missing_idx))
      src[which(missing_idx) %in% linear_rows] <- "linear"
      src[!is.finite(y_imputed)] <- "missing"
      data.table::set(dt,idx[missing_idx],"weight_source",src)
    }
  }

  dt
}
