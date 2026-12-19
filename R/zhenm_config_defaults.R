#' Get default configuration for ZhenMeasure
#'
#' Returns default configuration parameters for quality control, imputation,
#' and phenotype calculation using the national standard method.
#'
#' @param qc_method QC method: "national_standard" (the only supported method since V1.0.0)
#' @return A list of configuration parameters
#'
#' @section Completeness boundary:
#' Every input uses whole missing dates. The inclusive span runs from the
#' first recorded date to the last. The largest allowed number of missing
#' dates is the span times \code{national_standard$max_missing_rate}, rounded
#' down to a whole day. At 15 percent, nine missing days in sixty pass this
#' check and ten fail. Other eligibility checks still apply.
#'
#' @section Weight window and whole-animal eligibility:
#' In a whole-window standard phenotype, weights within \code{test_weight_range} (default 45 to 110 kg) define the endpoint dates.
#' Eligible feed between those dates contributes even on days without a usable weight.
#' With \code{require_full_weight_range = TRUE}, the earliest nonmissing daily weight after weight QC must be at or below the lower bound; the latest must be at or above the upper bound.
#' Setting it to \code{FALSE} relaxes admission only; the day-selection window and other QC rules still apply.
#' The legacy reversed range \code{c(200, 20)} warns, disables full-range admission and restores the default window.
#' @export
#' @section Feed imputation:
#' The default \code{feed_impute_mode = "local_median_v2"} fills whole-day gaps
#' using this animal's reliable measurements within 14 calendar days of each
#' gap edge. With support on both sides and at least ten reliable measured days
#' in total, interpolate between the medians of the nearest seven measurements
#' on each side. With one supported side, use the median of its nearest up to
#' three measurements, preferring the nearest seven calendar days.
#' Measured zeros can support these estimates. Only positive finite estimates
#' are written. \code{feed_impute_source} records the method or why the gap
#' remains missing. Daily tables with no visit provenance use finite,
#' nonnegative intake as observed unless an available flag disqualifies it.
#' Set \code{feed_impute_mode = "national_v2"} for the original per-animal
#' choice of LOESS (short gaps) or the feed-on-weight regression (long gaps).
#' LOESS accepts one positive finite \code{loess_span} (default 0.30).
#' No whole-day route falls back to a full-period median. Final estimates are
#' capped at the upper bound of \code{feed_intake_range} (default 6000 g).
#' @section Weight imputation:
#' The default \code{national_standard$weight_imputation_method = "shared_kalman"}
#' uses fixed process and observation variances with individual growth states.
#' If the method is omitted, the shared-parameter method is used.
#' The former \code{"per_pig_kalman"} value is deprecated. It warns and
#' uses \code{"shared_kalman"}.
#' @section Partial-day feed correction:
#' Set \code{national_standard$partial_feed_method} to \code{"kalman_pooled"}
#' to compensate documented record-level intake reductions on interior dates of
#' the requested phenotype window. The default \code{"none"} preserves the
#' existing workflow. In the optional daily columns, \code{partial_retained_g}
#' is the record-level daily sum before other daily corrections,
#' \code{partial_prediction_g} is the full-day estimate (source
#' \code{kalman_pooled} or \code{median}), and \code{partial_added_g} is the
#' amount added. \code{partial_value_source} identifies the value actually used.
#' The run also returns and exports \code{partial_feed_summary} with counts.
#'
#' @examples
#' # Get national standard config
#' cfg <- ZhenM_default_config("national_standard")
ZhenM_default_config <- function(qc_method = "national_standard") {
  if (!identical(qc_method, "national_standard")) {
    stop("Legacy QC method was removed in V1.0.0. Use 'national_standard'.", call. = FALSE)
  }

  base_config <- list(
    qc_method = "national_standard",
    impute_method = "national_standard",
    phenotype_method = "standard_fcr",
    days_to_weight = NULL,
    # Use one data.table thread by default; the main entry point restores the previous setting on exit.
    dt_threads = 1L
  )

  base_config$national_standard <- list(
    # Weight QC
    weight_range = c(25, 140),
    weight_threshold = 0.25,
    daily_weight_threshold = 0.90,
    growth_curve_r2_min = 0.95,
    # R14 candidate. R08 raw alert: 20kg/4d, 3 days each side,
    # <=7d span and <=6kg spread. Continuity thresholds from R10.
    weight_gap_control = FALSE,
    weight_imputation_method = "shared_kalman",
    weight_source_tracking = FALSE,
    weight_rlm_axis = "row",
    weight_gap_criteria = list(fit_days=3L, fit_span_days=3,
      support_days=7L, support_span_days=13, max_gap_days=14,
      tolerance_kg=3, mad_multiplier=3, offset_kg=10, gain_min=-0.3, gain_max=2.5),
    # Standard phenotype window (kg) and optional whole-animal admission.
    test_weight_range = c(45, 110),
    require_full_weight_range = TRUE,

    feed_impute_mode = "local_median_v2",

    # Feed QC
    feed_intake_range = c(0, 6),
    feed_anomaly_types = c(
      "feed_negative", "feed_too_high", "duration_negative",
      "duration_too_long", "duration_zero_with_feed",
      "speed_too_slow", "speed_too_fast", "speed_extreme_low_feed",
      "speed_zero_long_duration"
    ),
    duration_max = 1800,
    speed_min = 2,
    speed_max = 170,
    speed_extreme = 500,
    feed_extreme_threshold = 50,
    speed_zero_long_duration_sec = 500,

    # Imputation
    impute_r2_min = 0.95,
    loess_span = 0.30,
    extrapolation_start_range = 10,
    extrapolation_end_range = 15,

    # Data completeness
    min_test_days = 60,
    min_stage_days = 20,
    max_missing_rate = 0.15,

    # FCR ranges (Table 2)
    fcr_ranges = data.frame(
      weight_min = c(30, 40, 50, 60, 70, 80, 90, 100, 110),
      weight_max = c(40, 50, 60, 70, 80, 90, 100, 110, 120),
      fcr_min = c(0.76, 1.06, 1.14, 1.28, 1.35, 1.36, 1.34, 1.34, 1.31),
      fcr_max = c(3.16, 3.08, 3.30, 3.41, 3.59, 3.86, 4.12, 4.27, 4.50),
      stringsAsFactors = FALSE
    ),

    # FCR anchor correction (optional, disabled by default)
    use_fcr_anchor = FALSE,
    fcr_anchor_threshold = 0.5,

    # Record-level correction supplies the daily intake by default. Enabling the daily mixed model attempts a separate fit from raw visits.
    # A successful fit replaces eligible daily values. An unavailable fit leaves upstream intake in place.
    use_record_feed_correction = TRUE,
    use_lmm_feed_correction = FALSE,
    # Optional pooled prediction for documented record-level cuts on interior days.
    partial_feed_method = "none",

    # Trim error-specific intake (g) and occupancy (s) totals in the training set, following Casey (2003) as cited by Jiao et al. (2016).
    # The daily intake limit is applied separately to the final daily value.
    lmm_trim_dfie_g = c(0, 3500),
    lmm_trim_otde_s = c(0, 5000),

    # STL time-series feed QC (optional, disabled by default)
    use_stl_feed = FALSE,
    stl_period = 7,
    stl_s_window = "periodic",
    stl_robust = TRUE,
    stl_mad_multiplier = 3,
    stl_min_obs = 30,

    # Gompertz growth curve QC (optional, disabled by default)
    use_gompertz = FALSE,
    gompertz_min_obs = 60,
    gompertz_mad_multiplier = 4,
    gompertz_maxiter = 100
  )

  base_config
}

#' Identify retired configuration keys
#'
#' Return messages for retired keys supplied by the caller. Exclude these paths from the general unknown-key warning.
#'
#' @param user_config User configuration.
#' @return A named list of messages, empty when no retired key was supplied.
#' @keywords internal
.removed_config_keys <- function(user_config) {
  defined <- list(
    use_lmm_stacking = paste0(
      "config \u952e national_standard$use_lmm_stacking \u5df2\u88ab\u79fb\u9664\uff0c\u8bbe\u7f6e\u4e0d\u4f1a\u751f\u6548\u3002",
      "\u65e5\u7ea7 LMM \u91c7\u98df\u91cf\u6821\u6b63\u5df2\u6309 Jiao et al. (2014) \u91cd\u5199\uff0c",
      "\u4e0d\u518d\u533a\u5206\u300c\u515c\u5e95\u300d\u4e0e\u300c\u53e0\u52a0\u300d\u4e24\u79cd\u6a21\u5f0f\u3002\u8be5\u5b9e\u73b0\u9ed8\u8ba4\u5173\u95ed\uff0c",
      "\u5982\u9700\u542f\u7528\u8bf7\u8bbe national_standard$use_lmm_feed_correction = TRUE\u3002"
    )
  )
  defined[intersect(names(defined), names(user_config$national_standard))]
}

#' Collect key paths in user config that are absent from defaults
#'
#' Compare nested lists against the defaults. Treat data frames as leaves so that their column names are not interpreted as configuration keys.
#'
#' @param default Reference configuration.
#' @param user User configuration.
#' @param prefix Parent path for recursive calls.
#' @return Character vector of unrecognized key paths.
#' @keywords internal
.unknown_config_keys <- function(default, user, prefix = "") {
  unknown <- character(0)
  for (nm in names(user)) {
    path <- if (prefix == "") nm else paste(prefix, nm, sep = ".")
    if (!nm %in% names(default)) {
      unknown <- c(unknown, path)
    } else {
      d <- default[[nm]]
      u <- user[[nm]]
      if (is.list(d) && !is.data.frame(d) && is.list(u) && !is.data.frame(u)) {
        unknown <- c(unknown, .unknown_config_keys(d, u, path))
      }
    }
  }
  unknown
}

#' Merge user config with defaults
#'
#' @param user_config User-provided configuration list
#' @param qc_method QC method (always "national_standard" since V1.0.0)
#' @return Merged configuration. Unknown keys trigger a warning.
#' @keywords internal
ZhenM_merge_config <- function(user_config = NULL, qc_method = "national_standard") {
  default <- ZhenM_default_config(qc_method)

  if (is.null(user_config)) return(default)

  # Accept saved 1.5.1 settings without exposing a second completeness rule.
  mode <- user_config[["national_standard"]][["missing_rate_mode"]]
  if (!is.null(mode)) {
    if (!is.character(mode) || length(mode) != 1L ||
        !mode %in% c("legacy", "integer_days")) {
      stop("Remove the obsolete missing_rate_mode setting.", call. = FALSE)
    }
    if (mode == "legacy") {
      warning("missing_rate_mode = 'legacy' was retired. All inputs now use whole missing days. Remove this setting.", call. = FALSE)
    }
    user_config[["national_standard"]][["missing_rate_mode"]] <- NULL
  }

  # Report retired keys separately from unrecognized keys.
  removed_keys <- .removed_config_keys(user_config)
  for (nm in names(removed_keys)) {
    warning(removed_keys[[nm]], call. = FALSE)
  }

  unknown_keys <- setdiff(
    .unknown_config_keys(default, user_config),
    paste0(qc_method, ".", names(removed_keys))
  )
  if (length(unknown_keys) > 0) {
    warning(paste0(
      "config \u4e2d\u5b58\u5728\u672a\u8bc6\u522b\u7684\u952e\uff08\u53ef\u80fd\u662f\u62fc\u5199\u9519\u8bef\uff0c\u5c06\u4e0d\u4f1a\u751f\u6548\uff09: ",
      paste(unknown_keys, collapse = ", ")
    ), call. = FALSE)
  }

  merged <- utils::modifyList(default, user_config)
  if (is.null(merged$national_standard)) merged$national_standard <- default$national_standard
  merged$national_standard[["feed_impute_mode"]] <- .feed_gap_mode(merged$national_standard)
  require_full <- merged$national_standard$require_full_weight_range
  if (!is.logical(require_full) || length(require_full) != 1L || is.na(require_full)) {
    stop("national_standard$require_full_weight_range must be TRUE or FALSE", call. = FALSE)
  }
  bounds <- merged$national_standard$test_weight_range
  if (!is.numeric(bounds) || length(bounds) != 2L || anyNA(bounds)) {
    stop("national_standard$test_weight_range must contain two numeric bounds in kg", call. = FALSE)
  }
  if (bounds[1] > bounds[2]) {
    if (!all(bounds == c(200, 20)) && !all(bounds == c(1e9, -1e9))) {
      stop("test_weight_range must be increasing; use require_full_weight_range = FALSE to disable whole-animal admission", call. = FALSE)
    }
    warning("Reversed test_weight_range is deprecated. Using require_full_weight_range = FALSE and the default 45-110 kg phenotype window.", call. = FALSE)
    merged$national_standard$require_full_weight_range <- FALSE
    merged$national_standard$test_weight_range <- default$national_standard$test_weight_range
  }
  weight_method <- merged$national_standard[["weight_imputation_method"]]
  if (identical(weight_method, "per_pig_kalman")) {
    warning(
      "\u4f53\u91cd\u63d2\u8865\u65b9\u6cd5 'per_pig_kalman' \u5df2\u5f03\u7528\u3002\u672c\u6b21\u4f7f\u7528 'shared_kalman'\u3002\u8bf7\u79fb\u9664\u8be5\u914d\u7f6e\u9879\u6216\u6539\u7528 'shared_kalman'\u3002",
      call. = FALSE
    )
    weight_method <- "shared_kalman"
  }
  if (is.null(weight_method)) weight_method <- "shared_kalman"
  merged$national_standard[["weight_imputation_method"]] <- weight_method
  merged
}
