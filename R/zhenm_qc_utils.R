#' Create logger helper functions for QC modules
#' @param logger Logger object (from ZhenM_create_logger)
#' @return List with log_info, log_detail, log_subsection functions
#' @keywords internal
.create_logger_helpers <- function(logger) {
  list(
    log_info = function(msg) {
      if (!is.null(logger) && is.list(logger) && "info" %in% names(logger)) 
        logger$info(msg)
    },
    log_detail = function(msg) {
      if (!is.null(logger) && is.list(logger) && "detail" %in% names(logger)) 
        logger$detail(msg)
    },
    log_subsection = function(title) {
      if (!is.null(logger) && is.list(logger) && "subsection" %in% names(logger))
        logger$subsection(title)
    },
    # Send the summary to the detailed logger when available, otherwise to the console.
    log_summary = function(msg) {
      if (!is.null(logger) && is.list(logger) && "detail" %in% names(logger)) {
        logger$detail(msg)
      } else {
        message(msg)
      }
    }
  )
}

#' Normalize weight range to grams
#' @param weight_range Numeric vector [min, max] in kg or g
#' @return Numeric vector [min_g, max_g] in grams
#' @keywords internal
.normalize_weight_range <- function(weight_range) {
  wr <- suppressWarnings(as.numeric(weight_range))
  if (length(wr) < 2 || any(is.na(wr[1:2]))) return(c(-Inf, Inf))
  # Default config is in kg (e.g., 25-140). Convert to g for weight_g.
  if (max(abs(wr), na.rm = TRUE) <= 500) return(wr * 1000)
  wr
}

#' Normalize feed range to grams
#' @param feed_range Numeric vector [min, max] in kg or g
#' @return Numeric vector [min_g, max_g] in grams
#' @keywords internal
.normalize_feed_range <- function(feed_range) {
  fr <- suppressWarnings(as.numeric(feed_range))
  if (length(fr) < 2 || any(is.na(fr[1:2]))) return(c(-Inf, Inf))
  # Default config is in kg. Convert to g for feed_g.
  if (max(abs(fr), na.rm = TRUE) <= 500) return(fr * 1000)
  fr
}

# ============================================================================
# WEIGHT QC HELPER FUNCTIONS (consolidated from ZhenM_qc_weight_helpers.R)
# ============================================================================

#' Safely fit RLM model with error handling
#'
#' Fit the selected robust model and handle fitting errors uniformly.
#'
#' @param y Response variable (numeric vector)
#' @param x Predictor variable (numeric vector)
#' @param formula_type Type of formula: "linear" or "polynomial"
#' @param maxit Maximum iterations for RLM
#'
#' @return RLM model object or NULL if fitting fails
#' @keywords internal
.safe_rlm_fit <- function(y, x, formula_type = "linear", maxit = 60) {
  valid <- !is.na(y) & !is.na(x)
  if (sum(valid) < 10) {
    return(NULL)
  }

  # The formula interface constructs these numeric columns before the same RLM fit.
  tryCatch({
    predictor <- x[valid]
    design <- switch(formula_type,
      "linear" = cbind("(Intercept)" = 1, "x[valid]" = predictor),
      "polynomial" = cbind("(Intercept)" = 1, "x[valid]" = predictor,
                           "I(x[valid]^2)" = predictor^2),
      NULL
    )
    if (is.null(design)) return(NULL)
    # The formula method supplies sequential rows and explicitly passes unit weights.
    rownames(design) <- seq_len(nrow(design))
    MASS::rlm(design, y[valid], weights = rep(1, nrow(design)), maxit = maxit)
  }, error = function(e) NULL)
}

#' Map daily values to individual records
#'
#' Match daily values to visits by date.
#'
#' @param dt Data table containing records
#' @param idx Row indices for specific animal
#' @param daily_data Data table with daily values (must have record_date column)
#' @param value_col Column name in daily_data containing values to map
#' @param output_col Output column name in dt
#'
#' @return Data table with mapped values
#' @keywords internal
.map_daily_values_to_records <- function(dt, idx, daily_data, value_col, output_col) {
  dt_sub <- dt[idx]

  # Create mapping table with duplicate dates removed (keep first occurrence)
  map_data <- unique(daily_data[, c("record_date", value_col), with = FALSE], by = "record_date")
  data.table::setnames(map_data, value_col, "map_value")

  # Preserve the input row order when mapping daily results back to visits.
  matched_values <- map_data$map_value[match(dt_sub$record_date, map_data$record_date)]

  data.table::set(dt, i = idx, j = output_col, value = matched_values)
  return(dt)
}

#' Build an animal_id -> row-index lookup (issue #36)
#'
#' Build the lookup once to avoid scanning the full table for each animal.
#'
#' Preserve the original positions in ascending order within each group.
#'
#' @param dt Input data table.
#' @param id_col Animal identifier column.
#' @return Named list of row positions by animal.
#' @keywords internal
.build_row_index <- function(dt, id_col = "animal_id") {
  split(seq_len(nrow(dt)), dt[[id_col]])
}

#' Look up one animal's row indices (issue #36)
#'
#' Missing and unrecognized IDs yield an empty index.
#'
#' @param rows_by_id Lookup from .build_row_index().
#' @param id Single animal identifier.
#' @return Integer vector of matching row positions, in input order.
#' @keywords internal
.row_index_of <- function(rows_by_id, id) {
  if (length(id) != 1L || is.na(id)) return(integer(0))
  v <- rows_by_id[[as.character(id)]]
  if (is.null(v)) integer(0) else v
}

#' Initialize QC flag columns
#'
#' Initialize QC flag columns for national_standard method
#'
#' @param dt Data table
#' @param method QC method: "national_standard" (the only supported method since V1.0.0)
#'
#' @return Data table with initialized flag columns
#' @keywords internal
.init_qc_flags <- function(dt, method = "national_standard") {
  flags <- c(
    "flag_weight_out_of_range", "flag_weight_low",
    "flag_daily_weight_low", "flag_growth_curve_poor",
    "flag_Gompertz_WT", "flag_STL_FI",
    "is_outlier_wt"
  )

  dt[, (flags) := FALSE]
  return(dt)
}

#' Check growth curve fit quality
#'
#' Check the fit of a growth curve using its coefficient of determination.
#'
#' @param y Response variable
#' @param x Predictor variable (day sequence or time)
#' @param min_r2 Minimum acceptable R\u00b2 value
#'
#' @return List with r2, pass (logical), and error message
#' @keywords internal
.check_growth_fit <- function(y, x, min_r2 = 0.5) {
  valid <- !is.na(y) & !is.na(x)
  if (sum(valid) < 10) {
    return(list(r2 = NA_real_, pass = FALSE, error = "\u6570\u636e\u4e0d\u8db3 (< 10\u6761)"))
  }
  
  fit <- tryCatch(
    lm(y[valid] ~ x[valid] + I(x[valid]^2)),
    error = function(e) NULL
  )
  
  if (is.null(fit)) {
    return(list(r2 = NA_real_, pass = FALSE, error = "\u62df\u5408\u5931\u8d25"))
  }
  
  r2 <- summary(fit)$r.squared
  if (is.na(r2) || is.nan(r2)) {
    return(list(r2 = NA_real_, pass = FALSE, error = "R\u00b2 \u4e0d\u53ef\u7528"))
  }
  pass <- r2 >= min_r2

  list(r2 = r2, pass = pass, error = NULL)
}

#' Evaluate growth-curve quality by animal
#'
#' Flag animals with too few valid weight points or inadequate quadratic fit.
#'
#' @param daily_data Daily data containing animal_id, record_date and daily_weight_g.
#' @param min_r2 Minimum acceptable coefficient of determination.
#' @return list(animals_to_delete, n_insufficient, n_low_r2)\uff1b
#'   animals_to_delete follows the order of unique animal IDs in the input.
#' @keywords internal
.check_growth_curve_batch <- function(daily_data, min_r2) {
  ids_to_check <- unique(daily_data$animal_id)
  if (length(ids_to_check) == 0) {
    return(list(animals_to_delete = character(), n_insufficient = 0L, n_low_r2 = 0L))
  }

  pts_by_id <- split(daily_data[!is.na(daily_weight_g)], by = "animal_id")
  delete_flag <- logical(length(ids_to_check))

  n_insufficient <- 0L
  n_low_r2 <- 0L
  for (i in seq_along(ids_to_check)) {
    id <- ids_to_check[i]
    # Treat missing IDs as having insufficient points.
    valid_pts <- if (is.na(id)) NULL else pts_by_id[[as.character(id)]]

    if (is.null(valid_pts) || nrow(valid_pts) < 10) {
      delete_flag[i] <- TRUE
      n_insufficient <- n_insufficient + 1L
      next
    }

    x <- as.numeric(valid_pts$record_date - min(valid_pts$record_date))
    y <- valid_pts$daily_weight_g

    fit_res <- .check_growth_fit(y, x, min_r2 = min_r2)
    if (!fit_res$pass) {
      delete_flag[i] <- TRUE
      n_low_r2 <- n_low_r2 + 1L
    }
  }

  list(
    animals_to_delete = ids_to_check[delete_flag],
    n_insufficient = n_insufficient,
    n_low_r2 = n_low_r2
  )
}
