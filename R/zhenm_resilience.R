.behavior_scalar <- function(x, name, lower, upper = Inf, integer = FALSE) {
  if (length(x) != 1L || !is.numeric(x) || !is.finite(x) ||
      x < lower || x > upper || (integer && x != trunc(x))) {
    stop("Invalid ", name, call. = FALSE)
  }
}

# A formal result owns its window. A direct table defines its own observation period.
.behavior_input <- function(result, field, date_field) {
  direct <- is.data.frame(result)
  src <- if (direct) result else result[[field]]
  if (is.null(src)) src <- data.frame()
  dt <- data.table::as.data.table(data.table::copy(src))
  if (!"animal_id" %in% names(dt)) {
    if (nrow(dt)) stop("Missing animal_id", call. = FALSE)
    dt[, animal_id := character()]
  }
  dt[, animal_id := as.character(animal_id)]
  if (anyNA(dt$animal_id) || any(!nzchar(dt$animal_id))) stop("Missing animal_id", call. = FALSE)
  if (date_field %in% names(dt)) {
    dt[, record_date := data.table::as.IDate(get(date_field))]
  } else if (!"record_date" %in% names(dt)) {
    dt[, record_date := as.Date(NA)]
  }
  if (direct) {
    wins <- unique(dt[, .(animal_id)])
    bounds <- dt[!is.na(record_date), .(start_date = min(record_date), end_date = max(record_date)), by = animal_id]
    wins <- merge(wins, bounds, by = "animal_id", all.x = TRUE, sort = FALSE)
  } else {
    ph <- result[["phenotypes"]]
    if (!is.data.frame(ph) || !"animal_id" %in% names(ph)) stop("Supply a whole-window result or a direct table.", call. = FALSE)
    if ("stage_label" %in% names(ph) || anyDuplicated(ph$animal_id)) {
      stop("One whole phenotype window per animal is required.", call. = FALSE)
    }
    if (!all(c("start_date", "end_date") %in% names(ph))) stop("Whole-window start_date and end_date are required.", call. = FALSE)
    wins <- data.table::data.table(animal_id = as.character(ph$animal_id),
                                   start_date = data.table::as.IDate(ph$start_date),
                                   end_date = data.table::as.IDate(ph$end_date))
  }
  idx <- match(dt$animal_id, wins$animal_id)
  keep <- !is.na(idx) & !is.na(dt$record_date) & dt$record_date >= wins$start_date[idx] &
    dt$record_date <= wins$end_date[idx]
  list(data = dt[which(keep)], windows = wins)
}

.resilience_fit <- function(date, y, method, min_n, min_span) {
  ok <- which(is.finite(y) & y >= 0)
  y <- y[ok]
  t <- as.numeric(date[ok])
  n <- length(ok)
  out <- list(n = n, span = if (n) diff(range(t)) + 1 else 0,
              residual = rep(NA_real_, n), ok = ok, reason = NA_character_,
              lnvar = NA_real_, rmse = NA_real_, cv = NA_real_, acf = NA_real_,
              zero = NA, n_pairs = 0L)
  if (n < min_n || out$span < min_span) {
    out$reason <- if (n < min_n) "insufficient_observed_days" else "insufficient_span"
    return(out)
  }
  t <- t - mean(t)
  x <- cbind(1, t)
  if (method == "rlm_quadratic") x <- cbind(x, t^2)
  if (n <= ncol(x) || qr(x)$rank < ncol(x)) {
    out$reason <- "insufficient_fit_rank"
    return(out)
  }
  ols <- stats::lm.fit(x, y)
  # An exact curve has no meaningful robust scale.
  fit <- if (method == "linear" || max(abs(ols$residuals)) < 1e-8) ols else
    tryCatch(MASS::rlm(x, y, maxit = 60), error = function(e) NULL)
  if (is.null(fit) || identical(fit$converged, FALSE) || any(!is.finite(fit$residuals))) {
    out$reason <- "detrend_fit_failed"
    return(out)
  }
  e <- as.numeric(fit$residuals)
  mse <- sum(e^2) / (n - ncol(x))
  centered <- e - mean(e)
  pairs <- which(diff(t) == 1)
  out$n_pairs <- length(pairs)
  out$zero <- mse <= 1e-8
  out$lnvar <- if (out$zero) NA_real_ else log(mse)
  out$rmse <- sqrt(mse)
  if (mean(y) > 0) out$cv <- out$rmse / mean(y)
  if (!out$zero && length(pairs) >= 10L && sum(centered^2) > 0) {
    out$acf <- sum(centered[pairs] * centered[pairs + 1L]) / sum(centered^2)
  }
  out$residual <- e
  out
}

.resilience_bouts <- function(fit, dates) {
  ans <- list(n_perturbation_bouts = NA_integer_, max_perturbation_area_g_d = NA_real_,
              recovery_slope_g_per_day = NA_real_, recovery_days = NA_integer_)
  if (!is.na(fit$reason)) return(ans)
  e <- fit$residual
  days <- as.numeric(dates[fit$ok])
  ans$n_perturbation_bouts <- 0L
  ans$max_perturbation_area_g_d <- 0
  if (fit$zero) return(ans)
  low <- which(e < -1.5 * stats::mad(e))
  if (length(low) < 2L) return(ans)
  runs <- split(low, cumsum(c(TRUE, diff(days[low]) != 1)))
  runs <- runs[lengths(runs) >= 2L]
  if (!length(runs)) return(ans)
  areas <- vapply(runs, function(ix) -sum(e[ix]), numeric(1))
  ans$n_perturbation_bouts <- length(runs)
  ans$max_perturbation_area_g_d <- max(areas)
  last <- max(runs[[which.max(areas)]])
  # Stop recovery tracking at the first missing day or subsequent low bout.
  for (j in seq_along(e)[seq_along(e) > last]) {
    if (days[j] - days[j - 1L] != 1 || j %in% low) break
    if (e[j] >= 0) {
      ans$recovery_days <- as.integer(days[j] - days[last])
      ans$recovery_slope_g_per_day <- (e[j] - e[last]) / (days[j] - days[last])
      break
    }
  }
  ans
}

.resilience_quantile <- function(samples, tau) {
  x <- as.numeric(scale(samples$age))
  if (any(!is.finite(x))) return(NULL)
  X <- cbind(1, x, x^2)
  if (qr(X)$rank != 3L) return(NULL)
  # Scale both axes so the three coefficients have similar numerical scales.
  y_scale <- max(1, stats::sd(samples$value))
  y <- samples$value / y_scale
  init <- stats::lm.fit(X, y)$coefficients
  init[1] <- init[1] + stats::quantile(y - drop(X %*% init), tau, names = FALSE)
  loss <- function(b) {
    u <- y - drop(X %*% b)
    mean(pmax(tau * u, (tau - 1) * u))
  }
  fit <- stats::optim(init, loss, method = "Nelder-Mead", control = list(maxit = 2000L, reltol = 1e-12))
  if (fit$convergence != 0 || any(!is.finite(fit$par))) return(NULL)
  drop(X %*% fit$par) * y_scale
}

#' Calculate longitudinal feed-intake and feeder-time resilience indicators
#'
#' @param result Whole-window pipeline result or a daily table with animal_id,
#'   record_date and daily_feed_g. A direct table defines its own window. Its
#'   caller must identify any imputed values using is_imputed_feed.
#' @param cohort_map Optional unique animal_id to cohort_id assignments.
#' @param detrend_method Linear least squares or quadratic robust regression.
#' @param include_imputed Include imputed and partially compensated feed days in
#'   the individual feed fit. Feeder time uses its own visit evidence.
#'   Cohort quantiles still use observed values only.
#' @param min_valid_days Minimum usable observations for each channel.
#' @param min_span_days Minimum inclusive span in calendar days.
#' @param qr_tau Conditional cohort quantile, strictly between zero and one.
#' @return One row per animal. DFI_RMSE is in g/day, TPD_RMSE in seconds/day,
#'   and CV and ACF1 are dimensionless. LnVar is log residual mean square
#'   with residual degrees of freedom; values at or below 1e-8 have missing
#'   LnVar. ACF1 uses calendar-adjacent pairs only (minimum ten).
#'   Consecutive deficits below -1.5 MAD for at least two days define bouts.
#'   Recovery slope is the residual change from the end of the largest bout
#'   to the first nonnegative residual, requiring uninterrupted follow-up.
#'   recovery_days counts calendar days between the same two dates. It is
#'   missing when no recovery is observed, including when no bout occurred.
#'   Cohort proportions require at least 20 eligible age-annotated animals
#'   for the corresponding channel. Status fields explain missing estimates.
#' @export
ZhenM_calc_resilience <- function(result, cohort_map = NULL,
                                  detrend_method = c("linear", "rlm_quadratic"),
                                  include_imputed = FALSE, min_valid_days = 20L,
                                  min_span_days = 28L, qr_tau = 0.05) {
  method <- match.arg(detrend_method)
  .behavior_scalar(min_valid_days, "min_valid_days", 1, integer = TRUE)
  .behavior_scalar(min_span_days, "min_span_days", 1, integer = TRUE)
  .behavior_scalar(qr_tau, "qr_tau", 0, 1)
  if (qr_tau <= 0 || qr_tau >= 1) stop("qr_tau must be inside (0, 1).", call. = FALSE)
  if (!is.logical(include_imputed) || length(include_imputed) != 1L || is.na(include_imputed)) stop("Invalid include_imputed", call. = FALSE)
  input <- .behavior_input(result, "daily_records", "record_date")
  dt <- input$data
  if (anyDuplicated(dt, by = c("animal_id", "record_date"))) stop("Duplicate animal-date rows.", call. = FALSE)
  if (!"daily_feed_g" %in% names(dt)) stop("Missing daily_feed_g", call. = FALSE)
  data.table::setorder(dt, animal_id, record_date)
  if (!"total_duration_sec" %in% names(dt)) dt[, total_duration_sec := NA_real_]
  if ("visits_n_valid" %in% names(dt)) dt[is.na(visits_n_valid) | visits_n_valid == 0, total_duration_sec := NA_real_]
  # A partial sum is not a measured daily duration. Reconstruct it from
  # eligible feeding visits and reconcile their count against the daily QC table.
  if (!is.data.frame(result) && is.data.frame(result$corrected_records)) {
    visits <- data.table::as.data.table(data.table::copy(result$corrected_records))
    dt[, total_duration_sec := NA_real_]
    if (all(c("animal_id", "record_date", "duration_sec", "feed_g") %in% names(visits))) {
      valid <- is.finite(visits$feed_g)
      if ("is_weight_only" %in% names(visits)) valid <- valid & visits$is_weight_only %in% FALSE
      for (flag in intersect(c("is_outlier_feed", "flag_feed_out_of_range"), names(visits))) {
        valid <- valid & visits[[flag]] %in% FALSE
      }
      visits <- visits[which(valid)]
      visits[, c("animal_id", "record_date") := list(as.character(animal_id), data.table::as.IDate(record_date))]
      totals <- visits[, .(num_clocks = .N, seconds = if (all(is.finite(duration_sec) & duration_sec >= 0))
        sum(duration_sec) else NA_real_), by = .(animal_id, record_date)]
      if ("visits_n_valid" %in% names(dt)) {
        totals <- totals[dt[, .(animal_id, record_date, visits_n_valid)], on = .(animal_id, record_date),
                         nomatch = 0L][num_clocks == visits_n_valid]
      }
      dt[totals, on = .(animal_id, record_date), total_duration_sec := i.seconds]
    }
  }
  eligible <- rep(TRUE, nrow(dt))
  if ("is_imputed_feed" %in% names(dt)) eligible <- eligible & dt$is_imputed_feed %in% FALSE
  if ("feed_was_observed" %in% names(dt)) eligible <- eligible & dt$feed_was_observed %in% TRUE
  if ("partial_added_g" %in% names(dt)) eligible <- eligible & !((dt$partial_added_g > 0) %in% TRUE)
  if ("lmm_correction_g" %in% names(dt)) eligible <- eligible & !(is.finite(dt$lmm_correction_g) & dt$lmm_correction_g != 0)
  if ("flag_feed_fcr_corrected" %in% names(dt)) eligible <- eligible & !(dt$flag_feed_fcr_corrected %in% TRUE)
  dt[, .observed := eligible]
  if (!"age_day" %in% names(dt)) dt[, age_day := NA_real_]
  if (!is.null(cohort_map)) {
    if (!is.data.frame(cohort_map) || !all(c("animal_id", "cohort_id") %in% names(cohort_map))) stop("Invalid cohort_map", call. = FALSE)
    map <- unique(as.data.frame(cohort_map)[, c("animal_id","cohort_id"), drop = FALSE])
    if (anyDuplicated(map$animal_id)) stop("Conflicting cohort assignments.", call. = FALSE)
    dt[, .cohort := as.character(map$cohort_id[match(animal_id, map$animal_id)])]
  }
  groups <- split(seq_len(nrow(dt)), dt$animal_id)
  summarize <- function(id) {
    sub <- dt[as.integer(groups[[id]])]
    feed <- sub$daily_feed_g
    if (!include_imputed) feed[!sub$.observed] <- NA_real_
    f <- .resilience_fit(sub$record_date, feed, method, min_valid_days, min_span_days)
    d <- .resilience_fit(sub$record_date, sub$total_duration_sec, method, min_valid_days, min_span_days)
    row <- list(animal_id = id, n_DFI_days = f$n, n_TPD_days = d$n,
                n_DFI_pairs = f$n_pairs, n_TPD_pairs = d$n_pairs,
                DFI_LnVar = f$lnvar, TPD_LnVar = d$lnvar,
                DFI_RMSE = f$rmse, TPD_RMSE = d$rmse, DFI_CV_resid = f$cv,
                DFI_ACF1 = f$acf, TPD_ACF1 = d$acf,
                flag_zero_variance = f$zero, flag_TPD_zero_variance = d$zero,
                exclusion_reason = f$reason, TPD_exclusion_reason = d$reason)
    data.table::as.data.table(c(row, .resilience_bouts(f, sub$record_date)))
  }
  ids <- input$windows$animal_id
  ans <- if (length(ids)) data.table::rbindlist(lapply(ids, summarize)) else summarize("")[0]
  for (channel in c("DFI", "TPD")) {
    prop <- paste0("QR_", channel, "_off_prop")
    status <- paste0("QR_", channel, "_status")
    ans[, (prop) := NA_real_]
    ans[, (status) := if (is.null(cohort_map)) "no_cohort_map" else "ineligible_or_missing_cohort_age"]
    if (is.null(cohort_map)) next
    sample <- dt[, .(animal_id, cohort = .cohort, age = age_day, record_date,
                       value = if (channel == "DFI") data.table::fifelse(.observed, daily_feed_g, NA_real_) else total_duration_sec)]
    sample <- sample[!is.na(cohort) & nzchar(cohort) & is.finite(age) & age >= 0 & is.finite(value) & value >= 0]
    counts <- sample[, .(days = .N, span = as.integer(max(record_date) - min(record_date)) + 1L), by = animal_id]
    sample <- sample[animal_id %in% counts[days >= min_valid_days & span >= min_span_days, animal_id]]
    for (grp in split(sample, by = "cohort")) {
      idx <- match(unique(grp$animal_id), ans$animal_id)
      if (length(idx) < 20L) {
        data.table::set(ans, idx, status, "insufficient_cohort")
        next
      }
      predicted <- .resilience_quantile(grp, qr_tau)
      if (is.null(predicted)) {
        data.table::set(ans, idx, status, "quantile_fit_failed")
        next
      }
      grp[, below := value < predicted]
      fractions <- grp[, .(fraction = mean(below)), by = animal_id]
      idx <- match(fractions$animal_id, ans$animal_id)
      data.table::set(ans, idx, prop, fractions$fraction)
      data.table::set(ans, idx, status, "estimated")
    }
  }
  merge(input$windows, ans, by = "animal_id", sort = FALSE)
}
