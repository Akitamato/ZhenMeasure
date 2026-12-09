# Shared-parameter trend model and partial-day writeback (#51 R07).
# The model is the pooled arm of research revision 5583bdd20c, with a per-date
# prediction source. Its public installation requires only package Imports.

.partial_feed_method <- function(cfg) {
  method <- cfg$national_standard$partial_feed_method
  if (is.null(method)) return("none")  # configuration saved before this option
  if (!identical(method, "none") && !identical(method, "kalman_pooled")) {
    stop("national_standard$partial_feed_method must be 'none' or 'kalman_pooled'.",
         call. = FALSE)
  }
  method
}

# Read both quantities from the very same records used by daily aggregation.
# A blank visit, a vanished visit, a flag alone or an upward repair is not a cut.
.partial_feed_evidence <- function(dt, id_col, feed_col, daily) {
  before <- if (is.null(feed_col)) rep(NA_real_, nrow(dt)) else dt[[feed_col]]
  after <- dt$feed_filtered
  cuts <- is.finite(before) & is.finite(after) & after < before
  normal <- dt$is_outlier_feed %in% FALSE & is.finite(after) & after > 0
  counts <- data.table::data.table(animal_id = dt[[id_col]], record_date = dt$record_date,
                                   cut = cuts, normal = normal)
  counts <- counts[, .(cuts = sum(cut), normal = sum(normal)), by = .(animal_id, record_date)]
  daily[counts, on = .(animal_id, record_date),
        c("partial_loss_visits", "partial_normal_visits") := .(i.cuts, i.normal)]
  daily[, partial_retained_g := daily_feed_g]
  daily
}

# Use the same stage membership and weight selection as the phenotype dispatcher.
# A day shared by two stages is protected if it is an endpoint of either stage.
.partial_feed_windows <- function(daily, method, cfg, mode, weights, ages, dates) {
  method <- match.arg(method, c("standard_fcr", "report", "monitor", "research"))
  days <- function(x, phenotype_method, cfg) {
    if (phenotype_method == "standard_fcr") x <- .standard_fcr_days(x, cfg)
    if (!nrow(x)) return(x[0, .(animal_id, record_date, edge = logical(), test_days = numeric())])
    x[, .(record_date = record_date,
          edge = record_date == min(record_date) | record_date == max(record_date),
          test_days = as.numeric(max(record_date) - min(record_date)) + 1),
      by = animal_id]
  }
  keys <- if (is.null(mode)) days(daily, method, cfg) else {
    switch(match.arg(mode, c("weight", "age", "date")),
           weight = .calc_phenotypes_by_weight_stages(daily, method, cfg, weights, days),
           age = .calc_phenotypes_by_age_stages(daily, method, cfg, ages, days),
           date = .calc_phenotypes_by_date_stages(daily, method, cfg, dates, days))
  }
  if (!nrow(keys)) return(daily[0, .(animal_id, record_date, edge = logical())])
  keys[, .(edge = any(edge)), by = .(animal_id, record_date)]
}

.partial_pool_fit <- function(series) {
  # Standardize each animal on its own observed S, then concatenate in sorted ID
  # order, preserving internal calendar gaps. StructTS requires an observed start.
  heads <- Filter(function(y) sum(is.finite(y)) >= 10L &&
                    isTRUE(stats::sd(y, na.rm = TRUE) > 0), series)
  fit <- list(model = NULL, heads = length(heads), warnings = 0L, status = "no_pool")
  if (length(heads) < 2L) return(fit)
  pool <- unlist(lapply(heads, function(y) (y - mean(y, na.rm = TRUE)) /
                          stats::sd(y, na.rm = TRUE)), use.names = FALSE)
  pool <- pool[seq.int(which(!is.na(pool))[1L], length(pool))]
  warnings <- 0L
  fit$model <- tryCatch(withCallingHandlers(stats::StructTS(pool, type = "trend")$model0,
    warning = function(w) {
      warnings <<- warnings + 1L
      invokeRestart("muffleWarning")
    }), error = function(e) NULL)
  fit$warnings <- warnings
  fit$status <- if (is.null(fit$model)) "pool_fit_failed" else "fitted"
  fit
}

.partial_pool_predict <- function(y, pool) {
  n <- length(y)
  prediction <- rep(NA_real_, n)
  source <- rep("none", n)
  observed <- is.finite(y)
  if (sum(observed) < 10L) {
    return(list(p = prediction, source = source, status = "insufficient_valid"))
  }
  status <- pool$status
  if (!is.null(pool$model)) {
    m <- mean(y[observed])
    s <- stats::sd(y[observed])
    if (is.finite(s) && s > 0) {
      z <- tryCatch(suppressWarnings(imputeTS::na_kalman(
        (y - m) / s, model = pool$model, smooth = TRUE, maxgap = Inf)),
        error = function(e) NULL)
      status <- "solve_failed"
      if (length(z) == n) {
        prediction[!observed] <- m + s * as.numeric(z)[!observed]
        solved <- !observed & !is.na(prediction)
        source[solved] <- "kalman_pooled"
        if (any(solved)) status <- "solved"
      }
    } else status <- "degenerate_scale"
  }
  # The frozen arm takes its median after writing its nonmissing predictions.
  # The 10-day guard precedes this fallback, including when the pool is empty.
  remaining <- !observed & is.na(prediction)
  values <- y
  values[!observed] <- prediction[!observed]
  med <- stats::median(values, na.rm = TRUE)
  if (any(remaining) && is.finite(med)) {
    prediction[remaining] <- med
    source[remaining] <- "median"
  }
  list(p = prediction, source = source, status = status)
}

.apply_partial_feed <- function(daily, cfg, method, mode, weights, ages, dates) {
  # This step runs after legacy imputation. Its training view contains only
  # observed record-level S. Imputed intake and damaged S never enter the pool.
  dt <- data.table::copy(daily)
  windows <- .partial_feed_windows(dt, method, cfg, mode, weights, ages, dates)
  dt[, partial_window := "outside"]
  dt[windows, on = .(animal_id, record_date),
     partial_window := data.table::fifelse(i.edge, "boundary", "interior")]
  dt[, partial_status := data.table::fcase(
    !is.finite(partial_retained_g) | partial_retained_g <= 0, "unknown",
    partial_normal_visits == 0L, "no_normal_intake",
    partial_loss_visits > 0L, "partial_known",
    n_outlier_feed > 0L, "flag_only",
    default = "no_observed_loss")]
  dt[, c("partial_prediction_g", "partial_added_g", "partial_model_status",
         "partial_prediction_source", "partial_value_source") :=
       .(NA_real_, 0, "not_requested", "none", "retained")]
  dt[is.na(daily_feed_g), partial_value_source := "missing"]
  impute_source <- if (identical(.feed_gap_mode(cfg$national_standard), "local_median_v2")) {
    "local_median_imputation"
  } else {
    "legacy_imputation"
  }
  dt[is_imputed_feed %in% TRUE & is.finite(daily_feed_g), partial_value_source := impute_source]
  # Preserve rows actually taken over by a fitted daily LMM or by the anchor.
  # A failed LMM has NA ledger values, and imposes no restriction on the candidate.
  if ("lmm_ef_g" %in% names(dt)) {
    dt[is.finite(lmm_ef_g) & is.finite(daily_feed_g) & !is_imputed_feed, partial_value_source := "lmm"]
  }
  if ("flag_feed_fcr_corrected" %in% names(dt)) {
    dt[flag_feed_fcr_corrected %in% TRUE & is.finite(daily_feed_g) & !is_imputed_feed, partial_value_source := "fcr_anchor"]
  }
  target <- dt[partial_window == "interior" & partial_status == "partial_known" &
                 partial_value_source == "retained" & daily_feed_g == partial_retained_g,
               .(animal_id, record_date)]
  pool <- list(heads = 0L, warnings = 0L, status = "not_requested")
  if (nrow(target)) {
    calendar <- windows[, .(record_date = seq(min(record_date), max(record_date), by = "day")),
                        by = animal_id]
    data.table::setorder(calendar, animal_id, record_date)
    calendar[, y := NA_real_]
    observations <- dt[partial_window != "outside" & partial_status == "no_observed_loss" &
                         partial_retained_g <= .feed_daily_max_g(cfg$national_standard),
                       .(animal_id, record_date, partial_retained_g)]
    calendar[observations, on = .(animal_id, record_date), y := i.partial_retained_g]
    # split() on integer groups preserves setorder's ID order even for numeric IDs.
    groups <- split(seq_len(nrow(calendar)), cumsum(!duplicated(calendar$animal_id)))
    series <- lapply(groups, function(idx) calendar$y[idx])
    pool <- .partial_pool_fit(series)
    calendar[, target_day := FALSE]
    calendar[target, on = .(animal_id, record_date), target_day := TRUE]
    for (i in seq_along(groups)) {
      idx <- groups[[i]]
      take <- which(calendar$target_day[idx])
      if (!length(take)) next
      prediction <- .partial_pool_predict(series[[i]], pool)
      writeback <- calendar[idx[take], .(animal_id, record_date)]
      writeback[, c("p", "source", "status") :=
                  .(prediction$p[take], prediction$source[take], prediction$status)]
      dt[writeback, on = .(animal_id, record_date),
         c("partial_prediction_g", "partial_prediction_source", "partial_model_status") :=
           .(i.p, i.source, i.status)]
    }
    dt[partial_model_status == "solved" & partial_prediction_source == "median",
       partial_model_status := "missing_model_prediction"]
    dt[partial_prediction_source != "none" &
         (!is.finite(partial_prediction_g) | partial_prediction_g < 0),
       partial_model_status := "invalid_prediction"]
    accept <- which(is.finite(dt$partial_prediction_g) & dt$partial_prediction_g >= 0)
    dt[accept, partial_added_g := pmax(partial_prediction_g - partial_retained_g, 0)]
    dt[partial_added_g > 0,
       c("daily_feed_g", "is_imputed_feed", "partial_value_source") :=
         .(partial_retained_g + partial_added_g, TRUE, partial_prediction_source)]
  }
  counts <- dt[, .(days = .N, added_g = sum(partial_added_g)),
               by = .(partial_window, partial_status, partial_model_status,
                      partial_prediction_source, partial_value_source)]
  counts[, c("pool_status", "pool_heads", "pool_warnings") :=
           .(pool$status, pool$heads, pool$warnings)]
  list(daily = dt, summary = counts)
}
