# Select whole-day imputation after QC.
.feed_gap_mode <- function(ns) {
  mode <- ns[["feed_impute_mode"]] %||% "local_median_v2"
  if (!is.character(mode) || length(mode) != 1L ||
      !mode %in% c("local_median_v2", "national_v2")) {
    stop("feed_impute_mode must be local_median_v2 or national_v2", call. = FALSE)
  }
  mode
}

.impute_feed_dispatch <- function(daily, cfg) {
  ns <- cfg$national_standard
  if (identical(.feed_gap_mode(ns), "local_median_v2")) {
    return(.impute_feed_local_median(.complete_feed_calendar(daily), cfg))
  }
  .cap_estimated_feed(.impute_feed_national_v2(daily, cfg), ns)
}

.complete_feed_calendar <- function(daily) {
  d <- data.table::copy(data.table::as.data.table(daily))
  if (!nrow(d)) return(d)
  if (is.integer(d$daily_feed_g)) d[, daily_feed_g := as.numeric(daily_feed_g)]
  if (!"is_imputed_feed" %in% names(d)) d[, is_imputed_feed := FALSE]
  if (!inherits(d$record_date, "Date") || anyNA(d$record_date) || anyNA(d$animal_id) ||
      anyDuplicated(d, by = c("animal_id", "record_date"))) {
    stop("Feed imputation requires one dated row per animal and day", call. = FALSE)
  }
  calendar <- d[, .(record_date = seq(min(record_date), max(record_date), by = "day")), by = animal_id]
  extra <- calendar[!d, on = .(animal_id, record_date)]
  if (!nrow(extra)) return(d)
  if (!"feed_was_observed" %in% names(d)) d[, feed_was_observed := .feed_observation_rows(d)]
  extra[, c("daily_feed_g", "feed_was_observed", "is_imputed_feed") := .(NA_real_, FALSE, FALSE)]
  if ("is_imputed_wt" %in% names(d)) extra[, is_imputed_wt := FALSE]
  if ("daily_missing_cause" %in% names(d)) extra[, daily_missing_cause := "unknown"]
  data.table::rbindlist(list(d, extra), use.names = TRUE, fill = TRUE)
}

.cap_estimated_feed <- function(d, ns) {
  limit <- .feed_daily_max_g(ns)
  estimated <- d$is_imputed_feed %in% TRUE & d$feed_impute_source != "previous_estimate"
  invalid <- which(estimated & (!is.finite(d$daily_feed_g) | d$daily_feed_g <= 0))
  if (length(invalid)) {
    data.table::set(d, i = invalid, j = "daily_feed_g", value = NA_real_)
    data.table::set(d, i = invalid, j = "is_imputed_feed", value = FALSE)
    if ("feed_impute_source" %in% names(d))
      data.table::set(d, i = invalid, j = "feed_impute_source", value = "invalid_prediction")
  }
  cap <- which(estimated & is.finite(d$daily_feed_g) & d$daily_feed_g > limit)
  if (!"flag_comp_capped_at_max" %in% names(d) &&
      (length(cap) || identical(.feed_gap_mode(ns), "local_median_v2"))) {
    d[, flag_comp_capped_at_max := FALSE]
  }
  if (length(cap)) {
    data.table::set(d, i = cap, j = "flag_comp_capped_at_max", value = TRUE)
    data.table::set(d, i = cap, j = "daily_feed_g", value = limit)
  }
  d
}

.feed_gap_shoulders <- function(day, values, target) {
  known <- which(is.finite(values))
  left <- utils::tail(known[day[known] < day[target[1L]] & day[known] >= day[target[1L]] - 14], 7L)
  last <- target[length(target)]
  right <- utils::head(known[day[known] > day[last] & day[known] <= day[last] + 14], 7L)
  list(left = left, right = right)
}

.local_feed_baseline <- function(day, values, target, shoulders = .feed_gap_shoulders(day, values, target)) {
  left <- shoulders$left
  right <- shoulders$right
  if (!length(left) && !length(right)) return(rep(NA_real_, length(target)))
  if (!length(left)) return(rep(stats::median(values[right]), length(target)))
  if (!length(right)) return(rep(stats::median(values[left]), length(target)))
  left_day <- day[utils::tail(left, 1L)]
  frac <- (day[target] - left_day) / (day[right[1L]] - left_day)
  stats::median(values[left]) * (1 - frac) + stats::median(values[right]) * frac
}

.feed_impute_tracking <- function(dt) {
  if (is.integer(dt$daily_feed_g)) dt[, daily_feed_g := as.numeric(daily_feed_g)]
  if (!"is_imputed_feed" %in% names(dt)) dt[, is_imputed_feed := FALSE]
  dt[, feed_impute_source := data.table::fifelse(is.na(daily_feed_g), "unfilled",
    data.table::fifelse(is_imputed_feed %in% TRUE, "previous_estimate", "retained"))]
  invisible(dt)
}

.feed_reliable_values <- function(dt) {
  values <- dt$daily_feed_g
  reliable <- .feed_observation_rows(dt) & !(dt$is_imputed_feed %in% TRUE)
  if ("feed_anchor_reliable" %in% names(dt)) {
    reliable <- reliable & dt$feed_anchor_reliable %in% TRUE
  } else if ("n_outlier_feed" %in% names(dt)) {
    reliable[which(dt$n_outlier_feed > 0L)] <- FALSE
  }
  if ("partial_loss_visits" %in% names(dt)) reliable[which(dt$partial_loss_visits > 0L)] <- FALSE
  if ("flag_feed_fcr_corrected" %in% names(dt)) reliable[dt$flag_feed_fcr_corrected %in% TRUE] <- FALSE
  if ("flag_daily_feed_over_limit" %in% names(dt)) reliable[dt$flag_daily_feed_over_limit %in% TRUE] <- FALSE
  values[!reliable | !is.finite(values) | values < 0] <- NA_real_
  values
}

.impute_feed_local_median <- function(dt, cfg) {
  data.table::setorder(dt, animal_id, record_date)
  .feed_impute_tracking(dt)
  train <- .feed_reliable_values(dt)
  for (idx in .build_row_index(dt)) {
    missing <- is.na(dt$daily_feed_g[idx])
    if (!any(missing)) next
    day <- as.integer(dt$record_date[idx])
    values <- train[idx]
    unknown <- which(!is.finite(values))
    groups <- split(unknown, cumsum(c(TRUE, diff(unknown) != 1L)))
    for (gap in groups) {
      target <- gap[missing[gap]]
      if (!length(target)) next
      shoulders <- .feed_gap_shoulders(day, values, gap)
      left <- shoulders$left
      right <- shoulders$right
      destination <- idx[target]
      if (!length(left) && !length(right)) {
        data.table::set(dt, destination, "feed_impute_source", "no_reliable_shoulders")
        next
      }
      if (length(left) && length(right)) {
        if (sum(is.finite(values)) < 10L) {
          data.table::set(dt, destination, "feed_impute_source", "insufficient_observations")
          next
        }
        prediction <- .local_feed_baseline(day, values, gap, shoulders)[match(target, gap)]
        label <- "local_median_bilateral"
      } else {
        # The shoulder list is limited to 14 calendar days. Nearest up to
        # three in that list also selects the nearest three within seven days
        # whenever three exist there.
        near <- if (length(left)) utils::tail(left, 3L) else utils::head(right, 3L)
        prediction <- rep(stats::median(values[near]), length(target))
        label <- "local_median_single_side"
      }
      usable <- is.finite(prediction) & prediction > 0
      if (any(!usable)) data.table::set(dt, destination[!usable], "feed_impute_source", "invalid_prediction")
      if (!any(usable)) next
      data.table::set(dt, destination[usable], "daily_feed_g", prediction[usable])
      data.table::set(dt, destination[usable], "is_imputed_feed", TRUE)
      data.table::set(dt, destination[usable], "feed_impute_source", label)
    }
  }
  .cap_estimated_feed(dt, cfg$national_standard)
}
