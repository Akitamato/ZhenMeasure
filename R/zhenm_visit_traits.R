#' Summarize observed feeding visits within phenotype windows
#'
#' @param result A whole-window pipeline result, a QC visit table with animal_id,
#'   record_date and measured feed_g, or a daily table with visits_n_valid.
#'   Visits can have duration_sec or observed start and end timestamps. Daily-only
#'   callers may supply visit_feed_sum_g and visit_duration_sum_sec: these must
#'   be complete measured totals over exactly the counted visits. Corrected daily
#'   intake and unaudited duration totals are not substitutes.
#' @return One row per animal with visits_per_day, feeder_minutes_per_day,
#'   minutes_per_visit and feed_g_per_visit. Per-day denominators are inclusive
#'   calendar window days. Check visit_count_days against window_days for
#'   recording coverage. A day with zero QC visits cannot establish zero intake
#'   or duration per visit. A window with no visit-count evidence is missing.
#'   With a pipeline result the QC daily count is authoritative: visits must
#'   reconcile by animal and day before their amounts or times can be used.
#'   A missing total for any counted visit makes the corresponding window
#'   summary missing. feed_visits and timed_visits report corroborated counts.
#' @export
ZhenM_calc_visit_traits <- function(result) {
  direct <- is.data.frame(result)
  daily <- if (direct && "visits_n_valid" %in% names(result)) result else
    if (!direct) result[["daily_records"]]
  has_counts <- is.data.frame(daily) && "visits_n_valid" %in% names(daily)
  if (has_counts && !all(c("animal_id","record_date") %in% names(daily))) {
    stop("Daily visit counts require animal_id and record_date.", call. = FALSE)
  }
  if (has_counts) {
    input <- .behavior_input(result, "daily_records", "record_date")
    days <- input$data
    if (anyDuplicated(days, by = c("animal_id", "record_date"))) stop("Duplicate animal-date visit counts.", call. = FALSE)
    n <- days$visits_n_valid
    if (is.logical(n) && all(is.na(n))) n <- as.integer(n)
    if (!is.numeric(n) || any(!is.na(n) & (!is.finite(n) | n < 0 | n != floor(n)))) {
      stop("visits_n_valid must contain nonnegative integer counts or NA.", call. = FALSE)
    }
    days <- days[, .(animal_id, record_date, visits_n_valid = as.numeric(visits_n_valid))]
    day_feed <- input$data[["visit_feed_sum_g"]]
    day_time <- input$data[["visit_duration_sum_sec"]]
    days[, grams := if (is.null(day_feed)) NA_real_ else as.numeric(day_feed)]
    days[, seconds := if (is.null(day_time)) NA_real_ else as.numeric(day_time)]
    windows <- input$windows
  }
  raw <- if (direct && !has_counts) result else if (!direct) result[["corrected_records"]]
  if (!has_counts || is.data.frame(raw)) {
    if (!is.data.frame(raw) || !all(c("animal_id", "record_date", "feed_g") %in% names(raw))) {
      if (!has_counts) stop("Supply QC visits with animal_id, record_date and feed_g, or daily visit counts.", call. = FALSE)
    } else {
      input <- .behavior_input(if (direct) raw else result, "corrected_records", "record_date")
      v <- input$data
      if ("is_weight_only" %in% names(v)) v <- v[is_weight_only %in% FALSE]
      for (flag in intersect(c("is_outlier_feed", "flag_feed_out_of_range"), names(v))) v <- v[get(flag) %in% FALSE]
      v <- v[is.finite(feed_g) & feed_g >= 0]
      sec <- if ("duration_sec" %in% names(v)) as.numeric(v$duration_sec) else rep(NA_real_, nrow(v))
      if (all(c("start_time", "end_time") %in% names(v))) {
        clock_ok <- if ("visit_clock_observed" %in% names(v)) v$visit_clock_observed %in% TRUE else TRUE
        inferred <- .meal_clock(v$end_time) - .meal_clock(v$start_time)
        fill <- is.na(sec) & clock_ok & is.finite(inferred) & inferred > 0
        sec[fill] <- inferred[fill]
      }
      v[, .seconds := sec]
      observed <- v[, .(n = .N, grams = sum(feed_g),
                         seconds = if (all(is.finite(.seconds) & .seconds > 0)) sum(.seconds) else NA_real_),
                    by = .(animal_id, record_date)]
      if (has_counts) {
        days[observed, on = .(animal_id, record_date, visits_n_valid = n),
             c("grams","seconds") := .(i.grams, data.table::fcoalesce(i.seconds, seconds))]
      } else {
        days <- data.table::setnames(observed, "n", "visits_n_valid")
        windows <- input$windows
      }
    }
  }
  out <- data.table::copy(windows)
  out[, window_days := as.integer(end_date - start_date) + 1L]
  out[, c("visit_count_days", "recorded_visits", "feed_visits", "timed_visits") := 0L]
  out[, c("visits_per_day", "feeder_minutes_per_day", "minutes_per_visit", "feed_g_per_visit") := NA_real_]
  known <- days[is.finite(visits_n_valid)]
  if (!nrow(known)) return(out[])
  totals <- known[, {
    positive <- visits_n_valid > 0
    fed <- positive & is.finite(grams) & grams >= 0
    timed <- positive & is.finite(seconds) & seconds > 0
    .(visit_count_days = .N, recorded_visits = sum(visits_n_valid),
      feed_visits = sum(visits_n_valid[fed]), timed_visits = sum(visits_n_valid[timed]),
      grams = sum(grams[fed]), minutes = sum(seconds[timed]) / 60)
  }, by = animal_id]
  out[totals, on = "animal_id", `:=`(
    visit_count_days = i.visit_count_days, recorded_visits = i.recorded_visits,
    feed_visits = i.feed_visits, timed_visits = i.timed_visits,
    visits_per_day = i.recorded_visits / window_days,
    feeder_minutes_per_day = data.table::fifelse(i.recorded_visits > 0 & i.timed_visits == i.recorded_visits,
                                                i.minutes / window_days, NA_real_),
    minutes_per_visit = data.table::fifelse(i.recorded_visits > 0 & i.timed_visits == i.recorded_visits,
                                           i.minutes / i.recorded_visits, NA_real_),
    feed_g_per_visit = data.table::fifelse(i.recorded_visits > 0 & i.feed_visits == i.recorded_visits,
                                          i.grams / i.recorded_visits, NA_real_))]
  out[]
}
