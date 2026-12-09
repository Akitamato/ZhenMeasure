.meal_clock <- function(x) {
  if (inherits(x, "POSIXt")) return(as.numeric(x))
  out <- rep(NA_real_, length(x))
  if (!is.character(x)) return(out)
  timed <- grepl("^\\d{4}-\\d{2}-\\d{2}[ T]\\d{2}:\\d{2}(:\\d{2}(\\.\\d+)?)?Z?$", x)
  text <- sub("Z$", "", sub("T", " ", x[timed], fixed = TRUE))
  text[nchar(text) == 16L] <- paste0(text[nchar(text) == 16L], ":00")
  out[timed] <- as.numeric(as.POSIXct(text, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"))
  out
}

.meal_threshold <- function(interval, method, fixed, min_n) {
  x <- log(interval[is.finite(interval) & interval > 0])
  n <- length(x)
  rule <- function(source, why = NA_character_, seconds = fixed)
    list(criterion_sec = seconds, criterion_source = source, criterion_reason = why, n_intervals = n)
  if (method == "fixed") return(rule("fixed"))
  if (n < min_n) return(rule("fallback_fixed", "insufficient_intervals"))
  m <- as.numeric(stats::quantile(x, c(.25, .75)))
  variance <- stats::var(x)
  if (!is.finite(variance) || variance <= .05) return(rule("fallback_fixed", "no_separated_modes"))
  sig <- rep(sqrt(variance / 2), 2)
  pi <- c(.5, .5)
  last <- -Inf
  converged <- FALSE
  for (iteration in seq_len(200L)) {
    a <- log(pi[1L]) + stats::dnorm(x, m[1L], sig[1L], log = TRUE)
    b <- log(pi[2L]) + stats::dnorm(x, m[2L], sig[2L], log = TRUE)
    top <- pmax(a, b)
    mix <- top + log(exp(a - top) + exp(b - top))
    ll <- sum(mix)
    if (is.finite(last) && abs(ll - last) / n < 1e-6) {
      converged <- TRUE
      break
    }
    last <- ll
    resp <- exp(a - mix)
    w <- cbind(resp, 1 - resp)
    n_k <- colSums(w)
    if (min(n_k) < 2) return(rule("fallback_fixed", "collapsed_component"))
    pi <- n_k / n
    m <- colSums(w * x) / n_k
    sig <- sqrt(pmax(.05, colSums(w * cbind((x - m[1L])^2, (x - m[2L])^2)) / n_k))
  }
  if (!converged) return(rule("fallback_fixed", "em_not_converged"))
  separation <- abs(diff(m)) / sqrt(mean(sig^2))
  ll_one <- sum(stats::dnorm(x, mean(x), sqrt(mean((x - mean(x))^2)), log = TRUE))
  if (separation < 2 || 2 * (ll - ll_one) <= 3 * log(n)) {
    return(rule("fallback_fixed", "no_separated_modes"))
  }
  odds <- function(q) log(pi[1L]) + stats::dnorm(q, m[1L], sig[1L], log = TRUE) -
    log(pi[2L]) - stats::dnorm(q, m[2L], sig[2L], log = TRUE)
  crossing <- tryCatch(exp(stats::uniroot(odds, sort(m), tol = 1e-10)$root), error = function(e) NA_real_)
  if (!is.finite(crossing) || crossing < 30 || crossing > 3600) {
    return(rule("fallback_fixed", "unusable_intersection"))
  }
  rule("lognormal_mixture", seconds = crossing)
}

#' Derive meal size, frequency, duration and feeding rate from timed visits
#'
#' @param result Whole-window pipeline result (corrected_records and phenotypes)
#'   or a visit table with animal_id, start_time, feed_g (or feed_filtered)
#'   and end_time or duration_sec. Use POSIX timestamps or unambiguous UTC
#'   ISO dates with clock times. Direct inputs define their observation period.
#' @param criterion_method Fit two normal components to log-positive gaps or
#'   use a fixed threshold in seconds. Weak, unstable or unsupported fits use
#'   the fixed threshold and expose the fallback reason.
#' @param fixed_criterion_sec Positive fixed or fallback threshold in seconds.
#' @param estimation_scope Fit one threshold overall, per location, or per pig.
#'   At a change of location a new meal starts when using location-specific
#'   criteria. Missing locations use the fixed threshold.
#' @param min_intervals Minimum positive intervals for mixture fitting.
#' @return One row per animal. Meals per day uses all calendar days in the
#'   window (both endpoints included). A visit belongs to its reporting date.
#'   Within a pig, cross-midnight visits can form one meal. Nested overlaps
#'   stay in the same meal until the latest visit end. Active seconds sum visit
#'   durations and can exceed wall-clock span when visits overlap. The
#'   criterion_by_group and meals attributes contain the applied thresholds
#'   and meal totals. When multiple thresholds apply, meal_criterion_sec is NA.
#'   If no visits have usable clocks, a zero-row result carries an
#'   exclusion_reason attribute and an excluded_animals table.
#' @export
ZhenM_calc_meal_traits <- function(result, criterion_method = c("lognormal_mixture", "fixed"),
                                   fixed_criterion_sec = 300,
                                   estimation_scope = c("global", "location", "animal"),
                                   min_intervals = 50L) {
  method <- match.arg(criterion_method)
  scope <- match.arg(estimation_scope)
  .behavior_scalar(fixed_criterion_sec, "fixed_criterion_sec", .Machine$double.eps)
  .behavior_scalar(min_intervals, "min_intervals", 2L, integer = TRUE)
  direct <- is.data.frame(result)
  raw <- if (direct) result else result[["corrected_records"]]
  if (is.null(raw)) raw <- data.frame()
  visits <- data.table::as.data.table(data.table::copy(raw))
  n <- nrow(visits)
  start <- if ("start_time" %in% names(visits)) .meal_clock(visits$start_time) else rep(NA_real_, n)
  if ("visit_clock_observed" %in% names(visits)) start[!visits$visit_clock_observed %in% TRUE] <- NA_real_
  end <- if ("end_time" %in% names(visits)) .meal_clock(visits$end_time) else rep(NA_real_, n)
  duration <- if ("duration_sec" %in% names(visits)) as.numeric(visits$duration_sec) else rep(NA_real_, n)
  end <- ifelse(is.finite(end), end, start + duration)
  duration <- ifelse(is.finite(duration), duration, end - start)
  visits[, c(".start", ".end", ".duration") := list(start, end, duration)]
  if (!"record_date" %in% names(visits)) {
    visits[, record_date := as.Date(as.POSIXct(.start, origin = "1970-01-01", tz = "UTC"))]
  }
  prepared <- if (direct) visits else list(corrected_records = visits, phenotypes = result[["phenotypes"]])
  input <- .behavior_input(prepared, "corrected_records", "record_date")
  dt <- input$data
  ans <- input$windows
  ans[, c("meal_criterion_sec","meals_per_day","meal_size_mean_g","meal_size_sd_g",
          "meal_feeding_dur_mean_sec","meal_total_dur_mean_sec","meal_feeding_rate_g_min") :=
        rep(list(NA_real_), 7L)]
  ans[, c("n_visits","n_meals","n_overlap_visits") := list(0L, 0L, 0L)]
  ans[, c("criterion_source", "exclusion_reason") := list(NA_character_, "no_valid_visits")]
  has_clock <- is.finite(start) & is.finite(end)
  if (!any(has_clock)) {
    ans[, exclusion_reason := "missing_visit_timestamps"]
    empty <- ans[0]
    data.table::setattr(empty, "excluded_animals", ans[, .(animal_id, exclusion_reason)])
    data.table::setattr(empty, "exclusion_reason", "missing_visit_timestamps")
    return(empty)
  }
  if ("animal_id" %in% names(visits)) {
    ans[!animal_id %in% visits$animal_id[has_clock], exclusion_reason := "missing_visit_timestamps"]
  }
  feed_name <- intersect(c("feed_filtered", "feed_g"), names(dt))
  if (!length(feed_name)) {
    ans[, exclusion_reason := "missing_visit_feed"]
    return(ans[])
  }
  if ("is_weight_only" %in% names(dt)) dt <- dt[!is_weight_only %in% TRUE]
  for (flag in intersect(c("is_outlier_feed", "flag_feed_out_of_range"), names(dt))) dt <- dt[!get(flag) %in% TRUE]
  dt <- dt[is.finite(.start) & is.finite(.end) & .end >= .start &
           is.finite(.duration) & .duration > 0 & .end > .start &
           is.finite(get(feed_name[1L])) & get(feed_name[1L]) >= 0]
  if (!nrow(dt)) return(ans[])
  dt[, .feed := get(feed_name[1L])]
  data.table::setorder(dt, animal_id, .start, .end)
  if (scope == "location") {
    if (!"location" %in% names(dt)) dt[, location := NA_character_]
    dt[, .group := as.character(location)]
    dt[is.na(.group) | !nzchar(.group), .group := NA_character_]
  } else if (scope == "animal") dt[, .group := animal_id] else dt[, .group := "global"]
  dt[, .segment := data.table::rleid(.group), by = animal_id]
  dt[, .gap := .start - data.table::shift(cummax(.end)), by = .(animal_id, .segment)]
  rules <- dt[, {
    use <- if (is.na(.BY[[1L]])) "fixed" else method
    r <- .meal_threshold(.gap, use, fixed_criterion_sec, min_intervals)
    if (is.na(.BY[[1L]]) && method != "fixed") {
      r$criterion_source <- "fallback_fixed"
      r$criterion_reason <- "missing_location"
    }
    r
  }, by = .group]
  dt[rules, on = ".group", c(".threshold", ".source") := list(i.criterion_sec, i.criterion_source)]
  dt[, meal_id := cumsum(is.na(.gap) | .gap > .threshold), by = animal_id]
  meals <- dt[, .(feed_g = sum(.feed), active_sec = sum(.duration),
                  span_sec = max(.end) - min(.start), n_visits = .N,
                  n_overlap = sum(.gap <= 0, na.rm = TRUE)), by = .(animal_id, meal_id)]
  totals <- meals[, .(n_visits = sum(n_visits), n_meals = .N, n_overlap_visits = sum(n_overlap),
                      meal_size_mean_g = mean(feed_g), meal_size_sd_g = stats::sd(feed_g),
                      meal_feeding_dur_mean_sec = mean(active_sec),
                      meal_total_dur_mean_sec = mean(span_sec),
                      meal_feeding_rate_g_min = 60 * sum(feed_g) / sum(active_sec)), by = animal_id]
  choices <- dt[, .(meal_criterion_sec = if (data.table::uniqueN(.threshold) == 1L) .threshold[1L] else NA_real_,
                    criterion_source = if (data.table::uniqueN(.source) == 1L) .source[1L] else "multiple"), by = animal_id]
  totals <- merge(totals, choices, by = "animal_id", sort = FALSE)
  idx <- match(totals$animal_id, ans$animal_id)
  for (col in setdiff(names(totals), "animal_id")) data.table::set(ans, idx, col, totals[[col]])
  ans[n_meals > 0, meals_per_day := n_meals / (as.numeric(end_date - start_date) + 1)]
  ans[n_meals > 0, exclusion_reason := NA_character_]
  data.table::setnames(rules, ".group", "group")
  data.table::setattr(ans, "criterion_by_group", rules)
  data.table::setattr(ans, "meals", meals)
  ans[]
}
