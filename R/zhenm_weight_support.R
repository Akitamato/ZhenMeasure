# Append evidence about the exact weight rows used by the selected method.
.annotate_weight_support <- function(phenotypes, daily_records, method, cfg) {
  if (!isTRUE(cfg$national_standard$weight_gap_control)) return(phenotypes)
  result <- data.table::copy(phenotypes)
  if (!nrow(result)) return(result)
  audit <- attr(daily_records, "weight_gap_audit", exact = TRUE)
  if (!is.null(audit)) {
    audit <- data.table::copy(audit)
    if ("anchor_left" %in% names(audit)) audit[!is.na(anchor_left), left_date := anchor_left]
    if ("anchor_right" %in% names(audit)) audit[!is.na(anchor_right), right_date := anchor_right]
  }
  d <- data.table::copy(daily_records)
  if (method == "standard_fcr") d <- .standard_fcr_days(d, cfg)
  data.table::setorder(d, animal_id, record_date)
  data.table::set(d, j = "weight_source", value = .weight_provenance(d))
  annotations <- d[, {
    dates <- as.numeric(record_date)
    measured <- weight_source == "observed"
    source_known <- any(is.finite(daily_weight_g) & weight_source != "unknown")
    seen <- if (any(measured)) range(dates[measured]) else c(NA_real_, NA_real_)
    events <- if (is.null(audit)) NULL else audit[as.character(animal_id) == as.character(.BY$animal_id)]
    crossing <- if (is.null(events)) NULL else events[
      as.numeric(left_date) >= min(dates) & as.numeric(right_date) <= max(dates)]
    unresolved <- if (is.null(crossing)) NULL else crossing[status %in% c("offset", "insufficient")]
    n_unresolved <- if (is.null(unresolved)) 0L else nrow(unresolved)
    left_count <- right_count <- NA_integer_
    if (method %in% c("standard_fcr", "report")) {
      left_count <- data.table::uniqueN(record_date[measured & dates <= min(dates) + 6])
      right_count <- data.table::uniqueN(record_date[measured & dates >= max(dates) - 6])
    }
    if (method == "legacy") {
      # Legacy stage ADG uses exactly the first and last daily weight.
      left_count <- data.table::uniqueN(record_date[measured & dates == min(dates)])
      right_count <- data.table::uniqueN(record_date[measured & dates == max(dates)])
    }
    windows <- NA_integer_
    if (method == "monitor") {
      ends <- which(data.table::frollsum(as.integer(is.finite(daily_weight_g)), 8, align = "right") == 8)
      crossed <- rep(FALSE, length(ends))
      if (n_unresolved) for (i in seq_len(n_unresolved)) {
        crossed <- crossed | (dates[ends - 7] <= as.numeric(unresolved$left_date[i]) &
                               dates[ends] >= as.numeric(unresolved$right_date[i]))
      }
      windows <- sum(crossed)
    }
    # Regression drops missing weights, so confirm the span of rows actually fitted.
    regression_cross <- NA_integer_
    if (method == "research") {
      finite <- is.finite(daily_weight_g)
      regression_cross <- if (any(finite) && n_unresolved)
        sum(as.numeric(unresolved$left_date) >= min(dates[finite]) &
            as.numeric(unresolved$right_date) <= max(dates[finite])) else 0L
    }
    list(weight_measured_days = if (source_known) data.table::uniqueN(record_date[measured]) else NA_integer_,
      weight_observed_span_days = if (all(is.finite(seen))) diff(seen) else NA_real_,
      start_measured_days = if (source_known) left_count else NA_integer_,
      end_measured_days = if (source_known) right_count else NA_integer_,
      weight_crosses_unresolved_gap = if (is.null(audit)) NA else n_unresolved > 0L,
      weight_unresolved_gaps = if (is.null(audit)) NA_integer_ else n_unresolved,
      weight_rolling_windows_crossing = if (is.null(audit)) NA_integer_ else windows,
      weight_regression_crossing = if (is.null(audit)) NA_integer_ else regression_cross,
      weight_gap_evidence = if (is.null(audit)) "unavailable" else "available")
  }, by = animal_id]
  # A left join by row indices preserves the caller's ordering and all numeric results.
  at <- match(as.character(result$animal_id), as.character(annotations$animal_id))
  for (column in setdiff(names(annotations), "animal_id"))
    data.table::set(result, j = column, value = annotations[[column]][at])
  result
}
