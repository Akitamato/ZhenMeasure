# Write evidence onto the export copy while its rows still match the aggregation input.
.write_visit_feed_fields <- function(export, dt, days, id_col, raw, valid_zero, action) {
  if (nrow(export) != nrow(dt) || !identical(export[[id_col]], dt[[id_col]]) ||
      !identical(export$record_date, dt$record_date)) {
    stop("Visit export rows no longer align with the daily input.", call. = FALSE)
  }
  corrected <- dt$feed_filtered
  feeding <- dt$.feeding_visit %in% TRUE
  reason <- data.table::fcase(
    !feeding, "weight_only",
    !is.finite(raw), "missing_or_nonfinite",
    valid_zero, "observed_zero",
    raw == 0, "unconfirmed_zero",
    is.na(corrected), "unavailable_after_record_qc",
    corrected == 0, "zeroed_flagged_fallback",
    corrected < 0, "nonpositive_after_record_qc",
    dt$is_outlier_feed %in% TRUE, "flagged_unchanged",
    default = "unchanged"
  )
  if (!is.null(action)) {
    labels <- c("zeroed_negative_feed", "zeroed_extreme_low_feed", "zeroed_long_zero_visit",
                "rate_cap", "p99_cap", "rate_then_p99_cap")
    changed <- feeding & is.finite(raw) & action > 0L
    reason[changed] <- labels[action[changed]]
  }
  day_index <- days[dt, on = c(animal_id = id_col, record_date = "record_date"), which = TRUE]
  if (length(day_index) != nrow(dt) || anyNA(day_index)) {
    stop("Visit export rows do not map to the pre-correction daily groups.", call. = FALSE)
  }
  range_rejected <- days$has_feed_out_of_range_today[day_index]
  counted <- as.numeric(corrected)
  counted[is.finite(counted) & counted < 0] <- NA_real_
  counted[!feeding | !is.finite(raw) | range_rejected | reason == "unconfirmed_zero"] <- NA_real_
  data.table::set(export, j = "raw_feed_g", value = raw)
  data.table::set(export, j = "feed_counted_g", value = counted)
  data.table::set(export, j = "feed_record_action", value = reason)
  data.table::set(export, j = "feed_day_range_rejected", value = range_rejected)
}
