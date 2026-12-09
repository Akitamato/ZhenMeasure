# Keep intake and duration on the visit date. Move only a cross-day measurement;
# an extra scale row represents no feeding visit. Same-day paired rows stay paired.
.yx_event_rows <- function(dt, unique_feeds = TRUE) {
  if (!"weight_time" %in% names(dt) || "is_weight_only" %in% names(dt)) return(dt)
  wd <- ZhenM_safe_to_idate(dt$weight_time)
  fd <- dt$record_date
  measured <- is.finite(dt$weight_g) & !is.na(wd)
  # The workbook may attach several weighings to one feeding payload and
  # repeat one weighing alongside several visits. Identify the two channels
  # independently while both original clocks are still available.
  feed_fields <- setdiff(names(dt), c("weight_g", "weight_time"))
  repeated_feed <- if (unique_feeds) duplicated(dt, by = feed_fields) else rep(FALSE, nrow(dt))
  feed <- !is.na(fd) & !repeated_feed
  measured <- measured & !duplicated(dt, by = c("animal_id", "weight_time", "weight_g"))
  separate <- measured & (!feed | is.na(fd) | wd != fd)
  moved <- which(separate)
  weights <- dt[moved]
  if (length(moved)) {
    weights[, age_day := age_day + as.integer(wd[moved] - fd[moved])]
    weights[, record_date := wd[moved]]
    weights[, c("start_time", "end_time") := .(as.POSIXct(NA, tz = "UTC"), as.POSIXct(NA, tz = "UTC"))]
    weights[, c("feed_g", "duration_sec", "daily_feed_g") := NA_real_]
  }
  dt[!measured | separate, c("weight_g", "weight_time") := .(NA_real_, as.POSIXct(NA, tz = "UTC"))]
  dt <- dt[which(feed)]
  dt[, is_weight_only := FALSE]
  if (length(moved)) {
    weights[, is_weight_only := TRUE]
    dt <- data.table::rbindlist(list(dt, weights), use.names = TRUE)
  }
  data.table::setorder(dt, animal_id, record_date)
  ZhenM_attach_measurement_day(dt)
}


# The original shared parser chooses from several formats using the full vector.
# Only a homogeneous, validated ISO syntax is parsed on distinct text values.
.parse_yangxiang_temporal <- function(x, out = "datetime") {
  if (!is.character(x)) {
    return(if (identical(out, "date")) ZhenM_safe_to_idate(x) else .parse_datetime(x))
  }
  if (!length(x)) return(.parse_temporal(x, out))
  values <- unique(x)
  text <- trimws(values)
  present <- text[!is.na(text)]
  syntax <- "^[1-9][0-9]{3}-[0-9]{2}-[0-9]{2}$"
  timestamp <- "^[1-9][0-9]{3}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$"
  date_format <- if (all(grepl(syntax, present))) "%Y-%m-%d" else if (
    all(grepl(timestamp, present))) "%Y-%m-%d %H:%M:%S" else NULL
  if (is.null(date_format)) return(.parse_temporal(x, out))
  parsed <- as.POSIXct(strptime(text, format = date_format, tz = "UTC"), tz = "UTC")
  if (anyNA(parsed[!is.na(text)]) ||
      !identical(format(parsed[!is.na(text)], format = date_format, tz = "UTC"), present)) {
    return(.parse_temporal(x, out))
  }
  if (identical(out, "date")) parsed <- data.table::as.IDate(parsed, tz = "UTC")
  parsed[match(x, values)]
}
