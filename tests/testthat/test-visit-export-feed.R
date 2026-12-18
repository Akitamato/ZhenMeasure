test_that("the visit export captures actual sequential feed corrections in input row order", {
  dt <- data.table::data.table(
    animal_id = c("B", rep("A", 8), "B", "C"),
    record_date = data.table::as.IDate("2026-01-01") + c(2L, rep(0L, 6), 1L, 1L, 2L, 0L),
    feed_g = c(80, 100, 500, 300, 600, 8, NA, 0, 0, 7000, NA),
    duration_sec = c(60, 60, 60, 180, 60, 60, 60, 60, 60, 60, NA),
    weight_g = rep(60000, 11L),
    is_weight_only = seq_len(11L) == 11L,
    is_outlier_feed = seq_len(11L) %in% c(3:6, 8L, 10L),
    flag_speed_too_fast = seq_len(11L) %in% c(3L, 5L, 10L),
    flag_feed_too_high = seq_len(11L) %in% c(4L, 5L),
    flag_speed_extreme_low_feed = seq_len(11L) == 6L,
    flag_speed_too_slow = seq_len(11L) == 8L,
    flag_feed_out_of_range = seq_len(11L) == 10L
  )
  export <- dt[, .(animal_id, record_date)]
  before <- data.table::copy(dt)
  cfg <- ZhenM_default_config()
  days <- .aggregate_records_with_qc(dt, cfg, visit_export = export)
  expect_equal(days, ZhenM_standard_to_daily_filtered(dt, cfg))
  expect_equal(dt, before)
  expect_identical(export$raw_feed_g, dt$feed_g)
  expect_identical(export$feed_record_action,
                   c("unchanged", "unchanged", "rate_cap", "p99_cap", "rate_then_p99_cap",
                     "zeroed_extreme_low_feed", "missing_or_nonfinite", "observed_zero",
                     "observed_zero", "rate_cap", "weight_only"))
  expect_identical(export$feed_counted_g, c(NA, 100, 170, 100, 100, 0, NA, 0, 0, NA, NA))
  expect_identical(which(export$feed_day_range_rejected), c(1L, 10L))
  expect_identical(days$animal_id, c("A", "A", "B", "C"))
  expect_equal(days$daily_feed_g, c(470, 0, NA, NA))
  expect_false(any(names(export)[-(1:2)] %in% names(days)))

  cfg$national_standard$use_record_feed_correction <- FALSE
  fallback <- dt[, .(animal_id, record_date)]
  .aggregate_records_with_qc(dt, cfg, visit_export = fallback)
  expect_identical(fallback$feed_record_action[3:6], rep("zeroed_flagged_fallback", 4L))
  expect_identical(fallback$feed_counted_g[3:6], rep(0, 4L))
})

test_that("the visit CSV carries the renamed import field and row-aligned audit columns", {
  day <- 69:0
  raw <- data.frame(
    animal_id = "001", record_date = as.Date("2026-01-01") + day,
    start_time = "10:00:00", duration_sec = 120,
    feed_g = 200 + day, weight_g = 42000 + day * 1100 + 90 * sin(day * 0.71),
    visit_id = sprintf("V%03d", day)
  )
  out <- tempfile("visit-feed-export-")
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  result <- suppressMessages(run_zhen_measure(data = raw, data_type = "STANDARD", output_dir = out))
  visits <- result$corrected_records
  expect_gt(nrow(visits), 0L)
  expect_true("imported_daily_feed_g" %in% names(visits))
  expect_false("daily_feed_g" %in% names(visits))
  ordered <- match(visits$visit_id, raw$visit_id)
  expect_false(anyNA(ordered))
  expect_identical(visits$raw_feed_g, raw$feed_g[ordered])
  csv <- data.table::fread(file.path(out, "corrected_records.csv"))
  fields <- c("imported_daily_feed_g", "raw_feed_g", "feed_counted_g",
              "feed_record_action", "feed_day_range_rejected")
  for (field in fields[1:3]) {
    expect_equal(as.numeric(csv[[field]]), as.numeric(visits[[field]]))
  }
  expect_identical(csv$feed_record_action, visits$feed_record_action)
  expect_identical(csv$feed_day_range_rejected, visits$feed_day_range_rejected)
  expect_false(any(fields %in% names(result$daily_records)))
  expect_false(any(fields %in% names(result$phenotypes)))
})

test_that("duplicate NEDAP files change the carried import total without changing intake charged", {
  root <- tempfile("visit-feed-nedap-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  fields <- c("ID", "Visit_time", "Duration", "Feed_intake", "Weight", "Location")
  headers <- c("responder", "visit_time", "duration", "feed_intake", "weight", "location")
  mapping <- stats::setNames(lapply(seq_along(fields), function(i) {
    list(position = i, source_name = headers[[i]])
  }), fields)
  mapping$Duration$unit <- "s"
  mapping$Feed_intake$unit <- mapping$Weight$unit <- "g"
  format <- file.path(root, "mapping.json")
  jsonlite::write_json(list(standard_mapping = mapping), format, auto_unbox = TRUE)
  birth <- file.path(root, "birth.csv")
  data.table::fwrite(data.frame(ID = "001", birth_date = "2025-08-01"), birth)
  input <- file.path(root, "visits")
  dir.create(input)
  day <- 69:0
  raw <- data.table::data.table(
    responder = "001", visit_time = paste(as.Date("2026-01-01") + day, "10:00:00"),
    duration = 120, feed_intake = 200 + day,
    weight = 42000 + day * 1100 + 90 * sin(day * 0.71), location = "A"
  )
  data.table::fwrite(raw, file.path(input, "a.csv"))
  single <- suppressMessages(run_zhen_measure(input, "NEDAP", format_path = format, birth_info_path = birth))
  stopifnot(file.copy(file.path(input, "a.csv"), file.path(input, "b.csv")))
  repeated <- suppressMessages(run_zhen_measure(input, "NEDAP", format_path = format, birth_info_path = birth))
  a <- single$corrected_records
  b <- repeated$corrected_records
  expect_gt(nrow(a), 0L)
  expect_identical(a$record_date, b$record_date)
  expect_equal(a$imported_daily_feed_g, a$raw_feed_g)
  expect_equal(b$imported_daily_feed_g, 2 * a$imported_daily_feed_g)
  expect_identical(a$feed_counted_g, b$feed_counted_g)
  expect_equal(single$daily_records, repeated$daily_records)
  expect_equal(single$phenotypes, repeated$phenotypes)
})
