test_that("all inputs use the inclusive whole-day boundary", {
  span <- function(n, missing, id) {
    dates <- seq_len(n)
    dates <- setdiff(dates, seq_len(missing) * 2L)
    day <- as.Date("2025-01-01") + dates - 1L
    data.table::data.table(animal_id = id, record_date = day,
      weight_g = 42000 + 700 * dates, feed_g = 500, daily_feed_g = 500,
      age_day = 90L + dates, duration_sec = 400, location = "S",
      start_time = as.POSIXct(day, tz = "UTC") + 3600,
      end_time = as.POSIXct(day, tz = "UTC") + 4000)
  }
  ids <- function(n, m, mode = NULL, limit = 0.15) {
    cfg <- list(max_missing_rate = limit)
    if (!is.null(mode)) cfg$missing_rate_mode <- mode
    d <- data.table::rbindlist(list(span(n, m, "A1"), span(80L, 0L, "B1")))
    x <- ZhenM_qc_overall(d, config = list(national_standard = cfg))
    sort(unique(x$records$animal_id))
  }
  both <- c("A1", "B1")
  expect_false("missing_rate_mode" %in% names(ZhenM_default_config()$national_standard))
  expect_identical(ids(59, 0), "B1")
  for (n in c(60, 61, 63, 66)) {
    expect_identical(ids(n, 8), both)
    expect_identical(ids(n, 9), both)
    expect_identical(ids(n, 10), "B1")
  }
  expect_identical(ids(67, 10), both)
  expect_identical(ids(80, 12), both)
  expect_identical(ids(80, 13), "B1")
  expect_identical(ids(100, 29, limit = 0.29), both)
  expect_identical(ids(100, 29, limit = 0.29 - 1e-12), "B1")
  expect_identical(ids(60, 1, limit = 0), "B1")
  expect_identical(ids(60, 0, limit = 0), both)
  expect_identical(ids(60, 12, limit = 0.20), both)
  expect_identical(ids(60, 13, limit = 0.20), "B1")
  expect_identical(ids(60, 10, limit = 1), both)
  expect_identical(ids(60, 9, "integer_days"), both)
  expect_warning(migrated <- ids(60, 9, "legacy"), "retired")
  expect_identical(migrated, both)
  expect_error(ids(60, 9, "integer"), "missing_rate_mode")
  for (bad in list(-0.01, 1.1, Inf, NA_real_, c(0.1, 0.2), "15%")) {
    expect_error(ids(60, 9, limit = bad), "max_missing_rate")
  }
})
