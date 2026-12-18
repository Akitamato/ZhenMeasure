test_that("the day-count boundary is opt-in and retains equality", {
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
  expect_identical(ids(60, 9), "B1")
  expect_identical(ids(60, 9), ids(60, 9, "legacy"))
  expect_identical(ids(60, 8), c("A1", "B1"))
  expect_identical(ids(60, 9, "integer_days"), c("A1", "B1"))
  expect_identical(ids(60, 10, "integer_days"), "B1")
  expect_identical(ids(61, 10, "integer_days"), "B1")
  expect_identical(ids(59, 0, "integer_days"), "B1")
  expect_identical(ids(100, 29, "integer_days", 0.29), c("A1", "B1"))
  expect_identical(ids(100, 29, "integer_days", 0.29 - 1e-12), "B1")
  expect_identical(ids(60, 1, "integer_days", 0), "B1")
  expect_identical(ids(60, 0, "integer_days", 0), c("A1", "B1"))
  expect_error(ids(60, 9, "integer"), "missing_rate_mode")
  expect_error(ids(60, 9, "integer_days", 1.1), "max_missing_rate")
})
