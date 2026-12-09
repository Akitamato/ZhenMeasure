# Two first-sheet log formats with independent calendar and visit-clock fields.
.read_first_sheet_log <- function(path) {
  magic <- readBin(path, "raw", n = 8L)
  if (identical(magic, as.raw(c(208, 207, 17, 224, 161, 177, 26, 225)))) {
    reader <- readxl::read_xls
  } else if (length(magic) >= 4L && identical(magic[1:4], as.raw(c(80, 75, 3, 4)))) {
    # A BOSI export can be XLSX internally even though its name ends in .xls.
    reader <- readxl::read_xlsx
  } else {
    stop("Unsupported Excel workbook signature: ", basename(path), call. = FALSE)
  }
  reader(path, sheet = 1L, col_types = "text", .name_repair = "minimal")
}

.log_clock_seconds <- function(text) {
  text <- trimws(text)
  pattern <- "^([0-9]{1,2}):([0-9]{2}):([0-9]{2}(?:[.][0-9]+)?)$"
  # readxl can expose a time cell as an Excel fractional day.
  value <- suppressWarnings(as.numeric(text))
  result <- rep(NA_real_, length(text))
  fraction <- !is.na(value) & value >= 0 & value < 1
  result[fraction] <- round(value[fraction] * 86400, 6)
  clock <- grepl(pattern, text, perl = TRUE)
  if (any(clock)) {
    h <- as.numeric(sub(pattern, "\\1", text[clock], perl = TRUE))
    m <- as.numeric(sub(pattern, "\\2", text[clock], perl = TRUE))
    s <- as.numeric(sub(pattern, "\\3", text[clock], perl = TRUE))
    valid <- h < 24 & m < 60 & s < 60
    result[which(clock)[valid]] <- h[valid] * 3600 + m[valid] * 60 + s[valid]
  }
  result
}

.normalize_log_header <- function(x) {
  trimws(chartr("\uff08\uff09", "()", x))
}

.convert_first_sheet_logs <- function(data_path, data_type, format_path, birth_info_path, threads = 1L) {
  if (!grepl("[.]json$", format_path, ignore.case = TRUE)) {
    stop("Only JSON format (.json) is supported for data format configuration.", call. = FALSE)
  }
  format <- jsonlite::read_json(format_path)
  if (!identical(format$device_type, data_type) || !identical(as.integer(format$sheet), 1L)) {
    stop("Device mapping must match data_type and use sheet 1.", call. = FALSE)
  }
  scope <- format$source_scope
  if (!is.null(scope) && (!is.character(scope) || length(scope) != 1L ||
      is.na(scope) || !grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", scope))) {
    stop("source_scope must be one operator-verified site or batch identifier.", call. = FALSE)
  }
  if (is.null(scope)) scope <- NA_character_
  data_path <- normalizePath(data_path, mustWork = TRUE)
  required <- c("ID", "record_date", "Visit_time", "End_time", "Duration", "Feed_intake", "Weight")
  mapping <- format$standard_mapping
  if (!all(required %in% names(mapping))) {
    stop("Incomplete log mapping. Required fields: ", paste(required, collapse = ", "), call. = FALSE)
  }
  units <- c(Duration = "s", Feed_intake = "g", Weight = "kg")
  if (!all(vapply(names(units), function(field) identical(mapping[[field]]$unit, units[[field]]), logical(1)))) {
    stop("Log mapping requires Duration in s, Feed_intake in g, and Weight in kg.", call. = FALSE)
  }
  files <- list.files(data_path, pattern = "[.](xls|xlsx)$", full.names = TRUE,
                      recursive = TRUE, ignore.case = TRUE)
  files <- files[!startsWith(basename(files), "~$")]
  if (!length(files)) stop("No extracted Excel logs in ", data_path, call. = FALSE)
  standardize_log <- function(raw, path) {
    headers <- .normalize_log_header(names(raw))
    column <- function(field, optional = FALSE) {
      source <- mapping[[field]]$source_name
      index <- if (is.character(source) && length(source) == 1L) which(headers == .normalize_log_header(source)) else integer()
      if (length(index) == 1L) return(raw[[index]])
      if (optional && !length(index)) return(rep(NA_character_, nrow(raw)))
      stop("Missing or ambiguous column for ", field, " on sheet 1 of ", basename(path), call. = FALSE)
    }
    dates <- column("record_date")
    unique_dates <- unique(dates)
    day <- ZhenM_safe_to_idate(unique_dates)[match(dates, unique_dates)]
    reported_start <- column("Visit_time")
    reported_end <- column("End_time")
    reported_duration <- column("Duration")
    reported_feed <- column("Feed_intake")
    reported_weight <- column("Weight")
    start <- .log_clock_seconds(reported_start)
    finish <- .log_clock_seconds(reported_end)
    next_day <- !is.na(start) & !is.na(finish) & finish < start
    finish[next_day] <- finish[next_day] + 86400
    midnight <- as.POSIXct(as.Date(day), tz = "UTC")
    reported_id <- column("ID")
    id <- trimws(reported_id)
    id[!is.na(id) & !nzchar(id)] <- NA_character_
    duration <- .convert_by_unit_safe(reported_duration, "s", "duration_sec")
    derived_duration <- finish - start
    feed <- .convert_by_unit_safe(reported_feed, "g", "mass_g")
    input_status <- data.table::fcase(
      is.na(id), "unassigned_pig",
      is.na(day), "unknown_date",
      is.na(start) | is.na(finish), "unconfirmed_clock",
      !is.finite(duration), "unconfirmed_duration",
      abs(duration - derived_duration) > 0.01, "clock_duration_conflict",
      (duration == 0 | derived_duration == 0) & is.finite(feed) & feed > 0,
        "unconfirmed_zero_duration_positive_feed",
      default = "confirmed_visit"
    )
    file_key <- substring(path, nchar(sub("/+$", "", data_path)) + 2L)
    data.table::data.table(
      ID = id, AGE = rep(NA_real_, length(id)), DFI = rep(NA_real_, length(id)),
      Visit_time = midnight + start, End_time = midnight + finish,
      Duration = duration,
      Feed_intake = feed,
      Weight = .convert_by_unit_safe(reported_weight, "kg", "mass_g"),
      Location = column("Location", optional = TRUE), record_date = day,
      source_scope = rep(scope, length(id)), input_workbook = rep(file_key, length(id)),
      input_sheet = rep(1L, length(id)), input_data_row = seq_along(id),
      reported_pig_id = reported_id, reported_date = dates, reported_start = reported_start,
      reported_end = reported_end, reported_duration_sec = reported_duration,
      reported_feed_g = reported_feed, reported_weight_kg = reported_weight,
      implied_duration_sec = derived_duration, end_next_day = next_day, input_status = input_status,
      weight_date_basis = data.table::fcase(
        !is.finite(suppressWarnings(as.numeric(reported_weight))), "no_reported_weight",
        is.na(day), "date_unresolved",
        next_day, "reported_feed_date_cross_midnight",
        default = "reported_feed_date"
      )
    )
  }
  log_tables <- vector("list", length(files))
  seen_ids <- character()
  collect <- function(raw, path, i) {
    rows <- standardize_log(raw, path)
    ids <- unique(rows$ID[!is.na(rows$ID)])
    if (any(ids %in% seen_ids)) {
      stop("Pig identifiers overlap across Excel workbooks. Read each independently verified herd or batch separately.",
           call. = FALSE)
    }
    seen_ids <<- c(seen_ids, ids)
    log_tables[[i]] <<- rows
  }
  .read_ordered_files(files, threads, .read_first_sheet_log, collect)
  standard <- data.table::rbindlist(log_tables, use.names = TRUE)
  standard[!is.na(ID) & !is.na(record_date), DFI := .sum_known_feed(Feed_intake), by = .(ID, record_date)]
  if (!is.null(birth_info_path)) {
    birth <- .read_birth_info(birth_info_path)
    standard[, AGE := as.numeric(record_date - birth$birth_date[match(ID, birth$ID)])]
  }
  data.table::setattr(standard, "source_scope", scope)
  standard
}
