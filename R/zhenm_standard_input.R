# The public input schema is deliberately smaller than the internal QC schema.
.standard_input_fields <- c("animal_id", "record_date", "start_time", "duration_sec", "feed_g",
  "weight_g", "end_time", "age_day", "location", "weight_time", "visit_id")

.standard_text_path <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path) ||
      !file.exists(path) || dir.exists(path) ||
      !grepl("[.](csv|tsv|txt)$", path, ignore.case = TRUE)) {
    stop("Supply one existing .csv, .tsv or .txt file with a first-line header.", call. = FALSE)
  }
  path
}

.read_standard_text <- function(path) {
  path <- .standard_text_path(path)
  header <- readLines(path, n = 1L, warn = FALSE, encoding = "UTF-8")
  if (!length(header) || !nzchar(trimws(header))) {
    stop("Expected a comma- or tab-delimited header on the first line.", call. = FALSE)
  }
  candidates <- c(",", "\t")
  headers <- lapply(candidates, function(delimiter) {
    if (!grepl(delimiter, header, fixed = TRUE)) return(character())
    parsed <- tryCatch(utils::read.table(text = sub("^\ufeff", "", header), sep = delimiter,
      header = FALSE, colClasses = "character", quote = '"', na.strings = character(),
      comment.char = "", strip.white = FALSE), error = function(e) NULL)
    unname(unlist(parsed))
  })
  selected <- which(vapply(headers, function(x) "animal_id" %in% x, logical(1)))
  if (length(selected) != 1L) {
    stop("Expected an unambiguous first-line header with animal_id and comma or tab separators.", call. = FALSE)
  }
  declared <- headers[[selected]]
  sep <- candidates[[selected]]
  result <- withCallingHandlers(
    data.table::fread(file = path, header = TRUE, sep = sep, skip = 0L,
                     colClasses = "character", na.strings = NULL, strip.white = FALSE,
                     check.names = FALSE, fill = FALSE, blank.lines.skip = FALSE),
    warning = function(w) stop(conditionMessage(w), call. = FALSE)
  )
  if (!identical(names(result), declared)) {
    stop("The parsed columns do not match the first-line header.", call. = FALSE)
  }
  result
}

.standard_missing <- function(x) {
  is.na(x) | if (is.character(x) || is.factor(x)) !nzchar(trimws(as.character(x))) else FALSE
}

.standard_iso_date <- function(x) {
  if (inherits(x, "Date")) return(data.table::as.IDate(x))
  out <- rep(data.table::as.IDate(NA), length(x))
  if (!(is.character(x) || is.factor(x))) return(out)
  s <- trimws(as.character(x))
  k <- which(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", s))
  z <- suppressWarnings(as.Date(s[k], format = "%Y-%m-%d"))
  good <- !is.na(z) & format(z, "%Y-%m-%d") == s[k]
  out[k[good]] <- data.table::as.IDate(z[good])
  out
}

.standard_iso_clock <- function(x, day, tz) {
  if (inherits(x, "POSIXt")) return(as.POSIXct(as.numeric(as.POSIXct(x)), origin = "1970-01-01", tz = tz))
  out <- rep(NA_real_, length(x))
  finish <- function(z) as.POSIXct(z, origin = "1970-01-01", tz = tz)
  if (!(is.character(x) || is.factor(x))) return(finish(out))
  s <- trimws(as.character(x))
  short <- which(grepl("^[0-9]{2}:[0-9]{2}(:[0-9]{2}([.][0-9]+)?)?$", s) & !is.na(day))
  s[short] <- paste(day[short], s[short])
  # Parse the wall clock in UTC first so a calendar error cannot be normalized.
  # A local string needs an unambiguous time in the selected station time zone.
  pat <- "^[0-9]{4}-[0-9]{2}-[0-9]{2}[T ][0-9]{2}:[0-9]{2}(:[0-9]{2}([.][0-9]+)?)?(Z|[+-][0-9]{2}:?[0-9]{2})?$"
  k <- which(grepl(pat, s))
  if (!length(k)) return(finish(out))
  x <- s[k]
  offsets <- ifelse(grepl("(Z|[+-][0-9]{2}:?[0-9]{2})$", x),
                    sub("^.*(Z|[+-][0-9]{2}:?[0-9]{2})$", "\\1", x), "")
  wall <- sub("(Z|[+-][0-9]{2}:?[0-9]{2})$", "", x)
  wall <- sub("T", " ", wall, fixed = TRUE)
  minute_only <- nchar(wall) == 16L
  wall[minute_only] <- paste0(wall[minute_only], ":00")
  zoneless <- suppressWarnings(as.POSIXct(wall, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"))
  valid <- !is.na(zoneless) & format(zoneless, "%Y-%m-%d %H:%M:%S", tz = "UTC") == substr(wall, 1, 19)
  local <- which(valid & offsets == "")
  if (length(local)) {
    out[k[local]] <- as.numeric(lubridate::force_tz(zoneless[local], tzone = tz, roll_dst = c("NA", "NA")))
  }
  z <- which(valid & offsets == "Z")
  out[k[z]] <- as.numeric(zoneless[z])
  fixed <- which(valid & nzchar(offsets) & offsets != "Z")
  if (length(fixed)) {
    off <- gsub(":", "", offsets[fixed], fixed = TRUE)
    hours <- as.integer(substr(off, 2, 3))
    minutes <- as.integer(substr(off, 4, 5))
    good <- hours <= 23L & minutes <= 59L
    seconds <- (hours * 3600 + minutes * 60) * ifelse(substr(off, 1, 1) == "-", -1, 1)
    out[k[fixed[good]]] <- as.numeric(zoneless[fixed[good]]) - seconds[good]
  }
  finish(out)
}

.standard_source <- function(data, data_path, data_type = NULL, format_path = NULL) {
  explicit <- if (is.character(data_type) && length(data_type) == 1L && !is.na(data_type)) {
    toupper(data_type)
  } else if (is.null(data_type)) NULL else {
    stop("data_type must be one nonmissing string.", call. = FALSE)
  }
  if (!is.null(data)) {
    if (!is.null(data_path) || !is.null(format_path) || (!is.null(explicit) && explicit != "STANDARD")) {
      stop("An in-memory data table requires STANDARD (or omitted data_type) and no data_path or format_path.", call. = FALSE)
    }
    if (!is.data.frame(data)) stop("data must be a data.frame or data.table.", call. = FALSE)
    return(TRUE)
  }
  if (is.null(data_path) || is.null(explicit)) {
    stop("Supply data, or data_path with an explicit data_type.", call. = FALSE)
  }
  if (explicit == "STANDARD" && !is.null(format_path)) {
    stop("STANDARD does not take a device format_path.", call. = FALSE)
  }
  explicit == "STANDARD"
}

#' Check a general standard-input table
#' @param data A data.frame or data.table with text IDs.
#' @param data_path A CSV, TSV, TXT, XLSX or XLS file, or directory of these files, instead of data.
#' @param birth_info_path Optional CSV, TSV or TXT with text animal_id and ISO birth_date.
#' @param tz Station calendar time zone (IANA name or UTC). Defaults to UTC.
#' @param threads Positive integer CPU budget for parallel directory reading, default 1.
#' @param output_dir Optional output directory to exclude from directory input.
#' @return A list with ok, row-located issues, summary counts and normalized event records.
#' @export
ZhenM_check_standard_data <- function(data = NULL, data_path = NULL, birth_info_path = NULL,
                                      tz = "UTC", threads = 1L, output_dir = NULL) {
  .check_standard_input(data, data_path, birth_info_path, tz, threads, output_dir)
}

.check_standard_input <- function(data, data_path, birth_info_path, tz, threads, exclude = NULL) {
  source <- if (is.character(data_path) && length(data_path) == 1L) data_path else "<memory>"
  parts <- NULL
  part_index <- local_row <- NULL
  issues <- list()
  add <- function(code, field, detail, rows = NA_integer_, severity = "error", file = source) {
    if (!length(rows)) return(invisible(NULL))
    row <- as.integer(rows)
    if (missing(file) && length(parts)) {
      located <- !is.na(row)
      if (any(located)) {
        file <- rep(source, length(row))
        file[located] <- part_sources[part_index[row[located]]]
        row[located] <- local_row[row[located]]
      } else if (length(parts) == 1L) {
        file <- part_sources[[1L]]
      }
    }
    issues[[length(issues) + 1L]] <<- data.table::data.table(
      severity = severity, code = code, source = file, row = row, field = field, detail = detail)
  }
  summary <- list(source = source, tz = tz)
  provenance <- NULL
  finish <- function(records = NULL) {
    problem <- if (length(issues)) data.table::rbindlist(issues) else {
      data.table::data.table(severity = character(), code = character(), source = character(),
        row = integer(), field = character(), detail = character())
    }
    ok <- !any(problem$severity == "error")
    list(ok = ok, issues = problem, summary = summary, records = if (ok) records else NULL,
         provenance = provenance)
  }
  has_errors <- function() any(vapply(issues, function(issue) any(issue$severity == "error"), logical(1)))
  input <- tryCatch({
    .standard_source(data, data_path, data_type = "STANDARD")
    threads <- .validate_reader_threads(threads)
    if (is.null(data)) .standard_read_inputs(data_path, birth_info_path, exclude, threads) else list(table = data)
  }, error = function(e) {
    add("input_source", NA_character_, conditionMessage(e))
    NULL
  })
  if (is.null(input)) return(finish())
  incoming <- input$table
  track_files <- isTRUE(input$directory) ||
    (length(input$parts) == 1L && !is.na(input$parts[[1L]]$sheet))
  if (track_files) {
    parts <- input$parts
    sizes <- vapply(parts, function(file) file$rows, integer(1))
    part_sources <- vapply(parts, function(file) file$source, character(1))
    part_index <- rep(seq_along(parts), sizes)
    local_row <- sequence(sizes)
    summary$files <- data.table::data.table(
      path = vapply(parts, function(file) file$file, character(1)),
      sheet = vapply(parts, function(file) file$sheet, character(1)), rows = sizes)
    summary$read_threads <- input$timing$effective
    starts <- cumsum(sizes) - sizes
    for (i in seq_along(parts)) {
      for (field in names(parts[[i]]$numeric_ids)) {
        add("excel_numeric_id", field,
            paste("Numeric Excel identifier read as stored; leading zeros cannot be recovered.",
                  "Store identifiers as text in the workbook to preserve leading zeros."),
            starts[[i]] + parts[[i]]$numeric_ids[[field]], severity = "warning")
      }
    }
  }
  if (!is.character(tz) || length(tz) != 1L || is.na(tz) || !tz %in% c("UTC", OlsonNames())) {
    add("invalid_timezone", "tz", "Use UTC or a station's IANA time zone, for example Asia/Shanghai.")
    return(finish())
  }
  fields <- names(incoming)
  if (anyDuplicated(fields) || anyNA(fields) || any(!nzchar(fields))) {
    add("invalid_header", NA_character_, "Column names must be present and unique.")
    return(finish())
  }
  if (!"animal_id" %in% fields) add("required_column", "animal_id", "Supply the text animal_id column.")
  grams <- intersect(c("feed_g", "weight_g"), fields)
  kilos <- intersect(c("feed_kg", "weight_kg"), fields)
  if (length(grams) && length(kilos)) add("mixed_mass_units", paste(c(grams, kilos), collapse = ", "),
    "All mass columns in a table must use one unit: grams or kilograms, including empty columns.")
  if (!length(c(grams, kilos))) add("required_column", "feed_g/weight_g", "Supply a visit intake or weight column with _g or _kg.")
  invalid_units <- grep("^(feed|weight)_(mg|lb|lbs|oz|ton|unit)$", fields, value = TRUE)
  for (nm in invalid_units) add("invalid_mass_unit", nm, "Mass headers must use _g or _kg.")
  daily <- intersect(c("DFI", "daily_feed_g", "daily_weight_g", "median_weight_g", "cumulative_feed_g"), fields)
  for (nm in daily) add("daily_input", nm, "Supply individual visits and measurements rather than daily or cumulative values.")
  if (has_errors()) return(finish())

  n <- nrow(incoming)
  summary$input_rows <- n
  business <- intersect(fields, c(.standard_input_fields, kilos))
  for (nm in business) {
    column_value <- incoming[[nm]]
    if (!is.atomic(column_value) || !is.null(dim(column_value)) || length(column_value) != n) {
      add("invalid_column_shape", nm, "Supply one scalar value per event row.")
    }
  }
  if (has_errors()) return(finish())
  source_fields <- intersect(c("source", "source_file", "file_name", "input_workbook", "input_sheet",
    "input_data_row", "note", "notes", "remark", "remarks"), fields)
  summary$ignored_columns <- setdiff(fields, c(.standard_input_fields, kilos, source_fields))
  summary$provenance_fields <- source_fields
  summary$mass_unit <- if (length(kilos)) "kg" else "g"
  column <- function(key) if (key %in% fields) incoming[[key]] else rep(NA, n)
  text <- function(key) {
    x <- column(key)
    supplied <- !.standard_missing(x)
    if (key == "location" && is.numeric(x)) x <- as.character(x)
    if (!is.character(x) && !is.factor(x)) {
      add("text_required", key, "Use text to preserve original identifiers, including leading zeros.", which(supplied))
      return(rep(NA_character_, n))
    }
    x <- as.character(x)
    if (key %in% c("animal_id", "visit_id")) {
      add("identifier_whitespace", key, "Remove outer whitespace explicitly from the identifier.", which(supplied & trimws(x) != x))
    }
    x[!supplied] <- NA_character_
    x
  }
  number <- function(key) {
    x <- column(key)
    supplied <- !.standard_missing(x)
    y <- if (is.numeric(x) && !inherits(x, c("Date", "POSIXt"))) as.numeric(x) else
      if (is.character(x) || is.factor(x)) suppressWarnings(as.numeric(as.character(x))) else rep(NA_real_, n)
    add("invalid_number", key, "Expected a finite number or an empty value.", which(supplied & !is.finite(y)))
    y[!supplied] <- NA_real_
    y
  }
  id <- text("animal_id")
  add("missing_id", "animal_id", "An event requires its original animal identifier.", which(is.na(id) & .standard_missing(column("animal_id"))))
  visit <- text("visit_id")
  record <- .standard_iso_date(column("record_date"))
  add("invalid_date", "record_date", "Use a valid ISO calendar date (YYYY-MM-DD).",
      which(!.standard_missing(column("record_date")) & is.na(record)))
  clock <- function(key) {
    x <- column(key)
    y <- .standard_iso_clock(x, record, tz)
    add("invalid_time", key, "Use a valid ISO date and time, or a clock with record_date. Ambiguous local clocks need a UTC offset.",
        which((!.standard_missing(x) & is.na(y)) | (!is.na(y) & !is.finite(as.numeric(y)))))
    y
  }
  start <- clock("start_time")
  end <- clock("end_time")
  wt_time <- clock("weight_time")
  dur <- number("duration_sec")
  age <- number("age_day")
  loc <- text("location")
  feed <- number(if ("feed_kg" %in% kilos) "feed_kg" else "feed_g")
  wt <- number(if ("weight_kg" %in% kilos) "weight_kg" else "weight_g")
  if (has_errors()) return(finish())
  if (length(kilos)) {
    feed <- feed * 1000
    wt <- wt * 1000
    for (nm in c("feed_g", "weight_g")) {
      x <- if (nm == "feed_g") feed else wt
      add("mass_overflow", nm, "The converted gram value must be finite.", which(is.infinite(x)))
    }
    conversions <- paste0(kilos, " -> ", sub("_kg$", "_g", kilos), " (\u00d71000)")
    add("kg_converted", paste(kilos, collapse = ", "),
      paste("Explicit kilogram columns converted to grams:", paste(conversions, collapse = ", ")),
      severity = "info")
  }
  positive <- is.finite(wt) & wt > 0
  suspicious <- which(positive & wt >= 5 & wt <= 250)
  summary$weight_g_unit_check <- list(positive_finite_n = if (length(kilos)) 0L else sum(positive),
    suspicious_n = if (length(kilos)) 0L else length(suspicious))
  if (!length(kilos) && length(suspicious)) {
    counts <- if (track_files) {
      list(positive = tabulate(part_index[positive], length(parts)),
           suspicious = tabulate(part_index[suspicious], length(parts)))
    } else list(positive = sum(positive), suspicious = length(suspicious))
    for (i in which(counts$suspicious > 0L)) {
      suspect <- counts$suspicious[[i]] / counts$positive[[i]] >= 0.95
      detail <- sprintf(
        "%d/%d positive finite weights are between 5 and 250 g. Check the unit; use weight_kg or multiply the values by 1000.",
        counts$suspicious[[i]], counts$positive[[i]])
      if (suspect) {
        detail <- paste(detail, "\u6539\u5217\u540d\u4e3a weight_kg \u6216\u5148\u4e58 1,000\u3002")
        if ("feed_g" %in% grams) {
          detail <- paste(detail, "\u5982\u8868\u4e2d\u8fd8\u6709\u91c7\u98df\u5217\uff0c\u8bf7\u4e00\u5e76\u6838\u5bf9\uff0c\u6240\u6709\u8d28\u91cf\u5217\u5fc5\u987b\u4f7f\u7528\u540c\u4e00\u79cd\u5355\u4f4d\u3002")
        }
      }
      affected <- if (track_files) suspicious[part_index[suspicious] == i] else suspicious
      add("weight_g_scale", "weight_g", detail, affected, if (suspect) "error" else "warning")
    }
  }

  start_day <- data.table::as.IDate(start, tz = tz)
  weight_day <- data.table::as.IDate(wt_time, tz = tz)
  visit_evidence <- !is.na(feed) | !is.na(start) | !is.na(end) | !is.na(dur) | !is.na(visit)
  add("date_clock_conflict", "record_date/start_time", "record_date differs from the start day in the station time zone.",
      which(!is.na(record) & !is.na(start_day) & record != start_day))
  record[is.na(record)] <- start_day[is.na(record)]
  only_scale <- !visit_evidence & !is.na(wt)
  # A scale-only record takes its date from the scale clock whenever available.
  record[only_scale & !is.na(weight_day)] <- weight_day[only_scale & !is.na(weight_day)]
  add("missing_date", "record_date", "Supply an event date, a dated start time, or a dated independent weighing.",
      which(is.na(record)))
  add("missing_measurement", "feed_g/weight_g", "No measured intake or weight anywhere in the table.",
      if (!any(is.finite(feed) | is.finite(wt))) NA_integer_ else integer())
  add("empty_event", "feed_g/weight_g", "Supply a measurement or evidence of a visit.", which(!visit_evidence & is.na(wt)))
  add("weight_time_without_weight", "weight_time", "A scale clock requires a measured weight.", which(!is.na(wt_time) & is.na(wt)))
  delta <- as.numeric(end) - as.numeric(start)
  add("reversed_visit", "end_time", "end_time must not precede start_time.", which(!is.na(delta) & delta < 0))
  add("duration_clock_conflict", "duration_sec", "duration_sec differs from end_time minus start_time.",
      which(!is.na(delta) & !is.na(dur) & abs(delta - dur) > 1e-5))
  add("invalid_age", "age_day", "Age must be a nonnegative whole number of days.", which(!is.na(age) & (age < 0 | age != floor(age))))
  if (has_errors()) return(finish())

  dt <- data.table::data.table(animal_id = id, record_date = record, start_time = start,
    end_time = end, duration_sec = dur, feed_g = feed, weight_g = wt, age_day = age,
    location = loc, weight_time = wt_time, visit_id = visit, .standard_row = seq_len(n))
  event <- setdiff(names(dt), c("visit_id", ".standard_row"))
  keyed <- which(!is.na(visit))
  timed <- which(is.na(visit) & !is.na(start))
  untimed <- which(visit_evidence & is.na(visit) & is.na(start))
  key_fields <- c("animal_id", "visit_id")
  key_payload_fields <- c(key_fields, setdiff(event, "animal_id"))
  key_events <- unique(dt[keyed], by = key_payload_fields)
  clashes <- key_events[duplicated(key_events, by = key_fields) | duplicated(key_events, by = key_fields, fromLast = TRUE)]
  if (nrow(clashes)) {
    bad_rows <- dt[unique(clashes[, ..key_fields]), on = key_fields, .standard_row]
    add("visit_id_conflict", "animal_id/visit_id", "Records share a key but disagree on event fields.", bad_rows)
    return(finish())
  }
  remove <- c(keyed[duplicated(dt[keyed], by = key_payload_fields)], timed[duplicated(dt[timed], by = event)])
  suspected <- dt[untimed]
  repeat_row <- duplicated(suspected, by = event) | duplicated(suspected, by = event, fromLast = TRUE)
  groups <- data.table::uniqueN(suspected[repeat_row], by = event)
  summary$duplicates_removed <- length(remove)
  summary$unverifiable_visit_rows <- length(untimed)
  summary$suspected_duplicate_groups <- groups
  summary$suspected_duplicate_rows <- sum(repeat_row)
  if (length(untimed)) add("unverifiable_visit_identity", "visit_id/start_time",
    sprintf("%d \u6761\u8bbf\u95ee\u672a\u80fd\u53ef\u9760\u5224\u91cd\uff0c\u9ed8\u8ba4\u4fdd\u7559\u3002", length(untimed)), untimed[[1L]], severity = "warning")
  if (groups) add("unverified_duplicate", "visit_id/start_time",
    sprintf("\u65e0\u6cd5\u5224\u91cd\uff0c\u4e24\u884c\u5747\u4fdd\u7559\u3002\u7591\u4f3c\u7ec4\u6570 %d\uff0c\u6d89\u53ca %d \u884c\u3002", groups, sum(repeat_row)),
    suspected$.standard_row[repeat_row], severity = "warning")

  if (!is.null(birth_info_path)) {
    births <- tryCatch(.read_standard_text(birth_info_path), error = function(e) {
      add("birth_source", "birth_info_path", conditionMessage(e), file = as.character(birth_info_path)[1L])
      NULL
    })
    if (!is.null(births)) {
      bf <- birth_info_path
      if (anyDuplicated(names(births)) || !all(c("animal_id", "birth_date") %in% names(births))) {
        add("birth_header", "animal_id/birth_date", "Birth file needs unique animal_id and birth_date columns.", file = bf)
      } else {
        birth <- .standard_iso_date(births$birth_date)
        bid <- births$animal_id
        add("birth_id", "animal_id", "Expected a nonempty original text ID without outer whitespace.",
            which(.standard_missing(bid) | trimws(bid) != bid), file = bf)
        add("birth_date", "birth_date", "Expected a valid ISO birth date.", which(is.na(birth)), file = bf)
        dup <- duplicated(bid) | duplicated(bid, fromLast = TRUE)
        add("birth_id_conflict", "animal_id", "Birth file must have exactly one row per animal ID.", which(dup), file = bf)
        if (!has_errors()) {
          dated_age <- as.integer(record - birth[match(id, bid)])
          conflict <- !is.na(dated_age) & (dated_age < 0 | (!is.na(age) & age != dated_age))
          add("birth_age_conflict", "age_day", "Birth date gives a negative age or disagrees with supplied age_day.", which(conflict))
          missing_age <- which(is.na(age))
          dt[missing_age, age_day := dated_age[missing_age]]
        }
      }
    }
  }
  if (has_errors()) return(finish())

  dt[, is_weight_only := only_scale]
  dt[, visit_clock_observed := !is.na(start)]
  dt[, end_time_inferred := is.na(end) & !is.na(start) & !is.na(dur) & dur >= 0]
  dt[, duration_inferred := is.na(dur) & !is.na(delta)]
  inferred <- which(dt$duration_inferred)
  dt[inferred, duration_sec := delta[inferred]]
  dt[end_time_inferred == TRUE, end_time := start_time + duration_sec]
  dt[, .weight_date := weight_day]
  if (length(remove)) dt <- dt[-remove]
  move <- which(!dt$is_weight_only & !is.na(dt$weight_g) & !is.na(dt$.weight_date) & dt$.weight_date != dt$record_date)
  if (length(move)) {
    scales <- dt[move]
    scales[, age_day := age_day + as.integer(.weight_date - record_date)]
    scales[, record_date := .weight_date]
    no_clock <- as.POSIXct(NA, origin = "1970-01-01", tz = tz)
    scales[, `:=`(start_time = no_clock, end_time = no_clock, duration_sec = NA_real_, feed_g = NA_real_,
      is_weight_only = TRUE, visit_id = NA_character_, visit_clock_observed = FALSE, end_time_inferred = FALSE, duration_inferred = FALSE)]
    dt[move, `:=`(weight_g = NA_real_, weight_time = no_clock)]
    dt <- data.table::rbindlist(list(dt, scales), use.names = TRUE)
  }
  if (track_files || length(source_fields)) {
    provenance <- data.table::data.table(standard_input_row = seq_len(n),
                                          duplicate_removed = seq_len(n) %in% remove)
    if (length(source_fields)) {
      for (field in source_fields) data.table::set(provenance, j = field, value = incoming[[field]])
    }
    if (track_files) {
      data.table::set(provenance, j = "standard_source_file", value = summary$files$path[part_index])
      data.table::set(provenance, j = "standard_source_sheet", value = summary$files$sheet[part_index])
      data.table::set(provenance, j = "standard_source_row", value = local_row)
    }
    # Keep the established provenance column order for ordinary single text and memory input.
    data.table::setcolorder(provenance, c(source_fields, "standard_input_row", "duplicate_removed"))
  }
  data.table::setnames(dt, ".standard_row", "standard_input_row")
  dt[, .weight_date := NULL]
  dt[, device_type := "STANDARD"]
  dt <- ZhenM_validate_standard_records(dt, strict = FALSE)
  data.table::setattr(dt, "zhenm_standard_events", TRUE)
  summary$normalized_rows <- nrow(dt)
  summary$cross_day_weights <- length(move)
  summary$weight_only_rows <- sum(dt$is_weight_only)
  summary$measured_feed_rows <- sum(!is.na(dt$feed_g))
  summary$measured_weight_rows <- sum(!is.na(dt$weight_g))
  summary$observed_start_rows <- sum(dt$visit_clock_observed)
  summary$missing_visit_duration <- sum(!dt$is_weight_only & is.na(dt$duration_sec))
  summary$device_audit <- "No manufacturer-specific confirmation or source balance can be reconstructed from this table."
  if (summary$duplicates_removed) add("duplicates_removed", "visit_id/start_time",
    sprintf("Removed %d repeated visits.", summary$duplicates_removed), sort(remove), severity = "info")
  if (!summary$measured_feed_rows) add("feed_unavailable", "feed_g",
    "No measured intake; feed intake and feed-based phenotypes are unavailable.", severity = "warning")
  if (!summary$measured_weight_rows) add("weight_unavailable", "weight_g",
    "No measured weight; weight-window phenotypes are unavailable under the existing QC.", severity = "warning")
  if (summary$missing_visit_duration) add("duration_unavailable", "duration_sec",
    "Visits without duration skip checks requiring duration or speed.", severity = "info")
  if (!summary$observed_start_rows) add("clock_unavailable", "start_time",
    "No observed visit clock; meal intervals are unavailable.", severity = "info")
  finish(dt)
}

.standard_input_messages <- function(report, logger) {
  notes <- unique(report$issues[, .(severity, detail)])
  for (i in seq_len(nrow(notes))) {
    text <- notes$detail[[i]]
    if (notes$severity[[i]] == "warning") {
      if (!is.null(logger)) logger$warn(text)
      warning(text, call. = FALSE)
    } else if (notes$severity[[i]] == "info") {
      if (!is.null(logger)) logger$info(text)
      message(text)
    }
  }
}

# Zero speed alone does not invalidate an explicitly measured zero intake.
.standard_confirmed_zero <- function(dt) {
  zero <- dt$feed_g %in% 0
  slow <- dt$flag_speed_too_slow %in% TRUE
  other <- intersect(c("flag_duration_negative", "flag_duration_too_long", "flag_speed_zero_long_duration",
    "flag_STL_FI", "flag_feed_negative", "flag_feed_too_high", "flag_duration_zero_with_feed",
    "flag_speed_too_fast", "flag_speed_extreme_low_feed", "flag_feed_out_of_range"), names(dt))
  for (field in other) slow <- slow & !(dt[[field]] %in% TRUE)
  zero & slow
}
