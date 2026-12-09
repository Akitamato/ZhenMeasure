#' Unified data reading interface
#'
#' Reads visits from YANGXIANG, NEDAP, FIRE, BOSI or ZHONGLIANG and
#' converts it to ZhenMeasure standard format.
#'
#' @param data_path Path to raw data directory
#' @param data_type Data source type: "YANGXIANG", "NEDAP", "FIRE", "BOSI", or "ZHONGLIANG"
#' @param format_path Path to Data_format.json file (only .json is supported)
#' @param birth_info_path Optional birth-date file. Without birth information NEDAP and FIRE cannot derive age from visit dates.
#' @param threads Positive integer total CPU budget, default 1. The available CPU allocation
#'   can reduce the effective budget. A single file is read in the main process
#'   with one thread. In multi-file mode, one thread is reserved for the main
#'   process, which also reads files. Each additional reader uses one thread.
#'   Files are combined in
#'   their original order.
#' @return A data.table in standard format with columns:
#'   ID, AGE, DFI, Visit_time, End_time, Duration, Feed_intake, Weight, Location. BOSI/ZHONGLIANG also provide record_date.
#' @export
#' @examples
#' \dontrun{
#' # Read YANGXIANG data
#' data <- ZhenM_read_data("path/to/data", "YANGXIANG", "path/to/format.json")
#'
#' # Read NEDAP data with birth info
#' data <- ZhenM_read_data("path/to/data", "NEDAP", "path/to/format.json",
#'                       birth_info_path = "path/to/birth.xlsx")
#' }
ZhenM_read_data <- function(data_path, data_type, format_path, birth_info_path = NULL, threads = 1L) {
  threads <- .validate_reader_threads(threads)
  restore_threads <- .single_thread_scope()
  on.exit(restore_threads(), add = TRUE)
  # Validate inputs
  if (!dir.exists(data_path)) {
    stop(paste0("Data directory not found: ", data_path), call. = FALSE)
  }

  if (!file.exists(format_path)) {
    stop(paste0("Format file not found: ", format_path), call. = FALSE)
  }

  data_type <- toupper(data_type)
  if (!data_type %in% c("YANGXIANG", "NEDAP", "FIRE", "BOSI", "ZHONGLIANG")) {
    stop("data_type must be one of: YANGXIANG, NEDAP, FIRE, BOSI, ZHONGLIANG", call. = FALSE)
  }

  # Check birth info requirement
  if (data_type %in% c("NEDAP", "FIRE")) {
    if (is.null(birth_info_path)) {
      warning(paste0(data_type, " data typically requires birth_info_path to calculate AGE. ",
                    "AGE column will be NA without it."))
    } else if (!file.exists(birth_info_path)) {
      warning(paste0("Birth info file not found: ", birth_info_path, ". AGE will be NA."))
      birth_info_path <- NULL
    }
  }

  # Call appropriate conversion function
  standard_data <- switch(
    data_type,
    YANGXIANG = ZhenM_convert_yangxiang_to_standard(data_path, format_path, threads),
    NEDAP = ZhenM_convert_nedap_to_standard(data_path, format_path, birth_info_path, threads),
    FIRE = ZhenM_convert_fire_to_standard(data_path, format_path, birth_info_path, threads),
    BOSI = .convert_first_sheet_logs(data_path, data_type, format_path, birth_info_path, threads),
    ZHONGLIANG = .convert_first_sheet_logs(data_path, data_type, format_path, birth_info_path, threads)
  )

  # Put undated visits last; break ties by the animal's earliest visit, visit time and ID.
  if (data.table::is.data.table(standard_data) && "Visit_time" %in% names(standard_data)) {
    standard_data[, .visit_time_na_flag := is.na(Visit_time)]
    standard_data[, .id_min_time := {
      if (all(is.na(Visit_time))) {
        as.POSIXct(NA)
      } else {
        min(Visit_time, na.rm = TRUE)
      }
    }, by = ID]
    data.table::setorder(standard_data, .visit_time_na_flag, .id_min_time, Visit_time, ID)
    standard_data[, c(".visit_time_na_flag", ".id_min_time") := NULL]
  }

  # Add metadata
  data.table::setattr(standard_data, "data_type", data_type)
  data.table::setattr(standard_data, "data_path", data_path)
  data.table::setattr(standard_data, "format_path", format_path)
  data.table::setattr(standard_data, "birth_info_path", birth_info_path)

  message(paste0("Successfully read ", nrow(standard_data), " records from ",
                data_type, " data source"))
  message(paste0("  - Unique IDs: ", length(unique(standard_data$ID))))
  visit_dates <- if ("record_date" %in% names(standard_data)) standard_data$record_date else ZhenM_safe_to_idate(standard_data$Visit_time)
  visit_dates <- visit_dates[!is.na(visit_dates)]
  if (length(visit_dates) > 0) {
    message(paste0("  - Date range: ", min(visit_dates), " to ", max(visit_dates)))
  } else {
    message("  - Date range: NA (all Visit_time are NA)")
  }

  standard_data
}

#' Convert standard format to daily aggregated format
#'
#' Summarises raw visits by pig and date, including the median recorded weight.
#' For phenotype calculation use the processed daily table returned by
#' \code{run_zhen_measure(...)$daily_records}.
#'
#' @param standard_data A data.table in standard format (from ZhenM_read_data)
#' @return A data.table with daily aggregated data
#' @export
ZhenM_standard_to_daily <- function(standard_data) {
  dt <- data.table::copy(standard_data)

  # Add record_date
  log_device <- isTRUE(attr(standard_data, "data_type") %in% c("BOSI", "ZHONGLIANG"))
  if (!"record_date" %in% names(dt) || (!log_device && !"weight_time" %in% names(dt))) {
    dt[, record_date := ZhenM_safe_to_idate(Visit_time)]
  }

  if ("weight_time" %in% names(dt)) {
    dt <- .yx_event_rows(ZhenM_validate_standard_records(dt, strict = FALSE))
    return(dt[, .(median_weight_g = median(weight_g, na.rm = TRUE),
                  daily_feed_g = .sum_known_feed(feed_g), n_visits = sum(!is_weight_only),
                  total_duration_sec = sum(duration_sec, na.rm = TRUE), age_day = median(age_day, na.rm = TRUE),
                  location = if (all(is.na(location))) NA_character_ else paste(unique(location[!is.na(location)]), collapse = ";")),
              keyby = .(animal_id, record_date)])
  }
  # Aggregate to daily level
  daily_dt <- dt[, .(
    median_weight_g = median(Weight, na.rm = TRUE),
    daily_feed_g = .sum_known_feed(Feed_intake),
    n_visits = if (log_device) sum(!is.na(Visit_time) & !is.na(End_time)) else .N,
    total_duration_sec = sum(Duration, na.rm = TRUE),
    age_day = median(AGE, na.rm = TRUE),
    # Exclude missing values before joining labels.
    location = {
      loc <- unique(Location[!is.na(Location)])
      if (length(loc) == 0) NA_character_ else paste(loc, collapse = ";")
    }
  ), by = .(animal_id = ID, record_date)]

  # Sort
  data.table::setorder(daily_dt, animal_id, record_date)

  daily_dt
}

#' Get data summary statistics
#'
#' @param standard_data A data.table in standard format
#' @return A list with summary statistics
#' @export
ZhenM_data_summary <- function(standard_data) {
  dt <- data.table::copy(standard_data)
  log_device <- isTRUE(attr(standard_data, "data_type") %in% c("BOSI", "ZHONGLIANG"))
  if (!log_device) dt[, record_date := ZhenM_safe_to_idate(Visit_time)]

  # Return typed missing dates when the range cannot be determined.
  safe_range <- function(x) {
    if (all(is.na(x))) return(rep(x[NA_integer_], 2))
    range(x, na.rm = TRUE)
  }

  list(
    n_records = nrow(dt),
    n_animals = length(unique(dt$ID)),
    date_range = safe_range(dt$record_date),
    weight_range_kg = safe_range(dt$Weight / 1000),
    feed_range_g = safe_range(dt$Feed_intake),
    age_range = safe_range(dt$AGE),
    missing_age = sum(is.na(dt$AGE)),
    missing_weight = sum(is.na(dt$Weight)),
    missing_feed = sum(is.na(dt$Feed_intake)),
    data_type = attr(standard_data, "data_type")
  )
}


#' Convert YANGXIANG data to standard format
#'
#' Reads YANGXIANG raw data and converts it to ZhenMeasure standard format.
#'
#' @param data_path Path to YANGXIANG raw data directory (containing xlsx files)
#' @param format_path Path to Data_format.json file (only .json is supported)
#' @param threads Positive integer total CPU budget, default 1. The available CPU allocation
#'   can reduce the effective budget. A single file is read in the main process
#'   with one thread. In multi-file mode, one thread is reserved for the main
#'   process, which also reads files. Each additional reader uses one thread.
#'   Files are combined in
#'   their original order.
#' @return A data.table in standard format
#' @export
ZhenM_convert_yangxiang_to_standard <- function(data_path, format_path, threads = 1L) {
  threads <- .validate_reader_threads(threads)
  restore_threads <- .single_thread_scope()
  on.exit(restore_threads(), add = TRUE)
  # Read format info
  format_info <- .read_shared_data_format_file(format_path)

  # Read all xlsx files (including subdirectories)
  files <- list.files(data_path, pattern = "\\.xlsx$", full.names = TRUE, recursive = TRUE)
  if (length(files) == 0) {
    stop("No xlsx files found in YANGXIANG data directory", call. = FALSE)
  }

  blocks <- list()
  batch_tables <- list()
  headers <- character()
  projection <- NULL
  fields <- c("ID", "Weight", "Feed_intake", "Duration", "Visit_time", "End_time", "AGE", "DFI", "Location")
  positions <- unique(c(format_info$id_col, format_info$numeric_cols, format_info$date_cols,
    vapply(fields, function(field) {
      position <- format_info$field_map[[field]]$position
      if (length(position)) as.integer(position[[1L]]) else NA_integer_
    }, integer(1L))))
  positions <- positions[!is.na(positions) & positions >= 1L]

  collect <- function(result, file, i) {
    headers <<- union(headers, result$headers)
    batch_tables[[length(batch_tables) + 1L]] <<- result$table
  }
  merge_batch <- function(batch) {
    # Once every mapped position is in the union prefix, later files can append
    # names and provide values for earlier names, without changing that prefix.
    if (is.null(projection) && all(positions <= length(headers))) {
      projection <<- unique(c(headers[positions], .yangxiang_fallback_headers))
      for (block in blocks) .yx_keep_columns(block, projection)
      for (table in batch_tables) .yx_keep_columns(table, projection)
    }
    buffered <- length(batch_tables)
    # Build compact blocks even when the single-reader path only receives one
    # file at a time. Do not repeatedly copy a growing whole-line table.
    if (buffered < 8L && batch[[length(batch)]] != length(files)) return(buffered)
    block <- if (buffered == 1L) batch_tables[[1L]] else {
      data.table::rbindlist(batch_tables, use.names = TRUE, fill = TRUE)
    }
    blocks[[length(blocks) + 1L]] <<- block
    batch_tables <<- list()
    buffered
  }
  .read_ordered_files(files, threads, .read_yangxiang_projected, collect,
                      function() list(format_info, projection), merge_batch, first_alone = TRUE)

  dt <- if (length(blocks) == 1L) blocks[[1L]] else {
    data.table::rbindlist(blocks, use.names = TRUE, fill = TRUE)
  }
  rm(blocks)
  standard_dt <- .map_yangxiang_to_standard(dt, format_info, headers)

  # Validate
  ZhenM_validate_standard_format(standard_dt, strict = FALSE)

  standard_dt
}

#' Map YANGXIANG columns to standard format
#' @keywords internal
.map_yangxiang_to_standard <- function(dt, format_info, headers = names(dt)) {
  convert_by_unit <- function(x, unit, target) {
    vals <- suppressWarnings(as.numeric(x))
    if (is.null(unit) || is.na(unit) || trimws(unit) == "") return(vals)

    u <- tolower(trimws(unit))
    u <- gsub("\u03bc", "u", u, fixed = TRUE)

    if (target == "mass_g") {
      if (u %in% c("g", "gram", "grams")) return(vals)
      if (u %in% c("kg", "kilogram", "kilograms")) return(vals * 1000)
      if (u %in% c("mg", "milligram", "milligrams")) return(vals / 1000)
      return(vals)
    }

    if (target == "duration_sec") {
      if (u %in% c("s", "sec", "secs", "second", "seconds")) return(vals)
      if (u %in% c("min", "mins", "minute", "minutes")) return(vals * 60)
      if (u %in% c("h", "hr", "hrs", "hour", "hours")) return(vals * 3600)
      return(vals)
    }

    if (target == "age_day") {
      if (u %in% c("day", "days", "d")) return(vals)
      if (u %in% c("week", "weeks", "wk", "w")) return(vals * 7)
      if (u %in% c("month", "months", "mon", "m")) return(vals * 30)
      return(vals)
    }

    vals
  }

  safe_col_by_pos <- function(pos) {
    if (is.null(pos) || length(pos) == 0 || is.na(pos) || pos < 1 || pos > length(headers)) return(NULL)
    headers[pos]
  }

  mapped_col <- function(field_name) {
    fm <- format_info$field_map
    if (is.null(fm) || is.null(fm[[field_name]])) return(NULL)
    safe_col_by_pos(fm[[field_name]]$position)
  }

  mapped_unit <- function(field_name) {
    fm <- format_info$field_map
    if (is.null(fm) || is.null(fm[[field_name]])) return(NA_character_)
    fm[[field_name]]$unit
  }

  standard_dt <- data.table::data.table()

  # ID
  id_col_name <- mapped_col("ID")
  if (is.null(id_col_name)) id_col_name <- safe_col_by_pos(format_info$id_col)
  if (is.null(id_col_name)) stop("Cannot locate ID column from format file.", call. = FALSE)
  standard_dt[, ID := trimws(as.character(dt[[id_col_name]]))]

  # Numeric columns mapping
  num_names <- .col_names_by_pos(headers, format_info$numeric_cols)
  date_names <- .col_names_by_pos(headers, format_info$date_cols)

  # Weight (usually first numeric column)
  weight_col <- mapped_col("Weight")
  if (is.null(weight_col) && length(num_names) >= 1) {
    weight_col <- num_names[1]
    if ("\u8fdb\u5206\u680f\u5668\u4f53\u91cd" %in% names(dt)) weight_col <- "\u8fdb\u5206\u680f\u5668\u4f53\u91cd"
    if ("weight_g" %in% names(dt)) weight_col <- "weight_g"
  }
  if (!is.null(weight_col)) {
    standard_dt[, Weight := convert_by_unit(dt[[weight_col]], mapped_unit("Weight"), "mass_g")]
  } else {
    standard_dt[, Weight := NA_real_]
  }

  # Feed_intake (usually second numeric column)
  feed_col <- mapped_col("Feed_intake")
  if (is.null(feed_col) && length(num_names) >= 2) {
    feed_col <- num_names[2]
    if ("\u91c7\u98df\u91cf" %in% names(dt)) feed_col <- "\u91c7\u98df\u91cf"
    if ("feed_g" %in% names(dt)) feed_col <- "feed_g"
  }
  if (!is.null(feed_col)) {
    standard_dt[, Feed_intake := convert_by_unit(dt[[feed_col]], mapped_unit("Feed_intake"), "mass_g")]
  } else {
    standard_dt[, Feed_intake := NA_real_]
  }

  # Duration
  duration_col <- mapped_col("Duration")
  if (is.null(duration_col) && "\u91c7\u98df\u65f6\u957f" %in% names(dt)) duration_col <- "\u91c7\u98df\u65f6\u957f"
  if (is.null(duration_col) && "duration_sec" %in% names(dt)) duration_col <- "duration_sec"

  if (!is.null(duration_col)) {
    standard_dt[, Duration := convert_by_unit(dt[[duration_col]], mapped_unit("Duration"), "duration_sec")]
  } else {
    standard_dt[, Duration := NA_real_]
  }

  # Visit_time
  visit_col <- mapped_col("Visit_time")
  if (is.null(visit_col) && "\u91c7\u98df\u5f00\u59cb\u65f6\u95f4" %in% names(dt)) visit_col <- "\u91c7\u98df\u5f00\u59cb\u65f6\u95f4"
  if (is.null(visit_col) && "start_time" %in% names(dt)) visit_col <- "start_time"
  if (is.null(visit_col) && length(date_names) >= 1) visit_col <- date_names[1]

  if (!is.null(visit_col)) {
    standard_dt[, Visit_time := .parse_yangxiang_temporal(dt[[visit_col]])]
  } else {
    standard_dt[, Visit_time := as.POSIXct(NA)]
  }

  if (!is.null(visit_col)) .mark_ambiguous_clocks(standard_dt, .source_has_clock(dt[[visit_col]]))

  # End_time
  end_col <- mapped_col("End_time")
  if (is.null(end_col) && "\u91c7\u98df\u7ed3\u675f\u65f6\u95f4" %in% names(dt)) end_col <- "\u91c7\u98df\u7ed3\u675f\u65f6\u95f4"
  if (is.null(end_col) && "end_time" %in% names(dt)) end_col <- "end_time"

  if (!is.null(end_col)) {
    standard_dt[, End_time := .parse_yangxiang_temporal(dt[[end_col]])]
  } else {
    standard_dt[, End_time := as.POSIXct(NA)]
  }

  # Derive End_time from Duration when possible
  if (all(is.na(standard_dt$End_time)) && !all(is.na(standard_dt$Visit_time)) && !all(is.na(standard_dt$Duration))) {
    standard_dt[, End_time := Visit_time + Duration]
  }

  # AGE
  age_col <- mapped_col("AGE")
  if (is.null(age_col) && "\u65e5\u9f84" %in% names(dt)) age_col <- "\u65e5\u9f84"
  if (is.null(age_col) && "age_day" %in% names(dt)) age_col <- "age_day"

  if (!is.null(age_col)) {
    standard_dt[, AGE := convert_by_unit(dt[[age_col]], mapped_unit("AGE"), "age_day")]
  } else {
    standard_dt[, AGE := NA_real_]
  }

  # DFI (prefer explicit mapping from format file)
  dfi_col <- mapped_col("DFI")
  if (!is.null(dfi_col)) {
    standard_dt[, DFI := convert_by_unit(dt[[dfi_col]], mapped_unit("DFI"), "mass_g")]
  } else {
    standard_dt[, DFI := NA_real_]
  }

  # Location
  location_col <- mapped_col("Location")
  if (is.null(location_col) && "\u6d4b\u5b9a\u7ad9" %in% names(dt)) location_col <- "\u6d4b\u5b9a\u7ad9"
  if (is.null(location_col) && "location" %in% names(dt)) location_col <- "location"

  if (!is.null(location_col)) {
    standard_dt[, Location := as.character(dt[[location_col]])]
  } else {
    standard_dt[, Location := NA_character_]
  }

  # Reorder columns
  columns <- c("ID", "AGE", "DFI", "Visit_time", "End_time", "Duration", "Feed_intake", "Weight", "Location")
  if (".yx_weight_time" %in% names(dt)) {
    standard_dt[, weight_time := .parse_yangxiang_temporal(dt[[".yx_weight_time"]])]
    # Prefer the declared feeding day. A date label alone is not a feeding event.
    feed_day <- .parse_yangxiang_temporal(dt[[".yx_feed_date"]], "date")
    from_visit <- ZhenM_safe_to_idate(standard_dt$Visit_time)
    feed_day[is.na(feed_day)] <- from_visit[is.na(feed_day)]
    feeding <- !is.na(standard_dt$Visit_time) | !is.na(standard_dt$End_time) |
      is.finite(standard_dt$Feed_intake) | is.finite(standard_dt$Duration)
    feed_day[!feeding] <- NA_integer_
    standard_dt[, record_date := feed_day]
    columns <- c(columns, "record_date", "weight_time")
  }
  if (all(is.na(standard_dt$DFI)) && !all(is.na(standard_dt$Feed_intake))) {
    feed_day <- if ("record_date" %in% names(standard_dt)) standard_dt$record_date else ZhenM_safe_to_idate(standard_dt$Visit_time)
    standard_dt[!is.na(feed_day), DFI := .sum_known_feed(Feed_intake), by = .(ID, day = feed_day[!is.na(feed_day)])]
  }
  columns <- c(columns, intersect("visit_clock_observed", names(standard_dt)))
  standard_dt[, ..columns]
}

#' Convert NEDAP data to standard format
#'
#' Reads NEDAP raw data and converts it to ZhenMeasure standard format.
#' NEDAP data supports csv/txt/xls/xlsx files in nested folders.
#' NEDAP matches the required source headers by name when they are declared or
#' known from the original template. Position-only mappings use the first file
#' to resolve their names. Files may reorder columns or vary unmapped columns.
#'
#' @param data_path Path to NEDAP raw data directory
#' @param format_path Path to Data_format.json file
#' @param birth_info_path Path to birth info Excel/CSV file (optional)
#' @param threads Positive integer total CPU budget, default 1. The available CPU allocation
#'   can reduce the effective budget. A single file is read in the main process
#'   with one thread. In multi-file mode, one thread is reserved for the main
#'   process, which also reads files. Each additional reader uses one thread.
#'   Files are combined in
#'   their original order.
#' @return A data.table in standard format
#' @export
ZhenM_convert_nedap_to_standard <- function(data_path, format_path, birth_info_path = NULL, threads = 1L) {
  threads <- .validate_reader_threads(threads)
  restore_threads <- .single_thread_scope()
  on.exit(restore_threads(), add = TRUE)
  format_info <- .read_shared_data_format_file(format_path)

  files <- .find_tabular_files_recursive(data_path)
  if (length(files) == 0) {
    stop("No csv/txt/xls/xlsx files found in NEDAP data directory", call. = FALSE)
  }

  all_data <- vector("list", length(files))
  xlsx_skip <- .format_header_skip(format_info, default = 2)
  reference <- NULL
  collect <- function(table, file, i) {
    reference <<- .resolve_nedap_headers(names(table), format_info, file, reference)
    columns <- match(unname(reference), names(table))
    selected <- table[, columns, with = FALSE]
    data.table::setnames(selected, names(reference))
    all_data[[i]] <<- .carry_visit_clock(selected, intersect("Visit_time", names(selected)))
  }
  .read_ordered_files(files, threads, .read_tabular_file, collect,
                      function() list(xlsx_skip = xlsx_skip, name_repair = "minimal"))
  dt <- data.table::rbindlist(all_data, use.names = TRUE)

  birth_info <- NULL
  if (!is.null(birth_info_path) && file.exists(birth_info_path)) {
    birth_info <- .read_birth_info(birth_info_path)
  }

  standard_dt <- .map_nedap_to_standard(dt, format_info, birth_info)
  ZhenM_validate_standard_format(standard_dt, strict = FALSE)
  standard_dt
}

# Resolve the original bilingual template's display labels against the native export names.
.nedap_native_headers <- function(mappings) {
  headers <- c(ID = "responder", Visit_time = "visit_time", Duration = "duration",
               Feed_intake = "feed_intake", Weight = "weight", Location = "location")
  positions <- c(ID = 3L, Visit_time = 5L, Duration = 6L, Feed_intake = 9L, Weight = 8L, Location = 4L)
  labels <- c(ID = "\u4e2a\u4f53\u53f7(ID)", Visit_time = "\u91c7\u98df\u5f00\u59cb\u65f6\u95f4(Visit_time)",
              Duration = "\u91c7\u98df\u65f6\u957f(Duration)", Feed_intake = "\u91c7\u98df\u91cf(Feed_intake)",
              Weight = "\u4f53\u91cd(Weight)", Location = "\u6d4b\u5b9a\u680b\u820d(Location)")
  original <- vapply(names(headers), function(field) {
    mapping <- mappings[[field]]
    !is.null(mapping) && identical(mapping$position, positions[[field]]) &&
      (identical(mapping$source_header, headers[[field]]) ||
        (mapping$source_header_is_label && identical(mapping$source_header, labels[[field]])))
  }, logical(1L))
  if (all(original)) headers else NULL
}

.resolve_nedap_headers <- function(headers, format_info, file, reference = NULL) {
  fail <- function(message) stop("NEDAP header conflict in ", file, ": ", message, call. = FALSE)
  invalid <- which(is.na(headers) | !nzchar(headers) | duplicated(headers))
  if (!length(headers)) fail("no columns found")
  if (length(invalid)) {
    pos <- invalid[[1L]]
    fail(sprintf("column %d has an empty or duplicate header (%s)", pos, headers[[pos]]))
  }

  if (is.null(reference)) {
    fallback <- c(ID = format_info$id_col, Visit_time = format_info$date_cols[1L],
                  Duration = format_info$numeric_cols[1L], Feed_intake = format_info$numeric_cols[2L],
                  Weight = format_info$numeric_cols[3L], Location = format_info$character_cols[1L])
    mappings <- format_info$field_map
    native <- .nedap_native_headers(mappings)
    reference <- stats::setNames(rep(NA_character_, length(fallback)), names(fallback))
    for (field in names(reference)) {
      mapping <- mappings[[field]]
      wanted <- if (is.null(mapping)) NA_character_ else mapping$source_header
      if (isTRUE(mapping$source_header_is_label)) {
        if (!is.null(native)) {
          wanted <- native[[field]]
        } else if (!wanted %in% headers) {
          wanted <- NA_character_
        }
      }
      if (is.na(wanted) || !nzchar(wanted)) {
        pos <- if (is.null(mapping)) fallback[[field]] else mapping$position
        if (is.na(pos)) next
        if (pos < 1L || pos > length(headers)) {
          fail(sprintf("%s at configured column %d is outside the %d-column header",
                       field, pos, length(headers)))
        }
        wanted <- headers[[pos]]
      }
      reference[[field]] <- wanted
    }
    if (is.na(reference[["ID"]])) fail("Cannot locate ID column from format file")
    reference <- reference[!is.na(reference)]
  }

  missing <- !reference %in% headers
  if (any(missing)) {
    fields <- sprintf("%s requires header '%s'", names(reference)[missing], reference[missing])
    fail(paste(fields, collapse = ", "))
  }
  reference
}

#' Convert FIRE data to standard format
#'
#' Reads FIRE raw data and converts it to ZhenMeasure standard format.
#' FIRE data supports csv/txt/xls/xlsx files in nested folders.
#' Feed_intake and Weight are returned in grams. Declare kg for original kg
#' exports and g for data already converted to grams. Missing or unsupported
#' declarations use the legacy scale heuristic with a warning.
#'
#' @param data_path Path to FIRE raw data directory
#' @param format_path Path to Data_format.json file
#' @param birth_info_path Path to birth info Excel/CSV file (optional)
#' @param threads Positive integer total CPU budget, default 1. The available CPU allocation
#'   can reduce the effective budget. A single file is read in the main process
#'   with one thread. In multi-file mode, one thread is reserved for the main
#'   process, which also reads files. Each additional reader uses one thread.
#'   Files are combined in
#'   their original order.
#' @return A data.table in standard format
#' @export
ZhenM_convert_fire_to_standard <- function(data_path, format_path, birth_info_path = NULL, threads = 1L) {
  threads <- .validate_reader_threads(threads)
  restore_threads <- .single_thread_scope()
  on.exit(restore_threads(), add = TRUE)
  format_info <- .read_shared_data_format_file(format_path)

  files <- .find_tabular_files_recursive(data_path)
  if (length(files) == 0) {
    stop("No csv/txt/xls/xlsx files found in FIRE data directory", call. = FALSE)
  }

  all_data <- vector("list", length(files))
  xlsx_skip <- .format_header_skip(format_info, default = 2)
  collect <- function(table, file, i) {
    visit <- .get_mapped_col(table, format_info, "Visit_time")
    if (is.null(visit)) visit <- utils::head(.col_names_by_pos(names(table), format_info$date_cols), 1L)
    all_data[[i]] <<- .carry_visit_clock(table, visit)
  }
  .read_ordered_files(files, threads, .read_tabular_file, collect,
                      function() list(xlsx_skip = xlsx_skip))
  dt <- data.table::rbindlist(all_data, use.names = TRUE, fill = TRUE)

  birth_info <- NULL
  if (!is.null(birth_info_path) && file.exists(birth_info_path)) {
    birth_info <- .read_birth_info(birth_info_path)
  }

  standard_dt <- .map_fire_to_standard(dt, format_info, birth_info)
  ZhenM_validate_standard_format(standard_dt, strict = FALSE)
  standard_dt
}

#' Map NEDAP columns to standard format
#' @keywords internal
.map_nedap_to_standard <- function(dt, format_info, birth_info = NULL) {
  standard_dt <- data.table::data.table(ID = trimws(as.character(dt[["ID"]])))
  visit <- dt[["Visit_time"]]
  duration <- dt[["Duration"]]
  feed <- dt[["Feed_intake"]]
  weight <- dt[["Weight"]]
  location <- dt[["Location"]]
  standard_dt[, Visit_time := if (is.null(visit)) as.POSIXct(NA) else .parse_datetime(visit)]
  standard_dt[, Duration := if (is.null(duration)) NA_real_ else
    .convert_by_unit_safe(duration, .get_mapped_unit(format_info, "Duration"), "duration_sec")]
  standard_dt[, End_time := Visit_time + Duration]
  standard_dt[, Feed_intake := if (is.null(feed)) NA_real_ else
    .convert_by_unit_safe(feed, .get_mapped_unit(format_info, "Feed_intake"), "mass_g")]
  standard_dt[, Weight := if (is.null(weight)) NA_real_ else
    .convert_by_unit_safe(weight, .get_mapped_unit(format_info, "Weight"), "mass_g")]
  standard_dt[, Location := if (is.null(location)) NA_character_ else as.character(location)]

  .mark_ambiguous_clocks(standard_dt, dt[[".zm_start_known"]])
  clock_column <- intersect("visit_clock_observed", names(standard_dt))

  if (!is.null(birth_info)) {
    standard_dt <- merge(standard_dt, birth_info, by = "ID", all.x = TRUE)
    standard_dt[, AGE := as.numeric(ZhenM_safe_to_idate(Visit_time) - birth_date)]
    standard_dt[, birth_date := NULL]
  } else {
    standard_dt[, AGE := NA_real_]
  }

  if (!all(is.na(standard_dt$Visit_time))) {
    standard_dt[, record_date := ZhenM_safe_to_idate(Visit_time)]
    standard_dt[, DFI := .sum_known_feed(Feed_intake), by = .(ID, record_date)]
    standard_dt[, record_date := NULL]
  } else {
    standard_dt[, DFI := NA_real_]
  }

  output_cols <- c("ID", "AGE", "DFI", "Visit_time", "End_time", "Duration", "Feed_intake", "Weight", "Location", clock_column)
  standard_dt[, ..output_cols]
}

#' Map FIRE columns to standard format
#' @keywords internal
.map_fire_to_standard <- function(dt, format_info, birth_info = NULL) {
  standard_dt <- data.table::data.table()

  safe_col_by_pos <- function(pos) {
    if (is.null(pos) || length(pos) == 0 || is.na(pos) || pos < 1 || pos > ncol(dt)) return(NULL)
    names(dt)[pos]
  }

  id_col_name <- .get_mapped_col(dt, format_info, "ID")
  if (is.null(id_col_name)) id_col_name <- safe_col_by_pos(format_info$id_col)
  if (is.null(id_col_name)) stop("Cannot locate ID column from format file.", call. = FALSE)
  standard_dt[, ID := trimws(as.character(dt[[id_col_name]]))]

  visit_col <- .get_mapped_col(dt, format_info, "Visit_time")
  if (is.null(visit_col)) {
    date_names <- .col_names_by_pos(names(dt), format_info$date_cols)
    if (length(date_names) >= 1) visit_col <- date_names[1]
  }
  if (!is.null(visit_col)) {
    standard_dt[, Visit_time := .parse_datetime(dt[[visit_col]])]
  } else {
    standard_dt[, Visit_time := as.POSIXct(NA)]
  }

  end_col <- .get_mapped_col(dt, format_info, "End_time")
  if (is.null(end_col)) {
    date_names <- .col_names_by_pos(names(dt), format_info$date_cols)
    if (length(date_names) >= 2) end_col <- date_names[2]
  }
  if (!is.null(end_col)) {
    standard_dt[, End_time := .parse_datetime(dt[[end_col]])]
  } else {
    standard_dt[, End_time := as.POSIXct(NA)]
  }

  standard_dt[, Duration := as.numeric(difftime(End_time, Visit_time, units = "secs"))]

  feed_col <- .get_mapped_col(dt, format_info, "Feed_intake")
  if (is.null(feed_col)) {
    num_names <- .col_names_by_pos(names(dt), format_info$numeric_cols)
    if (length(num_names) >= 1) feed_col <- num_names[1]
  }
  if (!is.null(feed_col)) {
    standard_dt[, Feed_intake := .normalize_fire_mass_to_g(
      dt[[feed_col]],
      declared_unit = .get_mapped_unit(format_info, "Feed_intake"),
      field_name = "Feed_intake"
    )]
  } else {
    standard_dt[, Feed_intake := NA_real_]
  }

  weight_col <- .get_mapped_col(dt, format_info, "Weight")
  if (is.null(weight_col)) {
    num_names <- .col_names_by_pos(names(dt), format_info$numeric_cols)
    if (length(num_names) >= 2) weight_col <- num_names[2]
  }
  if (!is.null(weight_col)) {
    standard_dt[, Weight := .normalize_fire_mass_to_g(
      dt[[weight_col]],
      declared_unit = .get_mapped_unit(format_info, "Weight"),
      field_name = "Weight"
    )]
  } else {
    standard_dt[, Weight := NA_real_]
  }

  location_col <- .get_mapped_col(dt, format_info, "Location")
  if (is.null(location_col) && length(format_info$character_cols) > 0) {
    location_col <- .col_names_by_pos(names(dt), format_info$character_cols[1])
  }
  if (!is.null(location_col)) {
    standard_dt[, Location := as.character(dt[[location_col]])]
  } else {
    standard_dt[, Location := NA_character_]
  }

  .mark_ambiguous_clocks(standard_dt, dt[[".zm_start_known"]])
  clock_column <- intersect("visit_clock_observed", names(standard_dt))

  if (!is.null(birth_info)) {
    standard_dt <- merge(standard_dt, birth_info, by = "ID", all.x = TRUE)
    standard_dt[, AGE := as.numeric(ZhenM_safe_to_idate(Visit_time) - birth_date)]
    standard_dt[, birth_date := NULL]
  } else {
    standard_dt[, AGE := NA_real_]
  }

  if (!all(is.na(standard_dt$Visit_time))) {
    standard_dt[, record_date := ZhenM_safe_to_idate(Visit_time)]
    standard_dt[, DFI := .sum_known_feed(Feed_intake), by = .(ID, record_date)]
    standard_dt[, record_date := NULL]
  } else {
    standard_dt[, DFI := NA_real_]
  }

  output_cols <- c("ID", "AGE", "DFI", "Visit_time", "End_time", "Duration", "Feed_intake", "Weight", "Location", clock_column)
  standard_dt[, ..output_cols]
}
