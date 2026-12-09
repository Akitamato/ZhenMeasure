ZhenM_list_source_files <- function(data_path, patterns) {
  subfolders <- list.dirs(data_path, full.names = TRUE, recursive = TRUE)
  subfolders <- unique(c(data_path, subfolders))
  result <- character(0)

  for (subfolder in subfolders) {
    for (pattern in patterns) {
      result <- c(result, list.files(subfolder, pattern = pattern, full.names = TRUE))
    }
  }

  result <- unique(result[file.exists(result)])
  file_names <- basename(result)
  birth_like <- grepl("birth|\u51fa\u751f", file_names, ignore.case = TRUE)
  result[!birth_like]
}

#' Add the measurement day within each animal
#'
#' Day one is the earliest valid record date. Missing dates remain missing, including for animals without any valid dates.
#'
#' Reading and schema validation share this definition.
#'
#' @param dt Standard records containing animal_id and record_date.
#' @return The table with measurement_day added or replaced.
#' @keywords internal
ZhenM_attach_measurement_day <- function(dt) {
  if (!data.table::is.data.table(dt)) dt <- data.table::as.data.table(dt)
  if (!"record_date" %in% names(dt)) return(dt)

  dt[, measurement_day := NA_real_]
  first_day <- dt[!is.na(record_date), .(first_date = min(record_date, na.rm = TRUE)), by = animal_id]
  dt[first_day, on = "animal_id", measurement_day := as.numeric(record_date - i.first_date) + 1]
  dt
}

#' Read and parse data format file (JSON ONLY)
#' @keywords internal
.read_shared_data_format_file <- function(format_path) {
  if (!file.exists(format_path)) {
    stop(paste0("Format file not found: ", format_path), call. = FALSE)
  }
  
  if (!grepl("\\.json$", tolower(format_path))) {
    stop("Only JSON format (.json) is supported for data format configuration.", call. = FALSE)
  }

  # Format files are read as JSON using the package dependency jsonlite.
  parse_positions <- function(pos_str) {
    if (is.null(pos_str) || length(pos_str) == 0 || is.na(pos_str) || trimws(pos_str) == "") return(integer(0))
    vals <- suppressWarnings(as.integer(trimws(unlist(strsplit(as.character(pos_str), ",")))))
    vals[!is.na(vals)]
  }

  normalize_text <- function(x) {
    x <- gsub("\uff08", "(", x, fixed = TRUE)
    x <- gsub("\uff09", ")", x, fixed = TRUE)
    trimws(x)
  }

  to_standard_field <- function(name_value) {
    nv <- normalize_text(name_value)
    code <- sub("^.*\\(([^()]*)\\).*$", "\\1", nv)
    if (!identical(code, nv)) {
      code <- toupper(trimws(code))
      if (code %in% c("ID", "AGE", "DFI", "VISIT_TIME", "WEIGHT_TIME", "END_TIME", "DURATION", "FEED_INTAKE", "WEIGHT", "LOCATION")) {
        return(switch(code,
          VISIT_TIME = "Visit_time",
          WEIGHT_TIME = "Weight_time",
          END_TIME = "End_time",
          FEED_INTAKE = "Feed_intake",
          DURATION = "Duration",
          ID = "ID",
          AGE = "AGE",
          DFI = "DFI",
          WEIGHT = "Weight",
          LOCATION = "Location"
        ))
      }
    }
    key <- tolower(gsub("[^a-zA-Z]", "", nv))
    switch(key,
      id = "ID",
      age = "AGE",
      dfi = "DFI",
      visittime = "Visit_time",
      weighttime = "Weight_time",
      endtime = "End_time",
      duration = "Duration",
      feedintake = "Feed_intake",
      weight = "Weight",
      location = "Location",
      NA_character_
    )
  }

  cfg <- jsonlite::fromJSON(format_path, simplifyVector = FALSE)

  coerce_pos <- function(x) {
    if (is.null(x) || length(x) == 0) return(integer(0))
    if (is.list(x)) x <- unlist(x)
    if (is.character(x) && length(x) == 1 && grepl(",", x, fixed = TRUE)) return(parse_positions(x))
    vals <- suppressWarnings(as.integer(x))
    vals[!is.na(vals)]
  }

  read_types <- cfg$read_types
  type_map <- list(
    character_cols = coerce_pos(read_types$character_cols),
    numeric_cols = coerce_pos(read_types$numeric_cols),
    date_cols = coerce_pos(read_types$date_cols)
  )

  std_map <- cfg$standard_mapping
  if (is.null(std_map)) std_map <- cfg$field_map
  field_map <- list()

  if (!is.null(std_map) && length(std_map) > 0) {
    for (nm in names(std_map)) {
      item <- std_map[[nm]]
      std_field <- to_standard_field(nm)
      if (is.na(std_field) && !is.null(item$name)) {
        std_field <- to_standard_field(as.character(item$name)[1])
      }
      if (is.na(std_field)) next

      col_pos <- NA_integer_
      if (!is.null(item$position)) col_pos <- suppressWarnings(as.integer(item$position)[1])
      if (is.na(col_pos) && !is.null(item$column_position)) col_pos <- suppressWarnings(as.integer(item$column_position)[1])
      if (is.na(col_pos)) next

      unit <- NA_character_
      if (!is.null(item$unit)) unit <- as.character(item$unit)[1]

      src_name <- nm
      if (!is.null(item$source_name)) src_name <- as.character(item$source_name)[1]
      if (!is.null(item$name)) src_name <- as.character(item$name)[1]

      source_header <- as.character(item$source_name)[1L]
      # Older templates use the same descriptive label in name and source_name.
      source_header_is_label <- isTRUE(source_header == as.character(item$name)[1L]) &&
        grepl("\\([^()]+\\)$", normalize_text(source_header)) &&
        identical(to_standard_field(source_header), std_field)

      field_map[[std_field]] <- list(
        position = col_pos,
        unit = unit,
        source_name = src_name,
        source_header = source_header,
        source_header_is_label = source_header_is_label
      )
    }
  }

  id_col <- if (!is.null(field_map$ID)) field_map$ID$position else NA_integer_
  if (is.na(id_col) && length(type_map$character_cols) > 0) id_col <- type_map$character_cols[1]

  # The optional header_skip overrides each reader's default.
  list(
    id_col = id_col,
    character_cols = if (!is.null(type_map$character_cols)) type_map$character_cols else integer(0),
    numeric_cols = if (!is.null(type_map$numeric_cols)) type_map$numeric_cols else integer(0),
    date_cols = if (!is.null(type_map$date_cols)) type_map$date_cols else integer(0),
    field_map = field_map,
    header_skip = cfg$header_skip
  )
}

#' Resolve the number of rows preceding the Excel header
#'
#' @param format_info Parsed format configuration.
#' @param default Reader-specific fallback when header_skip is absent.
#' @return Nonnegative row count. Invalid values warn and use the default.
#' @keywords internal
.format_header_skip <- function(format_info, default) {
  if (!is.null(format_info$header_skip)) {
    n <- suppressWarnings(as.integer(format_info$header_skip))
    if (length(n) >= 1 && !is.na(n[1]) && n[1] >= 0) return(n[1])
    warning(sprintf("format \u6587\u4ef6 header_skip \u65e0\u6548\uff08\u9700\u975e\u8d1f\u6574\u6570\uff09\uff0c\u56de\u9000\u9ed8\u8ba4 %s", default), call. = FALSE)
  }
  as.integer(default)
}

#' Unit conversion helper function
#' @keywords internal
.convert_by_unit <- function(x, unit, target) {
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


#' Resolve column names from one-based positions
#'
#' Ignore invalid indices with a warning; return NULL if none remain.
#'
#' @param nm Column names.
#' @param pos One or more column positions.
#' @return Names at valid positions, or NULL.
#' @keywords internal
.col_names_by_pos <- function(nm, pos) {
  pos <- as.integer(pos)
  if (length(pos) == 0) return(NULL)
  ok <- !is.na(pos) & pos >= 1L & pos <= length(nm)
  if (!all(ok)) {
    warning(sprintf("\u5ffd\u7565\u65e0\u6548\u5217\u4f4d\u7f6e %s\uff08\u6709\u6548\u8303\u56f4 1..%d\uff09",
                    paste(pos[!ok], collapse = ", "), length(nm)), call. = FALSE)
  }
  if (!any(ok)) return(NULL)
  nm[pos[ok]]
}

#' Read single YANGXIANG xlsx file
#' @keywords internal
.read_yangxiang_file <- function(file, format_info, projection = NULL) {
  # Use the configured header offset, defaulting to one row.
  hdr_skip <- .format_header_skip(format_info, default = 1)

  # Read the sheet once and derive its column count from the result.
  raw <- data.table::as.data.table(
    readxl::read_xlsx(file, sheet = 1, col_types = "text", skip = hdr_skip)
  )

  weight_time_col <- .get_mapped_col(raw, format_info, "Weight_time")
  if (is.null(weight_time_col)) {
    matches <- intersect(c("\u8fdb\u8bbe\u5907\u65f6\u95f4", "\u8fdb\u5206\u680f\u5668\u65f6\u95f4", "\u79f0\u91cd\u65f6\u95f4", "Weight_time", "weight_time"), names(raw))
    if (length(matches) > 1L) stop("Ambiguous weighing timestamp in ", basename(file))
    if (length(matches)) weight_time_col <- matches[[1L]]
  }
  # Capture the literal timestamp before the legacy fill-down of merged metadata.
  # An undated weight cannot be attributed to a day by carrying a previous clock.
  feeding_day_col <- intersect(c("\u91c7\u98df\u65e5\u671f", "Feed_date", "feed_date"), names(raw))
  if (length(feeding_day_col) > 1L) stop("Ambiguous feed date in ", basename(file))
  weight_col <- .get_mapped_col(raw, format_info, "Weight")
  if (!is.null(weight_col)) data.table::setnames(raw, weight_col, ".yx_weight")
  raw[, source_file := basename(file)]

  # Fill down logic for merged cells
  id_col_name <- .col_names_by_pos(names(raw), format_info$id_col)
  if (is.null(id_col_name)) {
    stop(sprintf("\u65e0\u6cd5\u6309 format \u5b9a\u4f4d ID \u5217\uff08id_col=%s \u8d8a\u754c\uff0c\u6587\u4ef6 %s \u5171 %d \u5217\uff09",
                 paste(format_info$id_col, collapse = ","), basename(file), ncol(raw)), call. = FALSE)
  }
  ids <- trimws(as.character(raw[[id_col_name]]))
  ids[ids == ""] <- NA_character_

  # Fill down ID and date columns
  fill_cols <- .col_names_by_pos(names(raw), c(format_info$character_cols, format_info$date_cols))
  fill_cols <- setdiff(fill_cols, c("age_day", "daily_feed_g", "duration_sec",
                                     "feed_g", "weight_g", "\u5f53\u5929\u8fdb\u5206\u680f\u5668\u6b21\u6570"))

  visit_col <- .get_mapped_col(raw, format_info, "Visit_time")
  end_col <- .get_mapped_col(raw, format_info, "End_time")
  # A blank feeding timestamp may be a merged cell within one animal, but a
  # solitary weighing row and the next animal must never inherit a feeding visit.
  clock_cols <- unique(c(visit_col, end_col, weight_time_col, feeding_day_col))
  ids <- zoo::na.locf(ids, na.rm = FALSE)
  data.table::set(raw, j = id_col_name, value = ids)
  .yx_fill_merged_clocks(raw, clock_cols, ids, file, hdr_skip)
  fill_cols <- setdiff(fill_cols, clock_cols)
  if (!is.null(projection)) fill_cols <- intersect(fill_cols, projection)
  for (col in fill_cols) {
    if (col %in% names(raw)) data.table::set(raw, j = col, value = zoo::na.locf(raw[[col]], na.rm = FALSE))
  }
  raw[, .yx_weight_time := if (is.null(weight_time_col)) NA_character_ else get(weight_time_col)]
  raw[, .yx_feed_date := if (length(feeding_day_col)) get(feeding_day_col) else NA_character_]
  if (is.null(projection)) return(raw)
  headers <- data.table::copy(names(raw))
  .yx_keep_columns(raw, projection)
  list(table = raw, headers = headers)
}

#' Parse datetime with multiple formats
#' @keywords internal
.parse_datetime <- function(x) {
  if (inherits(x, "POSIXct")) return(x)
  if (inherits(x, "Date")) return(as.POSIXct(x, tz = "UTC"))
  # Share text parsing and Excel serial-date fallback with the public date helpers.
  .parse_temporal(x, out = "datetime")
}

#' Recursively find supported tabular data files
#' @keywords internal
.find_tabular_files_recursive <- function(data_path) {
  list.files(
    path = data_path,
    pattern = "\\.(csv|txt|xls|xlsx)$",
    full.names = TRUE,
    recursive = TRUE,
    ignore.case = TRUE
  )
}

#' Read one tabular source file by extension
#'
#' @param file Input file path.
#' @param xlsx_skip Number of rows preceding the Excel header.
#' @param name_repair Name repair applied by readxl to Excel headers
#' @keywords internal
.read_tabular_file <- function(file, xlsx_skip = 2L, name_repair = "unique") {
  file_lower <- tolower(file)
  if (grepl("\\.(xls|xlsx)$", file_lower)) {
    return(data.table::as.data.table(readxl::read_excel(
      file, sheet = 1, na = "", skip = xlsx_skip, .name_repair = name_repair
    )))
  }
  # Read text columns as character to preserve leading zeros and mixed date formats until conversion.
  data.table::fread(
    file,
    header = TRUE,
    stringsAsFactors = FALSE,
    colClasses = "character"
  )

}

#' Read birth info file
#' @keywords internal
.read_birth_info <- function(birth_info_path) {
  file_lower <- tolower(birth_info_path)

  if (grepl("\\.(xls|xlsx)$", file_lower)) {
    birth_dt <- data.table::as.data.table(readxl::read_excel(birth_info_path, sheet = 1))
  } else if (grepl("\\.csv$", file_lower)) {
    birth_dt <- data.table::fread(birth_info_path, keepLeadingZeros = TRUE)
  } else {
    stop("Birth info file must be xls/xlsx/csv", call. = FALSE)
  }

  names(birth_dt) <- tolower(names(birth_dt))

  # A birth information file needs both an ID and a birth date.
  if (ncol(birth_dt) < 2) {
    stop(paste0("\u51fa\u751f\u4fe1\u606f\u6587\u4ef6\u81f3\u5c11\u9700\u8981\u4e24\u5217\uff08ID \u4e0e\u51fa\u751f\u65e5\u671f\uff09: ", basename(birth_info_path)), call. = FALSE)
  }

  id_col <- names(birth_dt)[grepl("id|\u8033\u6807|\u7f16\u53f7", names(birth_dt), ignore.case = TRUE)][1]
  if (is.na(id_col)) id_col <- names(birth_dt)[1]

  birth_col <- names(birth_dt)[grepl("birth|\u51fa\u751f|\u65e5\u671f", names(birth_dt), ignore.case = TRUE)][1]
  if (is.na(birth_col)) birth_col <- names(birth_dt)[2]

  birth_dt <- birth_dt[, c(id_col, birth_col), with = FALSE]
  data.table::setnames(birth_dt, c("ID", "birth_date"))
  birth_dt[, birth_date := ZhenM_safe_to_idate(birth_date)]

  birth_dt[, ID := trimws(as.character(ID))]
  birth_dt <- unique(birth_dt[!is.na(ID) & nzchar(ID)])
  # A lookup must have at most one known birth date per animal.
  known <- birth_dt[!is.na(birth_date)]
  if (anyDuplicated(known$ID)) {
    stop("Conflicting birth dates for the same animal ID.", call. = FALSE)
  }
  known
}

#' Get mapped column name from format metadata
#' @keywords internal
.get_mapped_col <- function(dt, format_info, field_name) {
  safe_col_by_pos <- function(pos) {
    if (is.null(pos) || length(pos) == 0 || is.na(pos) || pos < 1 || pos > ncol(dt)) return(NULL)
    names(dt)[pos]
  }

  fm <- format_info$field_map
  if (!is.null(fm) && !is.null(fm[[field_name]])) {
    mapped <- safe_col_by_pos(fm[[field_name]]$position)
    if (!is.null(mapped)) return(mapped)
  }

  NULL
}

#' Get mapped unit from format metadata
#' @keywords internal
.get_mapped_unit <- function(format_info, field_name) {
  fm <- format_info$field_map
  if (is.null(fm) || is.null(fm[[field_name]])) return(NA_character_)
  fm[[field_name]]$unit
}

#' Safely convert by unit when metadata is available
#' @keywords internal
.convert_by_unit_safe <- function(x, from_unit, to_unit) {
  .convert_by_unit(x, from_unit, to_unit)
}

#' FIRE mass normalization helper (target: g)
#' @keywords internal
.normalize_fire_mass_to_g <- function(x, declared_unit = NA_character_, field_name = "Feed_intake") {
  vals <- suppressWarnings(as.numeric(x))
  unit <- tolower(trimws(ifelse(is.null(declared_unit) || is.na(declared_unit), "", declared_unit)))

  if (unit %in% c("kg", "kilogram", "kilograms")) return(vals * 1000)
  if (unit %in% c("g", "gram", "grams")) return(vals)

  # Preserve the legacy magnitude heuristic for missing or unsupported units.
  magnitude <- abs(vals[is.finite(vals)])
  cutoff <- c(Feed_intake = 20, Weight = 500)[field_name]
  use_kg <- length(magnitude) > 0L && !is.na(cutoff) && stats::median(magnitude) <= cutoff
  unit_label <- if (nzchar(unit)) paste0("'", declared_unit, "'") else "<missing>"
  assumption <- if (use_kg) "treated as kg" else "values kept as g"
  warning(sprintf("FIRE %s unit %s: legacy scale fallback (%s). Declare g or kg in the format JSON.",
                  field_name, unit_label, assumption), call. = FALSE)
  if (use_kg) vals * 1000 else vals
}
