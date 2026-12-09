# STANDARD uses the same event parser for every source.
.standard_file_pattern <- "[.](csv|tsv|txt|xlsx|xls)$"

.standard_directory_files <- function(path, exclude) {
  filenames <- list.files(path, pattern = .standard_file_pattern, ignore.case = TRUE)
  # Sort UTF-8 names directly, without sorting their potentially non-ASCII parent path.
  sort_keys <- enc2utf8(filenames)
  Encoding(sort_keys) <- "bytes"
  files <- file.path(path, filenames[order(sort_keys, method = "radix")])
  stems <- tolower(tools::file_path_sans_ext(basename(files)))
  exports <- c("phenotypes", "feeding_phenotypes", "daily_records", "raw_daily", "corrected_records",
    "qc_summary", "qc_flags", "qc_overall_summary", "weight_gap_audit", "partial_feed_summary",
    "input_evidence", "input_balance", "pipeline_steps", "stage_feed_ledger",
    "stage_feed_account", "stage_qc_feed_account", "stage_qc_detail")
  birth <- grepl("^(birth([_. -]?(info|date|dates|data|table|records))?|birthdays?|\u51fa\u751f(\u65e5\u671f|\u4fe1\u606f)?(\u8868)?|\u751f(\u65e5|\u65e5\u8868))$", stems)
  files <- files[file.exists(files) & !dir.exists(files) &
                   !startsWith(basename(files), "~$") & !birth & !stems %in% exports]
  excluded <- normalizePath(as.character(exclude), winslash = "/", mustWork = FALSE)
  files[!normalizePath(files, winslash = "/", mustWork = FALSE) %in% excluded]
}

.standard_excel_columns <- function(cells, fields) {
  # readxl supplies typed worksheet dates in UTC. These are wall clocks, so
  # preserve the displayed calendar and let the event parser apply station tz.
  clocks <- c("start_time", "end_time", "weight_time")
  excel_epoch <- c("1899-12-30", "1899-12-31", "1904-01-01")
  as_text <- function(value, field) {
    if (!length(value) || is.na(value)) return(NA_character_)
    if (inherits(value, "POSIXt")) {
      day <- format(value, "%Y-%m-%d", tz = "UTC")
      if (field == "record_date" && format(value, "%H:%M:%OS6", tz = "UTC") == "00:00:00.000000") return(day)
      if (field %in% clocks && day %in% excel_epoch) return(format(value, "%H:%M:%OS6", tz = "UTC"))
      return(format(value, "%Y-%m-%d %H:%M:%OS6", tz = "UTC"))
    }
    if (is.numeric(value)) {
      if (field %in% c("animal_id", "visit_id") && is.finite(value) && value == trunc(value)) {
        return(sprintf("%.0f", value))
      }
      return(sprintf("%.17g", value))
    }
    as.character(value)
  }
  numeric_ids <- list()
  columns <- lapply(seq_along(fields), function(i) {
    name <- fields[[i]]
    values <- cells[[i]][-1L]
    if (!is.na(name) && name %in% c("animal_id", "visit_id")) {
      numeric_ids[[name]] <<- which(vapply(values, function(x) is.numeric(x) && !is.na(x), logical(1)))
    }
    vapply(values, as_text, character(1), field = if (is.na(name)) "" else name)
  })
  table <- data.table::as.data.table(columns)
  data.table::setnames(table, fields)
  list(table = table, numeric_ids = numeric_ids)
}

.read_standard_excel <- function(file) {
  sheets <- readxl::excel_sheets(file)
  read_sheet <- function(sheet, range) {
    readxl::read_excel(file, sheet = sheet, range = range, col_names = FALSE,
                      col_types = "list", trim_ws = FALSE, .name_repair = "minimal")
  }
  header_range <- readxl::cell_limits(c(1L, 1L), c(1L, NA_integer_))
  headers <- lapply(sheets, function(sheet) {
    header <- read_sheet(sheet, header_range)
    vapply(header, function(x) {
      if (!length(x) || is.na(x[[1L]])) "" else as.character(x[[1L]])
    }, character(1), USE.NAMES = FALSE)
  })
  names(headers) <- sheets
  measures <- c("feed_g", "feed_kg", "weight_g", "weight_kg")
  visit_header <- function(x) "animal_id" %in% x && any(x %in% measures)
  candidates <- sheets[vapply(headers, visit_header, logical(1))]
  if (length(candidates) > 1L) {
    # Header-only templates do not make an otherwise single data sheet ambiguous.
    has_rows <- vapply(candidates, function(sheet) {
      probe <- readxl::read_excel(file, sheet = sheet, skip = 1L, col_names = FALSE,
                                  n_max = 1L, col_types = "text", trim_ws = FALSE,
                                  .name_repair = "minimal")
      nrow(probe) > 0L && any(!is.na(unlist(probe, use.names = FALSE)))
    }, logical(1))
    if (sum(has_rows) == 1L) candidates <- candidates[has_rows]
  }
  if (!length(candidates)) {
    birth <- vapply(headers, function(x) all(c("animal_id", "birth_date") %in% x), logical(1))
    if (any(birth)) return(list(kind = "birth", sheet = sheets[which(birth)[1L]]))
    # Pass an unambiguous malformed header to the ordinary validator, so it
    # can name missing columns. Do not accept a later row as the header.
    recognizable <- vapply(headers, function(x) any(x %in% c("animal_id", measures)), logical(1))
    candidates <- sheets[recognizable]
  }
  if (length(candidates) != 1L) {
    listed <- if (length(candidates)) candidates else sheets
    stop("Workbook sheets: ", paste(shQuote(listed), collapse = ", "),
         ". Put the STANDARD column names on row 1 and keep one data sheet per workbook; ",
         "save separate data sheets as separate input files.", call. = FALSE)
  }
  sheet <- candidates[[1L]]
  cells <- read_sheet(sheet, readxl::cell_limits(c(1L, 1L), c(NA_integer_, NA_integer_)))
  fields <- vapply(cells, function(x) {
    if (!length(x) || is.na(x[[1L]])) "" else as.character(x[[1L]])
  }, character(1), USE.NAMES = FALSE)
  if (any(!nzchar(fields)) || anyDuplicated(fields)) {
    duplicated_fields <- unique(fields[duplicated(fields)])
    missing <- which(!nzchar(fields))
    details <- c(if (length(missing)) paste("blank header at column", missing),
                 if (length(duplicated_fields)) paste("repeated header", shQuote(duplicated_fields)))
    stop("Sheet ", shQuote(sheet), " has invalid row-1 column names: ", paste(details, collapse = ", "),
         ".", call. = FALSE)
  }
  result <- .standard_excel_columns(cells, fields)
  c(list(kind = "visits", sheet = sheet), result)
}

.read_standard_file <- function(file) {
  tryCatch({
    if (grepl("[.]xlsx?$", file, ignore.case = TRUE)) {
      return(.read_standard_excel(file))
    }
    table <- .read_standard_text(file)
    if ("birth_date" %in% names(table) && !any(c("feed_g", "weight_g", "feed_kg", "weight_kg") %in% names(table))) {
      return(list(kind = "birth", sheet = NA_character_))
    }
    list(kind = "visits", sheet = NA_character_, table = table, numeric_ids = list())
  }, error = function(e) {
    stop("File ", shQuote(file), ": ", conditionMessage(e), call. = FALSE)
  })
}

.standard_read_inputs <- function(path, birth_info_path, exclude, threads) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("Supply one STANDARD input file or directory.", call. = FALSE)
  }
  directory <- dir.exists(path)
  if (directory) {
    files <- .standard_directory_files(path, c(birth_info_path, exclude))
  } else {
    if (!file.exists(path) || !grepl(.standard_file_pattern, path, ignore.case = TRUE)) {
      stop("Supply one existing .csv, .tsv, .txt, .xlsx or .xls file, or a STANDARD directory.", call. = FALSE)
    }
    files <- path
  }
  if (!length(files)) stop("No eligible STANDARD visit files in ", shQuote(path), ".", call. = FALSE)
  chunks <- list()
  batch_tables <- list()
  parts <- vector("list", length(files))
  headers <- NULL
  first_file <- NULL
  unit <- NULL
  collect <- function(item, file, i) {
    if (identical(item$kind, "birth")) {
      if (!directory) stop("File ", shQuote(file), " is a birth table; give it as birth_info_path.", call. = FALSE)
      return(invisible(NULL))
    }
    table <- item$table
    fields <- names(table)
    grams <- intersect(fields, c("feed_g", "weight_g"))
    kilos <- intersect(fields, c("feed_kg", "weight_kg"))
    label <- if (is.na(item$sheet)) file else paste(file, sprintf("[sheet %s]", shQuote(item$sheet)))
    if (directory) {
      if (anyDuplicated(fields)) {
        stop("File ", shQuote(label), " has repeated columns: ",
             paste(unique(fields[duplicated(fields)]), collapse = ", "), ".", call. = FALSE)
      }
      if (length(grams) && length(kilos)) {
        stop("File ", shQuote(label), " mixes gram and kilogram columns: ",
             paste(c(grams, kilos), collapse = ", "), ".", call. = FALSE)
      }
      current <- if (length(kilos)) "kg" else if (length(grams)) "g" else NA_character_
      if (is.null(headers)) {
        headers <<- fields
        first_file <<- label
        unit <<- current
      } else {
        if (!is.na(unit) && !is.na(current) && !identical(current, unit)) {
          stop("File ", shQuote(label), " uses ", current, " columns (", paste(c(grams, kilos), collapse = ", "),
               "); ", shQuote(first_file), " uses ", unit, ". Use one mass unit throughout the directory.", call. = FALSE)
        }
        missing <- setdiff(headers, fields)
        extra <- setdiff(fields, headers)
        if (length(missing) || length(extra)) {
          stop("File ", shQuote(label), " columns differ from ", shQuote(first_file), ". Missing: ",
               if (length(missing)) paste(missing, collapse = ", ") else "none", ". Extra: ",
               if (length(extra)) paste(extra, collapse = ", ") else "none", ".", call. = FALSE)
        }
      }
      data.table::setcolorder(table, headers)
    }
    parts[[i]] <<- list(file = file, sheet = item$sheet, source = label, rows = nrow(table),
                        numeric_ids = item$numeric_ids)
    batch_tables[[length(batch_tables) + 1L]] <<- table
    invisible(NULL)
  }
  combine <- function(batch) {
    if (length(batch_tables)) {
      chunks[[length(chunks) + 1L]] <<- if (length(batch_tables) == 1L) batch_tables[[1L]] else {
        data.table::rbindlist(batch_tables, use.names = TRUE)
      }
      batch_tables <<- list()
    }
    0L
  }
  timing <- .read_ordered_files(files, threads, .read_standard_file, collect,
                                args = function() list(), finish = combine)
  parts <- Filter(Negate(is.null), parts)
  if (!length(parts)) stop("No eligible STANDARD visit files in ", shQuote(path), ".", call. = FALSE)
  table <- if (length(chunks) == 1L) chunks[[1L]] else data.table::rbindlist(chunks, use.names = TRUE)
  list(table = table, parts = parts, directory = directory, timing = timing)
}
