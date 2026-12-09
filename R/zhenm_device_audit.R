# Source identity enters output keys after QC so the existing pig-ID checks
# continue to operate on the reported identifier.
.confirmed_device_input <- function(records) {
  scope <- attr(records, "source_scope", exact = TRUE)
  if (is.null(scope) || length(scope) != 1L || is.na(scope)) {
    stop("Supply source_scope for one verified farm or batch in the format JSON.", call. = FALSE)
  }
  evidence <- data.table::copy(records)
  evidence[, c("DFI", "AGE") := NULL]
  evidence[, analysis_animal_id := ifelse(is.na(ID), NA_character_, paste0(scope, "::", ID))]
  balance <- evidence[, .(
    records = .N, animals = data.table::uniqueN(ID, na.rm = TRUE),
    known_feed_rows = sum(is.finite(Feed_intake)),
    zero_feed_rows = sum(Feed_intake == 0, na.rm = TRUE),
    reported_feed_g = .sum_known_feed(Feed_intake),
    missing_weight_rows = sum(is.na(Weight)),
    missing_clock_rows = sum(is.na(Visit_time) | is.na(End_time))
  ), keyby = .(source_scope, input_status)]
  columns <- c("ID", "AGE", "DFI", "Visit_time", "End_time", "Duration",
               "Feed_intake", "Weight", "Location", "record_date",
               "input_workbook", "input_sheet", "input_data_row")
  visit <- records[input_status == "confirmed_visit", ..columns]
  weight_only <- records[input_status == "unconfirmed_zero_duration_positive_feed" &
    is.finite(Weight) & Weight > 0, ..columns]
  weight_only[, c("DFI", "Feed_intake", "Duration", "Visit_time", "End_time") :=
    list(NA_real_, NA_real_, NA_real_, as.POSIXct(NA, tz = "UTC"), as.POSIXct(NA, tz = "UTC"))]
  visit[, is_weight_only := FALSE]
  weight_only[, is_weight_only := TRUE]
  confirmed <- data.table::rbindlist(list(visit, weight_only))
  data.table::setorderv(confirmed, c("input_workbook", "input_sheet", "input_data_row"))
  data.table::setattr(confirmed, "data_type", attr(records, "data_type", exact = TRUE))
  confirmed[is_weight_only == FALSE, DFI := .sum_known_feed(Feed_intake), by = .(ID, record_date)]
  list(confirmed = confirmed, evidence = evidence, balance = balance, scope = scope)
}

.device_pipeline_count <- function(dt, stage, id, feed) {
  g <- dt[[feed]]
  data.table::data.table(stage = stage, rows = nrow(dt),
    animals = data.table::uniqueN(dt[[id]], na.rm = TRUE),
    finite_feed_rows = sum(is.finite(g)), zero_feed_rows = sum(g == 0, na.rm = TRUE),
    known_feed_g = if (is.null(g)) NA_real_ else .sum_known_feed(g))
}

.keep_stage_ledgers <- function(result) {
  for (name in c("stage_feed_ledger", "stage_feed_account", "stage_qc_feed_account", "stage_qc_detail")) {
    table <- attr(result$phenotypes, name, exact = TRUE)
    if (!is.null(table)) result[[name]] <- table
  }
  result
}

.scope_device_output <- function(result, scope, evidence, balance, steps) {
  namespaced <- c("corrected_records", "daily_records", "raw_daily", "phenotypes",
                  "weight_gap_audit", "stage_feed_ledger", "stage_feed_account",
                  "stage_qc_feed_account", "stage_qc_detail")
  for (name in intersect(namespaced, names(result))) {
    tab <- data.table::copy(result[[name]])
    if (!"animal_id" %in% names(tab)) next
    tab[, source_animal_id := as.character(animal_id)]
    tab[, source_scope := rep(scope, .N)]
    tab[, animal_id := ifelse(is.na(source_animal_id), NA_character_, paste0(scope, "::", source_animal_id))]
    result[[name]] <- tab
  }
  for (name in intersect(c("qc_summary", "qc_overall_summary", "partial_feed_summary"), names(result))) {
    if (is.null(result[[name]])) next
    result[[name]] <- data.table::copy(result[[name]])
    result[[name]][, source_scope := rep(scope, .N)]
  }
  # Attributes and tabular exports must carry the same identifiers.
  for (name in intersect(c("stage_feed_ledger", "stage_feed_account", "stage_qc_feed_account", "stage_qc_detail"), names(result))) {
    data.table::setattr(result$phenotypes, name, result[[name]])
  }
  result$input_evidence <- evidence
  result$input_balance <- balance
  result$pipeline_steps <- data.table::rbindlist(steps)
  result$pipeline_steps[, source_scope := scope]
  result
}
