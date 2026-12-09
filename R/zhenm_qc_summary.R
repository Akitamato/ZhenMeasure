#' Generate QC summary report
#'
#' @param qc_data Data with QC flags
#' @return Summary data.table
#' @export
ZhenM_generate_qc_summary <- function(qc_data) {
  dt <- data.table::as.data.table(qc_data)

  # Select detailed flag columns and exclude the combined weight and feed flags.
  possible_patterns <- c("^flag_", "^is_outlier_", "^logic_invalid$")
  all_potential_flags <- grep(paste(possible_patterns, collapse = "|"), names(dt), value = TRUE)
  
  exclude_cols <- c("is_outlier_wt", "is_outlier_feed")
  flag_cols <- setdiff(all_potential_flags, exclude_cols)

  if (length(flag_cols) == 0) {
    return(data.table::data.table(
      error_type = character(0),
      count = integer(0),
      percentage = numeric(0),
      severity = character(0)
    ))
  }
  
  n_rows <- nrow(dt)

  summary_list <- lapply(flag_cols, function(col) {
    # Count flagged rows.
    n_flagged <- sum(dt[[col]] == TRUE, na.rm = TRUE)
    # Report zero percent for an empty input.
    pct <- if (n_rows == 0) 0 else n_flagged / n_rows * 100

    # Assign severity by flag name.
    severity <- if (grepl("incomplete|growth_curve_poor|out_of_range", col)) {
      "HIGH"
    } else if (grepl("weight_low|daily_weight_low|feed_too_high", col)) {
      "MEDIUM"
    } else {
      "LOW"
    }

    data.table::data.table(
      error_type = col,
      count = n_flagged,
      percentage = round(pct, 2),
      severity = severity
    )
  })

  result <- data.table::rbindlist(summary_list)
  
  # Sort by the number of affected rows.
  data.table::setorder(result, -count)
  
  result
}
