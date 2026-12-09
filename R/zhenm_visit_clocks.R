# Excel may expose a date-only cell as UTC midnight. A fractional day or an
# explicit clock in the source text supplies time-of-day evidence.
.source_has_clock <- function(x) {
  if (inherits(x, "POSIXt")) return(!is.na(x) & as.numeric(x) %% 86400 != 0)
  if (inherits(x, "Date")) return(rep(FALSE, length(x)))
  text <- trimws(as.character(x))
  serial <- suppressWarnings(as.numeric(text))
  !is.na(text) & (grepl("[0-9]{1,2}:[0-9]{2}", text) |
                    (is.finite(serial) & serial > 0 & serial != floor(serial)))
}

.carry_visit_clock <- function(tab, field) {
  if (".zm_start_known" %in% names(tab))
    stop("Reserved internal visit clock column in source.", call. = FALSE)
  observed <- if (length(field)) .source_has_clock(tab[[field]]) else rep(FALSE, nrow(tab))
  data.table::set(tab, j = ".zm_start_known", value = observed)
  tab
}

# Normal files keep their existing schema. The marker is necessary when at
# least one calendar date has been parsed as a synthetic midnight.
.mark_ambiguous_clocks <- function(standard, observed) {
  if (any(!is.na(standard$Visit_time) & !observed)) {
    data.table::set(standard, j = "visit_clock_observed", value = observed)
  }
  standard
}
