#' Calculate residual feed intake within a reference cohort
#'
#' Compare animals using their existing whole-window standard phenotypes. This
#' optional analysis fits one model per explicitly mapped cohort.
#'
#' @param result A whole-window result from [run_zhen_measure()], with its
#'   \code{phenotypes}, \code{daily_records} and original \code{config}.
#' @param cohort_map A data frame with \code{animal_id} and \code{cohort_id}.
#'   Use the animal IDs returned in \code{result}, including any source
#'   prefixes. Supply a comparable reference group for each animal.
#' @param method \code{"initial_weight"} (default), or
#'   \code{"metabolic_mid_weight"}.
#' @return A data.table with one row per animal in the phenotypes or map.
#'   Fields include \code{animal_id}, \code{cohort_id}, \code{start_date},
#'   \code{end_date}, \code{n_group}, \code{method},
#'   \code{actual_adfi_g_d}, \code{predicted_adfi_g_d}, \code{rfi_g_d},
#'   and \code{exclusion_reason}. The count \code{n_group} is the number
#'   of animals passing data checks in the cohort, including when a fit
#'   cannot be estimated. It is missing for an unassigned animal.
#' @details
#' Both fits use an intercept and average daily gain in kg/day. The default
#' also uses initial weight in kg. The alternative uses the mean of the
#' actual start and end weights in kg, raised to the power 0.75. The
#' response is the package's processed daily feed intake. The returned
#' observed intake, prediction and residual are in g/day.
#'
#' Both methods use the same animals and existing windows. Every window day
#' needs an explicitly observed, nonnegative and finite feed amount without
#' prediction or imputation. Observed zero is allowed. All weights contributing
#' to the representative start and end weights need measured provenance.
#' Intake corrected using the optional day-level LMM or FCR anchor has no
#' per-day evidence of an unmodified amount and is excluded. The formal
#' endpoints and phenotype values are checked against the matching daily data.
#'
#' An animal needs a single nonblank cohort assignment. Repeated equal
#' assignments collapse to one. Unknown or conflicting metadata, duplicate
#' windows or daily dates, unsuitable windows and quality failures retain
#' a row and a reason. Each cohort needs at least 20 eligible animals and
#' both three-column designs must have full rank and positive residual
#' degrees of freedom. Unestimated predictions and residuals are
#' \code{NA}. A successful row has \code{NA} for its exclusion reason.
#'
#' This is an in-sample phenotype. Comparability of the mapped reference
#' animals, including management and feeding conditions, is supplied by
#' the caller.
#' @export
ZhenM_calc_rfi <- function(result, cohort_map,
                          method = c("initial_weight", "metabolic_mid_weight")) {
  method <- match.arg(method)
  if (!is.list(result) || !is.data.frame(result[["phenotypes"]]) ||
      !is.data.frame(result[["daily_records"]])) {
    stop("result must contain phenotypes and daily_records from a whole-window run.", call. = FALSE)
  }
  if (!is.data.frame(cohort_map) || !all(c("animal_id", "cohort_id") %in% names(cohort_map))) {
    stop("cohort_map must be a data frame with animal_id and cohort_id columns.", call. = FALSE)
  }
  phen <- as.data.frame(result[["phenotypes"]])
  if (any(c("stage_label", "stage_owned_days", "weight_stage", "age_stage", "date_stage") %in% names(phen))) {
    stop("RFI requires whole-window phenotypes. Use stage_mode = NULL.", call. = FALSE)
  }
  p_fields <- c("animal_id", "start_date", "end_date", "test_days",
                "start_weight_g", "end_weight_g", "ADG_g", "ADFI_g")
  if (nrow(phen) && !all(p_fields %in% names(phen))) {
    stop("phenotypes must contain the standard whole-window IDs, dates, weights, ADG_g and ADFI_g.", call. = FALSE)
  }
  ids_phen <- as.character(phen[["animal_id"]])
  ids_map <- as.character(cohort_map[["animal_id"]])
  if (length(ids_map) != nrow(cohort_map) || length(ids_phen) != nrow(phen) ||
      any(.rfi_missing_id(c(ids_phen, ids_map)))) {
    stop("animal_id must be nonmissing and nonblank in phenotypes and cohort_map.", call. = FALSE)
  }
  ids <- union(ids_phen, ids_map)
  output <- data.table::data.table(
    animal_id = ids, cohort_id = rep(NA_character_, length(ids)),
    start_date = as.Date(rep(NA_character_, length(ids))),
    end_date = as.Date(rep(NA_character_, length(ids))),
    n_group = rep(NA_integer_, length(ids)), method = rep(method, length(ids)),
    actual_adfi_g_d = rep(NA_real_, length(ids)),
    predicted_adfi_g_d = rep(NA_real_, length(ids)),
    rfi_g_d = rep(NA_real_, length(ids)),
    exclusion_reason = rep("missing_cohort", length(ids))
  )
  if (!length(ids)) return(output)
  labels <- as.character(cohort_map[["cohort_id"]])
  if (length(labels) != nrow(cohort_map)) stop("cohort_id must be a vector.", call. = FALSE)
  mapped <- !.rfi_missing_id(labels)
  groups <- lapply(split(labels[mapped], ids_map[mapped]), unique)
  assigned <- names(groups)[lengths(groups) == 1L]
  i <- match(assigned, ids)
  if (length(i)) {
    data.table::set(output, i, "cohort_id", unname(vapply(groups[assigned], `[[`, character(1), 1L)))
    data.table::set(output, i, "exclusion_reason", NA_character_)
  }
  i <- match(names(groups)[lengths(groups) > 1L], ids)
  if (length(i)) data.table::set(output, i, "exclusion_reason", "conflicting_cohort")

  p_index <- match(ids, ids_phen)
  duplicate <- ids %in% ids_phen[duplicated(ids_phen)]
  unique_row <- which(!is.na(p_index) & !duplicate)
  if (length(unique_row)) {
    rows <- p_index[unique_row]
    data.table::set(output, unique_row, "start_date", .rfi_as_date(phen[["start_date"]])[rows])
    data.table::set(output, unique_row, "end_date", .rfi_as_date(phen[["end_date"]])[rows])
    adfi <- phen[["ADFI_g"]]
    if (is.numeric(adfi)) {
      value <- as.numeric(adfi[rows])
      value[!is.finite(value) | value < 0] <- NA_real_
      data.table::set(output, unique_row, "actual_adfi_g_d", value)
    }
  }
  .rfi_exclude(output, is.na(p_index), "missing_phenotype")
  .rfi_exclude(output, duplicate, "duplicate_phenotype")

  pending <- which(is.na(output$exclusion_reason))
  if (length(pending)) {
    data.table::set(output, pending, "exclusion_reason",
                    .rfi_quality(result, phen, p_index[pending], output[pending]))
  }
  .rfi_fit_groups(output, phen, p_index, method)
}

.rfi_missing_id <- function(x) {
  is.na(x) | !nzchar(trimws(x))
}

.rfi_as_date <- function(x) {
  if (inherits(x, "Date")) return(as.Date(as.numeric(x), origin = "1970-01-01"))
  if (is.character(x) || is.factor(x)) return(as.Date(as.character(x), format = "%Y-%m-%d"))
  as.Date(rep(NA_character_, length(x)))
}

.rfi_exclude <- function(output, mask, reason) {
  rows <- which(mask & is.na(output$exclusion_reason))
  if (length(rows)) data.table::set(output, rows, "exclusion_reason", reason)
}

.rfi_quality <- function(result, phen, p_index, chosen) {
  fields <- c("test_days", "start_weight_g", "end_weight_g", "ADG_g", "ADFI_g")
  if (!all(vapply(phen[fields], is.numeric, logical(1)))) {
    return(rep("invalid_phenotype", nrow(chosen)))
  }
  values <- lapply(phen[fields], function(x) x[p_index])
  valid <- Reduce(`&`, lapply(values, is.finite)) &
    values$start_weight_g > 0 & values$end_weight_g > 0 & values$ADFI_g >= 0 &
    values$test_days == as.numeric(chosen$end_date - chosen$start_date) + 1 &
    chosen$end_date > chosen$start_date
  .rfi_exclude(chosen, !(valid %in% TRUE), "invalid_phenotype")
  daily <- result[["daily_records"]]
  if (!nrow(daily)) {
    .rfi_exclude(chosen, rep(TRUE, nrow(chosen)), "missing_daily_records")
    return(chosen$exclusion_reason)
  }
  d_fields <- c("animal_id", "record_date", "daily_feed_g", "daily_weight_g")
  if (!all(d_fields %in% names(daily)) ||
      !is.numeric(daily[["daily_feed_g"]]) || !is.numeric(daily[["daily_weight_g"]])) {
    stop("daily_records must have animal_id, record_date, daily_feed_g and daily_weight_g.", call. = FALSE)
  }
  cfg <- ZhenM_merge_config(result[["config"]])
  ns <- cfg$national_standard
  feed_flags <- c("feed_was_observed", "is_imputed_feed")
  if (!all(feed_flags %in% names(daily)) || isTRUE(ns$use_lmm_feed_correction) ||
      isTRUE(ns$use_fcr_anchor) ||
      (!identical(ns$partial_feed_method, "none") && !"partial_added_g" %in% names(daily))) {
    .rfi_exclude(chosen, rep(TRUE, nrow(chosen)), "feed_evidence_unavailable")
    return(chosen$exclusion_reason)
  }
  evidence_columns <- intersect(c("is_imputed_wt", "weight_source", "partial_added_g"), names(daily))
  fields <- c(d_fields, feed_flags, evidence_columns)
  d <- data.table::as.data.table(as.data.frame(daily)[, fields, drop = FALSE])
  data.table::set(d, j = "animal_id", value = as.character(d$animal_id))
  data.table::set(d, j = "record_date", value = .rfi_as_date(d$record_date))
  .rfi_exclude(chosen, !chosen$animal_id %in% d$animal_id, "missing_daily_records")
  .rfi_exclude(chosen, chosen$animal_id %in% d$animal_id[is.na(d$record_date)], "invalid_daily_date")
  use <- which(is.na(chosen$exclusion_reason))
  if (!length(use)) return(chosen$exclusion_reason)

  windows <- data.table::data.table(animal_id = chosen$animal_id[use],
                                     start_date = chosen$start_date[use],
                                     end_date = chosen$end_date[use])
  d <- d[d$animal_id %in% windows$animal_id]
  feed <- .feed_days_in_windows(d, windows, mask = FALSE)
  no_partial <- if ("partial_added_g" %in% names(feed)) {
    is.numeric(feed$partial_added_g) & is.finite(feed$partial_added_g) & feed$partial_added_g == 0
  } else rep(TRUE, nrow(feed))
  data.table::set(feed, j = "rfi_feed_ok",
                  value = .feed_observation_rows(feed) & feed$is_imputed_feed %in% FALSE &
                    is.finite(feed$daily_feed_g) & feed$daily_feed_g >= 0 & no_partial %in% TRUE)
  # Bind data.table's group symbols for R CMD check.
  .N <- .SD <- NULL
  f <- feed[, list(days = .N, duplicate = anyDuplicated(record_date) != 0L,
                    supported = all(.SD[["rfi_feed_ok"]])), by = "animal_id"]
  m <- match(chosen$animal_id, f$animal_id)
  .rfi_exclude(chosen, f$duplicate[m] %in% TRUE, "duplicate_daily_date")
  .rfi_exclude(chosen, is.na(m) | f$days[m] != values$test_days | !(f$supported[m] %in% TRUE),
               "incomplete_feed_window")
  use <- which(is.na(chosen$exclusion_reason))
  if (!length(use)) return(chosen$exclusion_reason)

  d <- d[d$animal_id %in% chosen$animal_id[use]]
  w <- .standard_fcr_days(d, cfg)
  data.table::set(w, j = "rfi_measured", value = .stage_measured_weight(w, "daily_weight_g"))
  ends <- w[, {
    dates <- .SD[["record_date"]]
    left <- dates <= min(dates) + 6
    right <- dates >= max(dates) - 6
    list(supported = all(.SD[["rfi_measured"]][left | right]))
  }, by = "animal_id"]
  m <- match(chosen$animal_id, ends$animal_id)
  .rfi_exclude(chosen, !(ends$supported[m] %in% TRUE), "unmeasured_weight_endpoint")
  use <- which(is.na(chosen$exclusion_reason))
  if (!length(use)) return(chosen$exclusion_reason)

  base <- .calc_base_phenotypes(w[w$animal_id %in% chosen$animal_id[use]], d)
  m <- match(chosen$animal_id[use], base$animal_id)
  equal <- base$start_date[m] == chosen$start_date[use] &
    base$end_date[m] == chosen$end_date[use]
  for (field in names(values)) {
    reference <- base[[field]][m]
    equal <- equal & is.finite(reference) &
      abs(reference - values[[field]][use]) <= 1e-7 + 1e-12 * abs(reference)
  }
  i <- use[!(equal %in% TRUE)]
  if (length(i)) data.table::set(chosen, i, "exclusion_reason", "whole_window_mismatch")
  chosen$exclusion_reason
}

.rfi_fit_groups <- function(output, phen, p_index, method) {
  group_rows <- split(seq_len(nrow(output)), output$cohort_id)
  for (rows in group_rows) {
    fit_rows <- rows[is.na(output$exclusion_reason[rows])]
    n <- length(fit_rows)
    data.table::set(output, rows, "n_group", n)
    if (n < 20L) {
      if (n) data.table::set(output, fit_rows, "exclusion_reason", "insufficient_cohort")
      next
    }
    i <- p_index[fit_rows]
    adg <- phen[["ADG_g"]][i] / 1000
    start <- phen[["start_weight_g"]][i] / 1000
    end <- phen[["end_weight_g"]][i] / 1000
    actual <- output$actual_adfi_g_d[fit_rows]
    designs <- list(initial_weight = cbind(1, adg, start),
                    metabolic_mid_weight = cbind(1, adg, ((start + end) / 2)^0.75))
    fits <- lapply(designs, function(x) tryCatch(stats::lm.fit(x, actual), error = function(e) NULL))
    if (any(vapply(fits, is.null, logical(1)))) {
      data.table::set(output, fit_rows, "exclusion_reason", "model_fit_failed")
      next
    }
    full_rank <- vapply(fits, function(fit) fit$rank == 3L && fit$df.residual > 0L, logical(1))
    if (!all(full_rank)) {
      data.table::set(output, fit_rows, "exclusion_reason", "rank_deficient_cohort")
      next
    }
    if (any(vapply(fits, function(fit) any(!is.finite(fit$fitted.values)), logical(1)))) {
      data.table::set(output, fit_rows, "exclusion_reason", "model_fit_failed")
      next
    }
    predicted <- fits[[method]]$fitted.values
    data.table::set(output, fit_rows, "predicted_adfi_g_d", predicted)
    data.table::set(output, fit_rows, "rfi_g_d", actual - predicted)
  }
  output
}
