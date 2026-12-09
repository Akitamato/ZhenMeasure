ZhenM_apply_bio_constraints <- function(final_pheno,
                                      data_type = NULL,
                                      yx_fcr_min = 2.0,
                                      yx_fcr_max = 3.2) {
  pheno_cols <- setdiff(names(final_pheno), "animal_id")
  adg_cols <- pheno_cols[grepl("ADG$", pheno_cols)]
  for (adg_col in adg_cols) {
    bad_idx <- which(!is.na(final_pheno[[adg_col]]) & final_pheno[[adg_col]] < 0)
    if (length(bad_idx) > 0) final_pheno[bad_idx, (adg_col) := NA_real_]
  }

  fcr_cols <- pheno_cols[grepl("FCR$", pheno_cols)]
  for (fcr_col in fcr_cols) {
    bad_idx <- which(!is.na(final_pheno[[fcr_col]]) & final_pheno[[fcr_col]] != 0 & final_pheno[[fcr_col]] < 1)
    if (length(bad_idx) > 0) {
      adg_col <- sub("FCR$", "ADG", fcr_col)
      adfi_col <- sub("FCR$", "ADFI", fcr_col)
      final_pheno[bad_idx, (fcr_col) := NA_real_]
      if (adg_col %in% names(final_pheno)) final_pheno[bad_idx, (adg_col) := NA_real_]
      if (adfi_col %in% names(final_pheno)) final_pheno[bad_idx, (adfi_col) := NA_real_]
    }

    if (!is.null(data_type) && identical(toupper(data_type), "YANGXIANG")) {
      bad_yx_idx <- which(!is.na(final_pheno[[fcr_col]]) & final_pheno[[fcr_col]] != 0 & (final_pheno[[fcr_col]] < yx_fcr_min | final_pheno[[fcr_col]] > yx_fcr_max))
      if (length(bad_yx_idx) > 0) {
        adg_col <- sub("FCR$", "ADG", fcr_col)
        adfi_col <- sub("FCR$", "ADFI", fcr_col)
        final_pheno[bad_yx_idx, (fcr_col) := NA_real_]
        if (adg_col %in% names(final_pheno)) final_pheno[bad_yx_idx, (adg_col) := NA_real_]
        if (adfi_col %in% names(final_pheno)) final_pheno[bad_yx_idx, (adfi_col) := NA_real_]
      }
    }
  }

  final_pheno
}

ZhenM_resolve_stage_ranges <- function(stage_mode, target_weight_stages, target_age_stages, daily_records) {
  if (identical(stage_mode, "weight")) {
    if (isFALSE(target_weight_stages)) {
      # Avoid constructing a stage from infinite bounds when every weight is missing.
      if (all(is.na(daily_records$median_weight_g))) return(list())
      min_wt <- min(daily_records$median_weight_g, na.rm = TRUE)
      max_wt <- max(daily_records$median_weight_g, na.rm = TRUE)
      return(stats::setNames(list(c(min_wt, max_wt)), paste0(round(min_wt / 1000), "-", round(max_wt / 1000), "kg")))
    }
    if (identical(target_weight_stages, "YANGXIANG")) {
      return(list("30-100kg" = c(30000, 100000), "30-115kg" = c(30000, 115000), "30-120kg" = c(30000, 120000)))
    }
    if (is.list(target_weight_stages)) return(target_weight_stages)
    stop("When stage_mode=weight, target_weight_stages must be FALSE, 'YANGXIANG', or a list.", call. = FALSE)
  }

  if (is.null(target_age_stages)) {
    stop("target_age_stages must be provided when stage_mode=age.", call. = FALSE)
  }
  if (is.list(target_age_stages)) return(target_age_stages)
  stop("target_age_stages must be a list, for example list('70-120d'=c(70,120)).", call. = FALSE)
}

#' Calculate stage-level phenotypes (stage-based interface)
#'
#' @param daily_records Daily-level data.
#' @param stage_mode Stage mode. Supported values are weight and age.
#' @param target_weight_stages Use a named list of weight ranges in grams, for example
#'   list(light = c(30000, 60000), heavy = c(60000, 90000)).
#'   Alternatively, use the overlapping YANGXIANG preset or FALSE for all nonmissing median_weight_g values, regardless of their source.
#' @param target_age_stages Named list of age ranges in days. For non-overlapping ranges, shared
#'   boundaries belong to the later stage. Unshared ends and single or
#'   overlapping observation windows retain their inclusive bounds. Feed is
#'   summed from the selected age records.
#' @param target_phenotype Target phenotype set.
#' @param data_type Device type for extra biological constraints.
#' @return A phenotype table keyed by animal_id.
#' @export
ZhenM_calc_phenotypes_stage <- function(
    daily_records,
    stage_mode = c("weight", "age"),
    target_weight_stages = "YANGXIANG",
    target_age_stages = NULL,
    target_phenotype = "ALL",
    data_type = NULL,
    config = NULL) {
  cfg <- ZhenM_merge_config(config, qc_method="national_standard")
  dt <- data.table::as.data.table(data.table::copy(daily_records))
  stage_mode <- match.arg(stage_mode)
  if (is.character(target_phenotype) && length(target_phenotype) == 1 && target_phenotype == "ALL") {
    target_phenotype <- c("ALL")
  }

  required_cols <- c("animal_id", "record_date", "daily_feed_g", "median_weight_g")
  missing_cols <- setdiff(required_cols, names(dt))
  if (length(missing_cols) > 0) stop(paste0("Missing required fields for phenotype calculation: ", paste(missing_cols, collapse = ", ")), call. = FALSE)

  if (!"age_day" %in% names(dt)) dt[, age_day := NA_real_]
  if (!"measurement_day" %in% names(dt)) dt[, measurement_day := NA_real_]

  # Prefer age_day, then measurement_day, then elapsed calendar days for the time axis.

  stages <- ZhenM_resolve_stage_ranges(stage_mode, target_weight_stages, target_age_stages, dt)
  additive <- identical(stage_mode, "weight") && is.list(target_weight_stages) &&
    .is_weight_partition(stages)
  if (additive) {
    dt <- unique(dt)
    ledger <- .partition_weight_feed(dt, .weight_stage_windows(dt), stages, "median_weight_g")
  }
  age_open_upper <- if (identical(stage_mode, "age")) .time_stage_open_upper(stages)
  phenotype_list <- list()

  for (stage_name in names(stages)) {
    range_vals <- stages[[stage_name]]
    if (identical(stage_mode, "weight")) {
      stage_data <- if (additive) {
        ledger[.stage_owner == stage_name & !is.na(.stage_anchor)]
      } else if (isFALSE(target_weight_stages)) {
        dt[!is.na(median_weight_g)]
      } else {
        dt[median_weight_g >= range_vals[1] & median_weight_g < range_vals[2]]
      }
      min_days_required <- ceiling((range_vals[2] - range_vals[1]) / 10000)
    } else {
      stage_data <- dt[.time_stage_contains(age_day, range_vals, age_open_upper[[stage_name]])]
      min_days_required <- max(7, ceiling((range_vals[2] - range_vals[1] + 1) * 0.2))
    }

    id_stage_days <- stage_data[, .(n_days_in_stage = data.table::uniqueN(record_date)), by = animal_id]
    valid_ids <- id_stage_days[n_days_in_stage >= min_days_required, animal_id]
    stage_data <- stage_data[animal_id %in% valid_ids]
    if (nrow(stage_data) == 0) next

    if (additive) {
      feed_days <- ledger[.stage_owner == stage_name & animal_id %in% valid_ids]
    } else {
      stage_data <- .mask_unobserved_feed(stage_data)
      stage_limits <- .weight_stage_windows(stage_data)
      # An age window can omit rows inside the calendar span (e.g., unknown age).
      feed_source <- if (identical(stage_mode, "age")) stage_data else dt
      feed_source <- unique(feed_source[, .(animal_id, record_date, daily_feed_g, median_weight_g, age_day, measurement_day,
                                   feed_was_observed = .feed_observation_rows(.SD))])
      feed_days <- .feed_days_in_windows(feed_source, stage_limits)
    }
    feed_means <- feed_days[, .(stage_adfi = if (all(is.na(daily_feed_g))) NA_real_ else mean(daily_feed_g, na.rm = TRUE),
                                stage_tfi = .sum_known_feed(daily_feed_g)), by = animal_id]
    stage_data[feed_means, on = "animal_id", `:=`(stage_adfi = i.stage_adfi, stage_tfi = i.stage_tfi)]
    res <- stage_data[order(record_date), {
      out <- list()
      daily_recs <- unique(.SD[, .(record_date, daily_feed_g, median_weight_g, age_day, measurement_day)])
      # Return NA for a stage without usable feed.
      val_adfi <- stage_adfi[1]
      start_wt <- daily_recs$median_weight_g[1]
      end_wt <- data.table::last(daily_recs$median_weight_g)
      ends <- c(1L, nrow(daily_recs))
      axis_values <- if (!anyNA(daily_recs$age_day[ends])) {
        daily_recs$age_day
      } else if (!anyNA(daily_recs$measurement_day[ends])) {
        daily_recs$measurement_day
      } else {
        as.numeric(daily_recs$record_date - daily_recs$record_date[1])
      }
      axis_start <- axis_values[1]
      axis_end <- axis_values[length(axis_values)]
      axis_diff <- axis_end - axis_start
      wt_diff <- end_wt - start_wt
      val_adg <- if (!is.na(axis_diff) && axis_diff > 0) wt_diff / axis_diff else NA_real_
      if (!is.na(val_adg) && val_adg < 0) val_adg <- NA_real_
      val_tfi <- stage_tfi[1]
      val_fcr <- NA_real_
      if (!is.na(val_adg) && val_adg > 0 && !is.na(val_adfi)) {
        wt_gain_kg <- (end_wt - start_wt) / 1000
        tfi_kg <- val_tfi / 1000
        if (!is.na(wt_gain_kg) && wt_gain_kg > 0) val_fcr <- tfi_kg / wt_gain_kg
      }

      if ("ALL" %in% target_phenotype || "ADFI" %in% target_phenotype) out$ADFI <- val_adfi
      if ("ALL" %in% target_phenotype || "ADG" %in% target_phenotype) out$ADG <- val_adg
      if ("ALL" %in% target_phenotype || "FCR" %in% target_phenotype) out$FCR <- val_fcr
      out
    }, by = animal_id]

    if (nrow(res) > 0) {
      evidence <- data.table::copy(stage_data)
      evidence[, daily_weight_g := median_weight_g]
      data.table::setattr(evidence,"weight_gap_audit",attr(daily_records,"weight_gap_audit",exact=TRUE))
      res <- .annotate_weight_support(res,evidence,"legacy",cfg)
      data.table::setnames(res, old = names(res)[-1], new = paste0(stage_name, "_", names(res)[-1]))
      phenotype_list[[stage_name]] <- res
    }
  }

  if (length(phenotype_list) > 0) {
    final_pheno <- Reduce(function(x, y) merge(x, y, by = "animal_id", all = TRUE), phenotype_list)
  } else {
    final_pheno <- data.table::data.table(animal_id = unique(dt$animal_id))
  }

  if (("ALL" %in% target_phenotype || "AGE" %in% target_phenotype) && identical(stage_mode, "weight") && any(!is.na(dt$age_day))) {
    target_weights <- if (identical(target_weight_stages, "YANGXIANG")) {
      c(100000, 115000, 120000)
    } else if (is.list(target_weight_stages)) {
      unlist(lapply(target_weight_stages, function(x) x[2]))
    } else {
      numeric(0)
    }

    if (length(target_weights) > 0) {
      daily_wt <- dt[!is.na(median_weight_g), .(med_wt = as.numeric(stats::median(median_weight_g, na.rm = TRUE)), age = as.numeric(stats::median(age_day, na.rm = TRUE))), by = .(animal_id, record_date)]
      data.table::setorder(daily_wt, animal_id, record_date)
      age_res <- daily_wt[, {
        out <- list()
        for (target_weight in target_weights) {
          hit_index <- which(med_wt >= target_weight)[1]
          out[[paste0(round(target_weight / 1000), "kg_AGE")]] <- if (!is.na(hit_index)) age[hit_index] else NA_real_
        }
        out
      }, by = animal_id]
      final_pheno <- merge(final_pheno, age_res, by = "animal_id", all = TRUE)
    }
  }

  final_pheno <- ZhenM_apply_bio_constraints(data.table::as.data.table(final_pheno), data_type = data_type)
  if (additive) final_pheno <- .attach_weight_feed_account(final_pheno, ledger)
  final_pheno
}
