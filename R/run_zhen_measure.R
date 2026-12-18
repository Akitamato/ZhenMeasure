#' ZhenMeasure V1.0.0 pipeline
#'
#' Entry point using national standard QC method.
#'
#' @param data_path Device input directory, or one STANDARD CSV, TSV, TXT, XLSX or XLS file or directory.
#' @param data_type "YANGXIANG", "NEDAP", "FIRE", "BOSI", "ZHONGLIANG", or "STANDARD".
#' @param format_path Device format JSON. Omit for STANDARD.
#' @param birth_info_path Device birth info file, or optional STANDARD delimited birth table.
#' @param qc_method QC method: "national_standard" (the only supported method since V1.0.0)
#' @param phenotype_method Phenotype calculation method: "standard_fcr", "report", "monitor", "research".
#'   A non-NULL argument takes precedence over a non-NULL config$phenotype_method.
#'   If neither is supplied, the method is "standard_fcr". Conflicting supplied
#'   values warn and use the argument. A complete configuration containing the
#'   default method counts as supplying that value. The result config and run
#'   log record the method actually used.
#' @param stage_mode Data partitioning mode (optional): NULL (no partitioning), "weight", "age", or "date"
#' @param target_weight_stages For stage_mode="weight": weight ranges in kg (e.g., c(30, 60, 90, 120) or "YANGXIANG")
#' @param target_age_stages Age ranges in days. Shared boundaries of consecutive stages belong to the
#'   later stage. A single stage and the last stage include their upper
#'   boundary.
#' @param target_date_stages Date ranges. Shared boundaries of consecutive stages belong to the later
#'   stage. A single stage and the last stage include their upper boundary.
#' @param output_dir Output directory path
#' @param config Optional configuration list. Set days_to_weight to a list
#'   with enabled = TRUE and optional arguments for ZhenM_calc_days_to_weight
#'   to join full-trajectory target ages to each animal's phenotype rows.
#' @param keep_ids Path to a text file containing original animal IDs to keep
#'   (one per line, including leading zeros). Default is NULL (keep all).
#' @param growth_curve Generate individual growth curves
#' @param growth_curve_test Generate combined growth curve
#' @param log_file Optional log file path. If provided, all messages and warnings
#'   during the run are appended to this file.
#' @param feeding_traits Optional whole-window feeding phenotypes. NULL skips them
#'   (default). Use "all" or any combination of "meals", "visits" and "resilience".
#'   The selected values are returned in feeding_phenotypes, one row per animal
#'   with the start and end dates of its phenotype window. Unavailable values are
#'   NA. With output_dir, this table is also written to feeding_phenotypes.csv.
#' @param cohort_map Optional data frame with animal_id (matching the output IDs)
#'   and cohort_id for the two cohort-relative resilience traits. Without it,
#'   these two traits are NA. Used only when resilience is selected.
#' @param threads Positive integer total CPU budget, default 1. The available CPU allocation
#'   can reduce the effective budget. A single file is read in the main process
#'   with one thread. In multi-file mode, one thread is reserved for the main
#'   process, which also reads files. Each additional reader uses one thread.
#'   Files are combined in
#'   their original order.
#'   The main process and native libraries use one thread throughout this
#'   workflow; file reads and weight QC use the parallel budget in separate stages.
#'   Weight QC uses parallel fits only when at least 50 animals each have
#'   10 or more nonmissing weight records after the absolute weight limits are applied.
#'   This count is taken before the final test weight range filter.
#'   A legacy
#'   \code{config$dt_threads} value cannot raise this main-process limit. All five
#'   device formats support multi-file reading. The caller's thread
#'   settings are restored when the function exits.
#' @param data In-memory STANDARD data frame; omit data_path and format_path.
#'   Set \code{config$standard_input_tz} for the station calendar (default UTC).
#' @section Corrected visit records:
#' \code{corrected_records} and \code{corrected_records.csv} include four visit
#' audit fields. \code{raw_feed_g} is the standardized visit amount in grams
#' before value masking and record-level correction. \code{feed_counted_g}
#' is the amount available to the initial daily sum after record correction
#' and the day-wide visit-range check. Zero distinguishes a measured zero
#' or a recorded amount explicitly set to zero. Missing denotes unavailable
#' intake, an unconfirmed zero, a noncontributing weight-only row or a day
#' rejected by the visit-range check. \code{feed_day_range_rejected} identifies
#' that day-wide check. \code{feed_record_action} records the visit reason,
#' including \code{observed_zero}, \code{missing_or_nonfinite}, zeroing by
#' rule, \code{rate_cap}, \code{p99_cap} and \code{rate_then_p99_cap}. The
#' combined code requires both rules to lower the value in that order.
#' The legacy cleaned \code{feed_g} remains available. The carried import-time
#' day total is now \code{imported_daily_feed_g}. It repeats on visits with
#' the same source total and can include records later removed at QC. Read
#' \code{daily_records} for analysis-day intake after daily QC, daily model
#' adjustments and imputation. The visit export covers the rows retained by
#' its existing cleaning and animal filters.
#' @return List with processed data and phenotypes. STANDARD also returns standard_input diagnostics.
#' @export
run_zhen_measure <- function(data_path = NULL, data_type = NULL, format_path = NULL,
                       birth_info_path = NULL,
                       qc_method = "national_standard",
                       phenotype_method = NULL,
                       stage_mode = NULL,
                       target_weight_stages = NULL,
                       target_age_stages = NULL,
                       target_date_stages = NULL,
                       output_dir = NULL,
                       config = NULL,
                       keep_ids = NULL,
                       growth_curve = FALSE,
                       growth_curve_test = FALSE,
                       log_file = NULL,
                       feeding_traits = NULL,
                       cohort_map = NULL,
                       threads = 1L,
                       data = NULL) {
  standard_mode <- .standard_source(data, data_path, data_type, format_path)
  if (standard_mode) data_type <- "STANDARD"
  threads <- .validate_reader_threads(threads)
  restore_threads <- .single_thread_scope()
  on.exit(restore_threads(), add = TRUE)
  feeding_groups <- .select_feeding_traits(feeding_traits)
  if (length(feeding_groups) && !is.null(stage_mode)) {
    stop("feeding_traits requires a whole-window run (stage_mode = NULL).", call. = FALSE)
  }

  if (!identical(qc_method, "national_standard")) {
    stop("Legacy QC method was removed in V1.0.0. Use 'national_standard'.", call. = FALSE)
  }

  methods <- c("standard_fcr", "report", "monitor", "research")
  configured_method <- if (is.list(config)) config[["phenotype_method"]]
  has_method_argument <- !is.null(phenotype_method)
  if (!has_method_argument) phenotype_method <- configured_method
  phenotype_method <- match.arg(phenotype_method, methods)

  method_conflict <- NULL
  if (has_method_argument && !is.null(configured_method)) {
    config_choice <- tryCatch(match.arg(configured_method, methods), error = function(e) NULL)
    if (!identical(config_choice, phenotype_method)) {
      method_conflict <- sprintf(
        "phenotype_method argument '%s' overrides config$phenotype_method (%s).",
        phenotype_method, paste(deparse(configured_method, nlines = 1L), collapse = "")
      )
    }
  }

  # Create the logger before the pipeline starts.
  logger <- NULL
  if (!is.null(log_file) && nzchar(trimws(log_file))) {
    logger <- ZhenM_create_logger(log_file, append = FALSE)
  }

  cfg <- ZhenM_merge_config(config, qc_method)
  cfg$phenotype_method <- phenotype_method
  partial_method <- .partial_feed_method(cfg)

  # Report the installed package version.
  pkg_banner <- paste0(
    "ZhenMeasure V",
    tryCatch(as.character(utils::packageVersion("ZhenMeasure")),
             error = function(e) "unknown")
  )

  run_impl <- function() {
    start_time <- Sys.time()

    if (!is.null(logger)) {
      logger$section(paste0(pkg_banner, " Pipeline \u5f00\u59cb"))
      logger$info(paste0("\u6570\u636e\u7c7b\u578b: ", data_type))
      logger$info(paste0("\u6570\u636e\u8def\u5f84: ", data_path))
      logger$info(paste0("\u8d28\u63a7\u65b9\u6cd5: ", qc_method))
      logger$info(paste0("\u8868\u578b\u65b9\u6cd5: ", phenotype_method))
      logger$info(paste0("data.table \u7ebf\u7a0b\u6570: ", data.table::getDTthreads()))
    }

    if (!is.null(method_conflict)) {
      if (!is.null(logger)) logger$warn(method_conflict)
      warning(method_conflict, call. = FALSE)
    }

    message(paste0("=== ", pkg_banner, " Pipeline ==="))
    message(paste0("data.table threads: ", data.table::getDTthreads()))
    message("Step 1: Reading data...")
    if (!is.null(logger)) logger$section("Step 1: \u6570\u636e\u8bfb\u53d6")
    if (standard_mode) {
      station_tz <- cfg$standard_input_tz %||% "UTC"
      input_check <- .check_standard_input(data, data_path, birth_info_path, station_tz, threads,
                                           exclude = c(output_dir, log_file))
      if (!input_check$ok) {
        issue <- input_check$issues[severity == "error"][1L]
        where <- if (is.na(issue$row)) issue$source else paste0(issue$source, ", data row ", issue$row)
        field <- if (is.na(issue$field)) "" else paste0(" [", issue$field, "]")
        stop(errorCondition(paste0("STANDARD input: ", where, field, ": ", issue$detail),
                            class = "zhenmeasure_standard_input_error", issues = input_check$issues))
      }
      .standard_input_messages(input_check, logger)
      if (!is.null(logger)) logger$info(input_check$summary$device_audit)
      standard_data_original <- input_check$records
      input_check$records <- NULL
    } else {
      standard_data_original <- ZhenM_read_data(data_path, data_type, format_path, birth_info_path, threads)
    }
    
    # Keep source column names for export.
    original_colnames <- names(standard_data_original)

    if (!is.null(logger)) {
      logger$detail(paste0("\u8bfb\u53d6\u6807\u51c6\u8bb0\u5f55\u6570: ", nrow(standard_data_original)))
      # Accept either ID spelling in the input summary.
      id_col <- if ("ID" %in% names(standard_data_original)) "ID" else "animal_id"
      logger$detail(paste0("\u8bfb\u53d6\u4e2a\u4f53\u6570: ", data.table::uniqueN(standard_data_original[[id_col]])))
    }
    
    # Device accounting retains the original reported records.
    is_log_device <- toupper(data_type) %in% c("BOSI", "ZHONGLIANG")
    if (is_log_device) {
      prepared <- .confirmed_device_input(standard_data_original)
      standard_data <- prepared$confirmed
      steps <- list(.device_pipeline_count(standard_data_original, "input_reported", "ID", "Feed_intake"),
                    .device_pipeline_count(standard_data[is_weight_only == FALSE], "input_confirmed", "ID", "Feed_intake"),
                    .device_pipeline_count(standard_data[is_weight_only == TRUE], "input_weight_only", "ID", "Feed_intake"))
    } else {
      # Overall QC makes its own working copy of the imported table.
      standard_data <- standard_data_original
      rm(standard_data_original)
    }

    message("Step 2: Overall QC on standard data...")
    if (!is.null(logger)) logger$section("Step 2: Overall QC (Standard Records)")
    qc_result <- ZhenM_qc_overall(standard_data, config = cfg, logger = logger, keep_ids = keep_ids)
    standard_data <- qc_result$records
    if (is_log_device) steps[[length(steps)+1L]] <- .device_pipeline_count(standard_data, "overall_qc", "animal_id", "feed_g")
    weight_gaps <- if (isTRUE(cfg$national_standard$weight_gap_control)) .detect_weight_gaps(standard_data,cfg) else NULL

    message("Step 3: Weight QC on standard data...")
    if (!is.null(logger)) logger$section("Step 3: \u4f53\u91cd\u8d28\u63a7 (Standard Records)")
    standard_data <- ZhenM_qc_weight_standard(standard_data, qc_method, cfg, logger, threads = threads)
    if (is_log_device) steps[[length(steps)+1L]] <- .device_pipeline_count(standard_data, "weight_qc", "animal_id", "feed_g")

    message("Step 4: Feed QC on standard data...")
    if (!is.null(logger)) logger$section("Step 4: \u91c7\u98df\u91cf\u8d28\u63a7 (Standard Records)")
    standard_data <- ZhenM_qc_feed_standard(standard_data, qc_method, cfg, logger)
    if (is_log_device) steps[[length(steps)+1L]] <- .device_pipeline_count(standard_data, "feed_qc", "animal_id", "feed_g")

    
    # Keep flagged records for the QC counts.
    qc_standard_data <- data.table::copy(standard_data)
    
    # Prepare a separate, cleaned visit-level export.
    corrected_records_output <- data.table::copy(qc_standard_data)
    if ("is_outlier_wt" %in% names(corrected_records_output)) {
      corrected_records_output[is_outlier_wt == TRUE, c("weight_g", "Weight") := NA_real_]
    }
    if ("is_outlier_feed" %in% names(corrected_records_output)) {
      if (standard_mode) {
        bad_feed <- corrected_records_output$is_outlier_feed %in% TRUE & !.standard_confirmed_zero(corrected_records_output)
        corrected_records_output[bad_feed, c("feed_g", "Feed_intake") := NA_real_]
      } else {
        corrected_records_output[is_outlier_feed == TRUE, c("feed_g", "Feed_intake") := NA_real_]
      }
    }
    message("Step 5: Converting to daily format (filtered)...")
    if (!is.null(logger)) logger$section("Step 5: \u8f6c\u6362\u4e3a\u65e5\u6c47\u603b\u683c\u5f0f\uff08\u6392\u9664\u5f02\u5e38\u8bb0\u5f55\uff09")
    daily_data <- .aggregate_records_with_qc(standard_data, cfg,
                                            visit_export = corrected_records_output)
    # Export selection follows capture while rows are still aligned.
    schema_fields <- ZhenM_standard_record_fields()[field != "source_file", field]
    trace_cols <- if (is_log_device) c("input_workbook", "input_sheet", "input_data_row") else character()
    if (standard_mode) trace_cols <- c("visit_id", "end_time_inferred", "duration_inferred", "standard_input_row")
    keep_cols <- intersect(c(schema_fields, "weight_time", "is_weight_only", trace_cols, "visit_clock_observed",
                             "raw_feed_g", "feed_counted_g", "feed_record_action", "feed_day_range_rejected"), names(corrected_records_output))
    corrected_records_output <- corrected_records_output[, ..keep_cols]
    if ("daily_feed_g" %in% names(corrected_records_output)) {
      data.table::setnames(corrected_records_output, "daily_feed_g", "imported_daily_feed_g")
    }
    
    # Drop visits with neither intake nor weight.
    if ("weight_g" %in% names(corrected_records_output) && "feed_g" %in% names(corrected_records_output)) {
      if (standard_mode) {
        corrected_records_output <- corrected_records_output[!is_weight_only | !is.na(weight_g)]
      } else {
        corrected_records_output <- corrected_records_output[!(is.na(weight_g) & (is.na(feed_g) | feed_g == 0))]
      }
    }
    
    if (is_log_device) steps[[length(steps)+1L]] <- .device_pipeline_count(daily_data, "qc_daily", "animal_id", "daily_feed_g")
    
    if (!is.null(logger)) {
      logger$detail(paste0("\u65e5\u6c47\u603b\u8bb0\u5f55\u6570: ", nrow(daily_data)))
      logger$detail(paste0("\u65e5\u6c47\u603b\u4e2a\u4f53\u6570: ", data.table::uniqueN(daily_data$animal_id)))
    }
    
    # Initialize imputation flags before filling daily values.
    data.table::setDT(daily_data) # Restore data.table's internal reference before by-reference updates.
    if (!"is_imputed_wt" %in% names(daily_data)) {
      data.table::set(daily_data, j = "is_imputed_wt", value = FALSE)
    }
    if (!"is_imputed_feed" %in% names(daily_data)) {
      data.table::set(daily_data, j = "is_imputed_feed", value = FALSE)
    }

    message("Step 5.5: Growth curve check on aggregated daily data...")
    if (!is.null(logger)) logger$section("Step 5.5: \u6574\u4f53\u751f\u957f\u66f2\u7ebf\u8d28\u63a7(\u57fa\u4e8e\u65e5\u9f84\u805a\u5408)")
    
    # Check growth curve R2 for each animal based on daily_weight_g
    # Evaluate the growth fit once per animal.
    min_r2 <- cfg$national_standard$growth_curve_r2_min
    gc_batch <- .check_growth_curve_batch(daily_data, min_r2 = min_r2)
    animals_to_delete <- gc_batch$animals_to_delete
    n_insufficient <- gc_batch$n_insufficient
    n_low_r2 <- gc_batch$n_low_r2

    if (length(animals_to_delete) > 0) {
      if (!is.null(logger)) {
        logger$info(sprintf("\u751f\u957f\u66f2\u7ebf\u8d28\u63a7\u5220\u9664\u4e2a\u4f53\u6570: %d\uff08\u70b9\u6570\u4e0d\u8db3 %d \u5934, R\u00b2\u4f4e\u4e8e\u9608\u503c %d \u5934\uff09",
                            length(animals_to_delete), n_insufficient, n_low_r2))
        if (length(animals_to_delete) <= 20) {
          logger$detail(sprintf("\u88ab\u5220\u9664\u7684\u5f02\u5e38\u4e2a\u4f53 ID: %s", paste(animals_to_delete, collapse = ", ")))
        } else {
          logger$detail(sprintf("\u88ab\u5220\u9664\u7684\u5f02\u5e38\u4e2a\u4f53 ID (\u524d20\u4e2a): %s, ...", paste(head(animals_to_delete, 20), collapse = ", ")))
        }
      }
      
      # Mark excluded animals before computing summary counts.
      if ("flag_growth_curve_poor" %in% names(qc_standard_data)) {
        qc_standard_data[animal_id %in% animals_to_delete, flag_growth_curve_poor := TRUE]
      }
      
      # Remove excluded animals from the daily table.
      daily_data <- daily_data[!animal_id %in% animals_to_delete]
      corrected_records_output <- corrected_records_output[!animal_id %in% animals_to_delete]
    } else {
      if (!is.null(logger)) logger$info("\u6240\u6709\u7559\u5b58\u4e2a\u4f53\u7684\u751f\u957f\u66f2\u7ebf\u5747\u7b26\u5408R\u00b2\u8d28\u91cf\u8981\u6c42")
    }

    if (is_log_device) steps[[length(steps)+1L]] <- .device_pipeline_count(daily_data, "growth_qc_daily", "animal_id", "daily_feed_g")

    message("Step 6: Feed imputation...")
    if (!is.null(logger)) logger$section("Step 6: \u6570\u636e\u586b\u5145")
    if (isTRUE(cfg$national_standard$weight_gap_control)) {
      weight_gaps <- .review_weight_gaps(daily_data,weight_gaps,cfg)
      data.table::setattr(daily_data,"weight_gap_audit",weight_gaps)
    }
    daily_data <- ZhenM_impute_national(daily_data, cfg)
    if (partial_method == "kalman_pooled") {
      partial <- .apply_partial_feed(daily_data, cfg, phenotype_method, stage_mode,
                                     target_weight_stages, target_age_stages, target_date_stages)
      daily_data <- partial$daily
    }

    if (!is.null(logger)) {
      n_imputed_feed <- sum(daily_data$is_imputed_feed, na.rm = TRUE)
      n_imputed_wt <- sum(daily_data$is_imputed_wt, na.rm = TRUE)
      logger$detail(paste0("\u91c7\u98df\u91cf\u586b\u5145\u8bb0\u5f55\u6570: ", n_imputed_feed))
      logger$detail(paste0("\u4f53\u91cd\u586b\u5145\u8bb0\u5f55\u6570: ", n_imputed_wt))
    }

    if (is_log_device) steps[[length(steps)+1L]] <- .device_pipeline_count(daily_data, "imputed_daily", "animal_id", "daily_feed_g")

    # Build the plotting baseline from deduplicated records to avoid counting visits twice.
    raw_daily <- .build_raw_daily(standard_data)
    raw_daily <- .annotate_raw_daily_flags(raw_daily, qc_standard_data, daily_data)

    message("Step 7: Calculating phenotypes...")
    if (!is.null(logger)) logger$section("Step 7: \u8868\u578b\u8ba1\u7b97")
    
    # Calculate whole-window or stage-specific phenotypes.
    phenotypes <- ZhenM_calc_phenotypes(
      daily_records = daily_data,
      phenotype_method = phenotype_method,
      config = cfg,
      stage_mode = stage_mode,
      target_weight_stages = target_weight_stages,
      target_age_stages = target_age_stages,
      target_date_stages = target_date_stages
    )

    if (!is.null(logger)) {
      counts <- .phenotype_output_counts(phenotypes)
      for (line in counts) logger$detail(line)
      logger$detail(paste0("\u8f93\u51fa\u8868\u578b\u5217: ", paste(setdiff(names(phenotypes), "animal_id"), collapse = ", ")))
      if (!is.null(stage_mode)) {
        logger$detail(paste0("\u9636\u6bb5\u5212\u5206\u6a21\u5f0f: ", stage_mode))
        if ("stage_label" %in% names(phenotypes)) {
          logger$detail(paste0("\u9636\u6bb5\u6570\u91cf: ", data.table::uniqueN(phenotypes$stage_label)))
        }
      }
    }

    message("Step 8: Generating QC summary...")
    if (!is.null(logger)) logger$info("Step 8: \u751f\u6210QC\u6458\u8981")
    qc_summary <- ZhenM_generate_qc_summary(qc_standard_data)

    if ("visit_clock_observed" %in% names(corrected_records_output) &&
        all(corrected_records_output$visit_clock_observed %in% TRUE)) {
      data.table::set(corrected_records_output, j = "visit_clock_observed", value = NULL)
    }

    # Preserve the public result names.
    result <- list(
      # Main outputs
      corrected_records = corrected_records_output,
      phenotypes = phenotypes,

      # Intermediate tables
      daily_records = daily_data,               # Daily inputs to phenotype calculation
      raw_daily = raw_daily,                    # Baseline daily values for the plots

      # QC summaries
      qc_summary = qc_summary,
      qc_overall_summary = qc_result$summary,
      config = cfg
    )

    if (partial_method == "kalman_pooled") result$partial_feed_summary <- partial$summary
    if (isTRUE(cfg$national_standard$weight_gap_control)) result$weight_gap_audit <- weight_gaps

    if (standard_mode) result$standard_input <- input_check
    result <- .keep_stage_ledgers(result)
    if (is_log_device) {
      steps[[length(steps)+1L]] <- .device_pipeline_count(phenotypes, "phenotypes", "animal_id", "total_feed_g")
      result <- .scope_device_output(result, prepared$scope, prepared$evidence, prepared$balance, steps)
    }

    if (!is.null(cfg$days_to_weight)) {
      opts <- cfg$days_to_weight
      if (!is.list(opts) || !identical(opts$enabled, TRUE) && !identical(opts$enabled, FALSE))
        stop("days_to_weight must be a list with enabled = TRUE or FALSE.", call. = FALSE)
      if (opts$enabled) {
        opts$enabled <- NULL
        ages <- do.call(ZhenM_calc_days_to_weight, c(list(result = result), opts))
        extra <- setdiff(names(ages), "animal_id")
        if (anyDuplicated(ages$animal_id) || length(intersect(extra, names(result$phenotypes))))
          stop("Ambiguous target-age output or phenotype column collision.", call. = FALSE)
        indices <- match(result$phenotypes$animal_id, ages$animal_id)
        for (nm in extra) data.table::set(result$phenotypes, j = nm, value = ages[[nm]][indices])
        result$days_to_weight <- ages
      }
    }
    if (length(feeding_groups)) {
      result$feeding_phenotypes <- .collect_feeding_phenotypes(result, feeding_groups, cohort_map)
    }
    if (!is.null(output_dir)) {
      message("Step 9: Writing outputs...")
      if (!is.null(logger)) logger$section("Step 9: \u8f93\u51fa\u6587\u4ef6")
      ZhenM_write_run_outputs(result, output_dir, logger = logger)

      if (growth_curve || growth_curve_test) {
        if (!is.null(logger)) logger$info("\u751f\u6210\u751f\u957f\u66f2\u7ebf\u56fe...")
        ZhenM_write_plot_outputs(result, output_dir, growth_curve, growth_curve_test)
      }
    }

    end_time <- Sys.time()
    duration <- difftime(end_time, start_time, units = "mins")

    if (!is.null(logger)) {
      logger$section("Pipeline \u5b8c\u6210")
      logger$info(paste0("\u603b\u8017\u65f6: ", round(as.numeric(duration), 2), " \u5206\u949f"))
      logger$info(paste0("\u6700\u7ec8\u8bb0\u5f55\u6570: ", nrow(daily_data)))
      logger$info(paste0("\u6700\u7ec8\u4e2a\u4f53\u6570: ", data.table::uniqueN(daily_data$animal_id)))
      logger$info(counts[1L])
    }

    message("=== Pipeline completed ===")
    invisible(result)
  }

  out <- tryCatch(
    run_impl(),
    error = function(e) {
      if (!is.null(logger)) {
        logger$warn(paste0("Pipeline \u9519\u8bef: ", conditionMessage(e)))
      }
      stop(e)
    },
    finally = {
      if (!is.null(logger)) {
        ZhenM_close_log(logger)
      }
    }
  )

  out
}
