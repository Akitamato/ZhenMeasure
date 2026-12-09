# Compatibility definition: %||% is a base operator since R 4.4.0
# Provide fallback for R >= 4.1.0 when not defined
if (!exists("%||%", envir = baseenv())) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}

.datatable.aware <- TRUE

utils::globalVariables(c(
  ".",
  "FRV",
  "Source_File",
  "V1",
  "age",
  "age_day",
  "age_mode",
  "age_num",
  "animal_id",
  "base_n",
  "birth_date",
  "daily_feed_g",
  "date_diff",
  "date_only",
  "day_med",
  "day_wt",
  "day_wt_interp",
  "device_type",
  "dropped_before_feed_qc",
  "dropped_before_weight_qc",
  "duration",
  "duration_sec",
  "end_time",
  "feed_g",
  "fill_group",
  "fitted_feed_g",
  "fitted_wt",
  "flag",
  "flag_Gompertz_WT",
  "flag_STL_FI",
  "flag_weight_low",
  "flag_daily_weight_low",
  "flag_growth_curve_poor",
  "flag_weight_out_of_range",
  "global_med_f",
  "global_med_w",
  "has_feed",
  "has_wt",
  "i.age_mode",
  "i.birth_date",
  "i.first_date",
  "i.id_med_frv",
  "i.smooth_trend",
  "is_imputed_feed",
  "is_imputed_wt",
  "is_outlier_feed",
  "is_outlier_wt",
  "is_rlm_outlier",
  "is_valid_day",
  "item",
  "keep_segment",
  "location",
  "max_wt",
  "measurement_day",
  "med_f",
  "med_w",
  "med_wt",
  "median_weight_g",
  "n",
  "n_day",
  "n_days",
  "n_days_in_stage",
  "n_removed",
  "n_valid_days",
  "pct",
  "qc_removed_overall",
  "record_date",
  "record_index",
  "required",
  "retained_after_feed_qc",
  "retained_after_weight_qc",
  "segment_id",
  "smooth_trend",
  "source_file",
  "stage",
  "start_time",
  "step",
  "temp_FRV",
  "type",
  "unit",
  "weight_g",
  "wt_mean",
  "wt_num",
  "wt_sd",
  "wt_span"
))

# data.table columns used by the optional partial-day feed correction.
utils::globalVariables(c(
  "edge", "i.cuts", "i.edge", "i.normal", "i.p", "i.partial_retained_g",
  "i.source", "i.status", "n_outlier_feed", "partial_added_g", "partial_loss_visits",
  "partial_model_status", "partial_normal_visits", "partial_prediction_g",
  "partial_prediction_source", "partial_retained_g", "partial_status",
  "partial_value_source", "partial_window", "target_day", "y"
))

# Columns evaluated by data.table in the optional feeding analyses.
utils::globalVariables(c(
  "..output_cols", ".cohort", ".duration", ".end", ".gap", ".group", ".observed",
  ".segment", ".source", ".start", ".threshold", "below", "clock_complete",
  "end_date", "feed", "i.criterion_sec", "i.criterion_source", "i.seconds",
  "low", "meal_id", "meals_per_day", "n_feed_observed", "n_meals", "n_overlap",
  "n_visits", "overlap", "prev_end", "span", "stretch", "total_duration_sec",
  "value", "visits", "visits_n_valid",
  "..keys", ".seconds", "active_sec", "cohort", "days", "exclusion_reason", "grams",
  "i.feed_visits", "i.grams", "i.minutes", "i.recorded_visits", "i.timed_visits",
  "i.visit_count_days", "num_clocks", "seconds", "span_sec", "window_days"
))

# Whole-day feed input and imputation audit columns.
utils::globalVariables(c(
  ".feed_anchor_raw_g", ".feed_anchor_visit_g", "feed_anchor_reliable",
  "flag_comp_capped_at_max"
))

# Columns used by the STANDARD checker and its provenance table.
utils::globalVariables(c("severity", "detail", "..key_fields", ".standard_row",
  ".weight_date", "end_time_inferred", "duration_inferred", "standard_input_row",
  "duplicate_removed", "visit_id"))
