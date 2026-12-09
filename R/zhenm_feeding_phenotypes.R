# Only phenotype values belong in the combined table. The dedicated interfaces
# additionally expose counts, exclusions, model status and meal-level detail.
.feeding_trait_columns <- list(
  meals = c("meals_per_day", "meal_size_mean_g", "meal_size_sd_g",
            "meal_feeding_dur_mean_sec", "meal_total_dur_mean_sec", "meal_feeding_rate_g_min"),
  visits = c("visits_per_day", "feeder_minutes_per_day", "minutes_per_visit", "feed_g_per_visit"),
  resilience = c("DFI_LnVar", "TPD_LnVar", "DFI_RMSE", "TPD_RMSE", "DFI_CV_resid",
                 "DFI_ACF1", "TPD_ACF1", "n_perturbation_bouts", "max_perturbation_area_g_d",
                 "recovery_slope_g_per_day", "recovery_days", "QR_DFI_off_prop", "QR_TPD_off_prop")
)

.select_feeding_traits <- function(traits) {
  if (is.null(traits)) return(character())
  groups <- names(.feeding_trait_columns)
  if (!is.character(traits) || !length(traits) || anyNA(traits) ||
      !all(traits %in% c("all", groups))) {
    stop("feeding_traits must be NULL, 'all', or a selection of 'meals', 'visits', 'resilience'.",
         call. = FALSE)
  }
  if ("all" %in% traits) groups else groups[groups %in% traits]
}

.collect_feeding_phenotypes <- function(result, groups, cohort_map) {
  keys <- c("animal_id", "start_date", "end_date")
  out <- data.table::copy(data.table::as.data.table(result$phenotypes)[, ..keys])
  for (group in groups) {
    traits <- switch(group,
      meals = ZhenM_calc_meal_traits(result),
      visits = ZhenM_calc_visit_traits(result),
      resilience = ZhenM_calc_resilience(result, cohort_map = cohort_map))
    # The public whole-window functions have at most one row per animal.
    # In particular, a meal result without clocks can have no rows.
    idx <- match(out$animal_id, traits$animal_id)
    for (column in .feeding_trait_columns[[group]]) {
      data.table::set(out, j = column, value = traits[[column]][idx])
    }
  }
  out[]
}
