#' Calculate age at a target weight from weighings and daily records
#'
#' Report the GB/T 45554-2025 age from the official test weighing, the first
#' measured day at or above the target and the first adjacent-day crossing.
#' The latter two use the supplied daily history and are independent of the
#' official weighing, which may have occurred outside that history.
#'
#' @param result A pipeline result with daily_records, or a daily table with
#'   animal_id, record_date, daily_weight_g and weight provenance
#'   (is_imputed_wt or weight_source). Device ages may be in age_day or age_days.
#' @param animal_meta Optional roster keyed by the exact output animal_id, with
#'   birth_date, breed and sex. For 120 kg supply final_weigh_date,
#'   final_weight_kg, final_cage_scale (logical) and final_fasting_hours.
#'   For 30 kg use initial_weigh_date, initial_weight_kg, initial_cage_scale
#'   and initial_fasting_hours. Dates are Date values or ISO calendar dates.
#'   A TRUE cage flag attests to an actual cage-scale measurement at that
#'   endpoint. Record fasting duration in hours and the measured weight in kg.
#'   The specified cage-scale range extends to 200 kg (sections 4.1.2 and 4.2.2).
#' @param target_weight_kg One positive target in kg. Defaults to 120.
#' @param ... Reserved. The former range and custom correction arguments are
#'   no longer used by the national-standard calculation.
#' @param require_birth_date_axis For daily crossings, TRUE requires a recorded
#'   birth date or one consistent implied birth date. FALSE also permits
#'   recorded device ages without filling gaps on an inconsistent age axis.
#'   The national-standard calculation always requires a recorded birth date.
#' @return One row per animal in the daily table. The existing adj_age_cf_days
#'   column holds the standard age in days to one decimal place. age_rule
#'   identifies the applied clause, age_status gives the reason if unavailable,
#'   and anchor_weight_kg and anchor_age_days identify the weighing used.
#'   first_obs_age_days and interp_age_kalman_days are the measured and
#'   interpolated crossing ages. age_axis and crossing_status describe the
#'   daily series; left_obs_gap_days and right_obs_gap_days give the distance
#'   to actual measurements on either side of the interpolated crossing.
#'   The fixed 30-to-120 kg ages, ADG and their status columns are described
#'   in \code{\link{ZhenM_calc_standard_adg}}. They use both official
#'   weighings and are independent of the requested crossing target.
#' @details GB/T 45554-2025 B.1 and Table B.1 give the final-weight equation
#'   for 120 kg: age + (120 - weight) * (age - A) / weight. B.2.3 gives the
#'   initial-weight equation for 30 kg: age + (30 - weight) * b. The published
#'   breeds are Large White (Yorkshire), Landrace and Duroc. Standard Chinese
#'   breed names are also accepted. At 120 kg sex is male/boar or female/gilt
#'   (including the corresponding Chinese labels); the 30 kg rule uses breed
#'   alone. The initial/final weighing definitions specify at least 12 hours
#'   without feed. Daily feeder weights and inferred device ages can support
#'   the crossing outputs. They do not establish the required test weighing.
#' @references GB/T 45554-2025, Specification for pig performance testing,
#'   sections 3.6, 3.7, 6.1 and Annex B.
#' @export
ZhenM_calc_days_to_weight <- function(result, animal_meta = NULL, target_weight_kg = 120,
                                     ..., require_birth_date_axis = TRUE) {
  if (...length())
    stop("Unsupported target-age argument. For GB/T 45554-2025 supply the documented animal_meta fields.")
  .gbt_check_target(target_weight_kg)
  if (!is.logical(require_birth_date_axis) || length(require_birth_date_axis) != 1L ||
      is.na(require_birth_date_axis)) stop("require_birth_date_axis must be TRUE or FALSE.")

  daily <- if (is.data.frame(result)) result else result[["daily_records"]]
  if (!is.data.frame(daily) || !all(c("animal_id", "record_date", "daily_weight_g") %in% names(daily)) ||
      !is.numeric(daily$daily_weight_g)) stop("Supply daily IDs, dates and numeric weights in grams.")
  d <- as.data.frame(daily)
  d$animal_id <- as.character(d$animal_id)
  d$record_date <- .rfi_as_date(d$record_date)
  if (any(.rfi_missing_id(d$animal_id))) stop("Missing animal_id in daily records.")
  if (!is.null(animal_meta)) .gbt_check_roster(animal_meta)
  ids <- unique(d$animal_id)
  n <- length(ids)
  meta <- if (is.null(animal_meta)) data.frame(animal_id = ids) else
    as.data.frame(animal_meta)[match(ids, as.character(animal_meta$animal_id)), , drop = FALSE]
  birth <- .gbt_birth_dates(meta)
  growth <- .gbt_standard_growth(meta, birth)
  target_age <- if (target_weight_kg == 30) growth$initial else if (target_weight_kg == 120) {
    growth$final
  } else {
    .gbt_test_weight_age(meta, birth, target_weight_kg)
  }
  d <- d[order(d$record_date), , drop = FALSE]
  obs <- .stage_measured_weight(d, "daily_weight_g") & d$daily_weight_g > 0
  weight <- d$daily_weight_g / 1000
  age_col <- intersect(c("age_day", "age_days"), names(d))
  ages <- if (length(age_col) && is.numeric(d[[age_col[1L]]])) d[[age_col[1L]]] else rep(NA_real_, nrow(d))
  ages[!is.finite(ages) | ages <= 0] <- NA_real_
  blank <- rep(NA_real_, n)
  out <- data.frame(animal_id = ids, target_weight_kg = rep(target_weight_kg, n),
    target_age, growth$traits,
    first_obs_age_days = blank, interp_age_kalman_days = blank,
    left_obs_gap_days = blank, right_obs_gap_days = blank,
    age_axis = rep(NA_character_, n), crossing_status = rep("missing_age_axis", n),
    row.names = NULL)
  rows <- split(seq_len(nrow(d)), d$animal_id)
  for (i in seq_along(ids)) {
    ix <- rows[[ids[i]]]
    day <- as.numeric(d$record_date[ix])
    if (anyNA(day) || anyDuplicated(day)) {
      out$crossing_status[i] <- "invalid_daily_dates"
      next
    }
    age <- ages[ix]
    if (!is.na(birth[i])) {
      age <- day - as.numeric(birth[i])
      out$age_axis[i] <- "birth_date"
    } else {
      offsets <- unique(stats::na.omit(age - day))
      if (length(offsets) == 1L) {
        age <- day + offsets[1L]
        out$age_axis[i] <- "verified_device_age"
      } else if (length(offsets) && !require_birth_date_axis) {
        out$age_axis[i] <- "unverified_device_age"
      } else {
        if (length(offsets)) out$crossing_status[i] <- "inconsistent_age_axis"
        next
      }
    }
    if (any(age <= 0, na.rm = TRUE)) {
      out$crossing_status[i] <- "invalid_age_axis"
      next
    }
    w <- weight[ix]
    measured <- obs[ix] & is.finite(age)
    above <- which(measured & w >= target_weight_kg)
    if (length(above)) out$first_obs_age_days[i] <- age[above[1L]]
    usable <- is.finite(w) & w > 0 & is.finite(age)
    left <- which(utils::head(usable & w < target_weight_kg, -1L) &
      utils::tail(usable & w >= target_weight_kg, -1L) & diff(day) == 1 & diff(age) > 0)
    out$crossing_status[i] <- "no_adjacent_upcrossing"
    if (length(left)) {
      j <- left[1L]
      frac <- (target_weight_kg - w[j]) / (w[j+1L] - w[j])
      out$interp_age_kalman_days[i] <- age[j] + frac * (age[j+1L] - age[j])
      when <- day[j] + frac
      before <- day[measured & day <= when]
      after <- day[measured & day >= when]
      if (length(before)) out$left_obs_gap_days[i] <- when - max(before)
      if (length(after)) out$right_obs_gap_days[i] <- min(after) - when
      out$crossing_status[i] <- "ok"
    }
  }
  data.table::as.data.table(out)
}

.gbt_calendar_date <- function(x) {
  date <- .rfi_as_date(x)
  if (inherits(x, "Date")) {
    day <- as.numeric(date)
    date[!is.finite(day) | day != trunc(day)] <- NA
  } else {
    text <- as.character(x)
    valid <- !is.na(date) & !is.na(text) & format(date, "%Y-%m-%d") == text
    date[!valid] <- NA
  }
  date
}

.gbt_test_weight_age <- function(meta, birth, target) {
  n <- nrow(meta)
  blank <- rep(NA_real_, n)
  out <- data.frame(adj_age_cf_days = blank, anchor_weight_kg = blank, anchor_age_days = blank,
    age_rule = rep(NA_character_, n), age_status = rep("target_not_in_standard", n))
  if (!target %in% c(30, 120) || !n) return(out)

  field <- function(name) if (name %in% names(meta)) meta[[name]] else rep(NA, n)
  label <- tolower(trimws(as.character(field("breed"))))
  label <- gsub("[[:space:]_-]+", "", label)
  breed <- rep(NA_integer_, n)
  breed[label %in% c("largewhite", "yorkshire", "\u5927\u767d", "\u5927\u767d\u732a",
    "\u5927\u7ea6\u514b", "\u5927\u7ea6\u514b\u590f", "\u5927\u7ea6\u514b\u590f\u732a")] <- 1L
  breed[label %in% c("landrace", "\u957f\u767d", "\u957f\u767d\u732a")] <- 2L
  breed[label %in% c("duroc", "\u675c\u6d1b\u514b", "\u675c\u6d1b\u514b\u732a")] <- 3L
  initial <- target == 30
  endpoint <- if (initial) "initial" else "final"
  weigh_date <- .gbt_calendar_date(field(paste0(endpoint, "_weigh_date")))
  weight <- field(paste0(endpoint, "_weight_kg"))
  fasting <- field(paste0(endpoint, "_fasting_hours"))
  cage <- field(paste0(endpoint, "_cage_scale"))
  # A missing input on one animal must not affect the rest of the roster.
  numeric_field <- function(x) {
    if (is.numeric(x)) return(as.numeric(x))
    suppressWarnings(as.numeric(as.character(x)))
  }
  weight <- numeric_field(weight)
  fasting <- numeric_field(fasting)
  age <- as.numeric(weigh_date - birth)
  measured_in_cage <- toupper(trimws(as.character(cage))) %in% "TRUE"

  # Published row order in both clauses: Large White, Landrace, Duroc.
  sex_supported <- rep(TRUE, n)
  if (initial) {
    adjusted <- age + (30 - weight) * c(1.550, 1.565, 1.536)[breed]
    rule <- "GB/T 45554-2025 B.2.3"
  } else {
    sex <- tolower(trimws(as.character(field("sex"))))
    male <- sex %in% c("male", "boar", "m", "\u516c", "\u516c\u732a")
    female <- sex %in% c("female", "gilt", "f", "\u6bcd", "\u6bcd\u732a")
    sex_supported <- male | female
    constant <- rep(NA_real_, n)
    constant[male] <- c(53.053, 54.863, 58.122)[breed[male]]
    constant[female] <- c(44.665, 47.834, 47.250)[breed[female]]
    adjusted <- age + (120 - weight) * (age - constant) / weight
    rule <- "GB/T 45554-2025 B.1"
  }
  out$age_status <- data.table::fcase(
    is.na(breed), "breed_not_in_standard",
    !sex_supported, "missing_or_unsupported_sex",
    !is.finite(as.numeric(birth)), "missing_birth_date",
    is.na(weigh_date) | is.na(weight), "missing_test_weighing",
    !is.finite(age) | age <= 0 | !is.finite(weight) | weight <= 0 | weight > 200, "invalid_test_weighing",
    !measured_in_cage, "unverified_cage_scale",
    !is.finite(fasting) | fasting < 12, "fasting_not_verified_12h",
    !is.finite(adjusted) | adjusted <= 0, "invalid_adjusted_age",
    default = "ok")
  ok <- out$age_status == "ok"
  out$age_rule[ok] <- rule
  out$anchor_weight_kg[ok] <- weight[ok]
  out$anchor_age_days[ok] <- age[ok]
  out$adj_age_cf_days[ok] <- .gbt_round_tenth(adjusted[ok])
  out
}

.gbt_round_tenth <- function(x) {
  # GB/T 8170 rounds exact decimal midpoints to even. Multiplication and
  # division can displace a midpoint by a few units of floating-point error.
  tenths <- x * 10
  midpoint <- floor(tenths) + 0.5
  tie <- abs(tenths - midpoint) <= 4 * .Machine$double.eps * pmax(1, abs(tenths))
  tenths[tie] <- midpoint[tie]
  round(tenths) / 10
}

#' Calculate GB/T 45554-2025 age at a target weight
#'
#' Apply the national-standard age correction to one official weighing per
#' animal. Each input row produces one output row, in roster order.
#' @param animal_meta Roster with a unique animal_id, birth_date and breed.
#'   For 120 kg include sex and the final_weigh_date, final_weight_kg,
#'   final_cage_scale and final_fasting_hours fields. For 30 kg supply
#'   the corresponding initial_ fields. Use Date values or ISO dates, a
#'   documented cage-scale weighing and at least 12 hours without feed.
#' @param target_weight_kg Target in kg. Defaults to 120. GB/T 45554-2025
#'   provides equations for 30 and 120 kg. Other positive targets return
#'   a missing adjusted age with the status target_not_in_standard.
#' @return A data.table in input order with animal_id (one row per
#'   animal), with target_weight_kg, adj_age_cf_days (adjusted age in days
#'   to one decimal), anchor_weight_kg, anchor_age_days, age_rule and age_status.
#' @seealso \code{\link{ZhenM_calc_standard_adg}} for 30-to-120 kg ADG and
#'   \code{\link{ZhenM_calc_days_to_weight}} to compare age with daily crossings.
#' @references GB/T 45554-2025, Annex B, clauses B.1 and B.2.3.
#' @examples
#' pigs <- data.frame(animal_id = "001", birth_date = as.Date("2025-01-01"),
#'                    breed = "Duroc", sex = "male",
#'                    final_weigh_date = as.Date("2025-06-30"),
#'                    final_weight_kg = 110, final_cage_scale = TRUE,
#'                    final_fasting_hours = 12)
#' ZhenM_calc_standard_age(pigs)
#' @export
ZhenM_calc_standard_age <- function(animal_meta, target_weight_kg = 120) {
  .gbt_check_roster(animal_meta)
  .gbt_check_target(target_weight_kg)
  meta <- as.data.frame(animal_meta)
  age <- .gbt_test_weight_age(meta, .gbt_birth_dates(meta), target_weight_kg)
  data.table::as.data.table(data.frame(animal_id = as.character(meta$animal_id),
    target_weight_kg = rep(target_weight_kg, nrow(meta)), age, row.names = NULL))
}

#' Calculate GB/T 45554-2025 average daily gain from 30 to 120 kg
#'
#' Use one official initial and final test weighing per animal. The function
#' accepts the roster alone and preserves its animal IDs and row order.
#' @param animal_meta A data frame with one row per animal and a unique
#'   animal_id. Supply breed, sex, birth_date, initial_weigh_date,
#'   initial_weight_kg, initial_cage_scale, initial_fasting_hours and the
#'   corresponding final_ fields. Dates are Date values or ISO calendar
#'   dates. A TRUE cage-scale flag and at least 12 hours without feed must
#'   be documented for each endpoint.
#' @return One row per animal with age_30kg_days and age_120kg_days (the
#'   adjusted ages to one decimal place), age_30kg_status and age_120kg_status
#'   (endpoint eligibility), gbt_adg_30_120_g_day (grams per day to one
#'   decimal place), and gbt_adg_status. A missing or ineligible endpoint,
#'   out-of-order weighings or a nonpositive adjusted interval leaves ADG
#'   missing. An eligible individual age is still available.
#' @details Clause B.2.4 divides 90,000 g by the difference between the
#'   reported 120 kg and 30 kg ages. Supply initial_ and final_ weighing
#'   fields on the same row. Use ZhenM_calc_days_to_weight() to join the
#'   same calculation to daily crossing ages.
#' @seealso \code{\link{ZhenM_calc_standard_age}} for a single target age.
#' @references GB/T 45554-2025, Annex B, clauses B.1, B.2.3 and B.2.4.
#' @examples
#' pigs <- data.frame(animal_id = "001", birth_date = as.Date("2025-01-01"),
#'                    breed = "Duroc", sex = "male",
#'                    initial_weigh_date = as.Date("2025-03-07"),
#'                    initial_weight_kg = 24.4, initial_cage_scale = TRUE,
#'                    initial_fasting_hours = 12,
#'                    final_weigh_date = as.Date("2025-06-30"),
#'                    final_weight_kg = 110, final_cage_scale = TRUE,
#'                    final_fasting_hours = 12)
#' ZhenM_calc_standard_adg(pigs)
#' @export
ZhenM_calc_standard_adg <- function(animal_meta) {
  .gbt_check_roster(animal_meta)
  meta <- as.data.frame(animal_meta)
  growth <- .gbt_standard_growth(meta, .gbt_birth_dates(meta))
  data.table::as.data.table(data.frame(animal_id = as.character(meta$animal_id),
                                      growth$traits, row.names = NULL))
}

.gbt_check_target <- function(target_weight_kg) {
  if (!is.numeric(target_weight_kg) || length(target_weight_kg) != 1L ||
      !is.finite(target_weight_kg) || target_weight_kg <= 0)
    stop("Supply one positive target weight in kg.")
}

.gbt_check_roster <- function(meta) {
  if (!is.data.frame(meta) || !"animal_id" %in% names(meta) ||
      any(.rfi_missing_id(as.character(meta$animal_id))) || anyDuplicated(as.character(meta$animal_id)))
    stop("animal_meta requires a unique nonblank animal_id.")
}

.gbt_birth_dates <- function(meta) {
  if ("birth_date" %in% names(meta)) .gbt_calendar_date(meta$birth_date) else
    as.Date(rep(NA_character_, nrow(meta)))
}

.gbt_standard_growth <- function(meta, birth) {
  initial <- .gbt_test_weight_age(meta, birth, 30)
  final <- .gbt_test_weight_age(meta, birth, 120)
  initial_missing <- initial$age_status != "ok"
  final_missing <- final$age_status != "ok"
  # Subtract in integer tenths of a day to preserve the reported ages.
  interval_tenths <- round(final$adj_age_cf_days * 10) - round(initial$adj_age_cf_days * 10)
  status <- data.table::fcase(
    initial_missing & final_missing, "both_endpoints_unavailable",
    initial_missing, "initial_endpoint_unavailable",
    final_missing, "final_endpoint_unavailable",
    final$anchor_age_days <= initial$anchor_age_days, "invalid_weighing_order",
    interval_tenths <= 0, "nonpositive_adjusted_interval",
    default = "ok")
  adg <- rep(NA_real_, nrow(meta))
  ok <- status == "ok"
  adg[ok] <- .gbt_round_tenth(90000 / (interval_tenths[ok] / 10))
  traits <- data.frame(age_30kg_days = initial$adj_age_cf_days,
                       age_120kg_days = final$adj_age_cf_days,
                       gbt_adg_30_120_g_day = adg,
                       age_30kg_status = initial$age_status,
                       age_120kg_status = final$age_status,
                       gbt_adg_status = status)
  list(initial = initial, final = final, traits = traits)
}
