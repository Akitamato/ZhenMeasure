\name{ZhenM_calc_rfi}
\alias{ZhenM_calc_rfi}
\title{Calculate residual feed intake within a reference cohort}
\usage{
ZhenM_calc_rfi(
  result,
  cohort_map,
  method = c("initial_weight", "metabolic_mid_weight")
)
}
\arguments{
\item{result}{A whole-window result from \code{\link{run_zhen_measure}}, with its
\code{phenotypes}, \code{daily_records} and original \code{config}.}
\item{cohort_map}{A data frame with \code{animal_id} and \code{cohort_id}.
Use the animal IDs returned in \code{result}, including any source prefixes.
Supply a comparable reference group for each animal.}
\item{method}{\code{"initial_weight"} (default) or
\code{"metabolic_mid_weight"}.}
}
\value{
A data.table with one row per animal in the phenotypes or map. It contains
\code{animal_id}, \code{cohort_id}, \code{start_date}, \code{end_date},
\code{n_group}, \code{method}, \code{actual_adfi_g_d},
\code{predicted_adfi_g_d}, \code{rfi_g_d}, and \code{exclusion_reason}.
The count \code{n_group} is the number of animals passing data checks in the
cohort, including when a model cannot be estimated. It is missing when the
animal has no unambiguous group. A successful row has \code{NA} for its
exclusion reason.
}
\description{
Fits one model per explicitly mapped cohort using existing whole-window
standard phenotypes. Both methods fit an intercept and average daily gain in
kg/day. The default uses initial weight in kg. The alternative uses the mean
of the actual start and end weights in kg, raised to the power 0.75.
Residual feed intake is the processed daily feed intake minus the fitted
daily feed intake. All three intake columns have units of g/day.
}
\details{
Both methods use the same existing windows and the same data checks.
Every calendar day must have a finite, nonnegative feed value with observed
provenance and no predicted intake. Observed zero is allowed. All weights
contributing to the start and end representatives must be measured.
Day-level LMM and FCR anchor correction lack an unmodified daily amount for
this analysis and are excluded. Positive partial-day model additions are
also excluded. The stored window, weights, ADG and ADFI are checked against
the daily data.

Repeated equal cohort assignments collapse to one. An animal with no
nonblank assignment or with conflicting assignments retains a diagnostic
row. Duplicate phenotype records or dates within a window and missing data
are also reported. Each cohort needs at least 20 eligible animals and both
designs must have full rank and positive residual degrees of freedom.
Predictions and residuals for excluded rows are \code{NA}.

Comparability of the groups, including management and feeding conditions,
is supplied by the caller. Values describe the fitted reference cohort.
}
\examples{
\dontrun{
result <- run_zhen_measure(
  data_path = "example.xlsx", data_type = "YANGXIANG",
  format_path = "YANGXIANG_data_format.json"
)
# Match the animal IDs in result$phenotypes to a verified roster.
cohort_map <- data.frame(animal_id = roster$animal_id,
                         cohort_id = roster$cohort_id)
b <- ZhenM_calc_rfi(result, cohort_map)
a <- ZhenM_calc_rfi(result, cohort_map, method = "metabolic_mid_weight")
}
}
