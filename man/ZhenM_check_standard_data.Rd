\name{ZhenM_check_standard_data}
\alias{ZhenM_check_standard_data}
\title{Check a general standard-input table}
\usage{
ZhenM_check_standard_data(data = NULL, data_path = NULL, birth_info_path = NULL,
                         tz = "UTC", threads = 1L, output_dir = NULL)
}
\arguments{
\item{data}{A data.frame or data.table. Supply text animal IDs and visit IDs.}
\item{data_path}{A CSV, TSV, TXT, XLSX or XLS file with a first-row header,
or a directory of these files. Supply either data or data_path.}
\item{birth_info_path}{Optional delimited table with text animal_id and ISO birth_date.}
\item{tz}{Station calendar time zone (UTC or an IANA name).}
\item{threads}{Positive integer CPU budget for directory reading, default 1.}
\item{output_dir}{Optional output directory to exclude from input discovery.}
}
\value{
A list with \code{ok}, \code{issues}, \code{summary} and \code{records}.
Issues identify the source, one-based data row, field, severity and explanation.
Normalized event records are returned when the input has no errors.
Excel and directory inputs also return file and worksheet provenance, including rows discarded by duplicate detection.
}
\description{
Parse and assess individual visits and weighings using the same adapter invoked
by \code{run_zhen_measure}. The input object is preserved.
}
\details{
Recommended fields are animal_id, record_date, start_time, duration_sec, feed_g
and weight_g. Optional fields are end_time, age_day, location, weight_time and
visit_id. Use either grams or explicitly named kilogram columns for the entire
table. Blank values denote unknown measurements. Zero intake denotes a
measured zero. Each date belongs to the station calendar. A full ISO clock may
include an explicit offset. A clock without a date needs record_date.
Excel accepts native dates and clock cells or the equivalent ISO text. Use
text cells for identifiers. Numeric Excel identifiers are read as stored,
and a warning explains that leading zeros cannot be recovered. A workbook
with multiple populated STANDARD sheets must be split into separate files
or combined onto one sheet.
A directory reads only its top-level files and needs identical headers
and mass units across files. Different column order is allowed. File order
is deterministic, the weight unit check is per file, and visit identity
checks apply across all files. See the installed guide at
\code{system.file("standard-input", "standard-input-guide.md", package = "ZhenMeasure")}.
}
\examples{
visits <- ZhenM_create_standard_template(format = "standard", example = TRUE)
ZhenM_check_standard_data(visits)
\dontrun{
ZhenM_check_standard_data(data_path = "visits.xlsx", tz = "Asia/Shanghai")
ZhenM_check_standard_data(data_path = "visits_directory", threads = 4)
}
}
