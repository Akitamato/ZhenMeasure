# From the unpacked preview directory: Rscript tools/quick-start.R FIRE
args <- commandArgs(TRUE)
devices <- c("STANDARD", "YANGXIANG", "FIRE", "NEDAP", "BOSI", "ZHONGLIANG")
if (!length(args) || !toupper(args[1L]) %in% devices || length(args) > 2L) {
  stop("Usage: Rscript tools/quick-start.R DEVICE [OUTPUT_DIRECTORY]")
}
device <- toupper(args[1L])
out <- if (length(args) == 2L) args[2L] else tempfile(pattern = paste0("ZhenMeasure-", device, "-"), tmpdir = getwd())
if (file.exists(out) && (!dir.exists(out) || length(list.files(out, all.files = TRUE, no.. = TRUE)))) {
  stop("Use an empty or new output directory: ", out)
}
library(ZhenMeasure)
stopifnot(as.character(packageVersion("ZhenMeasure")) == "1.5.0")
input <- file.path(device, "raw")
mapping <- file.path(device, "format", "mapping.json")
birth <- if (device %in% c("STANDARD", "YANGXIANG")) NULL else "shared/birth.csv"
if (device == "STANDARD") {
  input <- file.path(input, "visits.csv")
  mapping <- NULL
}
result <- run_zhen_measure(input, device, mapping, birth, output_dir = out, threads = 1L)
stopifnot(nrow(result$phenotypes) == 8L)
print(result$phenotypes[, c("animal_id", "ADG_g", "ADFI_g", "FCR")])
cat("Open ", file.path(normalizePath(out, winslash = "/"), "phenotypes.csv"), "\n", sep = "")
