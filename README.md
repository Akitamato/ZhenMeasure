# ZhenMeasure

[简体中文](README_zh.md) · [Installation](docs/installation.md) · [User guide](docs/user-guide.md) · [Licensing](docs/licensing.md)

ZhenMeasure is an R package for turning individual feeding-station visits and weighings into daily records and growth and feed-efficiency phenotypes for pigs. It accepts five device exports and a standard table that you can prepare yourself. Feeding and weighing can have different dates. The daily output records whether each value was measured or filled.

![From feeder records and scale measurements to daily records and phenotypes](docs/figures/workflow.svg)

## Try it with eight synthetic pigs

```r
install.packages("remotes")  # once
remotes::install_github("Akitamato/ZhenMeasure")
library(ZhenMeasure)

demo <- system.file("extdata", "demo", package = "ZhenMeasure", mustWork = TRUE)
out <- tempfile("zm-demo-")
x <- run_zhen_measure(data_path = file.path(demo, "STANDARD", "raw", "visits.csv"),
                      data_type = "STANDARD", output_dir = out, threads = 1L)
x$phenotypes[, c("animal_id", "ADG_g", "ADFI_g", "FCR")]
```

This example contains 4,800 synthetic visits from eight animals. The result has eight rows. ADG and ADFI are in grams per day. FCR is kilograms of feed per kilogram of gain. Open the printed output directory with `normalizePath(out)` to inspect the CSV files.

![Measured and cleaned series from a synthetic teaching example](docs/figures/demo-qc.png)

[Run the same example with another device](docs/user-guide.md) · [Prepare standard data](inst/standard-input/standard-input-guide.md) · [Read observed zeros and missing values](docs/zero-and-missing.md). This repository includes R package source, synthetic teaching inputs and user documentation. Example animals and measurements are fictional.
