# ![ZhenMeasure — quality control for pig feed intake and body weight](docs/figures/workflow.svg)

<p align="center">
  <a href="README_zh.md"><strong>简体中文</strong></a> ·
  <a href="#run-the-demo">Demo</a> ·
  <a href="#use-your-own-data">Inputs</a> ·
  <a href="docs/user-guide.md">Guide (中文)</a> ·
  <a href="https://github.com/Akitamato/ZhenMeasure/releases/latest">Releases</a>
</p>

**ZhenMeasure** checks raw records from electronic pig feeding stations in R. It processes feed intake and body weight separately, so a missing weight doesn't discard that day's valid feed intake. Trace a visit to the daily total, then calculate growth and feed efficiency over each pig's test period.

## Run the demo

Use **R 4.1 or later**. This example follows eight fictional pigs for 100 days. It reads a standard table included in the package.

```r
install.packages("remotes")  # Once
remotes::install_github(
  "Akitamato/ZhenMeasure",
  ref = "v1.5.2", upgrade = "never"
)
```

```r
library(ZhenMeasure)

demo <- system.file(
  "extdata", "demo",
  package = "ZhenMeasure", mustWork = TRUE
)
input <- file.path(
  demo, "STANDARD", "raw", "visits.csv"
)
out <- tempfile("zm-demo-")

x <- run_zhen_measure(
  data_path = input,
  data_type = "STANDARD",
  output_dir = out
)
cols <- c(
  "animal_id", "ADG_g", "ADFI_g", "FCR"
)
as.data.frame(x$phenotypes)[cols]
normalizePath(out)
```

**4,800 visits → 800 daily records → 8 phenotype rows.** Here is the first pig in the [v1.5.2 demo](https://github.com/Akitamato/ZhenMeasure/releases/tag/v1.5.2), with values rounded for display.

| Field | Pig `000101` | Meaning |
|---|---:|---|
| `ADG_g` | 755.87 | Average daily gain (g/day) |
| `ADFI_g` | 2,521.12 | Average daily feed intake (g/day) |
| `FCR` | 3.631 | Kilograms of feed per kilogram gained |

The last command prints a temporary folder. To keep the CSVs, set `output_dir` to a new folder in your project. [Installation help and offline options (中文)](docs/installation.md)

## What changed for pig 000101?

![March 17, a rate cap reduces daily intake from 2,376 g to 1,958.5 g. March 31, a 175 kg reading is rejected and the other weighing of 63.239 kg is retained.](docs/figures/demo-qc.png)

- **March 17 · Feed intake.** The feeder reported 460 g in 15 seconds. At the default limit of 170 g/min, this visit contributed **42.5 g**. The other visits still counted. The raw sum of 2,376 g became **1,958.5 g**.
- **March 31 · Weight.** The scale recorded two weights. The 175 kg reading exceeded the configured range. The day retained its measured weight of **63.239 kg**.

<details>
<summary><strong>Find the capped visit in your own run</strong></summary>

```r
visits <- as.data.frame(x$corrected_records)
subset(
  visits,
  animal_id == "000101" &
    feed_record_action == "rate_cap",
  select = c(
    record_date, duration_sec,
    raw_feed_g, feed_counted_g
  )
)
```

`raw_feed_g` is the original amount in grams. `feed_counted_g` is the contribution to the first daily sum. Later daily corrections and estimates stay in the daily table. The visit export covers retained rows only.

</details>

### Which file should I open?

| Question | CSV | What to look for |
|---|---|---|
| How much did a pig eat that day? | `daily_records.csv` | Use `daily_feed_g`. Check `feed_was_observed`, `is_imputed_feed` and `is_imputed_wt` for measurement gaps. |
| Why did a visit change? | `corrected_records.csv` | Compare `raw_feed_g` and `feed_counted_g` alongside `feed_record_action` and `feed_day_range_rejected`. |
| What was the final result? | `phenotypes.csv` | Check the start and end dates and weights before comparing ADG, ADFI or FCR. |
| How many records did QC affect? | `qc_overall_summary.csv` and `qc_summary.csv` | Check the screening and quality-control counts. |

**Do not sum `imported_daily_feed_g` across visits.** The imported total can repeat on each row.

**A confirmed zero differs from a missing reading.** In the demo, pig `000103` had six measured zeros on April 6. Pig `000104` had no intake measurement on April 10 and received an estimate. [Inspect both examples (中文)](docs/zero-and-missing.md)

## Use your own data

**Standard input.** Start with [a CSV](inst/extdata/demo/STANDARD/raw/visits.csv), [an Excel workbook](inst/extdata/demo/alternate/standard-visits.xlsx) or an R data frame. Each row represents one visit or one independent weighing. These six columns are a useful starting point.

```text
animal_id,record_date,start_time,duration_sec,feed_g,weight_g
```

Keep IDs as text. Enter `0` only for a confirmed zero intake. Leave missing or uncertain values blank. For kilograms, use `feed_kg` and `weight_kg` together. Keep the same units throughout a table or directory.

<details>
<summary><strong>Check the format before a full run</strong></summary>

```r
template <- ZhenM_create_standard_template(
  format = "standard", example = TRUE
)
ZhenM_check_standard_data(data = template)
```

This short example demonstrates the layout. For a complete data frame, use `run_zhen_measure(data = df, output_dir = out)` with a fresh output folder. For CSV, TSV, TXT, XLSX, XLS or a folder of matching files, use `data_type = "STANDARD"` and `data_path`. Supply `visit_id` when times are missing and visits might look identical. [Standard input guide (中文)](inst/standard-input/standard-input-guide.md)

</details>

**Device exports.** The same eight pigs are available in all five native formats. Choose a sample below to see its raw files and column mapping. Check the columns and units against your own export before reusing a mapping.

[Yangxiang](inst/extdata/demo/YANGXIANG) · [FIRE](inst/extdata/demo/FIRE) · [NEDAP](inst/extdata/demo/NEDAP) · [BOSI](inst/extdata/demo/BOSI) · [Zhongliang](inst/extdata/demo/ZHONGLIANG)

<details>
<summary><strong>Run a native format with the bundled files</strong></summary>

Change `device` to `"YANGXIANG"`, `"FIRE"`, `"NEDAP"`, `"BOSI"` or `"ZHONGLIANG"`. This example uses the `demo` folder defined above.

```r
device <- "NEDAP"
birth <- if (device != "YANGXIANG") {
  file.path(demo, "shared", "birth.csv")
}
folder <- file.path(demo, device)
z <- run_zhen_measure(
  data_path = file.path(folder, "raw"),
  data_type = device,
  format_path = file.path(
    folder, "format", "mapping.json"
  ),
  birth_info_path = birth,
  output_dir = tempfile("zm-device-")
)
nrow(z$phenotypes)
```

</details>

## Settings that affect results

- **Eligibility.** Since [v1.5.2](NEWS.md), all inputs count whole missing dates from the first through the last record. At the default 15% limit, 9 missing dates in 60 pass this check and 10 fail. A day with a visit but no weight counts as recorded. Other checks, including weight coverage, still apply. Set `max_missing_rate` under `national_standard` to change the limit. Remove the old `missing_rate_mode` option.
- **Filling gaps.** The default uses a shared-parameter Kalman model for weight and medians from nearby days for missing daily intake. Compensation for partial intake loss within a day is off by default.
- **More traits.** Set `feeding_traits = "all"` for meal, visit and resilience traits in `feeding_phenotypes.csv`. Two cohort-relative traits require `cohort_map`. For residual feed intake, use `ZhenM_calc_rfi()` with a comparison group. [Standardised age](man/ZhenM_calc_standard_age.Rd) and [gain](man/ZhenM_calc_standard_adg.Rd) require additional measurements. [Explore the 30-pig example](inst/extdata/demo/advanced)
- **Larger batches.** `threads` defaults to 1. Set a positive integer for parallel file reading and weight checks. Single files are read serially.

Use `?run_zhen_measure` for arguments and `citation("ZhenMeasure")` to cite the installed version. [Report an issue](https://github.com/Akitamato/ZhenMeasure/issues) with a small synthetic example and your package version.

[Licenses](docs/licensing.md) · Code **MIT** · Synthetic data **CC0** · Documentation and figures **CC BY 4.0**
