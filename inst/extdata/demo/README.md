# Synthetic teaching data

These are six representations of the same eight fictional pigs. The input files, mappings and animal metadata are dedicated to the public domain under [CC0 1.0 Universal](https://creativecommons.org/publicdomain/zero/1.0/). Example scripts use the package's MIT license.

Each device directory has a `raw/` folder. Native devices also have a `format/mapping.json` file. The `shared/` directory holds supporting metadata. From a writable copy of this directory, run `Rscript tools/quick-start.R STANDARD`, or replace STANDARD with a device name. The script prints the eight output phenotypes. Give a new or empty output directory as its second argument.

The `alternate/` directory contains a standalone standard workbook. The separate `advanced/` directory contains a larger synthetic cohort with 30 animals, a cohort assignment and independent test-weighing metadata. Its 30 animals include the original eight.
