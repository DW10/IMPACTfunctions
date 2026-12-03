
# IMPACTfunctions <img src="man/figures/logo.png" align="right" height="139" alt="IMPACTfunctions logo" />

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/SAFEHR-data/IMPACTfunctions/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/SAFEHR-data/IMPACTfunctions/actions/workflows/R-CMD-check.yaml)
[![License:
MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

IMPACTfunctions is an R package for building study datasets from the
IMPACT peri-operative dataset. It provides functions to select a cohort,
filter medications and flowsheets for it, and calculate one feature per
patient. The functions warn when something is clinically doubtful, such
as summing doses recorded in different units, and use shared
dictionaries so that analyses are consistent between users and datasets.

> **Under development.** Functions may change between versions without
> backward compatibility. Reporting issues and bugs is part of how we
> validate both the package and the dataset, and is very welcome.

## Installation

``` r
pak::pkg_install("SAFEHR-data/IMPACTfunctions", upgrade = TRUE)
```

> 🔒 **On UCLH RStudio Server?** The network proxy can block the
> download. See [Installing the package on RStudio
> Server](https://impactfunctions.dylanwhitaker.co.uk/articles/FAQ.html#installing-the-package-on-rstudio-server-uclh-network)
> in the FAQ.

## Example

``` r
library(IMPACTfunctions)
library(dplyr)

# Open an extract (or use load_synthetic_dataset() to try the package without data)
impact <- load_dataset(folder_path = "/IMPACT_data/20261112",
                       prefix = "Periop_",
                       suffix = ".parquet")

# Tonsillectomy cohort with complete admission records
cohort <- cohort_complete_admissions(Procedures) %>%
  cohort_procedure_codes(cohort_name = "Tonsillectomy",
                         include_OPCS = c("F34", "F35")) %>%
  collect()

# Morphine given after surgery, as a total dose per admission
morphine <- filter_medication(cohort, medication = "morphine sulfate",
                              search_column = "simple_generic_name",
                              timeframe = "post_op")

cohort <- calculate_medication_feature(cohort, MAR = morphine,
                                       format = "joined",
                                       feature = "sum_dose",
                                       feature_name = "post_op_morphine_mg")
```

## Documentation

- [Get
  started](https://impactfunctions.dylanwhitaker.co.uk/articles/IMPACTfunctions.html):
  loading data, the function families and what each covers.
- [Worked
  example](https://impactfunctions.dylanwhitaker.co.uk/articles/worked_example.html):
  a tonsillectomy study dataset built from start to finish.
- [Articles](https://impactfunctions.dylanwhitaker.co.uk/articles/):
  cohorts, medications, flowsheets and PCA.
- [Reference](https://impactfunctions.dylanwhitaker.co.uk/reference/):
  every function.
- [FAQ](https://impactfunctions.dylanwhitaker.co.uk/articles/FAQ.html):
  common errors and how to fix them.

Package version 0.2.0.9000, tested against the IMPACT extract dated
`20261112`.

## Contributing

Bug reports and pull requests are welcome. See
[CONTRIBUTING.md](.github/CONTRIBUTING.md), or open an
[issue](https://github.com/SAFEHR-data/IMPACTfunctions/issues).

## Acknowledgments

Package written using the [R Packages book](https://r-pkgs.org/).
