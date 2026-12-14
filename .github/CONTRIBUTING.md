# Contributing to IMPACTfunctions

Thanks for helping. Bug reports, questions about the data and pull requests are all welcome.

- **Found a bug or a confusing error?** Open an [issue](https://github.com/SAFEHR-data/IMPACTfunctions/issues). The "error message / broken function" template asks for what we need to reproduce it.
- **Adding a function?** UCLH colleagues can follow the [SLAB guide on contributing to an R package](https://uclh.slab.com/posts/how-to-contribute-to-an-r-package-kkfuh997?shr=a5jb3q7t0av7r0z9e22b36l5) (UCLH network only).

Never commit real patient data, or a path that reveals where it lives.

# Branches and pull requests

- Branch from `dev` and open your pull request against `dev`. `main` only receives release merges.
- Add a bullet to the top section of `NEWS.md` describing any user-facing change.
- Create or update the relevant vignette when you add a function or change what one does (see [Vignettes](#vignettes)).
- Run `devtools::document()`, `devtools::test()` and `devtools::check()` before opening the PR. CI runs `R CMD check` on R release and R oldrel.
- Pull requests into `main` get a Netlify preview of the pkgdown site.

# Tests

The package uses [`testthat`](https://testthat.r-lib.org/) (3rd edition). Tests live in `tests/testthat/`, generally one file per `R/` source file (e.g. `R/cohort_enforce.R` -> `tests/testthat/test-cohort_enforce.R`).

## Running tests

Run the whole suite from the package root:

```r
devtools::test()
```

Run a single test file while you're working on it:

```r
devtools::load_all()
testthat::test_file("tests/testthat/test-cohort_enforce.R")
```

`R CMD check` (so also `devtools::check()` and the `R-CMD-check.yaml` GitHub Action) runs the whole suite automatically via `tests/testthat.R` - no separate CI step is needed.

## Adding a new test file

1. Create `tests/testthat/test-<name of the R file you're testing>.R`, e.g. a new `R/foo.R` gets `tests/testthat/test-foo.R`.
2. Use the shared fixtures from `tests/testthat/helper-synthetic.R` (`test_procedures`, `test_demographics`, `test_hospitalmar`, `test_measurements`) rather than calling `load_synthetic_dataset()` yourself - they're loaded once per test session and reused across all test files.
3. Prefer **oracle-style assertions** over hardcoded numbers: compute what you expect independently (e.g. with a plain `dplyr::filter()` on the collected fixture) and check the function's output against that, rather than asserting a fixed row count or value. The synthetic dataset generator is seeded and stamped with the package version (see `generate_synthetic_dataset()`), so it's stable for a given version - but not guaranteed to stay byte-identical once the generator or dataset is updated in a future version. A hardcoded expected count would silently rot when that happens; an oracle-style assertion keeps working.
4. If your test calls a `cohort_enforce_*()`-style function with `add_to_eligability_criteria = TRUE`, call `local_reset_eligibility_criteria()` (from `helper-synthetic.R`) at the top of the `test_that()` block first. This clears the package's global `eligibility_criteria` tracker before the test and again afterwards, so tests don't leak state into each other or trigger its "applied the same criteria twice" warning.
5. Run `devtools::test()` before opening a PR.

## Testing against a real dataset locally

Tests that need a real (non-synthetic) IMPACT extract go in a `tests/testthat/test-local-*.R` file, gated by `skip_if_no_local_data()` (see `tests/testthat/helper-local-data.R`). These never run in CI and are skipped for anyone who hasn't opted in. To run them yourself, set (e.g. in a project-level `.Renviron`, which is gitignored):

```
IMPACTFUNCTIONS_LOCAL_DATA_PATH=/path/to/a/real/IMPACT/extract
```

Never commit real patient data, or a path that reveals where it lives, to the repository.

# Vignettes

The vignettes in `vignettes/` are the articles on the pkgdown site. They are how most users learn the package, so keep them in step with the code.

**When you add a function or change what one does, create or update the relevant vignette in the same pull request.** That includes new arguments, new options (such as a new `feature` type), changed defaults, renamed functions and changed output columns.

- **Changed function:** find the vignettes that use it (search `vignettes/` for its name) and update the examples and the text around them.
- **New function in an existing family:** add it to that family's vignette, and to the function-family table in `vignettes/IMPACTfunctions.Rmd` (Get started).
- **New family or a new kind of data:** write a new vignette. Add it to `articles:` in `_pkgdown.yml`, link it from Get started, and point to it from the function's help page with `@seealso vignette("<name>")`.
- **Renamed or removed vignette:** add a `redirects:` entry in `_pkgdown.yml` so old links still work.

Writing them:

- Use the synthetic dataset (`load_synthetic_dataset()`), so every vignette builds in CI without real data.
- If the synthetic data can't support an example yet, set `eval = FALSE` on that chunk, explain why in the text and link the issue that tracks adding the data. Never fake output.
- Check the build with `devtools::build_vignettes()` or `pkgdown::build_articles()`. `devtools::check()` also builds them.

# Updating the dictionaries

The IMPACT dictionaries (table names, medication routes, opioid equivalence, dose units, PCA flowsheets) live in a Google Sheet and are copied into `data/` by `data-raw/IMPACT_dicts.R`. When an issue asks for a dictionary change:

1. Update the Google Sheet so it matches the agreed names.
2. Search the package for anything that uses the old name and update it.
3. Run `devtools::load_all()` then `generate_synthetic_dataset(clear_cache = TRUE)` to regenerate the synthetic dataset.
4. Run `data-raw/IMPACT_dicts.R` (it asks you to log in to Google) to refresh the files in `data/`.
5. Run `devtools::check()` to make sure the vignettes still build, bump the version with `usethis::use_version()` and open a PR that references the issue.
6. Tell users they need to update the package to get the new dictionaries.
