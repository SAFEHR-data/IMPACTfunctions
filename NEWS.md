# IMPACTfunctions 0.2.0.9002

## Breaking changes

* `search_flowsheet_name()` now takes `string` before `flowsheet`. Positional
  calls written for 0.2.0 need updating.
* `calculate_flowsheet_feature(feature = "list_values")` now returns a single
  `"|"`-separated string per link column instead of a list-column.

## PCA data

* `proccess_pca_data()` bug fixes (reported from UCLH use):
  * The cumulative dose count is now multiplied by the fitted bolus size to
    give mg. It was divided, which gave wrong totals for any bolus other than
    1 mg (#107).
  * The bolus candidates are in mg for every drug: fentanyl is now 0.02 / 0.04
    mg (it was 25 / 50, mcg values compared with mg), and oxycodone (0.5, 1,
    1.5, 2 mg) is added. New argument `bolus_candidates` lets sites supply
    their own (#108).
  * The bolus size is fitted against `volume_given` when there is no
    `mg_given` row. With neither, the dose count is left out with a warning;
    previously the first candidate (0.5 mg for morphine) was used silently
    (#109).
  * Nurse-controlled analgesia (NCA) rows, previously dropped, are now treated
    as the amount given in each hour and returned with the new column
    `delivery = "NCA"` (PCA rows have `delivery = "PCA"`). Admissions with NCA
    rows only are also handled (#110).

## Flowsheet data

* `search_flowsheet_name()` follows the `search_drug_names()` pattern:
  `search_column` defaults to both `flowsheet_question_name` and
  `flowsheet_row_epic_id`, soft search matches either, and strict search on
  `flowsheet_row_epic_id` works (it previously errored, which also broke
  `filter_flowsheet_data(check_search = TRUE)` with that column).
* `calculate_flowsheet_feature()`:
  * gains `feature = "median_values"`.
  * coerces `value` to numeric for `"sum_values"`, `"mean_values"` and
    `"median_values"`.
  * the multiple-flowsheet check now fires: mixing flowsheet IDs aborts unless
    `override_flowsheet_check = TRUE`. Previously it never triggered.
  * warns, rather than aborting with an empty "Multiple flowsheet IDs" error,
    when the filtered flowsheet has no rows.
* `filter_flowsheet_data()` works when `timeframe` is not supplied. Its
  documented default previously failed with "object 'timeframe_df' not found".

## Documentation

* The intro vignette is now the "Get started" page (`vignette("IMPACTfunctions")`),
  with an overview of every function family and the article that covers it (#79).
* The README is shorter and links to the website. The function coverage table
  moved to Get started.
* The pkgdown reference index is grouped by function family, and articles have
  readable titles.
* The "Selecting cohorts" article is rewritten: complete admissions, single
  criteria and `diagnostics = TRUE`, OPCS code rules, combining and flagging
  cohorts, and reporting with `eligibility_criteria`. It no longer mentions
  functions that don't exist (#79).
* "Extracting features" is split into new "Medications" and "Flowsheets"
  articles that cover every argument of the search, filter and calculate
  functions, including `mar_source`, routes, the safety checks, OME and the
  multiple-flowsheet check. Old links redirect to Medications (#79).
* New "Worked example" article builds a tonsillectomy analgesia study dataset
  from start to finish: cohorts, patient characteristics, analgesia before and
  during surgery, recovery opioids, pain scores and procedure duration, with a
  table of the study's steps the package doesn't yet cover (#79).
* New "Procedure times" article explains how `calculate_procedure_times()`
  picks start and end times, with a worked example and how to choose the width
  limits. The "PCA data" article is rewritten for `fetch_pca_data()`,
  `proccess_pca_data()`, `pca_diagnostics()` and `filter_medication(mar_source =
  "PCA")`. Both are shown without output until the synthetic data has `Phases`
  and PCA flowsheets (#91). This completes the vignette overhaul (#79).
* New `CONTRIBUTING.md` with the branch workflow, how to run and add tests, and
  how to update the dictionaries. These developer notes moved out of the FAQ.

## Medication data

* `search_drug_names()` errors on an invalid `search_column` and requires a
  single column for strict search.

# IMPACTfunctions 0.2.0

First tagged release. CI runs again, there is a test suite, and the
cohorting bugs listed in the v0.2.0 milestone are fixed.

## Breaking changes

* **Opioid equivalence (OME) values change.** The OME formula divided the dose
  by the opioid equivalence factor instead of multiplying by it, and `sum_ome`
  in `calculate_medication_feature()` summed the raw `dose` column instead of
  `ome`. Both are fixed (#62), so OME results will differ from earlier versions.

## Medication data

* `preproccess_MAR()` gains `standardise_units` (default `TRUE`), which converts
  `dose` into a common `dose_mg` column using the new `dictionary_dose_units`
  dictionary. Units that cannot be safely converted are left as `NA` and listed
  in a warning (#62).
* `calculate_medication_feature()` checks dose units before summing: silent when
  everything is in mg, a warning for a single non-mg unit, and an error for mixed
  units.
* `filter_medication()` and `filter_flowsheet_data()` replace
  `extract_medication()` and `extract_flowsheet_data()`. The old names still work
  but are deprecated.
* New PCA functions: `fetch_pca_data()`, `proccess_pca_data()` and the
  interactive `pca_diagnostics()` dashboard (#52). The `dictionary_flowsheet_pca`
  dataset is now documented.

## Cohorting fixes

* `cohort_enforce_single_procedure()` no longer errors on Arrow tables
  ("Slicing grouped data not supported in Arrow") (#60).
* `cohort_procedure_codes()`:
  * attaches `cohort_name` to the result; previously the argument was silently
    ignored (#58).
  * honours `add_to_eligability_criteria = FALSE` in the uncoded-removal step as
    well (#59).
  * the Exclusion row in `eligibility_criteria` now lists the `exclude_OPCS`
    codes instead of the `include_OPCS` codes.

## Infrastructure

* GitHub Actions work again (#43, #9). The repository only allows local
  actions, so the workflows now run in `rocker/r-ver` containers using plain
  shell and R steps: R CMD check on R release and R 4.4, a version-increment
  check on PRs into `main`, and the pkgdown site deploy to Netlify.
* R CMD check is clean of warnings, and CI fails on any new warning.
* New testthat suite covering the cohorting, eligibility, medication, flowsheet,
  PCA helper and search functions, using the synthetic dataset.
* `zoo` is now listed in `Imports`.
* Added a pkgdown website for the package, built and deployed automatically via
  GitHub Actions.

## Loading a dataset

* `load_dataset()` now **returns** the dataset as an `impact_dataset` object, in
  the same way that `read_csv()` returns a tibble, rather than only writing the
  tables into the global environment as a side effect:

  ```r
  impact <- load_dataset("~/data/IMPACT/full_extract", prefix = "SCB_Periop_")
  impact$Procedures
  ```

  An `impact_dataset` is a named list of arrow bindings that also records where
  the dataset was read from and when. `names()`, `$`, `[[` and `[` all work as
  they would on a list, and `print()` gives a summary of the tables and their
  dimensions.

* **This is backwards compatible.** `load_dataset()` still attaches the tables
  to your environment by name, because most functions in this package default to
  bare table names (for example `extract_medication(MAR = HospitalMar)`).
  Existing scripts do not need to change.

* New `attach_dataset()` makes that step explicit and optional. Use
  `load_dataset(..., attach = FALSE)` to leave your environment untouched, and
  `attach_dataset(impact)` to attach the tables later. `attach_dataset()` warns
  when it overwrites an existing object rather than doing so silently, and takes
  an `envir` argument so it need not target the global environment.

* `load_synthetic_dataset()` now returns an `impact_dataset` too, so real and
  synthetic data are handled the same way. `list2env(load_synthetic_dataset(),
  envir = .GlobalEnv)` continues to work, but `attach_dataset()` is preferred.

* New `is_impact_dataset()`.

## Bug fixes

* `load_dataset()` no longer errors when it encounters an extract containing the
  `anesthesia_csn` spelling. The column-renaming branch referred to `names[i]`,
  which resolves to the base function `names`, so the load aborted with
  `object of type 'builtin' is not subsettable` instead of repairing the name.
  It now renames the column as intended, and no longer relies on a tidyselect
  behaviour deprecated since tidyselect 1.1.0.
