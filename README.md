
<!-- README.md is generated from README.Rmd. Please edit that file -->

# REDCapExploreR <a href="https://chop-cgtinformatics.github.io/REDCapExploreR/"><img src="man/figures/logo.png" align="right" height="138" /></a>

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![R-CMD-check](https://github.com/CHOP-CGTInformatics/REDCapExploreR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/CHOP-CGTInformatics/REDCapExploreR/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/CHOP-CGTInformatics/REDCapExploreR/branch/main/graph/badge.svg)](https://app.codecov.io/gh/CHOP-CGTInformatics/REDCapExploreR?branch=main)
<!-- badges: end -->

REDCapExploreR provides exploratory tools for REDCap projects accessed
through the REDCap API. Use it to build structured codebooks, review
form completion with record status dashboards, and generate general data
quality reports.

## Installation

You can install the development version of REDCapExploreR like so:

``` r
devtools::install_github("CHOP-CGTInformatics/REDCapExploreR")
```

## Core workflows

Store REDCap credentials outside your scripts, then pass them to the
build functions:

``` r
library(REDCapExploreR)

redcap_uri <- Sys.getenv("REDCAP_URI")
token <- Sys.getenv("REDCAP_TOKEN")

status_data <- build_record_status_data(
  redcap_uri = redcap_uri,
  token = token
)
plot_record_status(status_data)

codebook <- build_codebook(redcap_uri = redcap_uri, token = token)
quality_report <- build_quality_report(redcap_uri = redcap_uri, token = token)
```

Quality reports include selected checks, thresholds, evaluation date,
and package version in `quality_report$metadata$settings`. Their printed
overview also states how many field-row values were eligible for
missingness assessment.

The package includes `mock_redcap_project`, `mock_record_status_data`,
`mock_codebook`, and `mock_quality_report` for offline exploration. See
[Get
Started](https://chop-cgtinformatics.github.io/REDCapExploreR/articles/REDCapExploreR.html)
for an overview, the [function
reference](https://chop-cgtinformatics.github.io/REDCapExploreR/reference/index.html)
for complete API documentation, and the [quality report
article](https://chop-cgtinformatics.github.io/REDCapExploreR/articles/quality-report.html)
for a comprehensive guide to quality report checks, output elements, and
assumptions.

## Field relationships

What does `weight_kg` depend on, and where does REDCap use it? Try
`field_relationship_summary()` with the bundled codebook to find
settings to review before changing the field. The example runs offline
on project metadata.

``` r
library(REDCapExploreR)
report <- field_relationship_summary("weight_kg", mock_codebook)
report$relationships |>
  dplyr::select(item_name, direction, connection) |>
  knitr::kable(col.names = c("Item", "Direction", "Connection"))
```

| Item                | Direction  | Connection |
|:--------------------|:-----------|:-----------|
| baseline_weight_kg  | upstream   | direct     |
| bmi                 | downstream | direct     |
| visit_summary       | downstream | direct     |
| starting_weight     | downstream | direct     |
| weight_at_entry     | downstream | direct     |
| diagnostic_example  | downstream | direct     |
| custom_record_label | downstream | direct     |
| weight_review       | downstream | indirect   |

- **Upstream (1).** The `@DEFAULT` action tag on `weight_kg` reads from
  `baseline_weight_kg`.
- **Direct downstream (6).** `bmi` uses weight in its calculation.
  `starting_weight` and `weight_at_entry` use it in action tags.
  `visit_summary` displays and embeds it. `diagnostic_example` and the
  `custom_record_label` project setting use it in display text.
- **Indirect downstream (1).** The branching logic on `weight_review`
  reads `bmi`, which in turn uses `weight_kg`.

**Conceptual guide.** The diagram illustrates one path through the
bundled example. The function returns a list of R tables.

<img src="man/figures/field-relationship-chain.png" width="380"
  alt="Selected references around weight_kg. The upstream field baseline_weight_kg supplies its default. The bmi calculation is a direct downstream use, and weight_review uses bmi in branching logic, an indirect downstream use." />

`report$relationships` contains the same overview columns as the
viewer’s **Relationships** table. Expand **Field definition** in the
viewer’s **Related Field Definition** column or use
`related_field_definition` in R.

Use **Metadata References** (`report$metadata_references`) to see the
original expressions behind the diagram’s downstream path. The BMI
calculation uses `[weight_kg]` directly, and the branching logic on
`weight_review` uses `[bmi]`.

``` r
report$metadata_references |>
  dplyr::filter(dependent_name %in% c("bmi", "weight_review")) |>
  dplyr::select(dependent_name, expression) |>
  knitr::kable(col.names = c("Metadata item", "Original expression"))
```

| Metadata item | Original expression                   |
|:--------------|:--------------------------------------|
| bmi           | \[weight_kg\] / (\[height_cm\]/100)^2 |
| weight_review | \[bmi\] \> 30                         |

An occurrence is one appearance of a reference. The `visit_summary`
field note contains `[weight_kg]` twice, so **Reference occurrences**
shows **2 occurrences**. Expand the count in the viewer or read the
row’s `details$occurrences` in R.

Use `view_field_relationship_summary(report)` to browse the report.
**Field** (`report$field`) describes the selected field. **Project
Coverage** (`report$coverage`) summarizes the metadata available across
the codebook and counts locations with interpretation limits. Request
**Project Diagnostics** (`report$diagnostics`) with
`include_diagnostics = TRUE` to see those findings, or **Full Inspection
Log** (`report$inspection_log`) with `include_inspection_log = TRUE` to
trace individual metadata locations. See the [field relationships
article](https://chop-cgtinformatics.github.io/REDCapExploreR/articles/field-relationships.html)
for the full walkthrough.

## Collaboration

We invite you to give feedback and collaborate with us! If you are
familiar with GitHub and R packages, please feel free to submit a [pull
request](https://github.com/CHOP-CGTInformatics/REDCapExploreR/pulls).
Please do let us know if REDCapExploreR fails for whatever reason with
your database and submit a bug report by creating a GitHub
[issue](https://github.com/CHOP-CGTInformatics/REDCapExploreR/issues).

Please note that this project is released with a [Contributor Code of
Conduct](https://github.com/CHOP-CGTInformatics/REDCapExploreR/blob/main/CONDUCT.md).
By participating you agree to abide by its terms.
