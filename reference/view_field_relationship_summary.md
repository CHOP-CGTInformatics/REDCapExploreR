# View a field relationship summary

Shows a searchable Relationships table with upstream and downstream
chains, and a Metadata References table with original expressions,
interpretation findings, and expandable reference occurrences. The
viewer also shows the field definition and inspection coverage.

## Usage

``` r
view_field_relationship_summary(relationships, page_length = 25)
```

## Arguments

- relationships:

  A report from
  [`field_relationship_summary()`](https://chop-cgtinformatics.github.io/REDCapExploreR/reference/field_relationship_summary.md).

- page_length:

  Number of rows shown per table page.

## Value

An `htmltools` browsable HTML object.

## Details

Viewer sections follow the order of the R report. **Field** lays out the
selected field's metadata as **Attribute** and **Value** pairs.
**Relationships**, **Metadata References**, and **Project Coverage** use
readable labels for their R columns. **Project Diagnostics** and **Full
Inspection Log** appear when requested in the R report. The log uses the
R column names.

In **Relationships**, expand **Field definition** in **Related Field
Definition**. In **Metadata References**, expand a count in **Reference
occurrences** to see the reference text and character positions. Expand
**Technical details** in **Details** for identifiers and other
supporting information in **Metadata References** or **Project
Diagnostics**. See
[`field_relationship_summary()`](https://chop-cgtinformatics.github.io/REDCapExploreR/reference/field_relationship_summary.md)
for the column definitions and an example that traces a finding into the
log.

## Examples

``` r
relationships <- field_relationship_summary("weight_kg", mock_codebook)
if (FALSE) { # \dontrun{
view_field_relationship_summary(relationships)
} # }
```
