# Summarize how a REDCap field is related to project metadata

Identifies upstream references and downstream uses of one REDCap field
using a codebook's metadata. Helps reviewers explore project structure
and locate configuration to inspect before changing a field.

## Usage

``` r
field_relationship_summary(
  field,
  codebook,
  include_diagnostics = FALSE,
  include_inspection_log = FALSE
)
```

## Arguments

- field:

  One exact dictionary field name, including checkbox parent names.

- codebook:

  A codebook returned by
  [`build_codebook()`](https://chop-cgtinformatics.github.io/REDCapExploreR/reference/build_codebook.md).

- include_diagnostics:

  Include project-wide interpretation findings as an additional
  `diagnostics` tibble (Project Diagnostics). Default is `FALSE`.

- include_inspection_log:

  Include the project-wide inventory of metadata locations, reference
  findings, and exclusions as an additional `inspection_log` tibble.
  Default is `FALSE`. This is independent of `include_diagnostics`.

## Value

A list with classes `redcap_field_relationship_summary` and `list`,
containing four tibbles by default:

- `field` (Field): one row with the selected field's definition and
  context. The viewer shows its columns as **Attribute** and **Value**
  pairs.

- `relationships` (Relationships): related fields and settings with
  their direction, connection, reference chain, and interpretation note.
  The `related_field_definition` list-column contains the related
  field's dictionary metadata.

- `metadata_references` (Metadata References): grouped references and
  interpretation findings for the selected field and related items. The
  `details` list-column holds technical metadata, chain paths, and
  individual reference occurrences.

- `coverage` (Project Coverage): project-wide source counts,
  interpretation limits, and exclusions.

Optional tibbles are `diagnostics` (project-wide interpretation
findings, when `include_diagnostics = TRUE`) and `inspection_log` (the
full inspection inventory, when `include_inspection_log = TRUE`).

## Details

A codebook supplies field definitions, expressions, and event/repeat
context needed to interpret references. Build it once to explore several
fields without repeated API calls. Record data is not needed. Older
codebooks without complete definitions must be rebuilt.

Use dictionary field names rather than labels or exported checkbox
columns. For example, supply `symptoms`, not `symptoms___fever`.

## Relationships

Each related item appears once per direction. R and the viewer show the
same columns with these labels:

- `item_name` (**Item**) is the field name or project setting key.

- `direction` (**Direction**) is `"upstream"` for an input the selected
  field depends on, or `"downstream"` for an item that uses it.

- `item_kind` (**Kind**) is `"field"` or `"project_setting"`.

- `form_name` (**Instrument**) and `field_label` (**Label**) identify
  the instrument and display label of a related field.

- `connection` (**Connection**) is `"direct"` for one reference step or
  `"indirect"` for two or more.

- `reference_chain` (**Reference chain**) shows one shortest path,
  starting with the selected field. Arrows point toward the item that
  uses the reference, including when they point back toward the selected
  field.

- `interpretation_note` (**Interpretation note**) describes any limits
  along the displayed chain.

- `related_field_definition` (**Related Field Definition**) is a one-row
  table of the related field's dictionary metadata. Expand **Field
  definition** in the viewer. Project settings have an empty definition.

Chains describe links between fields and settings. Review event, arm,
and repeating-instance context when deciding how a reference applies.

## Metadata References

Each row groups matching occurrences in the same metadata location and
expression or records an additional interpretation finding.

- `entry_type` (**Entry type**) is `"reference"` or
  `"interpretation_issue"`.

- `dependent_name` (**Metadata item**) is the field or project setting
  containing the expression.

- `metadata_column` (**Metadata location**) identifies where the
  expression appears, such as `field_note` (**Field note**).

- `choice_code` (**Containing choice code**) and `referenced_choice`
  (**Referenced choice**) appear when applicable. See Checkbox
  references.

- `relationship` (**Relationship type**) identifies the kind of use,
  such as **Calculation** (`calculation_input`). The viewer adds the
  action tag when present.

- `expression` (**Original expression**) is the original REDCap
  expression or display text.

- `explanation` (**Explanation**) describes the use on a reference row
  in plain language.

- `occurrence_count` (**Reference occurrences**) counts appearances of
  the matching reference. Additional findings have zero occurrences.

- `interpretation_note` (**Interpretation note**) describes any limit
  for that row.

- `details` (**Details**) holds supporting metadata and chain paths.
  `path` gives occurrence IDs and `field_path` gives the item names in
  order. Additional findings can include `issue_occurrence_ids` from the
  inspection.

Expand **Reference occurrences** in the viewer, or read the
`occurrences` table in the R row's `details`. It gives the text as
written, the first and last character positions (counting from 1), and
an `occurrence_id`. IDs are assigned across the codebook before related
occurrences are selected, so a field's report can contain gaps. Use
`dplyr::bind_rows(purrr::map(report$metadata_references$details, "occurrences"))`
to combine those tables.

## Interpreting references

A blank **Interpretation note** means the report detected no
interpretation limit for that row. Use the original configuration to
verify how expressions behave in REDCap. Findings covered by reference
rows appear in their notes. Additional findings have their own rows.

In Metadata References `details`, `field_matched` records whether the
field exists in the dictionary. The `resolution` value is `"resolved"`
when the field and supported qualifiers were identified,
`"context_dependent"` when event or repeating-instance context is needed
or event mapping is unavailable, `"unresolved"` when a field or
qualifier could not be interpreted or a checked constraint failed, or
`"unclassified"` for syntax or action-tag behavior the parser cannot
interpret.

Known field references remain linked when qualifiers need
interpretation. Unknown fields and unsupported annotation candidates do
not create traversable links; Metadata References retains the relevant
interpretation findings.

## Checkbox references

The report includes whole-checkbox and individual-option references.
`referenced_choice` displays the referenced option's code and label.
Find the respective raw values `reference_choice` and
`reference_choice_label` in `details`. `choice_code` identifies the
choice label containing the expression. The table includes each choice
column when at least one row supplies its value.

## Inspection scope

Inspected sources include branching logic, calculations, supported field
annotations, piping, embedding, and the custom record label. The report
does not evaluate expressions, predict changes to stored values, or
establish referential integrity. Configuration outside the inspected
metadata, such as alerts and external scripts, may contain additional
uses.

`coverage` and optional `diagnostics` describe the entire project and
are identical for every field using the same codebook. Metadata
References keeps findings for the selected field and related items. The
optional flags control returned detail, not analysis or API calls.

## Project Coverage

`coverage` has the same columns as **Project Coverage** in the viewer.

- `scope` (**Scope**): `"sources"` (**Project sources**) for counts by
  supported metadata source, `"project_notes"` (**Project interpretation
  limits**) for project-wide findings when present, or `"boundaries"`
  (**Excluded configuration**) for settings outside the inspection.

- `metadata_column` (**Metadata source**): a source such as
  `branching_logic` or `choice_label`. This is missing for rows that
  apply across sources.

- `status` (**Status**): for a source, `"available"`,
  `"partially_available"`, or `"unavailable"` means the codebook
  supplied metadata at all, some, or none of its locations. Blank values
  still count as available. The other statuses are
  `"interpretation_limits"` for project-wide findings and
  `"not_inspected"` for excluded configuration.

- `location_count` (**Metadata locations**): number of locations for
  that source, including unavailable locations, or number of distinct
  affected locations on the interpretation limits row.

- `available_count` (**Available locations**): number of locations
  supplied by the codebook, including blanks.

- `expression_count` (**Nonblank expressions**): number of available
  locations with nonblank text inspected for references.

- `reference_count` (**Reference occurrences**): number of reference
  occurrences extracted from a source, or number of occurrences with
  interpretation limits on that rollup row. A location can have an
  interpretation limit without an extracted reference.

- `note` (**Explanation**): explains a source's limited availability,
  project interpretation limits, or the excluded configuration.

The counts are `NA` where they do not apply. The interpretation limits
row counts locations and occurrences already covered by the source rows.
Definitions and parser versions are available in `inspection_log`.

## Project Diagnostics

Request `include_diagnostics = TRUE` to see interpretation findings
across the project, including metadata unrelated to the selected field.
Each row groups findings at one metadata location with the same
interpretation status. The R table and viewer share five overview
columns:

- `dependent_name` (**Metadata item**): the field or project setting
  containing the expression.

- `metadata_column` (**Metadata location**): where the expression
  appears.

- `choice_code` (**Containing choice code**): the option whose label
  contains the expression, when applicable.

- `expression` (**Original expression**): the original metadata text.

- `interpretation_note` (**Interpretation note**): what limited
  interpretation.

The `details` list-column (expand **Technical details** in **Details**)
contains `source_id` (metadata location ID), `dependent_kind` (field or
project setting), `status` (interpretation category), and
`occurrence_ids` (IDs of extracted references with that finding). Use
the IDs to look up entries in the optional `inspection_log`. An issue in
the expression itself, such as unmatched brackets, can have an empty
`occurrence_ids` vector.

## Full Inspection Log

Request `include_inspection_log = TRUE` for the project-wide log. The
`inspection_log` tibble and the viewer's **Full Inspection Log** show
the same columns and rows.

- `source_id`: ID of a metadata location. The source row and its
  reference findings share this ID.

- `dependent_kind`: `"field"`, `"project_setting"`, or `"configuration"`
  for an excluded configuration category.

- `dependent_name`: name of the field, project setting, or excluded
  category.

- `metadata_column`: key for the metadata location, such as `field_note`
  or `choice_label`.

- `choice_code`: code of the choice whose label supplies the text, when
  the location is a choice label.

- `expression`: original text at the location. A reference row repeats
  the full source text.

- `context`: parser mode for a source (for example, `"annotation"` or
  `"text"`), relationship type for a reference (for example,
  `"displayed_value"`), or `"unsupported"` for excluded configuration.

- `available`: whether the codebook supplied the metadata. Blank values
  count as available. Excluded configuration rows use `FALSE`.

- `reference_count`: total extracted occurrences for a source, including
  occurrences with findings. A reference row counts one of those
  occurrences. Excluded configuration rows count zero.

- `status`: source outcome, reference interpretation outcome, or
  exclusion. Source outcomes are `"blank"`, `"unavailable"`,
  `"inspected"`, `"unclassified"`, and `"not_inspected"`. Reference
  outcomes are `"unresolved"`, `"unclassified"`, and
  `"context_dependent"`. Excluded configuration is `"not_inspected"`.
  The status `"inspected"` means the source was scanned for references.
  Its reference rows can still record individual interpretation limits.

- `detail`: explanation of the outcome or exclusion.

- `occurrence_id`: ID of the individual extracted reference on a
  reference row.

- `row_kind`: `"source"` for a retained metadata location, `"reference"`
  for an extracted occurrence with a finding, or `"scope"` for excluded
  configuration.

- `definitions_version`: schema version of the codebook's retained
  definitions.

- `parser_version`: version of the relationship parser that produced the
  log.

Values are missing where a column does not apply. Use the `source_id`
and `occurrence_ids` from `diagnostics$details` in the same report to
trace a finding. The example below looks up the source and reference
rows for the `retired_weight` finding in `mock_codebook`.

## See also

[`build_codebook()`](https://chop-cgtinformatics.github.io/REDCapExploreR/reference/build_codebook.md),
[`view_field_relationship_summary()`](https://chop-cgtinformatics.github.io/REDCapExploreR/reference/view_field_relationship_summary.md),
[`save_field_relationship_summary()`](https://chop-cgtinformatics.github.io/REDCapExploreR/reference/save_field_relationship_summary.md)

## Examples

``` r
report <- field_relationship_summary("weight_kg", mock_codebook)
report$relationships |>
  dplyr::select(item_name, direction, connection)
#> # A tibble: 8 × 3
#>   item_name           direction  connection
#>   <chr>               <chr>      <chr>     
#> 1 baseline_weight_kg  upstream   direct    
#> 2 bmi                 downstream direct    
#> 3 visit_summary       downstream direct    
#> 4 starting_weight     downstream direct    
#> 5 weight_at_entry     downstream direct    
#> 6 diagnostic_example  downstream direct    
#> 7 custom_record_label downstream direct    
#> 8 weight_review       downstream indirect  
report$metadata_references |>
  dplyr::filter(dependent_name %in% c("bmi", "weight_review")) |>
  dplyr::select(dependent_name, expression)
#> # A tibble: 2 × 2
#>   dependent_name expression                       
#>   <chr>          <chr>                            
#> 1 bmi            [weight_kg] / ([height_cm]/100)^2
#> 2 weight_review  [bmi] > 30                       
dplyr::bind_rows(purrr::map(report$metadata_references$details, "occurrences"))
#> # A tibble: 13 × 27
#>    occurrence_id source_id source_field       dependent_kind  dependent_name    
#>            <int>     <int> <chr>              <chr>           <chr>             
#>  1             2        70 baseline_weight_kg field           weight_kg         
#>  2             3        80 weight_kg          field           bmi               
#>  3             5        85 bmi                field           weight_review     
#>  4             6        92 weight_kg          field           visit_summary     
#>  5             7        92 weight_kg          field           visit_summary     
#>  6             8        93 weight_kg          field           visit_summary     
#>  7             9        93 weight_kg          field           visit_summary     
#>  8            11        96 weight_kg          field           starting_weight   
#>  9            12        96 weight_kg          field           starting_weight   
#> 10            13       101 weight_kg          field           weight_at_entry   
#> 11            14       106 weight_kg          field           diagnostic_example
#> 12            15       107 weight_kg          field           diagnostic_example
#> 13            19       124 weight_kg          project_setting custom_record_lab…
#> # ℹ 22 more variables: metadata_column <chr>, choice_code <chr>,
#> #   expression <chr>, reference_text <chr>, start <int>, end <int>,
#> #   relationship <chr>, action_tag <chr>, field_matched <lgl>,
#> #   interpretation <chr>, interpretation_reason <chr>, event <chr>,
#> #   instance <chr>, modifier <chr>, reference_choice <chr>,
#> #   reference_choice_label <chr>, resolution <chr>, reason <chr>,
#> #   event_context <chr>, traversal_role <chr>, interpretation_note <chr>, …

review <- field_relationship_summary(
  "age", mock_codebook,
  include_diagnostics = TRUE, include_inspection_log = TRUE
)
finding <- review$diagnostics |>
  dplyr::filter(dependent_name == "diagnostic_example", metadata_column == "field_note")
ids <- finding$details[[1]]
review$inspection_log |>
  dplyr::filter(source_id == ids$source_id, row_kind == "source" | occurrence_id %in% ids$occurrence_ids) |>
  dplyr::select(row_kind, source_id, occurrence_id, reference_count, status, detail)
#> # A tibble: 2 × 6
#>   row_kind  source_id occurrence_id reference_count status     detail           
#>   <chr>         <int>         <int>           <int> <chr>      <chr>            
#> 1 source          108            NA               1 inspected  References extra…
#> 2 reference       108            16               1 unresolved Field identity c…
```
