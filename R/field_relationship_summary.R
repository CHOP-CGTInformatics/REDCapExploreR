#' @title Summarize how a REDCap field is related to project metadata
#' @description Identifies upstream references and downstream uses of one REDCap
#'   field using a codebook's metadata. Helps reviewers explore project structure
#'   and locate configuration to inspect before changing a field.
#' @param field One exact dictionary field name, including checkbox parent names.
#' @param codebook A codebook returned by [build_codebook()].
#' @param include_diagnostics Include project-wide interpretation findings as an
#'   additional `diagnostics` tibble (Project Diagnostics). Default is `FALSE`.
#' @param include_inspection_log Include the project-wide inventory of metadata
#'   locations, reference findings, and exclusions as an additional
#'   `inspection_log` tibble. Default is `FALSE`. This is independent of
#'   `include_diagnostics`.
#' @details
#' A codebook supplies field definitions, expressions, and event/repeat context
#' needed to interpret references. Build it once to explore several fields
#' without repeated API calls. Record data is not needed. Older codebooks without
#' complete definitions must be rebuilt.
#'
#' Use dictionary field names rather than labels or exported checkbox columns.
#' For example, supply `symptoms`, not `symptoms___fever`.
#' @returns A list with classes `redcap_field_relationship_summary` and `list`,
#'   containing four tibbles by default:
#' - `field` (Field): one row with the selected field's definition and context.
#'   The viewer shows its columns as **Attribute** and **Value** pairs.
#' - `relationships` (Relationships): related fields and settings with their
#'   direction, connection, reference chain, and interpretation note. The
#'   `related_field_definition` list-column contains the related field's
#'   dictionary metadata.
#' - `metadata_references` (Metadata References): grouped references and
#'   interpretation findings for the selected field and related items. The
#'   `details` list-column holds technical metadata, chain paths, and individual
#'   reference occurrences.
#' - `coverage` (Project Coverage): project-wide source counts, interpretation limits, and exclusions.
#'
#' Optional tibbles are `diagnostics` (project-wide interpretation findings, when
#' `include_diagnostics = TRUE`) and `inspection_log` (the full inspection
#' inventory, when `include_inspection_log = TRUE`).
#' @section Relationships:
#' Each related item appears once per direction. R and the viewer show the
#' same columns with these labels:
#'
#' - `item_name` (**Item**) is the field name or project setting key.
#' - `direction` (**Direction**) is `"upstream"` for an input the selected field
#'   depends on, or `"downstream"` for an item that uses it.
#' - `item_kind` (**Kind**) is `"field"` or `"project_setting"`.
#' - `form_name` (**Instrument**) and `field_label` (**Label**) identify the
#'   instrument and display label of a related field.
#' - `connection` (**Connection**) is `"direct"` for one reference step or
#'   `"indirect"` for two or more.
#' - `reference_chain` (**Reference chain**) shows one shortest path, starting
#'   with the selected field. Arrows point toward the item that uses the
#'   reference, including when they point back toward the selected field.
#' - `interpretation_note` (**Interpretation note**) describes any limits along
#'   the displayed chain.
#' - `related_field_definition` (**Related Field Definition**) is a one-row
#'   table of the related field's dictionary metadata. Expand **Field definition**
#'   in the viewer. Project settings have an empty definition.
#'
#' Chains describe links between fields and settings. Review event, arm, and
#' repeating-instance context when deciding how a reference applies.
#' @section Metadata References:
#' Each row groups matching occurrences in the same metadata location and
#' expression or records an additional interpretation finding.
#'
#' - `entry_type` (**Entry type**) is `"reference"` or `"interpretation_issue"`.
#' - `dependent_name` (**Metadata item**) is the field or project setting
#'   containing the expression.
#' - `metadata_column` (**Metadata location**) identifies where the expression
#'   appears, such as `field_note` (**Field note**).
#' - `choice_code` (**Containing choice code**) and `referenced_choice`
#'   (**Referenced choice**) appear when applicable. See Checkbox references.
#' - `relationship` (**Relationship type**) identifies the kind of use, such as
#'   **Calculation** (`calculation_input`). The viewer adds the action tag when present.
#' - `expression` (**Original expression**) is the original REDCap expression
#'   or display text.
#' - `explanation` (**Explanation**) describes the use on a reference row in plain language.
#' - `occurrence_count` (**Reference occurrences**) counts appearances of the
#'   matching reference. Additional findings have zero occurrences.
#' - `interpretation_note` (**Interpretation note**) describes any limit for that row.
#' - `details` (**Details**) holds supporting metadata and chain paths.
#'   `path` gives occurrence IDs and `field_path` gives the item names in order.
#'   Additional findings can include `issue_occurrence_ids` from the inspection.
#'
#' Expand **Reference occurrences** in the viewer, or read the `occurrences`
#' table in the R row's `details`. It gives the text as written, the first and
#' last character positions (counting from 1), and an `occurrence_id`. IDs are
#' assigned across the codebook before related occurrences are selected, so
#' a field's report can contain gaps. Use
#' `dplyr::bind_rows(purrr::map(report$metadata_references$details, "occurrences"))`
#' to combine those tables.
#' @section Interpreting references:
#' A blank **Interpretation note** means the report detected no interpretation
#' limit for that row. Use the original configuration to verify how expressions
#' behave in REDCap. Findings covered by reference rows appear in their notes.
#' Additional findings have their own rows.
#'
#' In Metadata References `details`, `field_matched` records whether the field
#' exists in the dictionary. The `resolution` value is `"resolved"` when the
#' field and supported qualifiers were identified, `"context_dependent"` when
#' event or repeating-instance context is needed or event mapping is unavailable,
#' `"unresolved"` when a field or qualifier could not be interpreted or a
#' checked constraint failed, or
#' `"unclassified"` for syntax or action-tag behavior the parser cannot interpret.
#'
#' Known field references remain linked when qualifiers need interpretation.
#' Unknown fields and unsupported annotation candidates do not create traversable
#' links; Metadata References retains the relevant interpretation findings.
#' @section Checkbox references:
#' The report includes whole-checkbox and individual-option references.
#' `referenced_choice` displays the referenced option's code and label.
#' Find the respective raw values `reference_choice` and `reference_choice_label`
#' in `details`. `choice_code` identifies the choice label containing the
#' expression. The table includes each choice column when at least one row
#' supplies its value.
#' @section Inspection scope:
#' Inspected sources include branching logic, calculations, supported field
#' annotations, piping, embedding, and the custom record label. The report does
#' not evaluate expressions, predict changes to stored values, or establish
#' referential integrity. Configuration outside the inspected metadata, such as
#' alerts and external scripts, may contain additional uses.
#'
#' `coverage` and optional `diagnostics` describe the entire project and are
#' identical for every field using the same codebook. Metadata References keeps
#' findings for the selected field and related items. The optional flags control
#' returned detail, not analysis or API calls.
#' @section Project Coverage:
#' `coverage` has the same columns as **Project Coverage** in the viewer.
#'
#' - `scope` (**Scope**): `"sources"` (**Project sources**) for counts by
#'   supported metadata source, `"project_notes"` (**Project interpretation
#'   limits**) for project-wide findings when present, or `"boundaries"`
#'   (**Excluded configuration**) for settings outside the inspection.
#' - `metadata_column` (**Metadata source**): a source such as `branching_logic` or `choice_label`.
#'   This is missing for rows that apply across sources.
#' - `status` (**Status**): for a source, `"available"`, `"partially_available"`, or
#'   `"unavailable"` means the codebook supplied metadata at all, some, or none
#'   of its locations. Blank values still count as available. The other statuses
#'   are `"interpretation_limits"` for project-wide findings and
#'   `"not_inspected"` for excluded configuration.
#' - `location_count` (**Metadata locations**): number of locations for that source, including unavailable
#'   locations, or number of distinct affected locations on the interpretation
#'   limits row.
#' - `available_count` (**Available locations**): number of locations supplied by the codebook, including
#'   blanks.
#' - `expression_count` (**Nonblank expressions**): number of available locations with nonblank text
#'   inspected for references.
#' - `reference_count` (**Reference occurrences**): number of reference occurrences extracted from a source,
#'   or number of occurrences with interpretation limits on that rollup row.
#'   A location can have an interpretation limit without an extracted reference.
#' - `note` (**Explanation**): explains a source's limited availability, project interpretation
#'   limits, or the excluded configuration.
#'
#' The counts are `NA` where they do not apply. The interpretation limits row
#' counts locations and occurrences already covered by the source rows.
#' Definitions and parser versions are available in `inspection_log`.
#' @section Project Diagnostics:
#' Request `include_diagnostics = TRUE` to see interpretation findings across
#' the project, including metadata unrelated to the selected field. Each row
#' groups findings at one metadata location with the same interpretation status.
#' The R table and viewer share five overview columns:
#'
#' - `dependent_name` (**Metadata item**): the field or project setting containing the expression.
#' - `metadata_column` (**Metadata location**): where the expression appears.
#' - `choice_code` (**Containing choice code**): the option whose label contains
#'   the expression, when applicable.
#' - `expression` (**Original expression**): the original metadata text.
#' - `interpretation_note` (**Interpretation note**): what limited interpretation.
#'
#' The `details` list-column (expand **Technical details** in **Details**)
#' contains `source_id` (metadata location ID), `dependent_kind` (field or project
#' setting), `status` (interpretation category), and `occurrence_ids` (IDs of
#' extracted references with that finding). Use the IDs to look up entries in
#' the optional `inspection_log`. An issue in the expression itself, such as
#' unmatched brackets, can have an empty `occurrence_ids` vector.
#' @section Full Inspection Log:
#' Request `include_inspection_log = TRUE` for the project-wide log. The
#' `inspection_log` tibble and the viewer's **Full Inspection Log** show the
#' same columns and rows.
#'
#' - `source_id`: ID of a metadata location. The source row and its reference
#'   findings share this ID.
#' - `dependent_kind`: `"field"`, `"project_setting"`, or `"configuration"`
#'   for an excluded configuration category.
#' - `dependent_name`: name of the field, project setting, or excluded category.
#' - `metadata_column`: key for the metadata location, such as `field_note`
#'   or `choice_label`.
#' - `choice_code`: code of the choice whose label supplies the text,
#'   when the location is a choice label.
#' - `expression`: original text at the location. A reference row repeats
#'   the full source text.
#' - `context`: parser mode for a source (for example, `"annotation"` or
#'   `"text"`), relationship type for a reference (for example,
#'   `"displayed_value"`), or `"unsupported"` for excluded configuration.
#' - `available`: whether the codebook supplied the metadata. Blank values
#'   count as available. Excluded configuration rows use `FALSE`.
#' - `reference_count`: total extracted occurrences for a source, including
#'   occurrences with findings. A reference row counts one of those
#'   occurrences. Excluded configuration rows count zero.
#' - `status`: source outcome, reference interpretation outcome, or exclusion.
#'   Source outcomes are `"blank"`, `"unavailable"`, `"inspected"`,
#'   `"unclassified"`, and `"not_inspected"`. Reference outcomes are
#'   `"unresolved"`, `"unclassified"`, and `"context_dependent"`.
#'   Excluded configuration is `"not_inspected"`. The status `"inspected"`
#'   means the source was scanned for references. Its reference rows can
#'   still record individual interpretation limits.
#' - `detail`: explanation of the outcome or exclusion.
#' - `occurrence_id`: ID of the individual extracted reference on a reference row.
#' - `row_kind`: `"source"` for a retained metadata location, `"reference"`
#'   for an extracted occurrence with a finding, or `"scope"` for excluded
#'   configuration.
#' - `definitions_version`: schema version of the codebook's retained definitions.
#' - `parser_version`: version of the relationship parser that produced the log.
#'
#' Values are missing where a column does not apply. Use the `source_id` and
#' `occurrence_ids` from `diagnostics$details` in the same report to trace a
#' finding. The example below looks up the source and reference rows for the
#' `retired_weight` finding in `mock_codebook`.
#' @seealso [build_codebook()], [view_field_relationship_summary()],
#'   [save_field_relationship_summary()]
#' @examples
#' report <- field_relationship_summary("weight_kg", mock_codebook)
#' report$relationships |>
#'   dplyr::select(item_name, direction, connection)
#' report$metadata_references |>
#'   dplyr::filter(dependent_name %in% c("bmi", "weight_review")) |>
#'   dplyr::select(dependent_name, expression)
#' dplyr::bind_rows(purrr::map(report$metadata_references$details, "occurrences"))
#'
#' review <- field_relationship_summary(
#'   "age", mock_codebook,
#'   include_diagnostics = TRUE, include_inspection_log = TRUE
#' )
#' finding <- review$diagnostics |>
#'   dplyr::filter(dependent_name == "diagnostic_example", metadata_column == "field_note")
#' ids <- finding$details[[1]]
#' review$inspection_log |>
#'   dplyr::filter(source_id == ids$source_id, row_kind == "source" | occurrence_id %in% ids$occurrence_ids) |>
#'   dplyr::select(row_kind, source_id, occurrence_id, reference_count, status, detail)
#' @export
field_relationship_summary <- function(field, codebook, include_diagnostics = FALSE, include_inspection_log = FALSE) {
  get_validate_relationship_input(field, codebook, include_diagnostics, include_inspection_log)
  sources <- get_relationship_sources(codebook)
  references <- get_project_relationship_references(sources, codebook)
  edges <- references |>
    filter(.data$field_matched, .data$interpretation == "recognized") |>
    mutate(
      from = paste0("field:", .data$source_field),
      to = paste(.data$dependent_kind, .data$dependent_name, sep = ":")
    )
  upstream <- get_relationship_traversal(field, edges, "upstream")
  downstream <- get_relationship_traversal(field, edges, "downstream")
  seed <- paste0("field:", field)
  upstream_nodes <- c(seed, upstream$node)
  downstream_nodes <- c(seed, downstream$node)
  upstream_edges <- paste0("field:", references$source_field) %in% upstream_nodes &
    paste(references$dependent_kind, references$dependent_name, sep = ":") %in% upstream_nodes
  downstream_edges <- paste0("field:", references$source_field) %in% downstream_nodes &
    paste(references$dependent_kind, references$dependent_name, sep = ":") %in% downstream_nodes
  direct <- references$source_field %in% field |
    (references$dependent_kind == "field" & references$dependent_name == field)
  related <- references[upstream_edges | downstream_edges | direct, ]
  related$traversal_role <- case_when(
    related$source_field == field & related$dependent_kind == "field" & related$dependent_name == field ~ "self",
    upstream_edges[upstream_edges | downstream_edges | direct] &
      downstream_edges[upstream_edges | downstream_edges | direct] ~ "both",
    related$dependent_kind == "field" & related$dependent_name == field ~ "upstream",
    related$source_field == field ~ "downstream",
    upstream_edges[upstream_edges | downstream_edges | direct] ~ "upstream",
    TRUE ~ "downstream"
  )
  related$interpretation_note <- get_relationship_interpretation_note(related$resolution, related$reason)
  related$direct <- related$source_field %in% field |
    (related$dependent_kind == "field" & related$dependent_name == field)
  items <- bind_rows(
    get_relationship_items(codebook, upstream, references, "upstream"),
    get_relationship_items(codebook, downstream, references, "downstream")
  )
  explanations <- get_relationship_explanations(field, related, upstream, downstream)
  inspection_log <- get_relationship_inspection_log(sources, references, codebook)
  diagnostics <- get_relationship_diagnostics(inspection_log)
  issues <- get_relationship_issues(diagnostics, field, items, related$occurrence_id)
  grouped <- get_relationship_metadata_references(explanations, related)
  report <- list(
    field = get_relationship_definitions(codebook, field),
    relationships = items,
    metadata_references = get_metadata_reference_table(get_metadata_references_with_issues(grouped, issues)),
    coverage = get_relationship_coverage(inspection_log)
  )
  if (include_diagnostics) report$diagnostics <- get_relationship_diagnostics_table(diagnostics)
  if (include_inspection_log) report$inspection_log <- inspection_log
  class(report) <- c("redcap_field_relationship_summary", "list")
  report
}

#' @title Validate a field relationship request
#' @description Checks the complete definition schema at the public boundary.
#' @param field A requested field name.
#' @param codebook A codebook object.
#' @param include_diagnostics Whether project-wide interpretation issues were requested.
#' @param include_inspection_log Whether the full inspection inventory was requested.
#' @returns Nothing; invalid inputs raise an error.
#' @noRd
get_validate_relationship_input <- function(field, codebook, include_diagnostics, include_inspection_log) {
  if (!is.logical(include_diagnostics) || length(include_diagnostics) != 1 || is.na(include_diagnostics)) {
    cli_abort("{.arg include_diagnostics} must be TRUE or FALSE.")
  }
  if (!is.logical(include_inspection_log) || length(include_inspection_log) != 1 || is.na(include_inspection_log)) {
    cli_abort("{.arg include_inspection_log} must be TRUE or FALSE.")
  }
  if (!is.character(field) || length(field) != 1 || is.na(field) || trimws(field) == "") {
    cli_abort("{.arg field} must be one nonblank dictionary field name.")
  }
  get_validate_codebook(codebook)
  definitions <- codebook$definitions
  required <- c("field_name", "form_name", "field_type", "branching_logic", "select_choices_or_calculations")
  if (!is.list(definitions) || !identical(definitions$schema_version, 1L) ||
    !is.data.frame(definitions$fields) || !is.data.frame(definitions$project) ||
    !is.list(definitions$source_columns) ||
    !is.character(definitions$source_columns$fields) ||
    !is.character(definitions$source_columns$project) ||
    !all(required %in% names(definitions$fields))) {
    cli_abort("Rebuild {.arg codebook} with {.fun build_codebook} to include complete definitions (schema 1).")
  }
  names <- definitions$fields$field_name
  if (!is.character(names) || any(get_is_missing(names)) || anyDuplicated(names)) {
    cli_abort("Codebook definitions must have unique, nonblank field names.")
  }
  if (!field %in% names) {
    cli_abort("{.field {field}} is not a dictionary field. Use an exact field name, including checkbox parent names.")
  }
  invisible(NULL)
}

#' @export
print.redcap_field_relationship_summary <- function(x, ...) {
  report <- get_current_relationship_report(x)
  items <- report$relationships
  references <- report$metadata_references
  cat("<REDCap field relationships>\n")
  cat("Field: ", report$field$field_name, " (", report$field$form_name, ")\n", sep = "")
  cat("Relationships: ", nrow(items), if (nrow(items) == 1L) " row\n" else " rows\n", sep = "")
  upstream <- sum(items$direction == "upstream")
  cat("  Upstream: ", upstream, if (upstream == 1) " item\n" else " items\n", sep = "")
  direct <- sum(items$direction == "downstream" & items$connection == "direct")
  indirect <- sum(items$direction == "downstream" & items$connection == "indirect")
  cat("  Downstream: ", direct, " direct ", if (direct == 1) "item" else "items",
    ", ", indirect, " indirect ", if (indirect == 1) "item\n" else "items\n",
    sep = ""
  )
  reference_rows <- nrow(references)
  occurrences <- sum(references$occurrence_count)
  cat("Metadata References: ", reference_rows, if (reference_rows == 1L) " row, " else " rows, ",
    occurrences, if (occurrences == 1L) " occurrence\n" else " occurrences\n",
    sep = ""
  )
  if (occurrences == 0L) {
    cat("No references to ", report$field$field_name, " were found in the inspected metadata.\n", sep = "")
  } else {
    types <- references |>
      filter(.data$entry_type == "reference") |>
      count(.data$relationship, wt = .data$occurrence_count)
    cat("  ", paste(get_relationship_type_label(types$relationship), types$n, sep = ": ", collapse = "; "), "\n", sep = "")
  }
  coverage <- report$coverage
  source_rows <- coverage$scope == "sources"
  cat("Project Coverage: ", sum(coverage$available_count[source_rows]), " of ", sum(coverage$location_count[source_rows]),
    " supported metadata locations available.",
    sep = ""
  )
  issue_locations <- sum(coverage$location_count[coverage$scope == "project_notes"])
  if (issue_locations > 0L) {
    cat(" ", issue_locations, if (issue_locations == 1L) " location has" else " locations have", " interpretation limits.", sep = "")
  }
  cat("\n")
  if (!is.null(report$diagnostics)) {
    diagnostic_rows <- nrow(report$diagnostics)
    cat("Project Diagnostics: ", diagnostic_rows, if (diagnostic_rows == 1L) " row\n" else " rows\n", sep = "")
  }
  if (!is.null(report$inspection_log)) {
    log_rows <- nrow(report$inspection_log)
    cat("Full Inspection Log: ", log_rows, if (log_rows == 1L) " row\n" else " rows\n", sep = "")
  }
  invisible(x)
}

#' @title Read saved relationship reports in the current layout
#' @description Consolidates tables from earlier reports for printing and viewing.
#' @param report A field relationship report.
#' @returns A report with the current table layouts.
#' @noRd
get_current_relationship_report <- function(report) {
  if (is.null(report$relationships)) {
    report$relationships <- bind_rows(upstream = report$upstream, downstream = report$downstream, .id = "direction")
    report$metadata_references <- get_relationship_metadata_references(report$summary, report$references)
    report[c("upstream", "downstream", "summary", "references")] <- NULL
  } else if ("reference_evidence" %in% names(report)) {
    names(report)[names(report) == "reference_evidence"] <- "metadata_references"
  }
  if ("depth" %in% names(report$relationships)) {
    items <- report$relationships
    chain_columns <- c(
      "direction", "item_kind", "item_name", "depth", "connection", "path",
      "field_path", "relationship_types", "status_note", "reference_chain"
    )
    definitions <- select(items, -all_of(chain_columns))
    items <- select(items, all_of(chain_columns))
    items$interpretation_note <- items$status_note
    report$relationships <- get_relationship_table(items, definitions)
  } else if ("details" %in% names(report$relationships)) {
    items <- report$relationships
    if (nrow(items) > 0L && !is.data.frame(items$details[[1]])) {
      items$details <- map(items$details, "definition")
    }
    names(items)[names(items) == "details"] <- "related_field_definition"
    report$relationships <- items
  }
  if ("status_note" %in% names(report$metadata_references)) {
    rename_note <- function(table) {
      names(table)[names(table) == "status_note"] <- "interpretation_note"
      table
    }
    tables <- intersect(c("relationships", "metadata_references", "issues", "diagnostics"), names(report))
    report[tables] <- map(report[tables], rename_note)
    report$metadata_references$occurrences <- map(report$metadata_references$occurrences, rename_note)
  }
  if ("issues" %in% names(report)) {
    report$metadata_references <- get_metadata_references_with_issues(report$metadata_references, report$issues)
    report$issues <- NULL
  }
  if ("occurrences" %in% names(report$metadata_references)) {
    report$metadata_references <- get_metadata_reference_table(report$metadata_references)
  }
  if (!"available_count" %in% names(report$coverage)) {
    report$coverage <- get_current_project_coverage(report$coverage)
  }
  if (!is.null(report$diagnostics) && !"details" %in% names(report$diagnostics)) {
    report$diagnostics <- get_relationship_diagnostics_table(report$diagnostics)
  }
  report
}

#' @title Traverse field references in one direction
#' @description Finds minimum distances and deterministic shortest evidence paths.
#' @param field The selected field.
#' @param edges Recognized relationship occurrences with from/to node keys.
#' @param direction Either upstream or downstream.
#' @returns One row per reachable item, excluding the selected field.
#' @noRd
get_relationship_traversal <- function(field, edges, direction) {
  start <- paste0("field:", field)
  seen <- tibble(node = start, depth = 0L, path = list(integer()), field_path = list(field))
  frontier <- seen
  current_node_column <- if (direction == "downstream") "from" else "to"
  next_node_column <- if (direction == "downstream") "to" else "from"
  while (nrow(frontier) > 0) {
    next_rows <- bind_rows(map(seq_len(nrow(frontier)), \(i) {
      matches <- which(edges[[current_node_column]] == frontier$node[[i]])
      if (length(matches) == 0) {
        return(seen[0, ])
      }
      tibble(
        node = edges[[next_node_column]][matches], depth = frontier$depth[[i]] + 1L,
        path = map(matches, \(j) c(frontier$path[[i]], edges$occurrence_id[[j]])),
        field_path = map(matches, \(j) c(frontier$field_path[[i]], str_remove(edges[[next_node_column]][[j]], "^[^:]+:")))
      )
    }))
    frontier <- next_rows |>
      filter(!.data$node %in% seen$node) |>
      distinct(.data$node, .keep_all = TRUE)
    seen <- bind_rows(seen, frontier)
  }
  seen |> filter(.data$node != start)
}

#' @title Attach complete field definitions to related items
#' @description Keeps project settings distinct from dictionary fields.
#' @param codebook A validated codebook.
#' @param traversal Reachable items and paths.
#' @param references Project reference occurrences.
#' @param direction Upstream or downstream.
#' @returns Related items with their available definitions and display context.
#' @noRd
get_relationship_items <- function(codebook, traversal, references, direction) {
  kind <- str_remove(traversal$node, ":.*$")
  name <- str_remove(traversal$node, "^[^:]+:")
  definition <- get_relationship_definitions(codebook, ifelse(kind == "field", name, NA_character_))
  out <- tibble(
    direction = direction, item_kind = kind, item_name = name,
    connection = if_else(traversal$depth == 1, "direct", "indirect")
  )
  out$interpretation_note <- map_chr(traversal$path, \(path) {
    notes <- get_relationship_interpretation_note(
      references$resolution[match(path, references$occurrence_id)],
      references$reason[match(path, references$occurrence_id)]
    )
    paste(unique(notes[notes != ""]), collapse = " ")
  })
  out$reference_chain <- map2_chr(
    traversal$field_path, traversal$path,
    \(fields, path) get_relationship_chain(fields, path, references, direction)
  )
  get_relationship_table(out, definition)
}

#' @title Align relationship overview columns and related metadata
#' @description Nests the complete related field definition.
#' @param items Relationship overview rows.
#' @param definitions Dictionary definitions aligned with the relationship rows.
#' @returns The relationship table shown in R and the viewer.
#' @noRd
get_relationship_table <- function(items, definitions) {
  tibble(
    item_name = items$item_name,
    direction = items$direction,
    item_kind = items$item_kind,
    form_name = definitions$form_name,
    field_label = definitions$field_label,
    connection = items$connection,
    reference_chain = items$reference_chain,
    interpretation_note = items$interpretation_note,
    related_field_definition = map(seq_len(nrow(items)), \(i) {
      definitions[if (items$item_kind[[i]] == "field") i else integer(), ]
    })
  )
}

#' @title Attach exact occurrences to grouped metadata references
#' @description Nests original occurrence records inside each grouped explanation.
#' @param explanations Grouped explanations with the supporting occurrence IDs.
#' @param references Individual reference records.
#' @returns A metadata references tibble with nested occurrence records.
#' @noRd
get_relationship_metadata_references <- function(explanations, references) {
  ids <- explanations$occurrence_ids
  rows <- split(
    match(unlist(ids, use.names = FALSE), references$occurrence_id),
    rep.int(seq_along(ids), lengths(ids))
  )
  explanations$occurrences <- map(unname(rows), \(index) references[index, ])
  select(explanations, -"occurrence_ids")
}

#' @title Align metadata reference overview columns with the viewer
#' @description Keeps technical fields and individual occurrences in a details list-column.
#' @param references Grouped metadata references and interpretation findings.
#' @returns Metadata references with overview columns in display order.
#' @noRd
get_metadata_reference_table <- function(references) {
  references$referenced_choice <- get_relationship_choice_reference(
    references$source_field, references$reference_choice, references$reference_choice_label
  )
  overview <- c(
    "entry_type", "dependent_name", "metadata_column",
    if (any(!get_is_missing(references$choice_code))) "choice_code",
    if (any(!get_is_missing(references$referenced_choice))) "referenced_choice",
    "relationship", "expression", "explanation", "occurrence_count", "interpretation_note"
  )
  technical <- select(references, all_of(setdiff(names(references), c(overview, "referenced_choice"))))
  result <- select(references, all_of(overview))
  result$details <- map(seq_len(nrow(references)), \(i) map(technical, \(column) column[[i]]))
  result
}

#' @title Retrieve definitions with event and instrument display context
#' @param codebook A validated codebook.
#' @param fields Field names; NA represents a non-field item.
#' @description Preserves full expressions and annotations in dictionary metadata.
#' @returns A tibble with one row for each requested field.
#' @noRd
get_relationship_definitions <- function(codebook, fields) {
  definitions <- codebook$definitions$fields
  out <- definitions[match(fields, definitions$field_name), , drop = FALSE]
  context <- codebook$fields |>
    select("field_name", any_of(c("form_label", "event_names", "event_count", "repeating_status")))
  left_join(out, context, by = "field_name", relationship = "many-to-one")
}

#' @title Explain the meaning of related reference occurrences
#' @description Groups repeated occurrences without predicting changes to data.
#' @param field The selected field.
#' @param references Related occurrences with traversal roles.
#' @param upstream Upstream traversal paths.
#' @param downstream Downstream traversal paths.
#' @returns Relationship explanations and their supporting occurrence IDs.
#' @noRd
get_relationship_explanations <- function(field, references, upstream, downstream) {
  out <- references |>
    summarise(
      occurrence_ids = list(.data$occurrence_id),
      occurrence_count = n(),
      reason = paste(unique(.data$reason[!get_is_missing(.data$reason)]), collapse = " "),
      direct = any(.data$direct),
      .by = c(
        "source_field", "dependent_kind", "dependent_name", "source_id", "metadata_column",
        "choice_code", "expression", "relationship", "action_tag", "field_matched", "resolution",
        "traversal_role", "event", "instance", "modifier", "reference_choice", "reference_choice_label"
      )
    ) |>
    mutate(
      referenced_item = if_else(
        is.na(.data$reference_choice),
        if_else(is.na(.data$source_field), "an unidentified field", .data$source_field),
        get_relationship_choice_reference(.data$source_field, .data$reference_choice, .data$reference_choice_label)
      ),
      verb = case_when(
        .data$resolution == "unclassified" ~ "contains an unclassified candidate reference to ",
        .data$resolution == "unresolved" ~ "contains an unresolved reference to ",
        .data$relationship == "calculation_input" ~ "uses ",
        .data$relationship %in% c("visibility_condition", "initial_value", "annotation_condition") ~ "references ",
        .data$relationship == "embedded_field" ~ "embeds ",
        TRUE ~ "pipes data or labels from "
      ),
      purpose = case_when(
        .data$resolution %in% c("unresolved", "unclassified") ~ "",
        .data$relationship == "calculation_input" ~ " as a calculation input",
        .data$relationship == "visibility_condition" ~ " in its branching logic",
        .data$relationship == "initial_value" ~ " when assigning its default value",
        .data$relationship == "annotation_condition" ~ " in its @IF action-tag condition",
        TRUE ~ ""
      ),
      explanation = paste0(
        .data$dependent_name, " ", .data$verb,
        .data$referenced_item, .data$purpose, ".",
        if_else(.data$direct, "", paste0(" Connected to ", field, " through a reference chain.")),
        if_else(.data$resolution == "context_dependent", " Event or instance context needs interpretation.", "")
      )
    ) |>
    select(-c("verb", "purpose", "referenced_item"))
  paths <- map(seq_len(nrow(out)), \(i) {
    incoming <- out$traversal_role[[i]] == "upstream" ||
      (out$dependent_kind[[i]] == "field" && out$dependent_name[[i]] == field)
    traversal <- if (incoming) upstream else downstream
    key <- if (incoming) {
      paste(out$dependent_kind[[i]], out$dependent_name[[i]], sep = ":")
    } else {
      paste0("field:", out$source_field[[i]])
    }
    index <- match(key, traversal$node)
    prefix <- if (is.na(index)) integer() else traversal$path[[index]]
    names <- if (is.na(index)) field else traversal$field_path[[index]]
    last <- if (incoming) out$source_field[[i]] else out$dependent_name[[i]]
    list(path = c(prefix, out$occurrence_ids[[i]][1]), field_path = c(names, last))
  })
  out$interpretation_note <- get_relationship_interpretation_note(out$resolution, out$reason)
  out$path <- map(paths, "path")
  out$field_path <- map(paths, "field_path")
  out$reference_chain <- map_chr(seq_len(nrow(out)), \(i) {
    direction <- if (out$traversal_role[[i]] == "upstream" ||
      (out$dependent_kind[[i]] == "field" && out$dependent_name[[i]] == field)) {
      "upstream"
    } else {
      "downstream"
    }
    get_relationship_chain(out$field_path[[i]], out$path[[i]], references, direction)
  })
  out
}

#' @title Describe reference chains without implying value propagation
#' @description Labels each step and preserves the direction of the underlying reference.
#' @param fields Ordered field or setting names along the traversal.
#' @param path Occurrence IDs for the steps.
#' @param references Reference occurrences providing step types.
#' @param direction Upstream or downstream traversal.
#' @returns A readable reference chain.
#' @noRd
get_relationship_chain <- function(fields, path, references, direction) {
  rows <- references[match(path, references$occurrence_id), ]
  labels <- get_relationship_type_label(rows$relationship, rows$action_tag)
  steps <- if (direction == "upstream") {
    paste0(" <-[", labels, "]- ", fields[-1])
  } else {
    paste0(" -[", labels, "]-> ", fields[-1])
  }
  paste0(fields[[1]], paste(steps, collapse = ""))
}

#' @title Label relationship types for readers
#' @description Keeps machine-readable codes separate from presentation labels.
#' @param relationship Typed relationship codes.
#' @param action_tag Specific action tag, when present.
#' @returns Human-readable labels.
#' @noRd
get_relationship_type_label <- function(relationship, action_tag = NA_character_) {
  labels <- c(
    calculation_input = "Calculation", visibility_condition = "Branching logic",
    displayed_value = "Piping", initial_value = "Default value",
    annotation_condition = "Action-tag condition", embedded_field = "Field embedding",
    unclassified = "Unclassified reference"
  )
  action_tag <- rep_len(action_tag, length(relationship))
  label <- unname(labels[relationship])
  if_else(is.na(action_tag), label, paste0(label, " (", action_tag, ")"))
}

#' @title Explain reference interpretation when it needs attention
#' @description Resolved references have no interpretation note; other statuses
#'   retain the actual extraction or context reason.
#' @param resolution Reference interpretation status.
#' @param reason Source or qualifier interpretation details.
#' @returns Character notes, blank for resolved references.
#' @noRd
get_relationship_interpretation_note <- function(resolution, reason) {
  label <- case_when(
    resolution == "context_dependent" ~ "Context dependent",
    resolution == "unresolved" ~ "Unresolved reference",
    resolution == "unclassified" ~ "Unclassified reference",
    TRUE ~ ""
  )
  if_else(resolution == "resolved", "", paste0(label, ifelse(get_is_missing(reason), "", paste0(": ", reason))))
}

#' @title Describe an explicit checkbox choice reference
#' @description Preserves REDCap field notation and raw choice codes, with labels when available.
#' @param field Referenced dictionary field names.
#' @param choice Referenced raw checkbox choice codes.
#' @param label Checkbox choice labels, or NA when unavailable.
#' @returns Checkbox references with labels; NA for references without a choice.
#' @noRd
get_relationship_choice_reference <- function(field, choice, label) {
  if_else(
    is.na(choice), NA_character_,
    paste0("[", field, "(", choice, ")]", if_else(get_is_missing(label), "", paste0(" (", label, ")")))
  )
}
