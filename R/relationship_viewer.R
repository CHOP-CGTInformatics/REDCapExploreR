#' @title View a field relationship summary
#' @description Shows a searchable Relationships table with upstream and
#'   downstream chains, and a Metadata References table with original
#'   expressions, interpretation findings, and expandable reference occurrences.
#'   The viewer also shows the field definition and inspection coverage.
#' @details Viewer sections follow the order of the R report. **Field** lays out
#'   the selected field's metadata as **Attribute** and **Value** pairs.
#'   **Relationships**, **Metadata References**, and **Project Coverage** use
#'   readable labels for their R columns. **Project Diagnostics** and **Full
#'   Inspection Log** appear when requested in the R report. The log uses the R
#'   column names.
#'
#'   In **Relationships**, expand **Field definition** in **Related Field
#'   Definition**. In **Metadata References**, expand a count in **Reference
#'   occurrences** to see the reference text and character positions. Expand
#'   **Technical details** in **Details** for identifiers and other supporting
#'   information in **Metadata References** or **Project Diagnostics**.
#'   See [field_relationship_summary()] for the column definitions and an example
#'   that traces a finding into the log.
#' @param relationships A report from [field_relationship_summary()].
#' @param page_length Number of rows shown per table page.
#' @returns An `htmltools` browsable HTML object.
#' @examples
#' relationships <- field_relationship_summary("weight_kg", mock_codebook)
#' \dontrun{
#' view_field_relationship_summary(relationships)
#' }
#' @export
view_field_relationship_summary <- function(relationships, page_length = 25) {
  if (!inherits(relationships, "redcap_field_relationship_summary")) {
    cli_abort("{.arg relationships} must be returned by {.fun field_relationship_summary}.")
  }
  get_validate_page_length(page_length)
  relationships <- get_current_relationship_report(relationships)
  viewer_id <- basename(tempfile("redcap-viewer-"))
  tables <- get_relationship_viewer_tables(relationships)
  browsable(tagList(
    get_metadata_viewer_deps(),
    tags$main(
      id = viewer_id, class = "redcap-codebook-viewer",
      tags$header(
        class = "redcap-codebook-header",
        tags$h1(paste("Field relationships:", relationships$field$field_name)),
        tags$p("Use the tabs to switch tables and the column filters to narrow the rows."),
        tags$p(paste(
          "Interpretation notes highlight areas of uncertainty.",
          "A blank note means the report found no interpretation limit for that row."
        )),
        if (!any(relationships$metadata_references$entry_type == "reference")) {
          tags$p(paste(
            "No references to", relationships$field$field_name, "were found in the inspected metadata."
          ))
        }
      ),
      get_metadata_viewer_navigation(tables, viewer_id),
      get_metadata_viewer_sections(tables, page_length, viewer_id)
    )
  ))
}

#' @title Save a field relationship viewer
#' @description Writes a single HTML file with local dependencies inlined for
#'   offline exploration and sharing.
#' @param relationships A report from [field_relationship_summary()].
#' @param file Output HTML file path; its directory must exist.
#' @param page_length Number of rows shown per table page.
#' @returns The output path, invisibly.
#' @export
save_field_relationship_summary <- function(relationships, file, page_length = 25) {
  get_validate_html_file(file)
  viewer <- view_field_relationship_summary(relationships, page_length)
  get_save_metadata_single_file(viewer, file)
  invisible(file)
}

#' @title Prepare relationship viewer sections
#' @description Shows related items by direction and groups metadata references
#'   with their individual occurrences.
#' @param relationships A field relationship report.
#' @returns Section specifications for the shared metadata viewer.
#' @noRd
get_relationship_viewer_tables <- function(relationships) {
  has_issues <- any(!get_is_missing(relationships$metadata_references$interpretation_note))
  tables <- list(
    field = list(
      title = "Field", data = get_relationship_definition_attributes(relationships$field),
      description = "Review the selected field's definition, including its instrument, event context, and configured logic."
    ),
    relationships = list(
      title = "Relationships", data = get_relationship_viewer_items(relationships$relationships),
      html_columns = "Related Field Definition",
      description = paste(
        "Upstream items supply inputs. Downstream items use the selected field.",
        "Arrows point toward the item that uses the reference.",
        "Direct connections take one step. Indirect connections take two or more.",
        "Expand Field definition in Related Field Definition to see the related field's metadata.",
        "Interpretation notes apply to the displayed chain.",
        "Check the REDCap configuration, event, and repeating instance when assessing a change."
      )
    ),
    metadata_references = list(
      title = "Metadata References",
      data = get_relationship_viewer_references(relationships$metadata_references),
      html_columns = c("Reference occurrences", "Details"),
      description = paste(
        "Matching references in the same metadata location and expression are grouped.",
        "Interpretation issue rows report additional findings and add zero occurrences.",
        "Expand a count in Reference occurrences to see the exact text, ID, and character positions.",
        "Expand Technical details in Details for chain paths and qualifiers."
      )
    )
  )
  tables$coverage <- list(
    title = "Project Coverage",
    data = relationships$coverage |>
      mutate(
        scope = case_when(
          .data$scope == "sources" ~ "Project sources",
          .data$scope == "project_notes" ~ "Project interpretation limits",
          TRUE ~ "Excluded configuration"
        ),
        metadata_column = get_relationship_location_label(.data$metadata_column),
        status = case_when(
          .data$status == "available" ~ "Available",
          .data$status == "partially_available" ~ "Partially available",
          .data$status == "unavailable" ~ "Unavailable",
          .data$status == "not_inspected" ~ "Not inspected",
          .data$status == "interpretation_limits" ~ "Interpretation limits found"
        )
      ) |>
      rename(
        Scope = "scope", `Metadata source` = "metadata_column", Status = "status",
        `Metadata locations` = "location_count", `Available locations` = "available_count",
        `Nonblank expressions` = "expression_count", `Reference occurrences` = "reference_count", Explanation = "note"
      ),
    description = paste(
      "Counts cover the whole codebook. Available locations include blanks.",
      "Nonblank expressions count locations with text inspected for references.",
      "When present, the Project interpretation limits row counts affected locations and reference occurrences.",
      if (has_issues) {
        "See Metadata References for findings about the selected field and related items."
      } else {
        "Metadata References reports no findings for the selected field or related items."
      },
      if (is.null(relationships$diagnostics)) {
        "Request Project Diagnostics with include_diagnostics = TRUE to list project-wide findings."
      } else {
        "Open Project Diagnostics to see findings by location."
      }
    )
  )
  if (!is.null(relationships$diagnostics)) {
    tables$diagnostics <- list(
      title = "Project Diagnostics", data = get_relationship_viewer_issues(relationships$diagnostics),
      html_columns = "Details",
      description = if (nrow(relationships$diagnostics) == 0) {
        "No interpretation findings were detected across the inspected project metadata."
      } else {
        paste(
          "Review findings across the project, including locations unrelated to the selected field.",
          "Expand Technical details for the source and occurrence IDs.",
          if (is.null(relationships$inspection_log)) {
            "Request Full Inspection Log with include_inspection_log = TRUE to look up those IDs."
          } else {
            "Look up those IDs in Full Inspection Log."
          }
        )
      }
    )
  }
  if (!is.null(relationships$inspection_log)) {
    tables$inspection_log <- list(
      title = "Full Inspection Log", data = relationships$inspection_log,
      description = paste(
        "Filter by source_id to find a metadata location and its findings, or by occurrence_id for a specific reference finding.",
        "Use row_kind to filter to source, reference, or scope (excluded configuration)."
      )
    )
  }
  tables
}

#' @title Present metadata references without parser bookkeeping
#' @description Shows grouped reference explanations and interpretation findings.
#' @param data Metadata references for the selected field.
#' @returns A presentation table with one row per group or additional finding.
#' @noRd
get_relationship_viewer_references <- function(data) {
  labels <- c(
    "Entry type" = "entry_type", "Metadata item" = "dependent_name", "Metadata location" = "metadata_column",
    "Containing choice code" = "choice_code", "Referenced choice" = "referenced_choice",
    "Relationship type" = "relationship", "Original expression" = "expression", Explanation = "explanation",
    "Reference occurrences" = "occurrence_count", "Interpretation note" = "interpretation_note", Details = "details"
  )
  data |>
    mutate(
      entry_type = if_else(.data$entry_type == "reference", "Reference", "Interpretation issue"),
      metadata_column = get_relationship_location_label(.data$metadata_column),
      relationship = get_relationship_type_label(.data$relationship, map_chr(.data$details, "action_tag")),
      occurrence_count = map2_chr(
        .data$occurrence_count, .data$details,
        \(count, detail) get_relationship_viewer_occurrences(detail$occurrences, count)
      ),
      details = map_chr(.data$details, get_relationship_viewer_reference_details)
    ) |>
    rename(any_of(labels))
}

#' @title Show individual reference occurrences on demand
#' @description Escapes the original reference text in expandable HTML.
#' @param references Occurrences that support one grouped explanation.
#' @param count Reference occurrence count from the report overview.
#' @returns HTML for one Metadata References cell.
#' @noRd
get_relationship_viewer_occurrences <- function(references, count) {
  if (count == 0L) {
    return("0 occurrences")
  }
  details <- tags$details(
    tags$summary(paste(count, if (count == 1L) "occurrence" else "occurrences")),
    tags$ul(map(seq_len(count), \(index) {
      tags$li(
        tags$code(references$reference_text[[index]]),
        paste0(
          " (occurrence ID ", references$occurrence_id[[index]],
          ", characters ", references$start[[index]], " to ", references$end[[index]], ")"
        )
      )
    }))
  )
  as.character(details)
}

#' @title Show technical reference metadata on demand
#' @description Formats grouped metadata and paths. Individual occurrences have their own display.
#' @param details Technical metadata for a reference group or issue.
#' @returns HTML for one Metadata References Details cell.
#' @noRd
get_relationship_viewer_reference_details <- function(details) {
  details$occurrences <- NULL
  values <- details[map_lgl(details, \(value) any(!get_is_missing(value)))]
  attributes <- get_relationship_definition_attributes(values)
  get_relationship_viewer_attribute_details(attributes, "Technical details")
}

#' @title Present a concise inventory of related items
#' @description Shows one row per related item and direction, with its path.
#' @param data Upstream and downstream items labelled by direction.
#' @returns A presentation table with expandable field definitions.
#' @noRd
get_relationship_viewer_items <- function(data) {
  data |>
    mutate(
      .keep = "none",
      Item = .data$item_name,
      Direction = if_else(.data$direction == "upstream", "Upstream", "Downstream"),
      Kind = if_else(.data$item_kind == "field", "Field", "Project setting"),
      Instrument = .data$form_name,
      Label = .data$field_label,
      Connection = if_else(.data$connection == "direct", "Direct", "Indirect"),
      `Reference chain` = .data$reference_chain,
      `Interpretation note` = .data$interpretation_note,
      `Related Field Definition` = map_chr(.data$related_field_definition, get_relationship_viewer_item_definition)
    )
}

#' @title Format metadata attributes for viewing
#' @description Shares attribute names and values across the Field tab and expandable tables.
#' @param definition A single-row field definition or named metadata values.
#' @returns Attribute names and display values.
#' @noRd
get_relationship_definition_attributes <- function(definition) {
  tibble(
    Attribute = names(definition),
    Value = unname(map_chr(definition, \(value) paste(get_codebook_viewer_cell(value), collapse = ", ")))
  )
}

#' @title Show the related field definition on demand
#' @description Displays the field definition from the R report.
#' @param definition A related field definition, or an empty table for a project setting.
#' @returns HTML for one Related Field Definition cell.
#' @noRd
get_relationship_viewer_item_definition <- function(definition) {
  if (nrow(definition) == 0L) {
    return("")
  }
  attributes <- get_relationship_definition_attributes(definition)
  get_relationship_viewer_attribute_details(attributes, "Field definition")
}

#' @title Show metadata attributes in an expandable cell
#' @description Escapes attribute names and values in a native HTML disclosure.
#' @param attributes Display names and values.
#' @param title Label for the disclosure control.
#' @returns HTML for one cell.
#' @noRd
get_relationship_viewer_attribute_details <- function(attributes, title) {
  cell <- tags$details(
    tags$summary(title),
    tags$dl(map(seq_len(nrow(attributes)), \(i) {
      tagList(tags$dt(attributes$Attribute[[i]]), tags$dd(attributes$Value[[i]]))
    }))
  )
  as.character(cell)
}

#' @title Label REDCap metadata locations
#' @description Uses designer terminology for retained dictionary columns.
#' @param column Metadata column names.
#' @returns Readable metadata location labels.
#' @noRd
get_relationship_location_label <- function(column) {
  labels <- c(
    branching_logic = "Branching logic", select_choices_or_calculations = "Calculation",
    field_annotation = "Field annotation", field_label = "Field label", field_note = "Field note",
    section_header = "Section header", choice_label = "Choice label", custom_record_label = "Custom record label"
  )
  if_else(column %in% names(labels), unname(labels[column]), column)
}

#' @title Present interpretation issue evidence
#' @description Shows project-wide interpretation findings.
#' @param data Project-wide interpretation findings.
#' @returns An issue table with original evidence, interpretation notes, and expandable details.
#' @noRd
get_relationship_viewer_issues <- function(data) {
  data |>
    mutate(
      .keep = "none",
      `Metadata item` = .data$dependent_name,
      `Metadata location` = get_relationship_location_label(.data$metadata_column),
      `Containing choice code` = .data$choice_code,
      `Original expression` = .data$expression,
      `Interpretation note` = .data$interpretation_note,
      Details = map_chr(.data$details, \(detail) {
        get_relationship_viewer_attribute_details(get_relationship_definition_attributes(detail), "Technical details")
      })
    )
}
