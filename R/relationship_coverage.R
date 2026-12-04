#' @title Retain the complete relationship inspection log
#' @description Makes unavailable columns and out-of-scope configuration explicit.
#' @param sources Metadata locations and availability.
#' @param references All extracted project occurrences.
#' @param codebook A validated codebook.
#' @returns Source coverage and reference-level interpretation limits.
#' @noRd
get_relationship_inspection_log <- function(sources, references, codebook) {
  counts <- references |> count(.data$source_id, name = "reference_count")
  coverage <- sources |>
    left_join(counts, by = "source_id") |>
    mutate(
      reference_count = if_else(is.na(.data$reference_count), 0L, .data$reference_count),
      status = case_when(
        !.data$available ~ "unavailable",
        get_is_missing(.data$expression) ~ "blank",
        .data$context == "unsupported" ~ "not_inspected",
        TRUE ~ "inspected"
      ),
      detail = case_when(
        .data$status == "unavailable" ~ "Source column was not returned.",
        .data$status == "not_inspected" ~ "Setting text is retained but its behavior is not interpreted.",
        .data$status == "blank" ~ "Available source contains no expression.",
        TRUE ~ "References extracted without evaluating the expression."
      ),
      occurrence_id = NA_integer_, row_kind = "source"
    )
  source_issues <- map_chr(seq_len(nrow(sources)), \(i) {
    source <- sources[i, ]
    if (!source$available || get_is_missing(source$expression) || source$context == "unsupported") {
      return(NA_character_)
    }
    if (source$context == "annotation") {
      regions <- get_relationship_annotation_regions(source$expression)
      unknown <- regions$tag[map_lgl(seq_len(nrow(regions)), \(i) {
        !regions$tag[[i]] %in% c("@DEFAULT", "@CALCTEXT", "@CALCDATE", "@IF") &&
          nrow(get_relationship_tokens(substr(source$expression, regions$start[[i]], regions$end[[i]]), "text")) > 0
      })]
      if (length(unknown) > 0) {
        return(paste("Annotation behavior is not interpreted for", paste(unknown, collapse = ", ")))
      }
      if (any(!regions$complete & regions$tag %in% c("@DEFAULT", "@CALCTEXT", "@CALCDATE", "@IF"))) {
        return("Incomplete annotation argument.")
      }
    }
    text <- source$expression
    if (source$context %in% c("expression", "calculation")) {
      text <- str_remove_all(text, r"{'(?:\\.|[^'\\])*'|"(?:\\.|[^"\\])*"}")
    }
    text <- str_remove_all(text, r"{\[[^\[\]\r\n]+\](?:\s*\[[^\[\]\r\n]+\])*}")
    if (str_detect(text, "[\\[\\]]")) "Unmatched reference brackets." else NA_character_
  })
  partial <- !is.na(source_issues)
  coverage$status[partial] <- "unclassified"
  coverage$detail[partial] <- source_issues[partial]
  unresolved <- references |>
    filter(.data$resolution != "resolved") |>
    mutate(
      .keep = "none",
      source_id = .data$source_id, dependent_kind = .data$dependent_kind,
      dependent_name = .data$dependent_name, metadata_column = .data$metadata_column,
      choice_code = .data$choice_code, expression = .data$expression, context = .data$relationship,
      available = TRUE, reference_count = 1L, status = .data$resolution,
      detail = .data$reason, occurrence_id = .data$occurrence_id, row_kind = "reference"
    )
  outside <- tibble(
    source_id = NA_integer_, dependent_kind = "configuration",
    dependent_name = c("alerts", "survey_queues", "report_filters", "external_modules_and_scripts"),
    metadata_column = NA_character_, choice_code = NA_character_, expression = NA_character_,
    context = "unsupported", available = FALSE, reference_count = 0L, status = "not_inspected",
    detail = "Configuration is outside the inspected metadata.", occurrence_id = NA_integer_, row_kind = "scope"
  )
  bind_rows(coverage, unresolved, outside) |>
    mutate(definitions_version = codebook$definitions$schema_version, parser_version = 1L)
}

#' @title Summarize project-wide relationship inspection scope
#' @description Groups available sources and all project interpretation limits
#'   independently of the selected field.
#' @param inspection_log Complete project inspection log.
#' @returns Compact project-wide source counts, interpretation limits, and exclusions.
#' @noRd
get_relationship_coverage <- function(inspection_log) {
  sources <- inspection_log |>
    filter(.data$row_kind == "source", .data$context != "unsupported") |>
    summarise(
      location_count = n(), available_count = sum(.data$available),
      expression_count = sum(.data$available & !get_is_missing(.data$expression)),
      reference_count = sum(.data$reference_count),
      .by = "metadata_column"
    ) |>
    mutate(
      .keep = "none",
      scope = "sources", metadata_column = .data$metadata_column,
      status = case_when(
        .data$available_count == 0 ~ "unavailable",
        .data$available_count < .data$location_count ~ "partially_available",
        TRUE ~ "available"
      ),
      location_count = .data$location_count,
      available_count = .data$available_count,
      expression_count = .data$expression_count,
      reference_count = .data$reference_count,
      note = case_when(
        .data$status == "unavailable" ~ "The codebook did not supply this metadata source.",
        .data$status == "partially_available" ~ "The codebook supplied this metadata source for only some locations.",
        TRUE ~ ""
      )
    )
  notes <- inspection_log |>
    filter(.data$status %in% c("unresolved", "unclassified", "context_dependent"))
  project_notes <- if (nrow(notes) == 0) {
    sources[0, ]
  } else {
    tibble(
      scope = "project_notes", metadata_column = NA_character_, status = "interpretation_limits",
      location_count = n_distinct(notes$source_id), reference_count = sum(notes$row_kind == "reference"),
      note = paste(
        "Some project metadata could not be fully interpreted.",
        "Relationship reports may therefore omit references.",
        "Request Project Diagnostics to inspect those locations."
      )
    )
  }
  boundaries <- tibble(
    scope = "boundaries", metadata_column = NA_character_, status = "not_inspected",
    location_count = NA_integer_, reference_count = NA_integer_,
    note = paste(
      "Alerts, automated survey invitations, survey queues, report filters, data quality rules,",
      "external modules/scripts, and other project settings",
      "are outside the interpreted sources."
    )
  )
  bind_rows(sources, project_notes, boundaries) |>
    relocate("scope", "metadata_column", "status")
}

#' @title Read earlier project coverage tables
#' @description Recovers structured counts from the generated coverage text.
#' @param coverage A project coverage table with counts in the source notes.
#' @returns Project coverage in its current column order.
#' @noRd
get_current_project_coverage <- function(coverage) {
  counts <- str_match(coverage$note, "^([0-9]+) of [0-9]+ locations available; ([0-9]+) nonblank expressions inspected\\.$")
  coverage |>
    mutate(
      available_count = as.integer(counts[, 2]),
      expression_count = as.integer(counts[, 3]),
      note = case_when(
        .data$status == "unavailable" ~ "The codebook did not supply this metadata source.",
        .data$status == "partially_available" ~ "The codebook supplied this metadata source for only some locations.",
        .data$status == "available" ~ "",
        TRUE ~ .data$note
      )
    ) |>
    select("scope", "metadata_column", "status", "location_count", "available_count", "expression_count", "reference_count", "note")
}

#' @title Retain actionable interpretation issues for related metadata
#' @description Includes original evidence even when it is outside the reference chain.
#' @param diagnostics Project-wide interpretation issues.
#' @param field Selected field name.
#' @param items Related items in both directions.
#' @param reference_ids IDs of the related reference occurrences.
#' @returns One row per related metadata location and interpretation status.
#' @noRd
get_relationship_issues <- function(diagnostics, field, items, reference_ids) {
  fields <- c(field, items$item_name[items$item_kind == "field"])
  settings <- items$item_name[items$item_kind == "project_setting"]
  diagnostics |>
    filter(
      (.data$dependent_kind == "field" & .data$dependent_name %in% fields) |
        (.data$dependent_kind == "project_setting" & .data$dependent_name %in% settings) |
        map_lgl(.data$occurrence_ids, \(ids) any(ids %in% reference_ids))
    )
}

#' @title Combine metadata references and related interpretation findings
#' @description Folds findings into a single matching reference group and retains
#'   other findings as separate rows with zero reference occurrences.
#' @param references Grouped metadata references with their individual occurrences.
#' @param issues Findings in the selected field's inspected metadata and related items.
#' @returns One table containing reference groups and additional interpretation findings.
#' @noRd
get_metadata_references_with_issues <- function(references, issues) {
  ids <- map(references$occurrences, "occurrence_id")
  group_by_id <- setNames(rep.int(seq_along(ids), lengths(ids)), unlist(ids, use.names = FALSE))
  issue_groups <- map(issues$occurrence_ids, \(issue_ids) unique(unname(group_by_id[as.character(issue_ids)])))
  matched_rows <- map_dbl(seq_len(nrow(issues)), \(i) {
    rows <- issue_groups[[i]]
    if (length(rows) == 1L && !is.na(rows[[1]]) && setequal(issues$occurrence_ids[[i]], ids[[rows[[1]]]])) {
      rows[[1]]
    } else {
      NA_real_
    }
  })
  matched <- !is.na(matched_rows)
  references$reason[matched_rows[matched]] <- issues$detail[matched]
  references$interpretation_note[matched_rows[matched]] <- issues$interpretation_note[matched]
  covered <- map_lgl(seq_len(nrow(issues)), \(i) {
    rows <- issue_groups[[i]]
    length(rows) > 0L && !anyNA(rows) && all(references$interpretation_note[rows] == issues$interpretation_note[[i]])
  })
  references$entry_type <- rep("reference", nrow(references))
  references$issue_occurrence_ids <- rep(list(integer()), nrow(references))

  empty_occurrences <- if (nrow(references) > 0L) references$occurrences[[1]][0, ] else tibble()
  additional_issues <- issues[!covered, ] |>
    mutate(
      .keep = "none",
      source_id = .data$source_id,
      dependent_kind = .data$dependent_kind,
      dependent_name = .data$dependent_name,
      metadata_column = .data$metadata_column,
      choice_code = .data$choice_code,
      expression = .data$expression,
      resolution = .data$status,
      reason = .data$detail,
      interpretation_note = .data$interpretation_note,
      entry_type = "interpretation_issue",
      issue_occurrence_ids = .data$occurrence_ids,
      occurrence_count = 0L,
      occurrences = list(empty_occurrences)
    )
  bind_rows(references, additional_issues) |>
    relocate("entry_type")
}

#' @title Summarize project-wide interpretation issues
#' @description Retains issue evidence without blank, inspected, or unavailable source rows.
#' @param inspection_log Complete project inspection log.
#' @returns One row per metadata location and interpretation status.
#' @noRd
get_relationship_diagnostics <- function(inspection_log) {
  inspection_log |>
    filter(.data$status %in% c("unresolved", "unclassified", "context_dependent")) |>
    summarise(
      detail = paste(unique(if (any(.data$row_kind == "source")) {
        .data$detail[.data$row_kind == "source"]
      } else {
        .data$detail
      }), collapse = " "),
      occurrence_ids = list(.data$occurrence_id[!is.na(.data$occurrence_id)]),
      .by = c("source_id", "dependent_kind", "dependent_name", "metadata_column", "choice_code", "expression", "status")
    ) |>
    mutate(interpretation_note = get_relationship_interpretation_note(.data$status, .data$detail))
}

#' @title Align project diagnostics with the viewer
#' @description Nests the fields used to classify findings and locate their inspection records.
#' @param diagnostics Grouped project-wide interpretation findings.
#' @returns Project diagnostics with five overview columns and a details list-column.
#' @noRd
get_relationship_diagnostics_table <- function(diagnostics) {
  technical <- select(diagnostics, "source_id", "dependent_kind", "status", "occurrence_ids")
  result <- select(diagnostics, "dependent_name", "metadata_column", "choice_code", "expression", "interpretation_note")
  result$details <- map(seq_len(nrow(diagnostics)), \(i) map(technical, \(column) column[[i]]))
  result
}
