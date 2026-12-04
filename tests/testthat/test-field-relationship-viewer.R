test_that("metadata references group repeated references without a default filter", {
  book <- get_weight_codebook()
  book$definitions$fields$select_choices_or_calculations[4] <- "[weight_kg] + [weight_kg]"
  report <- field_relationship_summary("weight_kg", book)
  table <- get_relationship_viewer_tables(report)$metadata_references
  data <- table$data
  expect_equal(nrow(data), nrow(report$metadata_references))
  expect_named(report$metadata_references, c(
    "entry_type", "dependent_name", "metadata_column", "relationship", "expression",
    "explanation", "occurrence_count", "interpretation_note", "details"
  ))
  expect_named(data, c(
    "Entry type", "Metadata item", "Metadata location", "Relationship type", "Original expression",
    "Explanation", "Reference occurrences", "Interpretation note", "Details"
  ))
  expect_equal(data[["Original expression"]], report$metadata_references$expression)
  expect_false(any(c(
    "Field name matched", "Occurrence ID", "Reference text", "Containing choice code", "Referenced choice"
  ) %in% names(data)))
  occurrences <- data[["Reference occurrences"]][data[["Metadata item"]] == "bmi"]
  bmi <- dplyr::filter(report$metadata_references, .data$dependent_name == "bmi")
  tokens <- bmi$details[[1]]$occurrences
  expect_equal(bmi$occurrence_count, nrow(tokens))
  expect_match(occurrences, "<summary>2 occurrences</summary>", fixed = TRUE)
  expect_match(occurrences, "<code>[weight_kg]</code>", fixed = TRUE)
  expect_match(occurrences, paste0("occurrence ID ", tokens$occurrence_id[[1]], ", characters 1 to 11"), fixed = TRUE)
  expect_match(occurrences, paste0("occurrence ID ", tokens$occurrence_id[[2]], ", characters 15 to 25"), fixed = TRUE)
  details <- data$Details[data[["Metadata item"]] == "bmi"]
  expect_match(details, "<summary>Technical details</summary>", fixed = TRUE)
  expect_match(details, "<dt>source_id</dt>", fixed = TRUE)
  expect_match(details, "<dt>path</dt>", fixed = TRUE)
  widget <- get_metadata_datatable(data, 25, table$html_columns)
  expect_null(widget$x$options$searchCols)
  html <- as.character(view_field_relationship_summary(report))
  expect_match(html, "Expand a count in Reference occurrences", fixed = TRUE)
  expect_match(html, "Project Coverage", fixed = TRUE)
})

test_that("relationship viewer validates its inputs", {
  report <- field_relationship_summary("weight_kg", get_weight_codebook())
  expect_error(view_field_relationship_summary(list()), "must be returned")
  expect_error(view_field_relationship_summary(report, page_length = Inf), "positive integer")
})

test_that("viewer labels relationship types and hides routine interpretation statuses", {
  report <- field_relationship_summary("weight_kg", get_weight_codebook())
  data <- get_relationship_viewer_tables(report)$metadata_references$data
  expect_true("Calculation" %in% data[["Relationship type"]])
  expect_true("Explanation" %in% names(data))
  expect_true(all(data[["Interpretation note"]] == ""))
  expect_false("resolution" %in% names(data))
  expect_true(all(purrr::map_chr(report$metadata_references$details, "resolution") == "resolved"))
})

test_that("viewer explains how to navigate and interpret the tables", {
  report <- field_relationship_summary("weight_kg", mock_codebook, include_diagnostics = TRUE)
  tables <- get_relationship_viewer_tables(report)
  html <- as.character(view_field_relationship_summary(report))
  expect_match(html, "Use the tabs to switch tables and the column filters", fixed = TRUE)
  expect_match(html, "Interpretation notes highlight areas of uncertainty.", fixed = TRUE)
  expect_match(html, "A blank note means the report found no interpretation limit for that row", fixed = TRUE)
  expect_match(tables$relationships$description, "Interpretation notes apply to the displayed chain", fixed = TRUE)
  expect_match(tables$metadata_references$description, "additional findings and add zero occurrences", fixed = TRUE)
  expect_match(tables$diagnostics$description, "including locations unrelated to the selected field", fixed = TRUE)
})

test_that("Project Diagnostics appear only when explicitly requested", {
  book <- get_weight_codebook()
  ordinary <- field_relationship_summary("weight_kg", book)
  detailed <- field_relationship_summary("weight_kg", book, include_diagnostics = TRUE)
  expect_false("diagnostics" %in% names(get_relationship_viewer_tables(ordinary)))
  expect_true("diagnostics" %in% names(get_relationship_viewer_tables(detailed)))
  expect_match(as.character(view_field_relationship_summary(detailed)), "Project Diagnostics", fixed = TRUE)
  expect_match(get_relationship_viewer_tables(ordinary)$coverage$description, "with include_diagnostics = TRUE", fixed = TRUE)
  expect_match(get_relationship_viewer_tables(detailed)$coverage$description, "Open Project Diagnostics", fixed = TRUE)
  expect_equal(detailed$coverage, ordinary$coverage)
})

test_that("viewer roots have independent navigation identifiers", {
  report <- field_relationship_summary("weight_kg", get_weight_codebook())
  a <- as.character(view_field_relationship_summary(report))
  b <- as.character(view_codebook(get_weight_codebook()))
  id <- function(html) regmatches(html, regexpr('id="redcap-viewer-[^"]+"', html))
  expect_false(id(a) == id(b))
  expect_match(a, 'tabindex="0"', fixed = TRUE)
  expect_match(a, "aria-labelledby=", fixed = TRUE)
})

test_that("saved relationship HTML includes escaped metadata and local dependencies", {
  book <- get_weight_codebook()
  book$definitions$fields$field_annotation[2] <- '<img src=x onerror="alert(1)">'
  book$definitions$fields$select_choices_or_calculations[4] <- "[<em>event</em>][weight_kg]"
  report <- field_relationship_summary("weight_kg", book)
  file <- tempfile(fileext = ".html")
  expect_equal(save_field_relationship_summary(report, file), file)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "data-redcap-codebook-source", fixed = TRUE)
  expect_match(html, "&lt;img", fixed = TRUE)
  expect_match(html, "<details>", fixed = TRUE)
  expect_true(grepl("Related Field Definition", html, fixed = TRUE))
  expect_true(grepl("Technical details", html, fixed = TRUE))
  expect_true(grepl("Field definition", html, fixed = TRUE))
  expect_true(grepl("<dd>[&lt;em&gt;event&lt;/em&gt;][weight_kg]", html, fixed = TRUE))
  expect_true(grepl("<code>[&lt;em&gt;event&lt;/em&gt;][weight_kg]", html, fixed = TRUE))
  expect_false(grepl("<em>event</em>", html, fixed = TRUE))
  expect_false(grepl('<img src=x onerror="alert(1)">', html, fixed = TRUE))
  expect_false(grepl("<script[^>]+ src=", html))
})

test_that("empty viewer describes the inspected scope", {
  report <- field_relationship_summary("symptoms", get_weight_codebook())
  tables <- get_relationship_viewer_tables(report)
  expect_equal(nrow(tables$relationships$data), 0L)
  expect_equal(nrow(tables$metadata_references$data), 0L)
  html <- as.character(view_field_relationship_summary(report))
  expect_match(html, "No references to symptoms were found in the inspected metadata", fixed = TRUE)
})

test_that("viewer sections and print use report terms with concise item tables", {
  report <- field_relationship_summary("weight_kg", mock_codebook)
  tables <- get_relationship_viewer_tables(report)
  expect_named(tables, names(report))
  expect_equal(tables$field$title, "Field")
  expect_equal(tables$field$data$Attribute, names(report$field))
  expect_equal(tables$field$data$Value[tables$field$data$Attribute == "field_name"], report$field$field_name)
  expect_equal(tables$relationships$title, "Relationships")
  expect_equal(tables$metadata_references$title, "Metadata References")
  expect_output(print(report), "Relationships: 8 rows")
  expect_output(print(report), "Upstream: 1 item")
  expect_output(print(report), "Downstream: 6 direct items, 1 indirect item")
  expect_output(print(report), "Metadata References: 13 rows, 13 occurrences")
  expect_output(print(report), "Unclassified reference: 1", fixed = TRUE)
  expect_output(
    print(report),
    "Project Coverage: 117 of 117 supported metadata locations available. 3 locations have interpretation limits.",
    fixed = TRUE
  )
  printed <- utils::capture.output(print(report))
  expect_false(any(grepl("Indirect connections|Some project metadata could not be fully interpreted", printed)))
  items <- tables$relationships$data
  expect_named(items, c(
    "Item", "Direction", "Kind", "Instrument", "Label", "Connection",
    "Reference chain", "Interpretation note", "Related Field Definition"
  ))
  expect_named(report$relationships, c(
    "item_name", "direction", "item_kind", "form_name", "field_label", "connection",
    "reference_chain", "interpretation_note", "related_field_definition"
  ))
  expect_equal(items$Item, report$relationships$item_name)
  expect_equal(tolower(items$Direction), report$relationships$direction)
  expect_equal(items$Instrument, report$relationships$form_name)
  expect_equal(items$Label, report$relationships$field_label)
  expect_equal(items$`Reference chain`, report$relationships$reference_chain)
  expect_equal(tolower(items$Connection), report$relationships$connection)
  review_definition <- items$`Related Field Definition`[items$Item == "weight_review"]
  expect_match(review_definition, "<summary>Field definition</summary>", fixed = TRUE)
  expect_match(review_definition, "branching_logic", fixed = TRUE)
  expect_false(grepl("Occurrence IDs", review_definition, fixed = TRUE))
  expect_equal(items$Kind[items$Item == "custom_record_label"], "Project setting")
  setting <- dplyr::filter(report$relationships, .data$item_name == "custom_record_label")
  expect_equal(nrow(setting$related_field_definition[[1]]), 0L)
  expect_equal(items$`Related Field Definition`[items$Item == "custom_record_label"], "")
  expect_true(any(nzchar(tables$metadata_references$data[["Interpretation note"]])))
  expect_equal(tables$metadata_references$data[["Metadata item"]], report$metadata_references$dependent_name)
  evidence <- tables$metadata_references$data
  expect_true(any(startsWith(evidence[["Relationship type"]], "Unclassified reference"), na.rm = TRUE))
  expect_equal(evidence[["Interpretation note"]], report$metadata_references$interpretation_note)
  issue <- dplyr::filter(evidence, .data$`Entry type` == "Interpretation issue")
  expect_match(issue[["Original expression"]], "retired_weight", fixed = TRUE)
  expect_equal(issue[["Reference occurrences"]], "0 occurrences")
  expect_true(is.na(issue[["Relationship type"]]))
})

test_that("a bidirectional item retains its chain for each direction", {
  book <- get_weight_codebook()
  book$definitions$fields$branching_logic[2] <- "[review_required] > 0"
  report <- field_relationship_summary("weight_kg", book)
  bmi <- get_relationship_viewer_tables(report)$relationships$data |>
    dplyr::filter(Item == "bmi")
  expect_equal(bmi$Direction, c("Upstream", "Downstream"))
  expect_equal(bmi$`Reference chain`, report$relationships$reference_chain[report$relationships$item_name == "bmi"])
})

test_that("older report objects can still be printed and viewed", {
  report <- field_relationship_summary("weight_kg", mock_codebook, include_diagnostics = TRUE, include_inspection_log = TRUE)
  old_diagnostics <- get_relationship_diagnostics(report$inspection_log)
  items <- report$relationships |>
    dplyr::mutate(
      depth = 1L,
      path = list(1L),
      field_path = list("weight_kg"),
      relationship_types = "Piping"
    ) |>
    dplyr::select(-"related_field_definition", -"form_name", -"field_label") |>
    dplyr::rename(status_note = "interpretation_note")
  definitions <- purrr::map(report$relationships$related_field_definition, \(definition) {
    definition[if (nrow(definition) > 0L) 1L else NA_integer_, ]
  }) |>
    dplyr::bind_rows()
  items <- dplyr::bind_cols(items, definitions)
  flat <- report
  flat$relationships <- items
  expect_identical(get_current_relationship_report(flat), report)
  references <- get_legacy_flat_references(report$metadata_references) |>
    dplyr::filter(.data$entry_type == "reference") |>
    dplyr::select(-"entry_type", -"issue_occurrence_ids")
  summary <- dplyr::select(references, -"occurrences")
  summary$occurrence_ids <- purrr::map(references$occurrences, "occurrence_id")
  old_coverage <- report$coverage |>
    dplyr::mutate(
      note = dplyr::if_else(
        scope == "sources",
        paste0(available_count, " of ", location_count, " locations available; ", expression_count, " nonblank expressions inspected."),
        note
      ),
      examples = "", definitions_version = 1L, parser_version = 1L
    ) |>
    dplyr::select(metadata_column, location_count, reference_count, scope, status, note, examples, definitions_version, parser_version)
  legacy <- structure(list(
    field = report$field,
    upstream = dplyr::select(items[items$direction == "upstream", ], -"direction"),
    downstream = dplyr::select(items[items$direction == "downstream", ], -"direction"),
    summary = summary,
    references = get_report_occurrences(report),
    issues = old_diagnostics,
    coverage = old_coverage,
    diagnostics = old_diagnostics,
    inspection_log = report$inspection_log
  ), class = class(report))
  expect_equal(get_relationship_viewer_tables(get_current_relationship_report(legacy)), get_relationship_viewer_tables(report))
  expect_s3_class(view_field_relationship_summary(legacy), "shiny.tag.list")
  expect_equal(utils::capture.output(print(legacy)), utils::capture.output(print(report)))
})

test_that("older nested details retain the related field definition", {
  report <- field_relationship_summary("weight_kg", mock_codebook)
  legacy <- report
  legacy$relationships <- dplyr::rename(legacy$relationships, details = "related_field_definition")
  legacy$relationships$details <- purrr::map(legacy$relationships$details, \(definition) {
    list(depth = 1L, path = 1L, field_path = "weight_kg", relationship_types = "Piping", definition = definition)
  })
  expect_identical(get_current_relationship_report(legacy), report)
  expect_s3_class(view_field_relationship_summary(legacy), "shiny.tag.list")
})

test_that("the previous column name is normalized for populated and empty relationship tables", {
  for (field in c("weight_kg", "age")) {
    report <- field_relationship_summary(field, mock_codebook)
    legacy <- report
    legacy$relationships <- dplyr::rename(legacy$relationships, details = "related_field_definition")
    expect_identical(get_current_relationship_report(legacy), report)
  }
})

test_that("reports saved under the previous table name can still be printed and viewed", {
  report <- field_relationship_summary("weight_kg", mock_codebook)
  legacy <- report
  legacy$metadata_references <- get_legacy_flat_references(legacy$metadata_references)
  names(legacy)[names(legacy) == "metadata_references"] <- "reference_evidence"
  expect_identical(get_current_relationship_report(legacy), report)
  expect_match(as.character(view_field_relationship_summary(legacy)), "Metadata References", fixed = TRUE)
  expect_equal(utils::capture.output(print(legacy)), utils::capture.output(print(report)))
})

test_that("older interpretation note columns are normalized for printing and viewing", {
  report <- field_relationship_summary("weight_kg", mock_codebook, include_diagnostics = TRUE, include_inspection_log = TRUE)
  legacy <- report
  legacy$metadata_references <- get_legacy_flat_references(legacy$metadata_references)
  legacy$diagnostics <- get_relationship_diagnostics(legacy$inspection_log)
  tables <- c("relationships", "metadata_references", "diagnostics")
  old_note_name <- \(table) dplyr::rename(table, status_note = "interpretation_note")
  legacy[tables] <- purrr::map(legacy[tables], old_note_name)
  legacy$metadata_references$occurrences <- purrr::map(legacy$metadata_references$occurrences, old_note_name)
  expect_identical(get_current_relationship_report(legacy), report)
  expect_s3_class(view_field_relationship_summary(legacy), "shiny.tag.list")
  expect_equal(utils::capture.output(print(legacy)), utils::capture.output(print(report)))
})

test_that("viewer uses REDCap labels and shows specific action tags", {
  report <- field_relationship_summary("weight_kg", mock_codebook)
  data <- get_relationship_viewer_tables(report)$metadata_references$data
  expect_true(all(c(
    "Branching logic", "Piping", "Field embedding", "Default value (@DEFAULT)",
    "Action-tag condition (@IF)"
  ) %in% data[["Relationship type"]]))
  expect_true("Field annotation" %in% data[["Metadata location"]])
  expect_false(any(c("Evidence path", "Occurrence IDs", "Direction") %in% names(data)))
})

test_that("Project Coverage presents the R columns and counts independently of the field", {
  report <- field_relationship_summary("weight_kg", mock_codebook)
  weight <- get_relationship_viewer_tables(report)
  age <- get_relationship_viewer_tables(field_relationship_summary("age", mock_codebook))
  expect_equal(weight$coverage$title, "Project Coverage")
  expect_equal(weight$coverage$data, age$coverage$data)
  expect_match(weight$coverage$description, "See Metadata References for findings", fixed = TRUE)
  expect_match(age$coverage$description, "Metadata References reports no findings", fixed = TRUE)
  data <- weight$coverage$data
  expect_named(data, c(
    "Scope", "Metadata source", "Status", "Metadata locations", "Available locations",
    "Nonblank expressions", "Reference occurrences", "Explanation"
  ))
  expect_equal(unname(as.list(data[4:8])), unname(as.list(report$coverage[4:8])))
  expect_equal(data$Status[data$Scope == "Project interpretation limits"], "Interpretation limits found")
})

test_that("Project Diagnostics matches the R overview and displays expandable details", {
  project <- field_relationship_summary("age", mock_codebook, include_diagnostics = TRUE)
  log <- field_relationship_summary("age", mock_codebook, include_inspection_log = TRUE)
  both <- field_relationship_summary("age", mock_codebook, include_diagnostics = TRUE, include_inspection_log = TRUE)
  tables <- get_relationship_viewer_tables(project)
  expect_equal(tables$diagnostics$title, "Project Diagnostics")
  expect_match(tables$diagnostics$description, "with include_inspection_log = TRUE", fixed = TRUE)
  expect_equal(nrow(tables$diagnostics$data), 3L)
  overview <- tables$diagnostics$data
  expect_named(overview, c(
    "Metadata item", "Metadata location", "Containing choice code", "Original expression", "Interpretation note", "Details"
  ))
  expect_equal(overview$`Metadata item`, project$diagnostics$dependent_name)
  expect_equal(overview$`Metadata location`, c("Field annotation", "Field annotation", "Field note"))
  expect_equal(overview$`Containing choice code`, project$diagnostics$choice_code)
  expect_equal(overview$`Original expression`, project$diagnostics$expression)
  expect_equal(overview$`Interpretation note`, project$diagnostics$interpretation_note)
  expect_equal(tables$diagnostics$html_columns, "Details")
  expect_match(overview$Details[[1]], "<summary>Technical details</summary>", fixed = TRUE)
  details <- project$diagnostics$details[[1]]
  expect_match(overview$Details[[1]], "<dt>status</dt>", fixed = TRUE)
  expect_match(overview$Details[[1]], paste0("<dd>", details$status, "</dd>"), fixed = TRUE)
  expect_match(overview$Details[[1]], paste0("<dd>", details$source_id, "</dd>"), fixed = TRUE)
  expect_match(overview$Details[[1]], paste0("<dd>", details$occurrence_ids, "</dd>"), fixed = TRUE)
  expect_false("inspection_log" %in% names(tables))
  expect_false("diagnostics" %in% names(get_relationship_viewer_tables(log)))
  expect_equal(get_relationship_viewer_tables(log)$inspection_log$title, "Full Inspection Log")
  both_tables <- get_relationship_viewer_tables(both)
  expect_named(both_tables, names(both))
  expect_match(both_tables$diagnostics$description, "Look up those IDs in Full Inspection Log", fixed = TRUE)
  expect_identical(both_tables$inspection_log$data, both$inspection_log)
  expect_equal(both_tables$diagnostics$data[["Original expression"]], both$diagnostics$expression)
  expect_output(print(both), paste("Project Diagnostics:", nrow(both$diagnostics), "rows"))
  expect_output(print(both), paste("Full Inspection Log:", nrow(both$inspection_log), "rows"))
  file <- tempfile(fileext = ".html")
  save_field_relationship_summary(both, file)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "Project Diagnostics", fixed = TRUE)
  expect_match(html, "Full Inspection Log", fixed = TRUE)
  expect_match(html, "Filter by source_id to find a metadata location", fixed = TRUE)
})

test_that("empty Project Diagnostics describes the absence of interpretation findings", {
  report <- field_relationship_summary("weight_kg", get_weight_codebook(), include_diagnostics = TRUE)
  expect_equal(nrow(report$diagnostics), 0L)
  expect_match(as.character(view_field_relationship_summary(report)), "No interpretation findings were detected", fixed = TRUE)
})

test_that("relationship tables distinguish referenced options from containing choice labels", {
  report <- field_relationship_summary("symptoms", get_checkbox_relationship_codebook())
  tables <- get_relationship_viewer_tables(report)
  evidence <- tables$metadata_references$data |>
    dplyr::select("Metadata item", "Referenced choice", "Containing choice code")
  expect_equal(ncol(tables$metadata_references$data), ncol(report$metadata_references))
  expect_equal(evidence[["Referenced choice"]], report$metadata_references$referenced_choice)
  expect_equal(evidence[["Containing choice code"]], report$metadata_references$choice_code)
  expected <- tibble::tibble(
    `Metadata item` = c("high_grade", "prompt", "display"),
    `Referenced choice` = c("[symptoms(fever)] (Fever)", "[symptoms(fever)] (Fever)", NA),
    `Containing choice code` = c(NA, "1", NA)
  )
  expect_equal(evidence, expected)
  file <- tempfile(fileext = ".html")
  save_field_relationship_summary(report, file)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "Referenced choice", fixed = TRUE)
  expect_match(html, "Containing choice code", fixed = TRUE)
  expect_match(html, "[symptoms(fever)] (Fever)", fixed = TRUE)
})
