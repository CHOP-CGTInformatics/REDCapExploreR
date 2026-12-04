test_that("relationship inputs require exact fields and complete definitions", {
  book <- get_weight_codebook()
  expect_error(field_relationship_summary(NULL, book), "one nonblank")
  expect_error(field_relationship_summary(NA_character_, book), "one nonblank")
  expect_error(field_relationship_summary("", book), "one nonblank")
  expect_error(field_relationship_summary(c("weight_kg", "bmi"), book), "one nonblank")
  expect_error(field_relationship_summary("Weight", book), "exact field name")
  expect_error(field_relationship_summary("symptoms___1", book), "checkbox parent")
  expect_s3_class(field_relationship_summary("symptoms", book), "redcap_field_relationship_summary")
  old <- book
  old$definitions <- NULL
  expect_error(field_relationship_summary("weight_kg", old), "Rebuild")
  expect_s3_class(view_codebook(old), "shiny.tag.list")
  book$definitions$fields$field_name[2] <- "record_id"
  expect_error(field_relationship_summary("record_id", book), "unique, nonblank")
})

test_that("weight relationships preserve direction and indirect evidence", {
  report <- field_relationship_summary("weight_kg", get_weight_codebook())
  expect_named(report, c("field", "relationships", "metadata_references", "coverage"))
  items <- report$relationships
  expect_equal(items$item_name[items$direction == "upstream"], "record_id")
  downstream <- dplyr::filter(items, .data$direction == "downstream")
  expect_equal(downstream$item_name, c("bmi", "starting_weight", "visit_summary", "panel", "review_required", "review_notes"))
  expect_equal(downstream$connection, c(rep("direct", 4L), rep("indirect", 2L)))
  occurrences <- get_report_occurrences(report)
  expect_false("height_cm" %in% occurrences$source_field)
  expect_equal(report$field$field_annotation, "@READONLY")
  notes <- dplyr::filter(downstream, .data$item_name == "review_notes")
  note_reference <- dplyr::filter(report$metadata_references, .data$dependent_name == "review_notes")
  expect_equal(notes$reference_chain, note_reference$details[[1]]$reference_chain)
  expect_equal(note_reference$details[[1]]$field_path, c("weight_kg", "bmi", "review_required", "review_notes"))
  expect_true(all(note_reference$details[[1]]$path %in% occurrences$occurrence_id))
  definition <- notes$related_field_definition[[1]]
  expect_s3_class(definition, "tbl_df")
  expect_equal(definition$field_name, "review_notes")
  expect_equal(definition$branching_logic, "[review_required] = 1")
  expect_true(any(grepl("assigning its default value", report$metadata_references$explanation, fixed = TRUE)))
  expect_false(any(grepl("delete|risk score|will change", report$metadata_references$explanation)))
  expect_output(print(report), "4 direct items, 2 indirect items")
})

test_that("repeated occurrences and alternative paths do not duplicate items", {
  book <- get_weight_codebook()
  book$definitions$fields$select_choices_or_calculations[4] <- "[weight_kg] + [weight_kg]"
  book$definitions$fields$branching_logic[6] <- "[bmi] > 0 or [review_required] = 1"
  report <- field_relationship_summary("weight_kg", book)
  occurrences <- get_report_occurrences(report)
  expect_equal(sum(occurrences$dependent_name == "bmi"), 2)
  expect_equal(sum(report$relationships$item_name == "bmi"), 1)
  notes <- dplyr::filter(report$relationships, .data$item_name == "review_notes")
  expect_equal(notes$reference_chain, "weight_kg -[Calculation]-> bmi -[Branching logic]-> review_notes")
  expect_equal(sum(occurrences$dependent_name == "review_notes"), 2)
})

test_that("cycles and self references terminate while retaining edges", {
  book <- get_weight_codebook()
  book$definitions$fields$branching_logic[2] <- "[review_required] > 0 and [weight_kg] > 0"
  report <- field_relationship_summary("weight_kg", book)
  expect_equal(sum(report$relationships$direction == "downstream"), 6)
  occurrences <- get_report_occurrences(report)
  expect_true(any(occurrences$source_field == "weight_kg" & occurrences$dependent_name == "weight_kg"))
  expect_true("both" %in% occurrences$traversal_role)
  expect_false("weight_kg" %in% report$relationships$item_name)
})

test_that("disconnected fields have typed empty relationships and explicit coverage", {
  report <- field_relationship_summary("symptoms", get_weight_codebook())
  expect_equal(nrow(report$relationships), 0)
  expect_type(report$metadata_references$details, "list")
  expect_type(report$relationships$connection, "character")
  expect_type(report$relationships$related_field_definition, "list")
  expect_equal(nrow(report$metadata_references), 0)
  expect_output(print(report), "No references to symptoms were found in the inspected metadata")
  field_notes <- dplyr::filter(report$coverage, .data$metadata_column == "field_note")
  expect_equal(field_notes$status, "unavailable")
  expect_gt(field_notes$location_count, 0L)
  expect_equal(field_notes$available_count, 0L)
  expect_equal(field_notes$expression_count, 0L)
  expect_true(any(report$coverage$status == "not_inspected"))
})

test_that("unknown references are visible even outside the selected graph", {
  book <- get_weight_codebook()
  book$definitions$fields$branching_logic[10] <- "[missing_field] = '1'"
  book$definitions$fields$field_annotation[6] <- "@UNKNOWN([weight_kg])"
  report <- field_relationship_summary("height_cm", book, include_diagnostics = TRUE)
  status <- purrr::map_chr(report$diagnostics$details, "status")
  expect_true(any(status == "unresolved" & report$diagnostics$dependent_name == "symptoms"))
  expect_true(any(status == "unclassified" & report$diagnostics$dependent_name == "review_notes"))
  expect_true(any(report$coverage$scope == "project_notes"))
  weight <- field_relationship_summary("weight_kg", book)
  expect_true(any(get_report_occurrences(weight)$resolution == "unclassified"))
})

test_that("relationship reports use only the supplied codebook", {
  testthat::local_mocked_bindings(
    pull_redcap_project = function(...) stop("No records"),
    pull_redcap_codebook = function(...) stop("No API")
  )
  book <- get_weight_codebook()
  expect_s3_class(field_relationship_summary("weight_kg", book), "redcap_field_relationship_summary")
})

test_that("incomplete references disclose source coverage limits", {
  book <- get_weight_codebook()
  book$definitions$fields$branching_logic[6] <- "[weight_kg > 10"
  report <- field_relationship_summary("review_notes", book)
  expect_equal(report$metadata_references$entry_type, "interpretation_issue")
  expect_equal(report$metadata_references$details[[1]]$resolution, "unclassified")
  expect_equal(report$metadata_references$occurrence_count, 0L)
  expect_equal(nrow(report$metadata_references$details[[1]]$occurrences), 0L)
  expect_output(print(report), "No references to review_notes were found")
})

test_that("empty report tables use the same schema as populated reports", {
  book <- get_weight_codebook()
  empty <- field_relationship_summary("symptoms", book)
  populated <- field_relationship_summary("weight_kg", book)
  expect_named(empty$relationships, names(populated$relationships))
  expect_named(empty$metadata_references, names(populated$metadata_references))
})

test_that("status notes retain specific context and extraction reasons", {
  book <- get_weight_codebook()
  book$definitions$fields$branching_logic[6] <- "[previous-event-name][weight_kg] > 5"
  report <- field_relationship_summary("weight_kg", book)
  evidence <- report$metadata_references
  notes <- evidence$interpretation_note[evidence$dependent_name == "review_notes"]
  expect_match(notes, "Context dependent: Event is selected dynamically.", fixed = TRUE)
  occurrences <- get_report_occurrences(report)
  expect_equal(
    occurrences$interpretation_note[occurrences$resolution == "resolved"],
    rep("", sum(occurrences$resolution == "resolved"))
  )
  book$definitions$fields$field_annotation[6] <- "@UNKNOWN([weight_kg])"
  report <- field_relationship_summary("weight_kg", book)
  expect_true(any(grepl(
    "Annotation behavior is not interpreted for @UNKNOWN",
    report$metadata_references$interpretation_note,
    fixed = TRUE
  )))
  expect_true(any(grepl("Unclassified reference: Unsupported", get_report_occurrences(report)$interpretation_note, fixed = TRUE)))
})

test_that("unrelated blank fields increase inventory counts without adding relationships or issues", {
  book <- get_weight_codebook()
  before <- field_relationship_summary("weight_kg", book, include_inspection_log = TRUE)
  extra <- tibble::tibble(field_name = c("unused_a", "unused_b"), form_name = "main", field_type = "text", field_label = "Unused")
  expanded <- get_test_codebook(dplyr::bind_rows(book$definitions$fields, extra))
  after <- field_relationship_summary("weight_kg", expanded, include_inspection_log = TRUE)
  expect_equal(after$metadata_references, before$metadata_references)
  expect_equal(after$coverage$metadata_column, before$coverage$metadata_column)
  field_locations <- c("branching_logic", "field_annotation", "field_label", "field_note", "section_header")
  expect_equal(
    after$coverage$location_count[after$coverage$metadata_column %in% field_locations],
    before$coverage$location_count[before$coverage$metadata_column %in% field_locations] + 2L
  )
  unchanged_locations <- c("choice_label", "select_choices_or_calculations", "custom_record_label")
  expect_equal(
    after$coverage$location_count[after$coverage$metadata_column %in% unchanged_locations],
    before$coverage$location_count[before$coverage$metadata_column %in% unchanged_locations]
  )
  added <- dplyr::filter(after$inspection_log, .data$dependent_name %in% extra$field_name)
  expect_setequal(added$dependent_name, extra$field_name)
  expect_true(all(added$row_kind == "source"))
})

test_that("related interpretation findings appear once in metadata references", {
  report <- field_relationship_summary("weight_kg", mock_codebook)
  notes <- dplyr::filter(report$metadata_references, nzchar(.data$interpretation_note))
  expect_equal(notes$entry_type, c("reference", "reference", "interpretation_issue"))
  expect_equal(notes$occurrence_count, c(1L, 1L, 0L))
  expect_equal(notes$interpretation_note[notes$dependent_name == "weight_at_entry"], "Context dependent: Event is selected dynamically.")
  annotation <- dplyr::filter(notes, .data$dependent_name == "diagnostic_example", .data$metadata_column == "field_annotation")
  expect_match(annotation$interpretation_note, "Annotation behavior is not interpreted for @UNKNOWN", fixed = TRUE)
  missing <- dplyr::filter(notes, .data$entry_type == "interpretation_issue")
  expect_match(missing$expression, "retired_weight", fixed = TRUE)
  expect_match(missing$details[[1]]$reason, "Field identity could not be resolved", fixed = TRUE)
  expect_equal(nrow(missing$details[[1]]$occurrences), 0L)
  expect_length(missing$details[[1]]$issue_occurrence_ids, 1L)
  expect_equal(sum(report$metadata_references$occurrence_count), 13L)
  expect_false("diagnostics" %in% names(report))
  expect_false(any(get_report_occurrences(report)$source_field == "retired_weight"))
  expect_false("related_notes" %in% report$coverage$scope)
  expect_true(all(report$coverage$scope %in% c("sources", "project_notes", "boundaries")))
})

test_that("findings with occurrences outside a reference group retain their full scope", {
  book <- get_weight_codebook()
  fields <- book$definitions$fields
  fields$field_note <- ifelse(fields$field_name == "visit_summary", "[weight_kg:unknown] and [retired_weight]", NA_character_)
  book$definitions$fields <- fields
  book$definitions$source_columns$fields <- names(fields)
  report <- field_relationship_summary("weight_kg", book)
  notes <- report$metadata_references |>
    dplyr::filter(.data$dependent_name == "visit_summary", .data$metadata_column == "field_note")
  expect_equal(notes$entry_type, c("reference", "interpretation_issue"))
  expect_equal(notes$occurrence_count, c(1L, 0L))
  expect_length(notes$details[[2]]$issue_occurrence_ids, 2L)
  expect_true(notes$details[[1]]$occurrences$occurrence_id %in% notes$details[[2]]$issue_occurrence_ids)
})

test_that("findings already explained across multiple reference groups stay deduplicated", {
  book <- get_weight_codebook()
  book$definitions$fields$branching_logic[6] <- "[current-event-name][weight_kg] > 0 and [previous-event-name][weight_kg] > 0"
  report <- field_relationship_summary("weight_kg", book, include_diagnostics = TRUE)
  rows <- dplyr::filter(report$metadata_references, .data$dependent_name == "review_notes")
  expect_equal(rows$entry_type, rep("reference", 2L))
  expect_equal(rows$interpretation_note, rep("Context dependent: Event is selected dynamically.", 2L))
  issue <- dplyr::filter(report$diagnostics, .data$dependent_name == "review_notes")
  expect_length(issue$details[[1]]$occurrence_ids, 2L)
})

test_that("grouped evidence retains each repeated token at its original position", {
  book <- get_weight_codebook()
  fields <- book$definitions$fields
  fields$field_note <- ifelse(fields$field_name == "visit_summary", "Again [weight_kg] and [weight_kg]", NA_character_)
  book$definitions$fields <- fields
  book$definitions$source_columns$fields <- names(fields)
  report <- field_relationship_summary("weight_kg", book)
  evidence <- dplyr::filter(report$metadata_references, .data$dependent_name == "visit_summary")
  expect_setequal(evidence$metadata_column, c("field_label", "field_note"))
  expect_equal(evidence$occurrence_count, c(1L, 2L))
  expect_equal(evidence$expression, c("Weight: [weight_kg] kg", "Again [weight_kg] and [weight_kg]"))
  tokens <- evidence$details[[2]]$occurrences
  expect_equal(tokens$reference_text, rep("[weight_kg]", 2))
  expect_equal(unname(tokens$start), c(7L, 23L))
  expect_equal(unname(tokens$end), c(17L, 33L))
  expect_false(anyDuplicated(get_report_occurrences(report)$occurrence_id) > 0L)
})

test_that("mixed reference chains explain each step without predicting value changes", {
  metadata <- tibble::tibble(
    field_name = c("a", "b", "c"), form_name = "main", field_type = "text",
    field_label = c("A", "B pipes [a]", "C"), branching_logic = c(NA, NA, "[b] > 0")
  )
  report <- field_relationship_summary("a", get_codebook(get_codebook_project(list(metadata = metadata))))
  chain <- report$relationships$reference_chain[report$relationships$item_name == "c"]
  expect_equal(chain, "a -[Piping]-> b -[Branching logic]-> c")
  expect_match(
    as.character(view_field_relationship_summary(report)),
    "Check the REDCap configuration, event, and repeating instance when assessing a change",
    fixed = TRUE
  )
  upstream <- field_relationship_summary("c", get_codebook(get_codebook_project(list(metadata = metadata))))
  expect_equal(upstream$relationships$reference_chain[upstream$relationships$item_name == "a"], "c <-[Branching logic]- b <-[Piping]- a")
})

test_that("no-argument action tags do not create interpretation issues", {
  report <- field_relationship_summary("weight_kg", get_weight_codebook())
  expect_false(any(nzchar(report$metadata_references$interpretation_note)))
})

test_that("the diagnostics flag requires one logical value", {
  book <- get_weight_codebook()
  expect_error(field_relationship_summary("weight_kg", book, include_diagnostics = NA), "TRUE or FALSE")
  expect_error(field_relationship_summary("weight_kg", book, include_diagnostics = 1), "TRUE or FALSE")
  expect_error(field_relationship_summary("weight_kg", book, include_diagnostics = c(TRUE, FALSE)), "TRUE or FALSE")
})

test_that("project coverage includes all interpretation limits independently of the field", {
  weight <- field_relationship_summary("weight_kg", mock_codebook)
  age <- field_relationship_summary("age", mock_codebook)
  expect_equal(weight$coverage, age$coverage)
  expect_named(weight$coverage, c(
    "scope", "metadata_column", "status", "location_count", "available_count", "expression_count", "reference_count", "note"
  ))
  branching <- dplyr::filter(weight$coverage, .data$metadata_column == "branching_logic")
  expect_equal(branching$status, "available")
  expect_equal(branching$location_count, 21L)
  expect_equal(branching$available_count, 21L)
  expect_equal(branching$expression_count, 3L)
  expect_equal(branching$reference_count, 3L)
  headers <- dplyr::filter(weight$coverage, .data$metadata_column == "section_header")
  expect_equal(headers$status, "available")
  expect_equal(headers$available_count, headers$location_count)
  expect_equal(headers$expression_count, 0L)
  limits <- dplyr::filter(weight$coverage, .data$scope == "project_notes")
  expect_equal(nrow(limits), 1L)
  expect_equal(limits$location_count, 3L)
  expect_equal(limits$reference_count, 3L)
  expect_equal(limits$available_count, NA_integer_)
  expect_equal(limits$expression_count, NA_integer_)
  expect_false(any(nzchar(age$metadata_references$interpretation_note)))
  notes <- dplyr::filter(weight$metadata_references, nzchar(.data$interpretation_note))
  expect_equal(nrow(notes), 3L)
  expect_setequal(notes$dependent_name, c("diagnostic_example", "weight_at_entry"))
})

test_that("projects without interpretation limits omit the project notes aggregate", {
  report <- field_relationship_summary("weight_kg", get_weight_codebook())
  expect_false("project_notes" %in% report$coverage$scope)
  expect_false(any(grepl("interpretation limits", utils::capture.output(print(report)), fixed = TRUE)))
  expect_false(any(nzchar(report$metadata_references$interpretation_note)))
})

test_that("project diagnostics retain interpretation issues without the inspection inventory", {
  weight <- field_relationship_summary("weight_kg", mock_codebook, include_diagnostics = TRUE)
  age <- field_relationship_summary("age", mock_codebook, include_diagnostics = TRUE)
  expect_equal(weight$diagnostics, age$diagnostics)
  expect_false(any(nzchar(age$metadata_references$interpretation_note)))
  expect_equal(nrow(age$diagnostics), 3L)
  expect_named(age$diagnostics, c("dependent_name", "metadata_column", "choice_code", "expression", "interpretation_note", "details"))
  expect_named(age$diagnostics$details[[1]], c("source_id", "dependent_kind", "status", "occurrence_ids"))
  expect_setequal(purrr::map_chr(age$diagnostics$details, "status"), c("unresolved", "unclassified", "context_dependent"))
  expect_true(all(nzchar(age$diagnostics$expression)))
  expect_true(all(nzchar(age$diagnostics$interpretation_note)))
  expect_false("inspection_log" %in% names(age))
  expect_setequal(
    weight$metadata_references$interpretation_note[nzchar(weight$metadata_references$interpretation_note)],
    weight$diagnostics$interpretation_note
  )
})

test_that("project diagnostics include malformed sources without reference tokens", {
  book <- get_weight_codebook()
  book$definitions$fields$branching_logic[10] <- "[weight_kg > 10"
  report <- field_relationship_summary("height_cm", book, include_diagnostics = TRUE)
  issue <- dplyr::filter(report$diagnostics, .data$dependent_name == "symptoms")
  expect_equal(issue$details[[1]]$status, "unclassified")
  expect_match(issue$interpretation_note, "Unmatched reference brackets.", fixed = TRUE)
  expect_equal(issue$expression, "[weight_kg > 10")
  expect_identical(issue$details[[1]]$occurrence_ids, integer())
  expect_false("symptoms" %in% report$metadata_references$dependent_name)
})

test_that("the full inspection log is an independent opt-in", {
  ordinary <- field_relationship_summary("age", mock_codebook)
  log <- field_relationship_summary("age", mock_codebook, include_inspection_log = TRUE)
  both <- field_relationship_summary("age", mock_codebook, include_diagnostics = TRUE, include_inspection_log = TRUE)
  expect_false("diagnostics" %in% names(log))
  expect_true(all(c("source", "reference", "scope") %in% log$inspection_log$row_kind))
  expect_true(all(c("blank", "inspected", "not_inspected") %in% log$inspection_log$status))
  expect_equal(log$inspection_log, both$inspection_log)
  expect_equal(ordinary$coverage, both$coverage)
  expect_equal(ordinary$metadata_references, both$metadata_references)
  details <- both$diagnostics$details[[1]]
  source_rows <- dplyr::filter(both$inspection_log, .data$source_id == details$source_id)
  expect_true("source" %in% source_rows$row_kind)
  expect_setequal(source_rows$occurrence_id[source_rows$row_kind == "reference"], details$occurrence_ids)
  expect_error(field_relationship_summary("age", mock_codebook, include_inspection_log = NA), "include_inspection_log.*TRUE or FALSE")
  expect_error(field_relationship_summary("age", mock_codebook, include_inspection_log = 1), "include_inspection_log.*TRUE or FALSE")
  expect_error(
    field_relationship_summary("age", mock_codebook, include_inspection_log = c(TRUE, FALSE)),
    "include_inspection_log.*TRUE or FALSE"
  )
})

test_that("checkbox explanations identify raw option codes and labels without inventing other links", {
  report <- field_relationship_summary("symptoms", get_checkbox_relationship_codebook())
  grade <- dplyr::filter(report$metadata_references, .data$dependent_name == "high_grade")
  expect_equal(grade$referenced_choice, "[symptoms(fever)] (Fever)")
  expect_equal(grade$details[[1]]$reference_choice, "fever")
  expect_equal(grade$details[[1]]$reference_choice_label, "Fever")
  expect_equal(grade$explanation, "high_grade references [symptoms(fever)] (Fever) in its branching logic.")
  expect_equal(grade$expression, "[symptoms(fever)] = '1'")
  expect_false(any(get_report_occurrences(report)$reference_choice == "cough", na.rm = TRUE))
  expect_true("high_grade" %in% report$relationships$item_name)
  general <- dplyr::filter(report$metadata_references, .data$dependent_name == "display")
  expect_true(is.na(general$referenced_choice))
  expect_equal(general$explanation, "display pipes data or labels from symptoms.")
})

test_that("checkbox explanations preserve numeric codes and unknown options", {
  book <- get_checkbox_relationship_codebook()
  metadata <- book$definitions$fields
  metadata$select_choices_or_calculations[metadata$field_name == "symptoms"] <- "01, Fever | 02, Cough"
  metadata$select_choices_or_calculations[metadata$field_name == "prompt"] <- "1, Details for [symptoms(01)] | 2, Other"
  metadata$branching_logic[metadata$field_name == "high_grade"] <- "[symptoms(01)] = '1'"
  book <- get_codebook(get_codebook_project(list(metadata = metadata)))
  report <- field_relationship_summary("symptoms", book)
  grade <- dplyr::filter(report$metadata_references, .data$dependent_name == "high_grade")
  expect_equal(grade$referenced_choice, "[symptoms(01)] (Fever)")
  expect_equal(grade$details[[1]]$reference_choice, "01")
  expect_equal(grade$details[[1]]$reference_choice_label, "Fever")
  expect_equal(grade$explanation, "high_grade references [symptoms(01)] (Fever) in its branching logic.")
  book$definitions$fields$branching_logic[book$definitions$fields$field_name == "high_grade"] <- "[symptoms(missing)] = '1'"
  unknown <- field_relationship_summary("symptoms", book)$metadata_references |>
    dplyr::filter(.data$dependent_name == "high_grade")
  expect_equal(unknown$referenced_choice, "[symptoms(missing)]")
  expect_equal(unknown$details[[1]]$reference_choice, "missing")
  expect_true(is.na(unknown$details[[1]]$reference_choice_label))
  expect_equal(unknown$details[[1]]$resolution, "unresolved")
  expect_match(unknown$explanation, "[symptoms(missing)]", fixed = TRUE)
  expect_false(stringr::str_detect(unknown$explanation, "Fever"))
})
