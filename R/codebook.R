#' @title Build a REDCap codebook
#'
#' @description
#' `build_codebook()` pulls REDCap project metadata through the API and returns
#' a structured, tidy codebook intended to resemble the information users see in
#' the REDCap UI codebook while remaining useful for downstream R workflows.
#'
#' @param redcap_uri REDCap API URI.
#' @param token REDCap API token.
#'
#' @details
#' Only project metadata is retrieved; records are not exported. Counts describe
#' configured fields, instruments, and events, not populated data. Reuse the
#' returned codebook with [view_codebook()] or [field_relationship_summary()]
#' without additional API calls.
#'
#' Branching logic, calculations, and field annotations are retained as
#' configuration text. The codebook does not evaluate expressions or validate
#' their behavior.
#'
#' @section Metadata representation:
#' `fields` provides selected, display-oriented summaries. `definitions$fields`
#' and `definitions$project` retain complete standardized metadata, including
#' additional returned columns, for downstream analysis. Column names and selected
#' flags are normalized; these are not unmodified copies of the API responses.
#'
#' `definitions$source_columns` records which standardized columns were actually
#' returned, before missing columns are filled during normalization. This
#' distinguishes an unavailable metadata source from an available but blank one.
#'
#' `field_order` follows metadata row order, `form_order` follows each instrument's
#' first appearance, and `choice_order` follows the listed option order.
#'
#' @section Choices and checkbox exports:
#' `choices` contains one row per coded option for checkbox, radio, dropdown,
#' Yes/No, and True/False fields. Yes/No and True/False options are supplied
#' implicitly. Calculations are not parsed as choices. Choice codes are retained
#' as character values, including leading zeros.
#'
#' For checkbox rows in `choices` (`choice_type == "checkbox"`), combine
#' `field_name` and the raw `choice_value` with three underscores:
#' `paste0(field_name, "___", choice_value)`. This gives the expected raw export
#' column name, such as `symptoms___fever`. Use the choice code, not its label.
#' `field_name` remains the parent dictionary field name.
#'
#' @section Events and repeating configuration:
#' In `fields`, event counts and names summarize the events mapped to the field's
#' instrument. Repeating status summarizes instrument-level and event-level
#' repeating configuration across events; it may differ by event. Use
#' `event_instruments` and `repeating` for the detailed context rather than
#' treating a field's summary as applying uniformly to every event.
#'
#' Classic projects have empty event and event-instrument tables. Documented API
#' responses indicating non-applicable configuration produce empty tables;
#' permission and other retrieval failures are reported as errors.
#'
#' @returns A list with classes `redcap_codebook` and `list`, containing:
#' - `fields`: one row per field, with display-oriented metadata and configuration summaries.
#' - `choices`: one row per coded choice option.
#' - `forms`: one row per instrument/form.
#' - `events`: one row per REDCap event when the project is longitudinal.
#' - `event_instruments`: one row per event/form mapping when available.
#' - `repeating`: repeating instrument/event configuration when available.
#' - `project`: project-level summary metadata.
#' - `definitions`: a list of complete standardized field/project metadata,
#'   source column availability, and a schema version.
#'
#' The elements other than `definitions` are tibbles.
#'
#' @examples
#' \dontrun{
#' codebook <- build_codebook(
#'   redcap_uri = Sys.getenv("REDCAP_URI"),
#'   token = Sys.getenv("REDCAP_TOKEN")
#' )
#'
#' codebook$fields
#' codebook$choices
#' }
#'
#' @export
build_codebook <- function(redcap_uri, token) {
  if (missing(redcap_uri)) {
    cli_abort("{.arg redcap_uri} and {.arg token} are required.")
  }

  project <- get_codebook_project(
    pull_redcap_codebook(
      redcap_uri = redcap_uri,
      token = token
    )
  )

  get_codebook(project)
}

get_codebook <- function(project) {
  forms <- get_project_forms(project)
  choices <- get_codebook_choices(project)
  codebook <- list(
    fields = get_codebook_fields(project, forms, choices),
    choices = choices,
    forms = forms,
    events = project$events,
    event_instruments = project$event_instruments,
    repeating = project$repeating_instruments,
    project = get_codebook_project_summary(project),
    definitions = list(
      fields = project$metadata,
      project = project$project_info,
      source_columns = project$source_columns,
      schema_version = 1L
    )
  )

  class(codebook) <- c("redcap_codebook", class(codebook))
  codebook
}

#' @title View a REDCap codebook as interactive HTML tables
#'
#' @description
#' `view_codebook()` turns a `redcap_codebook` object from [build_codebook()]
#' into a static HTML viewer with tab-style section navigation and one
#' interactive table per codebook section. The returned object prints in the
#' RStudio/Posit Viewer. Use [save_codebook()] to save an HTML file for sharing
#' or email attachment. Event, event-instrument, and repeating-structure
#' sections are omitted when those API tables are empty.
#'
#' @param codebook A `redcap_codebook` object returned by [build_codebook()].
#' @param page_length Number of rows to show per interactive table page.
#'
#' @returns An `htmltools` browsable HTML object containing interactive `DT`
#'   tables.
#'
#' @examples
#' \dontrun{
#' codebook <- build_codebook(
#'   redcap_uri = Sys.getenv("REDCAP_URI"),
#'   token = Sys.getenv("REDCAP_TOKEN")
#' )
#'
#' viewer <- view_codebook(codebook)
#' save_codebook(codebook, "codebook.html")
#' }
#'
#' @export
view_codebook <- function(codebook, page_length = 25) {
  get_validate_codebook(codebook)
  get_validate_page_length(page_length)

  viewer_id <- basename(tempfile("redcap-viewer-"))
  tables <- get_codebook_viewer_tables(codebook)
  browsable(
    tagList(
      get_metadata_viewer_deps(),
      tags$main(
        id = viewer_id,
        class = "redcap-codebook-viewer",
        tags$header(
          id = paste0(viewer_id, "-top"),
          class = "redcap-codebook-header",
          tags$h1(codebook$project$project_title[[1]]),
          tags$p(
            class = "redcap-codebook-subtitle",
            "REDCap Codebook"
          ),
          tags$p(
            class = "redcap-codebook-intro",
            paste(
              "Review this project's fields, forms, choices, events, and",
              "repeat settings using the section tabs below. Metadata tables can",
              "be searched, sorted, paged, and scrolled horizontally for",
              "wide metadata."
            )
          ),
          get_codebook_viewer_summary(codebook)
        ),
        get_metadata_viewer_navigation(tables, viewer_id),
        get_metadata_viewer_sections(tables, page_length, viewer_id, project_details = TRUE)
      )
    )
  )
}

#' @title Save a REDCap codebook viewer
#'
#' @description
#' `save_codebook()` saves the interactive HTML viewer from [view_codebook()]
#' to disk as a single HTML file. Local CSS and JavaScript dependencies are
#' inlined so the file can be opened in a browser or attached to an email
#' without a separate dependency folder.
#'
#' @param codebook A `redcap_codebook` object returned by [build_codebook()].
#' @param file Output HTML file path.
#' @param page_length Number of rows to show per interactive table page.
#'
#' @returns The output file path, invisibly.
#'
#' @examples
#' \dontrun{
#' codebook <- build_codebook(
#'   redcap_uri = Sys.getenv("REDCAP_URI"),
#'   token = Sys.getenv("REDCAP_TOKEN")
#' )
#'
#' save_codebook(codebook, "codebook.html")
#' }
#'
#' @export
save_codebook <- function(
  codebook,
  file,
  page_length = 25
) {
  get_validate_html_file(file)

  viewer <- view_codebook(codebook, page_length = page_length)
  get_save_metadata_single_file(viewer, file)

  invisible(file)
}

#' @export
print.redcap_codebook <- function(x, ...) {
  project <- x$project

  cat("<REDCap codebook>\n")
  cat("Project: ", project$project_title, "\n", sep = "")
  cat("Forms: ", project$form_count, "\n", sep = "")
  cat("Fields: ", project$field_count, "\n", sep = "")
  cat("Events: ", project$event_count, "\n", sep = "")
  cat("Repeating enabled: ", project$repeating_enabled, "\n", sep = "")
  invisible(x)
}

get_codebook_project <- function(project) {
  if (
    !is.list(project) ||
      is.data.frame(project) ||
      !"metadata" %in% names(project)
  ) {
    cli_abort(
      "The REDCap codebook API pull must return a {.field metadata} table."
    )
  }

  list(
    source_columns = list(
      fields = get_metadata_names(get_clean_names(names(project$metadata))),
      project = get_clean_names(names(project$project_info))
    ),
    metadata = get_standard_metadata(project$metadata),
    events = get_standard_events(project$events),
    event_instruments = get_standard_event_instruments(
      project$event_instruments
    ),
    instruments = get_standard_instruments(project$instruments),
    repeating_instruments = get_standard_repeating_instruments(
      project$repeating_instruments
    ),
    arms = get_codebook_arms(project$arms),
    project_info = get_codebook_project_info(project$project_info),
    source = "api"
  )
}

get_codebook_fields <- function(project, forms, choices) {
  metadata <- project$metadata |>
    mutate(field_order = row_number())

  event_summary <- get_codebook_event_summary(project)
  repeating_summary <- get_codebook_repeating_summary(project)

  metadata |>
    left_join(
      forms |> select("form_name", "form_label", "form_order"),
      by = "form_name"
    ) |>
    left_join(
      choices |> count(.data$field_name, name = "choice_count"),
      by = "field_name"
    ) |>
    left_join(get_codebook_choice_labels(choices), by = "field_name") |>
    left_join(event_summary, by = "form_name") |>
    left_join(repeating_summary, by = "form_name") |>
    mutate(
      choice_count = if_else(is.na(.data$choice_count), 0L, .data$choice_count),
      validation = get_codebook_validation_label(
        .data$text_validation_type_or_show_slider_number,
        .data$text_validation_min,
        .data$text_validation_max
      ),
      identifier = tolower(as.character(.data$identifier)) %in%
        c("y", "yes", "1", "true"),
      descriptive_field = tolower(as.character(.data$field_type)) %in%
        c("descriptive", "descriptive_text"),
      event_count = if_else(is.na(.data$event_count), 0L, .data$event_count),
      repeating_status = if_else(
        is.na(.data$repeating_status),
        "Not repeating",
        .data$repeating_status
      )
    ) |>
    mutate(
      branching_logic = as.character(.data$branching_logic),
      field_note = if ("field_note" %in% names(metadata)) {
        as.character(.data$field_note)
      } else {
        NA_character_
      },
      matrix_group_name = if ("matrix_group_name" %in% names(metadata)) {
        as.character(.data$matrix_group_name)
      } else {
        NA_character_
      }
    ) |>
    select(
      "field_order", "form_order", "form_name", "form_label", "field_name", "field_label",
      "field_type", "descriptive_field", "required_field", "identifier", "choice_count",
      "choices", "validation", "branching_logic", "event_count", "event_names",
      "repeating_status", "field_note", "matrix_group_name"
    )
}

get_codebook_choices <- function(project) {
  metadata <- project$metadata |>
    mutate(field_order = row_number())

  get_choice_rows(metadata)
}

get_codebook_project_summary <- function(project) {
  project_info <- project$project_info
  has_title_col <- "project_title" %in% names(project_info)
  has_info_rows <- nrow(project_info) > 0
  has_project_title <- has_title_col && has_info_rows

  project_title <- if (has_project_title) {
    as.character(project_info$project_title[[1]])
  } else {
    "Unknown REDCap project"
  }

  tibble(
    project_title = project_title,
    project_id = get_project_info_value(project_info, "project_id"),
    field_count = n_distinct(project$metadata$field_name),
    form_count = n_distinct(project$metadata$form_name),
    event_count = get_codebook_event_count(project),
    repeating_enabled = get_repeating_enabled(project),
    creation_time = get_project_info_value(
      project_info,
      "creation_time"
    ),
    production_time = get_project_info_value(
      project_info,
      "production_time"
    ),
    in_production = get_project_info_value(
      project_info,
      "in_production"
    ),
    project_language = get_project_info_value(
      project_info,
      "project_language"
    ),
    purpose = get_project_info_value(project_info, "purpose"),
    purpose_other = get_project_info_value(
      project_info,
      "purpose_other"
    ),
    project_notes = get_project_info_value(
      project_info,
      "project_notes"
    ),
    custom_record_label = get_project_info_value(
      project_info,
      "custom_record_label"
    ),
    secondary_unique_field = get_project_info_value(
      project_info,
      "secondary_unique_field"
    ),
    is_longitudinal = get_project_info_value(
      project_info,
      "is_longitudinal"
    ),
    has_repeating_instruments_or_events = get_project_info_value(
      project_info,
      "has_repeating_instruments_or_events"
    ),
    surveys_enabled = get_project_info_value(
      project_info,
      "surveys_enabled"
    ),
    scheduling_enabled = get_project_info_value(
      project_info,
      "scheduling_enabled"
    ),
    record_autonumbering_enabled = get_project_info_value(
      project_info,
      "record_autonumbering_enabled"
    ),
    randomization_enabled = get_project_info_value(
      project_info,
      "randomization_enabled"
    ),
    ddp_enabled = get_project_info_value(project_info, "ddp_enabled"),
    project_irb_number = get_project_info_value(
      project_info,
      "project_irb_number"
    ),
    project_grant_number = get_project_info_value(
      project_info,
      "project_grant_number"
    ),
    project_pi_firstname = get_project_info_value(
      project_info,
      "project_pi_firstname"
    ),
    project_pi_lastname = get_project_info_value(
      project_info,
      "project_pi_lastname"
    ),
    project_pi_email = get_project_info_value(
      project_info,
      "project_pi_email"
    ),
    missing_data_codes = get_project_info_value(
      project_info,
      "missing_data_codes"
    ),
    external_modules = get_project_info_value(
      project_info,
      "external_modules"
    )
  )
}

get_project_info_value <- function(project_info, field_name) {
  if (!field_name %in% names(project_info) || nrow(project_info) == 0) {
    return(NA)
  }

  project_info[[field_name]][[1]]
}

get_codebook_arms <- function(arms) {
  arms <- get_optional_api_table(arms)
  if (nrow(arms) == 0 && ncol(arms) == 0) {
    return(arms)
  }

  names(arms) <- get_clean_names(names(arms))
  arms
}

get_codebook_project_info <- function(project_info) {
  project_info <- get_optional_api_table(project_info)
  if (nrow(project_info) == 0 && ncol(project_info) == 0) {
    return(tibble(project_title = character()))
  }

  names(project_info) <- get_clean_names(names(project_info))
  project_info
}

get_codebook_choice_labels <- function(choices) {
  if (nrow(choices) == 0) {
    return(tibble(field_name = character(), choices = character()))
  }

  choices |>
    group_by(.data$field_name) |>
    summarise(
      choices = paste(
        paste(.data$choice_value, .data$choice_label, sep = " = "),
        collapse = "\n"
      ),
      .groups = "drop"
    )
}

get_codebook_event_summary <- function(project) {
  event_instruments <- project$event_instruments
  if (
    nrow(event_instruments) == 0 ||
      !all(c("form_name", "redcap_event_name") %in% names(event_instruments))
  ) {
    return(tibble(
      form_name = character(),
      event_count = integer(),
      event_names = character()
    ))
  }

  event_instruments |>
    group_by(.data$form_name) |>
    summarise(
      event_count = n_distinct(.data$redcap_event_name),
      event_names = paste(unique(.data$redcap_event_name), collapse = ", "),
      .groups = "drop"
    )
}

get_codebook_repeating_summary <- function(project) {
  repeating <- project$repeating_instruments
  if (nrow(repeating) == 0) {
    return(tibble(form_name = character(), repeating_status = character()))
  }

  repeating_forms <- if ("form_name" %in% names(repeating)) {
    repeating |>
      filter(!get_is_missing(.data$form_name)) |>
      mutate(
        .keep = "none",
        form_name = as.character(.data$form_name),
        repeating_status = "Repeating instrument"
      )
  } else {
    tibble(form_name = character(), repeating_status = character())
  }

  repeating_events <- if (
    "redcap_event_name" %in%
      names(repeating) &&
      all(
        c("redcap_event_name", "form_name") %in%
          names(project$event_instruments)
      )
  ) {
    event_rows <- if ("form_name" %in% names(repeating)) {
      repeating |> filter(get_is_missing(.data$form_name))
    } else {
      repeating
    }
    event_names <- event_rows |>
      filter(!get_is_missing(.data$redcap_event_name)) |>
      pull(.data$redcap_event_name)

    project$event_instruments |>
      filter(.data$redcap_event_name %in% event_names) |>
      mutate(
        .keep = "none",
        form_name = as.character(.data$form_name),
        repeating_status = "Repeating event"
      )
  } else {
    tibble(form_name = character(), repeating_status = character())
  }

  bind_rows(repeating_forms, repeating_events) |>
    distinct(.data$form_name, .data$repeating_status) |>
    group_by(.data$form_name) |>
    summarise(
      repeating_status = paste(.data$repeating_status, collapse = "; "),
      .groups = "drop"
    )
}

get_codebook_validation_label <- function(
  validation_type,
  validation_min,
  validation_max
) {
  validation_type <- as.character(validation_type)
  validation_min <- as.character(validation_min)
  validation_max <- as.character(validation_max)

  map_chr(seq_along(validation_type), \(index) {
    pieces <- c(
      validation_type[[index]],
      if (!get_is_missing(validation_min[[index]])) {
        paste("min", validation_min[[index]])
      } else {
        NA_character_
      },
      if (!get_is_missing(validation_max[[index]])) {
        paste("max", validation_max[[index]])
      } else {
        NA_character_
      }
    )
    pieces <- pieces[!get_is_missing(pieces)]

    if (length(pieces) == 0) {
      return(NA_character_)
    }

    paste(pieces, collapse = "; ")
  })
}

get_codebook_event_count <- function(project) {
  if (
    nrow(project$events) == 0 ||
      !"redcap_event_name" %in% names(project$events)
  ) {
    return(NA_integer_)
  }

  n_distinct(project$events$redcap_event_name)
}

get_validate_codebook <- function(codebook) {
  if (!inherits(codebook, "redcap_codebook")) {
    cli_abort("{.arg codebook} must be a {.cls redcap_codebook} object.")
  }

  invisible(NULL)
}

get_validate_page_length <- function(page_length) {
  valid_page_length <- is.numeric(page_length) &&
    length(page_length) == 1 &&
    !is.na(page_length) &&
    is.finite(page_length) &&
    page_length <= .Machine$integer.max &&
    page_length > 0 &&
    page_length == as.integer(page_length)

  if (!valid_page_length) {
    cli_abort("{.arg page_length} must be a positive integer.")
  }

  invisible(NULL)
}

get_validate_html_file <- function(file) {
  valid_file <- is.character(file) &&
    length(file) == 1 &&
    !is.na(file) &&
    file != ""

  if (!valid_file) {
    cli_abort("{.arg file} must be a single non-empty HTML file path.")
  }

  parent_dir <- dirname(file)
  if (!dir.exists(parent_dir)) {
    cli_abort("The output directory for {.arg file} must already exist.")
  }

  invisible(NULL)
}

get_save_metadata_single_file <- function(viewer, file) {
  temp_dir <- tempfile("redcap-codebook-save-")
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  temp_file <- file.path(temp_dir, basename(file))
  save_html(viewer, file = temp_file, libdir = "lib")

  html <- paste(readLines(temp_file, warn = FALSE), collapse = "\n")
  html <- get_inline_html_styles(html, temp_dir)
  html <- get_inline_html_scripts(html, temp_dir)

  writeLines(html, file, useBytes = TRUE)
  invisible(file)
}

get_inline_html_styles <- function(html, base_dir) {
  get_inline_html_dependency(
    html = html,
    base_dir = base_dir,
    pattern = "<link([^>]+)href=\"([^\"]+)\"([^>]*)>",
    replacement = \(path, content) {
      paste0(
        "<style data-redcap-codebook-source=\"",
        path,
        "\">\n",
        content,
        "\n</style>"
      )
    }
  )
}

get_inline_html_scripts <- function(html, base_dir) {
  get_inline_html_dependency(
    html = html,
    base_dir = base_dir,
    pattern = "<script([^>]*)src=\"([^\"]+)\"([^>]*)></script>",
    replacement = \(path, content) {
      paste0(
        "<script data-redcap-codebook-source=\"",
        path,
        "\">\n",
        content,
        "\n</script>"
      )
    }
  )
}

get_inline_html_dependency <- function(html, base_dir, pattern, replacement) {
  matches <- gregexpr(pattern, html, perl = TRUE)
  starts <- matches[[1]]
  if (starts[[1]] == -1) {
    return(html)
  }

  match_text <- regmatches(html, matches)[[1]]
  paths <- map_chr(match_text, \(match) {
    sub(pattern, "\\2", match, perl = TRUE)
  })

  for (index in rev(seq_along(match_text))) {
    path <- paths[[index]]
    local_file <- file.path(base_dir, path)
    if (!file.exists(local_file)) {
      next
    }

    content <- paste(readLines(local_file, warn = FALSE), collapse = "\n")
    inline <- replacement(path, content)
    start <- starts[[index]]
    end <- start + attr(starts, "match.length")[[index]] - 1
    html <- paste0(
      substr(html, 1, start - 1),
      inline,
      substr(html, end + 1, nchar(html))
    )
  }

  html
}

get_codebook_viewer_tables <- function(codebook) {
  tables <- list(
    project = list(
      title = "Project",
      data = codebook$project,
      description = paste(
        "A one-row overview of the REDCap project structure. Use this table",
        "to quickly confirm the project title and high-level counts for",
        "fields, forms, events, and repeating configuration."
      )
    ),
    fields = list(
      title = "Fields",
      data = codebook$fields,
      description = paste(
        "One row per REDCap field in data dictionary order. Read across a row",
        "to see the field's form, label, type, required status, choices,",
        "validation rules, branching logic, event use, and repeating status."
      )
    ),
    choices = list(
      title = "Choices",
      data = codebook$choices,
      description = paste(
        "One row per coded option from choice-style fields such as radio,",
        "dropdown, checkbox, yes/no, and true/false fields. Use this table",
        "to review stored values alongside their display labels."
      )
    ),
    forms = list(
      title = "Forms",
      data = codebook$forms,
      description = paste(
        "One row per REDCap instrument or form in project order. Use this",
        "table to review form labels and the number of fields assigned to",
        "each instrument."
      )
    ),
    events = list(
      title = "Events",
      data = codebook$events,
      description = paste(
        "One row per REDCap event. Use this table to review event names,",
        "unique event identifiers, and arm information for longitudinal",
        "project schedules."
      )
    ),
    event_instruments = list(
      title = "Event Instruments",
      data = codebook$event_instruments,
      description = paste(
        "One row per event and instrument pairing. Use this table to see",
        "which forms are expected or enabled at each longitudinal event."
      )
    ),
    repeating = list(
      title = "Repeating",
      data = codebook$repeating,
      description = paste(
        "One row per repeating event or repeating instrument configuration.",
        "Use this table to identify which parts of the project can collect",
        "multiple instances for the same record."
      )
    )
  )

  get_codebook_visible_tables(tables)
}

get_codebook_visible_tables <- function(tables) {
  optional_sections <- c("events", "event_instruments", "repeating")

  keep <- map_lgl(names(tables), \(section_id) {
    !section_id %in% optional_sections ||
      get_codebook_viewer_has_rows(tables[[section_id]]$data)
  })

  tables[keep]
}

get_codebook_viewer_has_rows <- function(data) {
  !is.null(data) && nrow(as_tibble(data)) > 0
}

get_codebook_viewer_summary <- function(codebook) {
  project <- codebook$project
  summary_items <- list(
    Fields = project$field_count[[1]],
    Forms = project$form_count[[1]],
    Repeating = if (project$repeating_enabled[[1]]) "Yes" else "No"
  )

  if (!is.na(project$event_count[[1]]) && project$event_count[[1]] > 0) {
    summary_items <- append(
      summary_items,
      list(Events = project$event_count[[1]]),
      after = 2
    )
  }

  tags$dl(
    class = "redcap-codebook-summary",
    map(names(summary_items), \(label) {
      tags$div(
        class = "redcap-codebook-summary-item",
        tags$dt(label),
        tags$dd(as.character(summary_items[[label]]))
      )
    })
  )
}

get_metadata_viewer_navigation <- function(tables, viewer_id) {
  tags$nav(
    class = "redcap-codebook-nav",
    role = "tablist",
    tags$ul(
      map(seq_along(tables), \(index) {
        section_id <- names(tables)[[index]]
        tags$li(
          tags$button(
            type = "button",
            class = paste(
              "redcap-codebook-tab",
              if (index == 1) "is-active" else ""
            ),
            `data-section` = section_id,
            role = "tab",
            id = paste0(viewer_id, "-tab-", section_id),
            `aria-controls` = paste0(viewer_id, "-", section_id),
            tabindex = if (index == 1) "0" else "-1",
            `aria-selected` = if (index == 1) "true" else "false",
            tags$span(
              class = "redcap-codebook-tab-label",
              tables[[section_id]]$title
            ),
            tags$span(
              class = "redcap-codebook-tab-count",
              get_codebook_viewer_row_label(tables[[section_id]]$data)
            )
          )
        )
      })
    )
  )
}

get_metadata_viewer_sections <- function(tables, page_length, viewer_id, project_details = FALSE) {
  tagList(map(seq_along(tables), \(index) {
    section_id <- names(tables)[[index]]
    section <- tables[[section_id]]
    data <- get_codebook_viewer_data(section$data)

    tags$section(
      id = paste0(viewer_id, "-", section_id),
      `data-section` = section_id,
      `aria-labelledby` = paste0(viewer_id, "-tab-", section_id),
      class = paste(
        "redcap-codebook-section",
        if (index == 1) "is-active" else ""
      ),
      role = "tabpanel",
      tags$div(
        class = "redcap-codebook-section-header",
        tags$div(
          tags$h2(section$title),
          tags$p(class = "redcap-codebook-description", section$description)
        ),
        tags$span(
          class = "redcap-codebook-section-count",
          get_codebook_viewer_row_label(section$data)
        )
      ),
      tags$div(
        class = "redcap-codebook-table-panel",
        if (project_details && section_id == "project") {
          get_codebook_project_details(section$data)
        } else if (nrow(data) == 0) {
          tags$p(
            class = "redcap-codebook-empty",
            get_codebook_empty_message(section_id)
          )
        } else {
          get_metadata_datatable(data, page_length, section$html_columns)
        }
      )
    )
  }))
}

get_codebook_project_details <- function(project) {
  detail_groups <- get_project_detail_groups()

  tags$div(
    class = "redcap-codebook-project-details",
    map(names(detail_groups), \(group_name) {
      rows <- get_project_detail_rows(
        project,
        detail_groups[[group_name]]
      )
      if (nrow(rows) == 0) {
        return(NULL)
      }

      tags$div(
        class = "redcap-codebook-project-detail-group",
        tags$h3(group_name),
        tags$table(
          class = "redcap-codebook-project-detail-table",
          tags$tbody(
            map(seq_len(nrow(rows)), \(index) {
              tags$tr(
                tags$th(scope = "row", rows$label[[index]]),
                tags$td(rows$value[[index]])
              )
            })
          )
        )
      )
    })
  )
}

get_project_detail_groups <- function() {
  list(
    Overview = c(
      "Project title" = "project_title",
      "Project ID" = "project_id",
      "Fields" = "field_count",
      "Forms" = "form_count",
      "Events" = "event_count",
      "Repeating enabled" = "repeating_enabled",
      "Language" = "project_language",
      "Created" = "creation_time",
      "Production status" = "in_production",
      "Production time" = "production_time"
    ),
    `Project features` = c(
      "Longitudinal" = "is_longitudinal",
      "Repeating instruments or events" = "has_repeating_instruments_or_events",
      "Surveys enabled" = "surveys_enabled",
      "Scheduling enabled" = "scheduling_enabled",
      "Record autonumbering enabled" = "record_autonumbering_enabled",
      "Randomization enabled" = "randomization_enabled",
      "DDP enabled" = "ddp_enabled"
    ),
    `Labels and configuration` = c(
      "Custom record label" = "custom_record_label",
      "Secondary unique field" = "secondary_unique_field",
      "Missing data codes" = "missing_data_codes",
      "External modules" = "external_modules"
    ),
    `Administrative metadata` = c(
      "Purpose" = "purpose",
      "Purpose other" = "purpose_other",
      "Project notes" = "project_notes",
      "IRB number" = "project_irb_number",
      "Grant number" = "project_grant_number",
      "PI first name" = "project_pi_firstname",
      "PI last name" = "project_pi_lastname",
      "PI email" = "project_pi_email"
    )
  )
}

get_project_detail_rows <- function(project, fields) {
  bind_rows(map(names(fields), \(label) {
    field <- fields[[label]]
    if (!field %in% names(project)) {
      return(tibble())
    }

    value <- project[[field]][[1]]
    if (get_is_missing(value)) {
      return(tibble())
    }

    tibble(
      label = label,
      value = get_project_detail_value(value)
    )
  }))
}

get_project_detail_value <- function(value) {
  if (is.logical(value)) {
    return(if (value) "Yes" else "No")
  }

  get_codebook_viewer_cell(value)
}

get_codebook_viewer_row_label <- function(data) {
  row_count <- nrow(as_tibble(data))
  paste(row_count, if (row_count == 1) "row" else "rows")
}

get_codebook_empty_message <- function(section_id) {
  switch(section_id,
    choices = "No coded choice options were found in this project.",
    "No rows are available for this section."
  )
}

get_codebook_viewer_data <- function(data) {
  if (is.null(data)) {
    return(tibble())
  }

  data <- as_tibble(data)
  mutate(data, across(everything(), get_codebook_viewer_cell))
}

get_codebook_viewer_cell <- function(value) {
  if (is.list(value) && !is.atomic(value)) {
    return(map_chr(value, \(item) {
      paste(as.character(item), collapse = ", ")
    }))
  }

  as.character(value)
}

get_metadata_datatable <- function(data, page_length, html_columns = NULL) {
  options <- list(pageLength = as.integer(page_length), scrollX = TRUE)
  datatable(
    data,
    filter = "top",
    class = "display compact stripe hover redcap-codebook-table",
    rownames = FALSE,
    escape = setdiff(names(data), html_columns),
    options = options
  )
}

get_metadata_viewer_deps <- function() {
  htmlDependency(
    name = "redcap-codebook-viewer",
    version = "1.1.0",
    src = c(file = system.file("codebook-viewer", package = "REDCapExploreR")),
    stylesheet = "codebook.css",
    script = "codebook.js"
  )
}
