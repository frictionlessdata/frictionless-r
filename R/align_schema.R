#' Align a Table Schema to the columns in a CSV file
#'
#' Updates `schema$fields` with the columns found in the first CSV file of a
#' Data Resource, so that [read_from_path()] can map fields by name.
#'
#' @inheritParams read_resource
#' @returns A Table Schema with fields matching the CSV header.
#' @family parse functions
#' @noRd
align_schema <- function(package, resource_name) {
  # Get schema, includes check_schema()
  schema <- schema(package, resource_name)

  # Only exact matching is implemented so far
  fields_match <- schema$fieldsMatch %||% "exact"
  if (!identical(fields_match, "exact")) {
    cli::cli_abort(
      c(
        "{.field fieldsMatch} {.val {fields_match}} is not yet supported.",
        "i" = "Only {.val exact} is currently supported."
      ),
      class = "frictionless_error_fieldsmatch_not_supported"
    )
  }

  # Get resource and dialect to know whether a header is expected
  resource <- resource(package, resource_name)
  dialect <- read_descriptor(
    resource$dialect,
    attr(package, "directory"),
    safe = TRUE
  )

  # Without a header there are no column names to align
  if (!(dialect$header %||% TRUE)) {
    return(schema)
  }

  # Get field names and header names
  fields <- schema$fields
  field_names <- purrr::map_chr(fields, ~ purrr::pluck(.x, "name"))
  header_names <- read_header(package, resource_name)

  # Nothing to align
  if (identical(field_names, header_names)) {
    return(schema)
  }

  # Warn about schema fields missing from the file
  missing_fields <- setdiff(field_names, header_names)
  if (length(missing_fields) > 0) {
    cli::cli_warn(
      c(
        "Schema field{?s} {.val {missing_fields}} not found in the CSV file and
         removed from the schema.",
        "i" = "File: {.file {resource$path[[1]]}}."
      ),
      class = "frictionless_warning_fields_missing"
    )
  }

  # Warn about file columns missing from the schema
  extra_fields <- setdiff(header_names, field_names)
  if (length(extra_fields) > 0) {
    cli::cli_warn(
      c(
        "CSV column{?s} {.val {extra_fields}} not defined in the schema and
         added as character field{?s}.",
        "i" = "File: {.file {resource$path[[1]]}}."
      ),
      class = "frictionless_warning_fields_extra"
    )
  }

  # Warn if only the order differs
  if (length(missing_fields) == 0 && length(extra_fields) == 0) {
    cli::cli_warn(
      c(
        "Schema fields are not in CSV order and were reordered.",
        "i" = "Schema order: {.val {field_names}}.",
        "i" = "CSV order: {.val {header_names}}."
      ),
      class = "frictionless_warning_fields_order"
    )
  }

  # Rebuild fields in CSV order, keeping schema definitions by name and adding
  # undefined columns as name-only fields (read as character)
  names(fields) <- field_names
  schema$fields <- lapply(header_names, function(name) {
    if (name %in% field_names) {
      fields[[match(name, field_names)]]
    } else {
      list(name = name)
    }
  })

  schema
}

#' Read the header of a Data Resource
#'
#' @inheritParams read_resource
#' @returns A character vector of column names.
#' @family parse functions
#' @noRd
read_header <- function(package, resource_name) {
  # Get resource, includes check_package()
  resource <- resource(package, resource_name)
  paths <- resource$path

  # Get locale. Locale warnings are emitted when the data are read.
  locale <- suppressWarnings(locale(package, resource_name))

  # Get dialect (can be NULL)
  dialect <- read_descriptor(
    resource$dialect,
    attr(package, "directory"),
    safe = TRUE
  )
  escape_backslash <- if (dialect$escapeChar %||% "not set" == "\\") {
    TRUE
  } else {
    FALSE
  }
  escape_double <- if (dialect$escapeChar %||% "not set" == "\\") {
    # If escapeChar is set, set doubleQuote to FALSE (mutually exclusive)
    FALSE
  } else {
    dialect$doubleQuote %||% TRUE
  }

  # Read only the header of the first file
  header <- readr::read_delim(
    file = paths[[1]],
    delim = dialect$delimiter %||% ",",
    quote = dialect$quoteChar %||% "\"",
    escape_backslash = escape_backslash,
    escape_double = escape_double,
    locale = locale,
    comment = dialect$commentChar %||% "",
    trim_ws = dialect$skipInitialSpace %||% FALSE,
    n_max = 0,
    guess_max = 0,
    name_repair = "minimal",
    progress = FALSE,
    show_col_types = FALSE,
    skip_empty_rows = TRUE
  )

  names(header)
}
