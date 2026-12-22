#' Read data from the path of a Data Resource
#'
#' @inheritParams read_resource
#' @returns A [tibble::tibble()].
#' @family read functions
#' @noRd
read_from_path <- function(package, resource_name, col_select) {
  # Get resource, includes check_package()
  resource <- resource(package, resource_name)

  # Get paths, schema and fields, with schema aligned to the CSV header
  paths <- resource$path
  schema <- align_schema(package, resource_name)
  fields <- schema$fields
  field_names <- purrr::map_chr(fields, ~ purrr::pluck(.x, "name"))

  # Note: silent upgrade_resource() and upgrade_schema() are not needed, since
  # frictionless does not rely on v1 properties deprecated in v2.

  # Check all selected columns appear in schema
  if (!all(col_select %in% field_names)) {
    col_select_missing <- col_select[!col_select %in% field_names]
    cli::cli_abort(
      c(
        "Can't find column{?s} {.val {col_select_missing}} in field names.",
        "i" = "Field name{?s}: {.val {field_names}}."
      ),
      class = "frictionless_error_colselect_mismatch"
    )
  }

  # Get locale with decimal_mark, grouping_mark and encoding
  locale <- locale(package, resource_name)

  # Get col_types
  col_types <- cols(schema)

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
  skip <- if (dialect$header %||% TRUE) 1 else 0

  # Get missingValues (can be labelled values, simple list or NULL)
  missing_values <- if (purrr::pluck_depth(schema$missingValues) >= 3) {
    purrr::map(schema$missingValues, "value")
  } else {
    schema$missingValues
  }
  missing_values <- unlist(missing_values)

  # Read data (one or more paths) with read_delim (returns tibble)
  readr::read_delim(
    file = paths,
    delim = dialect$delimiter %||% ",",
    quote = dialect$quoteChar %||% "\"",
    escape_backslash = escape_backslash,
    escape_double = escape_double,
    col_names = field_names,
    col_types = col_types,
    # Use rlang {{}} to avoid "col_select" to be interpreted as the name of
    # a column, see https://rlang.r-lib.org/reference/topic-data-mask.html
    # col_select needs to be assigned/used above to avoid lazy eval error
    col_select = {{ col_select }},
    locale = locale,
    na = missing_values %||% "",
    comment = dialect$commentChar %||% "",
    trim_ws = dialect$skipInitialSpace %||% FALSE,
    # Skip header row when present
    skip = skip,
    skip_empty_rows = TRUE
  )
}
