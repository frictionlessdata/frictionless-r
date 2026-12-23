#' Read data from the path of a Data Resource
#'
#' @inheritParams read_resource
#' @returns A [tibble::tibble()].
#' @family read functions
#' @noRd
read_from_path <- function(package, resource_name, col_select) {
  # Get resource, includes check_package()
  resource <- resource(package, resource_name)

  # Get paths, schema and fields
  paths <- resource$path
  schema <- schema(package, resource_name)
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

  delim <- dialect$delimiter %||% ","
  quote <- dialect$quoteChar %||% "\""
  na <- missing_values %||% ""
  comment <- dialect$commentChar %||% ""
  trim_ws <- dialect$skipInitialSpace %||% FALSE

  read_files <- function(files) {
    readr::read_delim(
      file = files,
      delim = delim,
      quote = quote,
      escape_backslash = escape_backslash,
      escape_double = escape_double,
      col_names = field_names,
      col_types = col_types,
      # Use rlang {{}} to avoid "col_select" to be interpreted as the name of
      # a column, see https://rlang.r-lib.org/reference/topic-data-mask.html
      # col_select needs to be assigned/used above to avoid lazy eval error
      col_select = {{ col_select }},
      locale = locale,
      na = na,
      comment = comment,
      trim_ws = trim_ws,
      # Skip header row when present
      skip = skip,
      skip_empty_rows = TRUE
    )
  }

  has_data_rows <- function(path) {
    nrow(readr::read_delim(
      file = path,
      delim = delim,
      quote = quote,
      escape_backslash = escape_backslash,
      escape_double = escape_double,
      col_names = FALSE,
      col_types = readr::cols(.default = readr::col_character()),
      locale = locale,
      na = na,
      comment = comment,
      trim_ws = trim_ws,
      skip = skip,
      skip_empty_rows = TRUE,
      n_max = 1,
      progress = FALSE
    )) > 0
  }

  # Read data (one or more paths) with read_delim (returns tibble).
  # If multiple files mix populated and empty (0-column) files, vroom fails
  # with a 0-column width mismatch; retry with non-empty files only.
  tryCatch(
    read_files(paths),
    error = function(e) {
      is_empty_file_mismatch <- length(paths) > 1 &&
        grepl("Files must all have", conditionMessage(e), fixed = TRUE) &&
        grepl("(have|has) 0 column", conditionMessage(e))
      if (!is_empty_file_mismatch) {
        rlang::cnd_signal(e)
      }
      non_empty_paths <- paths[purrr::map_lgl(paths, has_data_rows)]
      if (length(non_empty_paths) == 0) {
        non_empty_paths <- paths[1]
      }
      read_files(non_empty_paths)
    }
  )
}
