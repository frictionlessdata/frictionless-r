#' Add properties
#'
#' Adds or inserts provided arguments as elements to a list.
#' Attributes and classes of the original list are retained.
#'
#' @details
#' `add_properties()` can be used to add (custom) metadata properties to a Data
#' Package, Data Resource, Table Dialect or Table Schema.
#' Note that added properties are not validated.
#' See the vignettes for an overview of all standard metadata properties.
#'
#' `add_properties()` has some advantages over:
#'
#' - [append()]: removes attributes and classes, invalidating a Data Package
#'   object.
#' - Direct assignment (`package$title <- "My package"`): no control over the
#'   position of the added element.
#'
#' `add_resource()` also supports adding metadata properties to a Data Resource,
#' except those automatically set by that function.
#'
#' @param x A list or vector.
#' @param ... Elements to add, as uniquely named arguments.
#' @param after Position after which new elements should be added.
#'   Use `0` to add elements at the beginning.
#' @param replace If `TRUE`, replace existing properties in their original
#'   positions. By default, adding a property that already exists is an error.
#' @returns `x` with the added or replaced elements.
#' @family edit functions
#' @export
#' @examples
#' # Add property to a generic list
#' list <- list(a = 1, b = 2)
#' add_properties(list, added = 3)
#'
#' # Add properties to a Data Package
#' package <- create_package()
#' package <- add_properties(
#'   package,
#'   title = "Example package",
#'   keywords = c("camera traps", "frictionlessdata"),
#'   after = 1 # Add after the first property
#' )
#' package
#'
#' str(package)
#'
#' # Update a property in place
#' add_properties(package, title = "New title", replace = TRUE)
add_properties <- function(x, ..., after = length(x), replace = FALSE) {
  # Check dots
  properties <- check_dots(...)

  if (!rlang::is_bool(replace)) {
    cli::cli_abort(
      "{.arg replace} must be either TRUE or FALSE.",
      class = "frictionless_error_replace_invalid"
    )
  }

  property_names <- names(properties)
  duplicates <- unique(property_names[duplicated(property_names)])
  if (length(duplicates) > 0) {
    cli::cli_abort(
      "{.val {duplicates}} {?was/were} supplied more than once.",
      class = "frictionless_error_property_duplicated"
    )
  }

  existing <- intersect(property_names, names(x))
  if (length(existing) > 0 && !replace) {
    cli::cli_abort(
      c(
        "{.arg x} already contains {.val {existing}}.",
        "i" = "Use {.arg replace = TRUE} to replace existing properties."
      ),
      class = "frictionless_error_property_already_exists"
    )
  }

  # Keep original attributes of x, except names (length will change with append)
  original_attributes <- attributes(x)
  original_attributes[["names"]] <- NULL

  # Replace existing properties in place, then insert only the new ones
  x <- unclass(x)
  if (length(existing) > 0) {
    x[existing] <- properties[existing]
    properties <- properties[!property_names %in% existing]
  }
  x <- base::append(x, properties, after = after)

  # Add original attributes
  for (attribute_name in names(original_attributes)) {
    attr(x, attribute_name) <- original_attributes[[attribute_name]]
  }

  return(x)
}

