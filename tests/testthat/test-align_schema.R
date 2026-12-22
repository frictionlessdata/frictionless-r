# Helper ----
package_with_csv <- function(csv, env = parent.frame()) {
  p <- example_package()
  directory <- withr::local_tempdir(.local_envir = env)
  writeLines(csv, file.path(directory, "deployments.csv"))
  attr(p, "directory") <- directory
  p
}

field_names <- function(schema) {
  purrr::map_chr(schema$fields, ~ purrr::pluck(.x, "name"))
}

# Return ----
test_that("align_schema() returns schema unchanged for an exact match", {
  p <- package_with_csv(c(
    "deployment_id,longitude,latitude,start,comments",
    "1,4.61612,50.76698,09/25/20,"
  ))

  expect_no_warning(aligned <- align_schema(p, "deployments"))
  expect_identical(aligned, schema(p, "deployments"))
})

test_that("align_schema() adds CSV columns missing from the schema", {
  p <- package_with_csv(c(
    "deployment_id,longitude,latitude,start,comments,extra",
    "1,4.61612,50.76698,09/25/20,,note"
  ))

  expect_warning(
    aligned <- align_schema(p, "deployments"),
    class = "frictionless_warning_fields_extra"
  )
  expect_equal(
    field_names(aligned),
    c("deployment_id", "longitude", "latitude", "start", "comments", "extra")
  )
  expect_null(aligned$fields[[6]]$type)

  df <- suppressWarnings(read_resource(p, "deployments"))
  expect_named(
    df,
    c("deployment_id", "longitude", "latitude", "start", "comments", "extra")
  )
  expect_type(df$extra, "character")
})

test_that("align_schema() removes schema fields missing from the CSV", {
  p <- package_with_csv(c(
    "deployment_id,longitude,latitude",
    "1,4.61612,50.76698"
  ))

  expect_warning(
    aligned <- align_schema(p, "deployments"),
    class = "frictionless_warning_fields_missing"
  )
  expect_equal(
    field_names(aligned),
    c("deployment_id", "longitude", "latitude")
  )

  df <- suppressWarnings(read_resource(p, "deployments"))
  expect_named(df, c("deployment_id", "longitude", "latitude"))
  expect_equal(df$longitude, 4.61612)
})

test_that("align_schema() reorders schema fields to CSV order", {
  p <- package_with_csv(c(
    "longitude,deployment_id,latitude,start,comments",
    "4.61612,1,50.76698,09/25/20,"
  ))

  expect_warning(
    aligned <- align_schema(p, "deployments"),
    class = "frictionless_warning_fields_order"
  )
  expect_equal(
    field_names(aligned),
    c("longitude", "deployment_id", "latitude", "start", "comments")
  )
  expect_equal(aligned$fields[[2]]$type, "string")

  df <- suppressWarnings(read_resource(p, "deployments"))
  expect_named(
    df,
    c("longitude", "deployment_id", "latitude", "start", "comments")
  )
  expect_equal(df$deployment_id, "1")
  expect_equal(df$longitude, 4.61612)
  expect_s3_class(df$start, "Date")
})

test_that("align_schema() keeps positional reading without a header", {
  p <- example_package()
  directory <- withr::local_tempdir()
  writeLines(
    "1,4.61612,50.76698,09/25/20,",
    file.path(directory, "deployments.csv")
  )
  attr(p, "directory") <- directory
  p$resources[[1]]$dialect <- list(header = FALSE)

  expect_no_warning(aligned <- align_schema(p, "deployments"))
  expect_identical(aligned, schema(p, "deployments"))

  df <- read_resource(p, "deployments")
  expect_named(
    df,
    c("deployment_id", "longitude", "latitude", "start", "comments")
  )
  expect_equal(df$deployment_id, "1")
})

# Error handling ----
test_that("align_schema() errors on fieldsMatch other than exact", {
  p <- example_package()
  p$resources[[1]]$schema$fieldsMatch <- "equal"

  expect_error(
    align_schema(p, "deployments"),
    class = "frictionless_error_fieldsmatch_not_supported"
  )
  expect_error(
    read_resource(p, "deployments"),
    class = "frictionless_error_fieldsmatch_not_supported"
  )
})
