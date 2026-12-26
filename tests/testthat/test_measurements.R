library(robis)
context("measurements")

species_nomof <- "Abra sibogai"
species_mof <- "Abra segmentum"

test_that("occurrence with mof = TRUE returns mof column", {
  skip_on_cran()
  records <- occurrence(scientificname = species_nomof, mof = TRUE)
  expect_true("mof" %in% names(records))
})

test_that("mof table has expected columns", {
  skip_on_cran()
  records <- occurrence(scientificname = species_mof, mof = TRUE)
  expect_true("mof" %in% names(records))
  m <- unnest_extension(records, extension = "MeasurementOrFact")
  expect_true(is.data.frame(m))
  expect_true(all(c("measurementType", "measurementValue") %in% names(m)))
})

test_that("measurements on dataframe with mof column returns dataframe", {
  skip_on_cran()
  records <- occurrence(scientificname = species_nomof, mof = TRUE)
  m <- unnest_extension(records, extension = "MeasurementOrFact")
  expect_true(is.data.frame(m))
})

test_that("measurements on dataframe without mof column returns NULL", {
  skip_on_cran()
  records <- occurrence(scientificname = species_nomof, mof = FALSE)
  suppressWarnings({
    m <- unnest_extension(records, extension = "MeasurementOrFact")
  })
  expect_true(is.null(m))
})

test_that("a missing level does not discard measurements", {
  local_mocked_bindings(get_extension_cols_cached = function(extension) {
    c("measurementType", "measurementValue")
  })
  records <- tibble::tibble(
    id = c("a", "b", "c", "d", "e"),
    site = 1:5,
    mof = list(
      data.frame(measurementType = "depth", measurementValue = c("3", "4")),
      data.frame(),
      data.frame(measurementType = "depth", measurementValue = "5", level = 1L),
      data.frame(measurementType = "depth", measurementValue = "6", level = NA),
      data.frame(measurementType = "depth", measurementValue = "7", level = 0)
    )
  )

  result <- unnest_extension(records, "MeasurementOrFact", fields = "site")
  expect_equal(result$id, c("a", "a", "c", "d", "e"))
  expect_equal(result$site, c(1, 1, 3, 4, 5))
  expect_equal(result$measurementValue, c("3", "4", "5", "6", "7"))
  expect_equal(result$level, c(NA, NA, 1, NA, 0))
})
