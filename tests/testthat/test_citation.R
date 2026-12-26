test_that("dataset citations respect publisher text and use metadata when missing", {
  people <- data.frame(
    givenname = c("Taylor", NA, "Taylor", "Alex"),
    surname = c("Marsh", NA, "Marsh", "Reed"),
    organization = c(NA, "Ocean Lab", NA, NA),
    type = c("creator", "contact", "metadataProvider", "associatedParty")
  )
  datasets <- tibble::tibble(
    title = "Seabird survey.",
    published = "2023-06-04T09:00:00Z",
    url = "https://example.org",
    contacts = list(NULL, people, people),
    citation = c("Publisher's citation.", NA, " ")
  )
  expected <- "Marsh, T., Ocean Lab. Seabird survey. Published 2023-06-04. https://example.org."
  expect_equal(generate_citation(datasets), c("Publisher's citation.", expected, expected))
  expect_equal(generate_citation(datasets[0, ]), character())

  custom <- generate_citation("Seabird survey.", "2023-06-04", "https://example.org", people[1:2, ])
  expect_equal(as.character(custom), expected)
})

test_that("dataset IDs are looked up together and returned in input order", {
  ids <- c("10000000-0000-0000-0000-000000000001", "20000000-0000-0000-0000-000000000002")
  local_mocked_bindings(dataset = function(datasetid) {
    expect_equal(datasetid, ids)
    data.frame(id = rev(ids), citation = c("Second", "First"))
  })
  expect_equal(generate_citation(ids[c(1, 2, 1)]), c("First", "Second", "First"))
  expect_equal(generate_citation(character()), character())
  expect_error(generate_citation("Not an ID"), "dataset")
})

test_that("unknown IDs do not silently shorten the citation list", {
  local_mocked_bindings(dataset = function(datasetid) tibble::tibble())
  expect_error(generate_citation("10000000-0000-0000-0000-000000000001"), "not found")
})

test_that("missing metadata produces an explicit missing value", {
  people <- data.frame(givenname = "Taylor", surname = "Marsh", organization = NA)
  partial <- tibble::tibble(
    title = "Survey", published = c(NA, "2024-01-01", "2024-01-01"),
    url = "https://example.org",
    contacts = list(people, NULL, data.frame(people, type = "associatedParty"))
  )
  expect_identical(generate_citation(partial), rep(NA_character_, 3))
})
