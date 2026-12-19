# made-up records near Greenwich
record <- function(...) {
  x <- list(latitudeE7 = 514800000, longitudeE7 = 0, accuracy = 20,
            timestamp = "2020-01-15T12:00:00.000Z", source = "WIFI")
  utils::modifyList(x, list(...))
}

prep <- function(...) {
  path <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(list(locations = list(...)), path, auto_unbox = TRUE, digits = NA)
  suppressWarnings(prepGMH(path))
}

test_that("records without a source are kept", {
  res <- prep(record(), record(latitudeE7 = 514900000, source = NULL))
  expect_equal(sort(res$GPSLatitude), c(51.48, 51.49))
  expect_equal(res$Accuracy, c(20, 20))
  expect_false("Source" %in% names(res))
})

test_that("records without a position, accuracy or timestamp are dropped", {
  res <- prep(record(), record(latitudeE7 = NULL), record(longitudeE7 = NULL),
              record(accuracy = NULL), record(timestamp = NULL))
  expect_equal(nrow(res), 1)
})
