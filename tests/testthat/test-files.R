test_that("pathtofiles stops when a directory is missing", {
  dir <- withr::local_tempdir()
  file.create(file.path(dir, "a.jpg"))
  expect_length(pathtofiles(dir), 1)
  expect_error(pathtofiles(c(dir, file.path(dir, "nope"))), "Directory not found")
})

test_that("getNewExif reuses cached rows despite fractional seconds", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "a.txt")
  writeLines("x", f)
  Sys.setFileTime(f, as.POSIXct("2024-01-01 10:00:00") + 0.5)
  cached <- getExif(f)
  cached$Model <- "from cache"
  expect_equal(getNewExif(f, cached)$Model, "from cache")
})
