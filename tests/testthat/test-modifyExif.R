make_exif <- function(path) {
  exif <- getExif(character(0))[1, ]
  exif$SourceFile <- path
  exif$FileName <- basename(path)
  exif$Directory <- dirname(path)
  exif
}

test_that("a failed ExifTool edit leaves the file where it was", {
  dir <- withr::local_tempdir()
  src <- file.path(dir, "bad.jpg")
  writeLines("not a jpeg", src)
  dir.create(file.path(dir, "out"))

  old <- make_exif(src)
  new <- old
  new$Directory <- file.path(dir, "out")
  new$CreateDate <- "2024:01:01 10:00:00"

  expect_error(suppressMessages(capture.output(modifyExif(old, new))), "ExifTool failed")
  expect_true(file.exists(src))
  expect_length(list.files(file.path(dir, "out")), 0)
})

test_that("a successful edit is written and the file moved", {
  dir <- withr::local_tempdir()
  src <- file.path(dir, "ok.jpg")
  grDevices::jpeg(src)
  plot(1)
  grDevices::dev.off()
  dir.create(file.path(dir, "out"))

  old <- make_exif(src)
  new <- old
  new$Directory <- file.path(dir, "out")
  new$Make <- "TestMake"

  suppressMessages(capture.output(modifyExif(old, new)))
  expect_false(file.exists(src))
  expect_equal(getExif(file.path(dir, "out", "ok.jpg"))$Make, "TestMake")
})
