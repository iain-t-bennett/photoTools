make_photos <- function(dir, names, times) {
  paths <- file.path(dir, names)
  for (p in paths) {
    grDevices::jpeg(p, width = 100, height = 100)
    graphics::par(mar = rep(0, 4))
    graphics::plot.new()
    grDevices::dev.off()
  }
  exif <- getExif(paths)
  exif$CreateDate <- times
  exif
}

# the server as set up by shnyExifFixTimeLocal
make_time_app <- function(exif, target) {
  env <- new.env(parent = asNamespace("photoTools"))
  env$exif_data <- exif
  env$target_path <- target
  env$existing_filenames <- character(0)
  server <- ExifFixTimeLocalServer
  environment(server) <- env
  shiny::shinyApp(ui = shiny::fluidPage(), server = server)
}

test_that("a second click on Write does not use the previous file's date", {
  skip_if_not(capabilities("jpeg"))
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  exif <- make_photos(dir, c("a.jpg", "b.jpg"),
                      c("2020:01:02 10:00:00", "2020:03:04 11:00:00"))
  capture.output(shiny::testServer(make_time_app(exif, out), {
    session$setInputs(sldShift = 0, txtDate_1 = as.Date("2020-01-02"),
                      txtTime_1 = "10:00:00", txtMake_1 = "", txtModel_1 = "")
    session$setInputs(btnWrite = 1)
    # the browser has not sent the form for b.jpg yet
    session$setInputs(btnWrite = 2)
    expect_equal(list.files(out), "20200102_100000_001.JPG")
    expect_equal(list.files(dir), "b.jpg")
    expect_equal(output$txtStatus, "2/2")

    session$setInputs(txtDate_2 = as.Date("2020-03-04"), txtTime_2 = "11:00:00",
                      txtMake_2 = "", txtModel_2 = "")
    session$setInputs(btnWrite = 3)
  }))
  expect_equal(list.files(out), c("20200102_100000_001.JPG", "20200304_110000_001.JPG"))
  written <- getExif(file.path(out, "20200304_110000_001.JPG"))
  expect_equal(written$DateTimeOriginal, "2020:03:04 11:00:00")
})

test_that("each file gets its own form fields", {
  skip_if_not(capabilities("jpeg"))
  dir <- withr::local_tempdir()
  exif <- make_photos(dir, c("a.jpg", "b.jpg"),
                      c("2020:01:02 10:00:00", "2020:03:04 11:00:00"))
  shiny::testServer(make_time_app(exif, withr::local_tempdir()), {
    expect_match(output$uiNew$html, "txtTime_1")
    session$setInputs(btnSkip = 1)
    expect_match(output$uiNew$html, "txtTime_2")
    expect_match(output$uiNew$html, "11:00:00")
  })
})
