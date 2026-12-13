make_files <- function(dir, names, lat, lon) {
  paths <- file.path(dir, names)
  file.create(paths)
  exif <- getExif(character(0))[seq_along(names), ]
  exif$SourceFile <- paths
  exif$FileName <- names
  exif$Directory <- dir
  exif$GPSLatitude <- lat
  exif$GPSLongitude <- lon
  exif
}

# the server as set up by shnyExifFixGPSLocal
make_app <- function(exif, target, source = exif$SourceFile[1]) {
  exif$LOCF_GPSSource <- source
  exif$NOCB_GPSSource <- NA_character_
  env <- new.env(parent = asNamespace("photoTools"))
  env$exif_data <- exif
  env$target_path <- target
  server <- ExifFixGPSLocalServer
  environment(server) <- env
  shiny::shinyApp(ui = shiny::fluidPage(), server = server)
}

test_that("hasGPS needs both coordinates and a non zero latitude", {
  exif <- data.frame(GPSLatitude = c(47, NA, 47, 0, -33), GPSLongitude = c(7, 7, NA, 0, 151))
  expect_equal(hasGPS(exif), c(TRUE, FALSE, FALSE, FALSE, TRUE))
})

test_that("one file that can not be moved does not stop the others", {
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  exif <- make_files(dir, c("a.jpg", "b.jpg"), 47, 7)
  file.create(file.path(out, "a_G.jpg"))
  capture.output(res <- confirmGPS(exif, out))
  expect_match(res$Error[1], "already exists")
  expect_true(is.na(res$Error[2]))
  expect_true(file.exists(file.path(dir, "a.jpg")))
  expect_true(file.exists(file.path(out, "b_G.jpg")))
})

test_that("confirming moves files with GPS and leaves the rest", {
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  exif <- make_files(dir, c("a.jpg", "b.jpg"), c(47, NA), c(7, NA))
  shiny::testServer(make_app(exif, out), {
    expect_length(list.files(out), 0)
    capture.output(session$setInputs(btnConfirm = 1))
    expect_equal(files()$FileName, "b.jpg")
    expect_equal(files()$LOCF_GPSSource, file.path(out, "a_G.jpg"))
    expect_equal(output$txtStatus, "1/1")
  })
  expect_equal(list.files(out), "a_G.jpg")
  expect_equal(list.files(dir), "b.jpg")
})

test_that("review leaves all files in place", {
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  exif <- make_files(dir, c("a.jpg", "b.jpg"), c(47, NA), c(7, NA))
  shiny::testServer(make_app(exif, out), {
    session$setInputs(btnReview = 1)
    expect_equal(nrow(files()), 2)
  })
  expect_length(list.files(out), 0)
})

test_that("the app copes when every file is confirmed", {
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  exif <- make_files(dir, "a.jpg", 47, 7)
  shiny::testServer(make_app(exif, out), {
    capture.output(session$setInputs(btnConfirm = 1))
    session$setInputs(btnSkip = 1)
    session$setInputs(btnWrite = 1)
    expect_equal(output$txtStatus, "No files left to fix")
  })
})

test_that("reloading after confirming only shows the remaining files", {
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  app <- make_app(make_files(dir, c("a.jpg", "b.jpg"), c(47, NA), c(7, NA)), out)
  shiny::testServer(app, capture.output(session$setInputs(btnConfirm = 1)))
  shiny::testServer(app, {
    expect_equal(files()$FileName, "b.jpg")
    expect_equal(nrow(with_gps), 0)
  })
})
