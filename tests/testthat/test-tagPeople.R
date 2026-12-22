# made-up photos: plain JPEGs, the first with an embedded thumbnail, sideways
# orientation and a date
make_photos <- function(dir) {
  paths <- file.path(dir, c("p1.jpg", "p2.jpg", "p3.jpg"))
  for (p in c(paths, file.path(dir, "thumb.tmp"))) {
    grDevices::jpeg(p, 120, 90)
    graphics::par(mar = c(0, 0, 0, 0))
    graphics::plot.new()
    grDevices::dev.off()
  }
  exifr::exiftool_call(shQuote(c("-q", "-overwrite_original", paste0("-ThumbnailImage<=", file.path(dir, "thumb.tmp")),
                                 "-Orientation#=6", "-DateTimeOriginal=2020:01:02 03:04:05")),
                       paths[1], quiet = TRUE)
  unlink(file.path(dir, "thumb.tmp"))
  paths
}

test_that("embedded thumbnails are extracted and the photos are left alone", {
  dir <- withr::local_tempdir()
  paths <- make_photos(dir)
  before <- tools::md5sum(paths)
  res <- extractThumbs(paths, file.path(dir, "thumbs"))
  expect_true(file.exists(res$thumb[1]))
  expect_true(all(is.na(res$thumb[2:3])))
  expect_equal(res$orientation, c(6L, 1L, 1L))
  expect_equal(res$taken[1], "2020:01:02 03:04:05")
  expect_equal(unname(tools::md5sum(paths)), unname(before))
  # a second run keeps what is there
  expect_equal(extractThumbs(paths, file.path(dir, "thumbs"))$thumb, res$thumb)
})

test_that("the app refuses to write its session over file_in", {
  dir <- withr::local_tempdir()
  paths <- make_photos(dir)
  f <- file.path(dir, "tags.csv")
  expect_error(shnyTagPeople(paths, file.path(dir, "people.csv"), file_out = f, file_in = f), "must not be file_in")
})

test_that("the app tags, saves after each change and adds people", {
  dir <- withr::local_tempdir()
  paths <- make_photos(dir)
  people_file <- file.path(dir, "people.csv")
  writeLines(c("person_id,name,relation", "ann,Ann,friend"), people_file)
  file_in <- file.path(dir, "all_tags.csv")
  writePeopleTags(tibble::tibble(file = c("p1.jpg", "other.jpg"), person_id = "ann", status = "yes",
                                 source = "user", note = NA_character_), file_in)
  file_out <- file.path(dir, "session.csv")
  app <- shnyTagPeople(paths, people_file, file_out = file_out, file_in = file_in,
                       captions = data.frame(file = "p2.jpg", caption = "two people", count = "2+"),
                       thumb_dir = file.path(dir, "thumbs"))

  # the session starts with this set's tags only, and file_in is never written
  expect_equal(readPeopleTags(file_out)$file, "p1.jpg")
  in_before <- tools::md5sum(file_in)

  shiny::testServer(app, {
    session$setInputs(tp_toggle = list(person = "ann", status = "yes", files = list("p2.jpg", "p3.jpg"), nonce = 1))
    expect_equal(sort(readPeopleTags(file_out)$file), c("p1.jpg", "p2.jpg", "p3.jpg"))

    session$setInputs(tp_toggle = list(person = "ann", status = "no", files = list("p3.jpg"), nonce = 2))
    out <- readPeopleTags(file_out)
    expect_equal(out$status[out$file == "p3.jpg"], "no")

    # unknown people and photos outside the set are ignored
    session$setInputs(tp_toggle = list(person = "nobody", status = "yes", files = list("p1.jpg"), nonce = 3))
    session$setInputs(tp_toggle = list(person = "ann", status = "yes", files = list("other.jpg"), nonce = 4))
    expect_equal(nrow(readPeopleTags(file_out)), 3)

    session$setInputs(txtName = "Bob Example", selRelation = "family", btnAdd = 1)
    expect_equal(readPeopleList(people_file)$person_id, c("ann", "bob_example"))
    session$setInputs(tp_toggle = list(person = "bob_example", status = "yes", files = list("p1.jpg"), nonce = 5))
    expect_equal(nrow(readPeopleTags(file_out)), 4)
  })
  expect_equal(tools::md5sum(file_in), in_before)

  # a second session carries on from file_out
  app2 <- shnyTagPeople(paths, people_file, file_out = file_out, file_in = file_in,
                        thumb_dir = file.path(dir, "thumbs"))
  expect_equal(nrow(readPeopleTags(file_out)), 4)

  # and the session merges back into the full list
  merged <- mergePeopleTags(readPeopleTags(file_in), readPeopleTags(file_out), basename(paths))
  expect_equal(sum(merged$file == "other.jpg"), 1)
  expect_equal(nrow(merged), 5)
})
