tag <- function(file, person_id, status = "yes") {
  tibble::tibble(file = file, person_id = person_id, status = status,
                 source = "user", note = NA_character_)
}

test_that("a missing file gives an empty tag table", {
  expect_equal(nrow(readPeopleTags(NULL)), 0)
  expect_equal(nrow(readPeopleTags(tempfile())), 0)
  expect_equal(names(readPeopleTags(NULL)), c("file", "person_id", "status", "source", "note"))
})

test_that("tags survive a write and read, extra columns included", {
  path <- withr::local_tempfile(fileext = ".csv")
  tags <- dplyr::bind_rows(tag("b.jpg", "ann"), tag("a.jpg", "bob", "no"))
  tags$extra <- c("x", NA)
  writePeopleTags(tags, path)
  back <- readPeopleTags(path)
  expect_equal(back$file, c("a.jpg", "b.jpg"))
  expect_equal(back$status, c("no", "yes"))
  expect_equal(back$extra, c(NA, "x"))
  expect_equal(list.files(dirname(path), pattern = "^\\.tmp_"), character(0))
})

test_that("reading keeps only the photos asked for, by file name", {
  path <- withr::local_tempfile(fileext = ".csv")
  writePeopleTags(dplyr::bind_rows(tag("a.jpg", "ann"), tag("b.jpg", "ann")), path)
  expect_equal(readPeopleTags(path, files = "/some/folder/b.jpg")$file, "b.jpg")
})

test_that("a file with only file and person_id reads as yes tags", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("file,person_id", "a.jpg,ann"), path)
  expect_equal(readPeopleTags(path)$status, "yes")
})

test_that("bad tables are refused", {
  expect_error(writePeopleTags(tag("a.jpg", "ann", "maybe"), tempfile()), "yes or no")
  expect_error(writePeopleTags(dplyr::bind_rows(tag("a.jpg", "ann"), tag("a.jpg", "ann", "no")), tempfile()),
               "same person twice")
})

test_that("toggling adds a person to every photo, then takes it off again", {
  tags <- togglePeopleTags(readPeopleTags(NULL), c("a.jpg", "b.jpg"), "ann")
  expect_equal(sort(tags$file), c("a.jpg", "b.jpg"))
  expect_equal(nrow(togglePeopleTags(tags, c("a.jpg", "b.jpg"), "ann")), 0)
})

test_that("toggling a mixed selection adds to the rest and keeps existing rows", {
  tags <- tag("a.jpg", "ann")
  tags$note <- "kept"
  tags <- togglePeopleTags(tags, c("a.jpg", "b.jpg"), "ann")
  expect_equal(nrow(tags), 2)
  expect_equal(tags$note[tags$file == "a.jpg"], "kept")
})

test_that("not this person replaces a yes tag and a later yes replaces the no", {
  tags <- togglePeopleTags(tag("a.jpg", "ann"), "a.jpg", "ann", status = "no")
  expect_equal(tags$status, "no")
  tags <- togglePeopleTags(tags, "a.jpg", "ann", status = "yes")
  expect_equal(tags$status, "yes")
  expect_equal(nrow(togglePeopleTags(tag("a.jpg", "ann", "no"), "a.jpg", "ann", "no")), 0)
})

test_that("toggling one person leaves the others alone", {
  tags <- togglePeopleTags(tag("a.jpg", "bob"), "a.jpg", "ann")
  expect_equal(sort(tags$person_id), c("ann", "bob"))
})

test_that("merging replaces the session's photos and keeps the rest", {
  all <- dplyr::bind_rows(tag("a.jpg", "ann"), tag("b.jpg", "bob"), tag("z.jpg", "ann"))
  session <- tag("a.jpg", "bob")
  merged <- mergePeopleTags(all, session, c("a.jpg", "b.jpg"))
  expect_equal(paste(merged$file, merged$person_id), c("a.jpg bob", "z.jpg ann"))
})

test_that("merging refuses session tags for photos outside the session", {
  expect_error(mergePeopleTags(tag("a.jpg", "ann"), tag("q.jpg", "ann"), "a.jpg"), "did not cover")
})

test_that("people get unique ids made from their names", {
  people <- addPerson(readPeopleList(tempfile()), "Zoë Example", "friend")
  people <- addPerson(people, "Zoe example")
  expect_equal(people$person_id, c("zoe_example", "zoe_example_2"))
  expect_equal(people$relation, c("friend", NA))
  expect_error(addPerson(people, "  "), "name is needed")
})

test_that("a people list needs ids and names", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("person_id", "ann"), path)
  expect_error(readPeopleList(path), "missing: name")
  writeLines(c("person_id,name", "ann,Ann", "ann,Ann B"), path)
  expect_error(readPeopleList(path), "unique")
})
