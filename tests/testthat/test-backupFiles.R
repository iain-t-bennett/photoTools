local_dirs <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  dirs <- list(source = file.path(root, "source"), target = file.path(root, "target"))
  lapply(dirs, dir.create)
  dirs
}

write_file <- function(text, ...) {
  path <- file.path(...)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(text, path)
}

run_backup <- function(...) {
  capture.output(res <- backupFiles(backupStatus(...)))
  res
}

test_that("files in new nested folders are copied", {
  d <- local_dirs()
  write_file("photo", d$source, "2027/2027-01/a (1).jpg")
  expect_true(run_backup(d$source, d$target)$Copied)
  expect_equal(list.files(d$target, recursive = TRUE), "2027/2027-01/a (1).jpg")
})

test_that("a missing target folder is created when its parent exists", {
  d <- local_dirs()
  write_file("photo", d$source, "2027-01/a.jpg")
  target <- file.path(d$target, "2027")
  expect_true(run_backup(d$source, target)$Copied)
  expect_true(file.exists(file.path(target, "2027-01/a.jpg")))
})

test_that("incomplete copies are replaced", {
  d <- local_dirs()
  write_file("full content", d$source, "a.jpg")
  file.create(file.path(d$target, "a.jpg"))
  expect_equal(backupStatus(d$source, d$target)$Action, "recopy")
  run_backup(d$source, d$target)
  expect_equal(readLines(file.path(d$target, "a.jpg")), "full content")
})

test_that("larger and extra files in the backup are left alone", {
  d <- local_dirs()
  write_file("short", d$source, "a.jpg")
  write_file("much longer", d$target, "a.jpg")
  write_file("extra", d$target, "b.jpg")
  expect_equal(backupStatus(d$source, d$target)$Action, c("conflict", "target only"))
  expect_equal(nrow(run_backup(d$source, d$target)), 0)
  expect_equal(readLines(file.path(d$target, "a.jpg")), "much longer")
  expect_true(file.exists(file.path(d$target, "b.jpg")))
})

test_that("nothing to copy is not an error", {
  d <- local_dirs()
  write_file("photo", d$source, "a.jpg")
  run_backup(d$source, d$target)
  expect_equal(nrow(run_backup(d$source, d$target)), 0)
})

test_that("disconnected drives stop the backup", {
  d <- local_dirs()
  gone <- file.path(d$target, "no_drive", "Photo")
  expect_error(backupStatus(d$source, gone), "Directory not found")
  expect_error(backupStatus(gone, d$target), "Directory not found")
})

test_that("failed copies are reported", {
  d <- local_dirs()
  write_file("photo", d$source, "a.jpg")
  status <- backupStatus(d$source, d$target)
  unlink(file.path(d$source, "a.jpg"))
  expect_warning(capture.output(res <- backupFiles(status)), "could not be backed up")
  expect_false(res$Copied)
  expect_length(list.files(d$target), 0)
})

test_that("a target that disappears during the backup is not recreated", {
  d <- local_dirs()
  write_file("photo", d$source, "2027-01/a.jpg")
  drive <- file.path(d$target, "drive")
  dir.create(drive)
  target <- file.path(drive, "Photo")
  status <- backupStatus(d$source, target)
  unlink(drive, recursive = TRUE)
  expect_warning(capture.output(res <- backupFiles(status)), "could not be backed up")
  expect_false(res$Copied)
  expect_false(dir.exists(drive))
})
