# People tags: who is in which photo.
#
# A tag table has one row per photo and person:
#   file       the photo's file name (no folder)
#   person_id  a short id from the people list
#   status     "yes" (in the photo) or "no" (not this person, so the tag is not
#              added again later)
#   source     where the tag came from, for example "user"
#   note       free text
# A people list has one row per person: person_id, name and, optionally,
# relation and any other columns.

tag_columns <- c("file", "person_id", "status", "source", "note")

empty_tags <- function() {
  tibble::tibble(file = character(), person_id = character(), status = character(),
                 source = character(), note = character())
}

# write a csv next to its target, then rename it over the target, so a crash
# never leaves a half written file
write_csv_safely <- function(x, path) {
  tmp <- tempfile(pattern = ".tmp_", tmpdir = dirname(path), fileext = ".csv")
  utils::write.csv(x, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  if (!file.rename(tmp, path)) {
    unlink(tmp)
    stop("Could not write ", path)
  }
  invisible(path)
}

check_tags <- function(tags) {
  missing <- setdiff(tag_columns, names(tags))
  if (length(missing)) stop("Tag table is missing: ", paste(missing, collapse = ", "))
  bad <- setdiff(tags$status, c("yes", "no"))
  if (length(bad)) stop("status must be yes or no, found: ", paste(bad, collapse = ", "))
  if (anyNA(tags$file) || anyNA(tags$person_id)) stop("Every tag needs a file and a person_id")
  if (anyDuplicated(tags[c("file", "person_id")])) stop("A photo has the same person twice")
  invisible(tags)
}

#' Reads a table of people tags
#'
#' @param path A csv with columns file and person_id, and optionally status,
#'   source and note. A missing file or NULL gives an empty table.
#' @param files Optional file names or paths: only tags for these photos are
#'   kept (matched by file name).
#'
#' @return tibble with columns file, person_id, status, source, note and any
#'   other columns in the file
#' @export
#'
#' @examples
#' \dontrun{
#' tags <- readPeopleTags("~/Pictures/people_tags.csv")
#' }
readPeopleTags <- function(path, files = NULL) {
  if (is.null(path) || !file.exists(path)) {
    tags <- empty_tags()
  } else {
    tags <- utils::read.csv(path, colClasses = "character", na.strings = "",
                            fileEncoding = "UTF-8", check.names = FALSE)
    tags <- tibble::as_tibble(tags)
    if (!"status" %in% names(tags)) tags$status <- "yes"
    if (!"source" %in% names(tags)) tags$source <- NA_character_
    if (!"note" %in% names(tags)) tags$note <- NA_character_
    tags$status[is.na(tags$status)] <- "yes"
  }
  check_tags(tags)
  if (!is.null(files)) tags <- tags[tags$file %in% basename(files), ]
  tags
}

#' Writes a table of people tags
#'
#' The file is written next to its target and then renamed over it, so an
#' interrupted write never leaves a half written file.
#'
#' @param tags A tag table, as from readPeopleTags
#' @param path The csv to write
#'
#' @return the path, invisibly
#' @export
#'
#' @examples
#' \dontrun{
#' writePeopleTags(tags, "~/Pictures/people_tags.csv")
#' }
writePeopleTags <- function(tags, path) {
  check_tags(tags)
  tags <- tags[order(tags$file, tags$person_id), ]
  write_csv_safely(tags, path)
}

#' Turns one person's tag on or off for a set of photos
#'
#' If every photo already has the person with this status, the tags are
#' removed. Otherwise every photo gets the person with this status: an existing
#' row with the other status is changed, and rows that already match are kept
#' as they are.
#'
#' @param tags A tag table, as from readPeopleTags
#' @param files File names of the photos
#' @param person_id The person
#' @param status "yes" (in the photo) or "no" (not this person)
#' @param source Recorded on new or changed rows
#'
#' @return the changed tag table
#' @export
#'
#' @examples
#' tags <- readPeopleTags(NULL)
#' tags <- togglePeopleTags(tags, c("a.jpg", "b.jpg"), "ann")
#' tags <- togglePeopleTags(tags, "b.jpg", "ann", status = "no")
togglePeopleTags <- function(tags, files, person_id, status = "yes", source = "user") {
  stopifnot(length(person_id) == 1, status %in% c("yes", "no"))
  files <- unique(basename(files))
  if (!length(files)) return(tags)
  this <- tags$person_id == person_id & tags$file %in% files
  matching <- this & tags$status == status
  if (all(files %in% tags$file[matching])) return(tags[!this, ])
  keep <- tags[!(this & !matching), ]
  add <- setdiff(files, tags$file[matching])
  new <- tibble::tibble(file = add, person_id = person_id, status = status,
                        source = source, note = NA_character_)
  dplyr::bind_rows(keep, new)
}

#' Merges the tags from one tagging session into a full tag table
#'
#' For each photo in files the session's tags replace the full table's, so tags
#' removed in the session are removed and a photo cleared in the session ends up
#' with no tags. Photos not in files keep their tags unchanged. The photos are
#' passed separately because a photo left without tags has no rows in the
#' session.
#'
#' @param all The full tag table
#' @param session The session's tag table
#' @param files File names of the photos in the session
#'
#' @return the merged tag table
#' @export
#'
#' @examples
#' all <- togglePeopleTags(readPeopleTags(NULL), c("a.jpg", "z.jpg"), "ann")
#' session <- togglePeopleTags(readPeopleTags(NULL), "b.jpg", "ann")
#' mergePeopleTags(all, session, c("a.jpg", "b.jpg"))
mergePeopleTags <- function(all, session, files) {
  check_tags(all)
  check_tags(session)
  files <- basename(files)
  outside <- setdiff(session$file, files)
  if (length(outside)) stop("The session has tags for photos it did not cover: ",
                            paste(utils::head(outside, 5), collapse = ", "))
  merged <- dplyr::bind_rows(all[!all$file %in% files, ], session)
  merged <- merged[order(merged$file, merged$person_id), ]
  check_tags(merged)
}

#' Reads a list of people
#'
#' @param path A csv with columns person_id and name, and optionally relation
#'   and any others. A missing file gives an empty list.
#'
#' @return tibble with person_id, name, relation and any other columns
#' @export
#'
#' @examples
#' \dontrun{
#' people <- readPeopleList("~/Pictures/people.csv")
#' }
readPeopleList <- function(path) {
  if (!file.exists(path)) {
    return(tibble::tibble(person_id = character(), name = character(), relation = character()))
  }
  people <- tibble::as_tibble(utils::read.csv(path, colClasses = "character", na.strings = "",
                                              fileEncoding = "UTF-8", check.names = FALSE))
  missing <- setdiff(c("person_id", "name"), names(people))
  if (length(missing)) stop("People list is missing: ", paste(missing, collapse = ", "))
  if (!"relation" %in% names(people)) people$relation <- NA_character_
  if (anyNA(people$person_id) || anyDuplicated(people$person_id)) {
    stop("Every person needs a unique person_id")
  }
  people
}

#' Adds a person to a list of people
#'
#' The id is made from the name (lower case, letters and digits joined by _)
#' and made unique with a number if needed.
#'
#' @param people A people list, as from readPeopleList
#' @param name The name to show
#' @param relation Optional, for example "friend"
#'
#' @return the people list with the new person last
#' @export
#'
#' @examples
#' people <- addPerson(readPeopleList(tempfile()), "Ann Example", "friend")
addPerson <- function(people, name, relation = NA_character_) {
  name <- trimws(name)
  if (!nzchar(name)) stop("A name is needed")
  # transliteration differs by system (macOS turns an accented e into "e), so
  # drop the accent marks it leaves behind
  base <- tolower(iconv(name, from = "UTF-8", to = "ASCII//TRANSLIT"))
  base <- gsub("[\"'`^~]", "", base)
  base <- gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", base))
  if (!nzchar(base)) base <- "person"
  id <- base
  k <- 2
  while (id %in% people$person_id) {
    id <- paste0(base, "_", k)
    k <- k + 1
  }
  dplyr::bind_rows(people, tibble::tibble(person_id = id, name = name, relation = relation))
}
