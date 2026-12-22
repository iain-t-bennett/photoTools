#' Extracts the preview images that cameras embed in photos
#'
#' Uses the largest embedded image ExifTool finds (PreviewImage, else
#' ThumbnailImage), so no image package is needed. Phones often embed only a
#' small thumbnail of about 160 pixels. The photos themselves are only read.
#' Previews already in thumb_dir are kept.
#'
#' @param paths Paths of the photos. File names must be unique.
#' @param thumb_dir Folder for the previews, created if needed
#'
#' @return tibble with SourceFile, file (the file name), thumb (path of the
#'   preview, NA if none), orientation (the photo's EXIF orientation, 1 if not
#'   set: previews are stored unrotated), taken (DateTimeOriginal, else
#'   CreateDate, as text) and type (FileType)
#' @export
#'
#' @examples
#' \dontrun{
#' thumbs <- extractThumbs(pathtofiles("~/Pictures/import"), tempfile("thumbs"))
#' }
extractThumbs <- function(paths, thumb_dir) {
  if (anyDuplicated(basename(paths))) stop("File names must be unique")
  dir.create(thumb_dir, recursive = TRUE, showWarnings = FALSE)
  thumb_dir <- normalizePath(thumb_dir)
  out <- tibble::tibble(SourceFile = paths, file = basename(paths),
                        thumb = file.path(thumb_dir, paste0(sub("\\.([^.]*)$", "_\\1", basename(paths)), ".jpg")))
  if (!length(paths)) {
    return(dplyr::mutate(out, orientation = integer(), taken = character(), type = character()))
  }

  # the larger preview first, then the thumbnail for photos still without one;
  # one call per 200 files keeps the command line short
  pattern <- file.path(thumb_dir, "%f_%e.jpg")
  for (tag in c("-PreviewImage", "-ThumbnailImage")) {
    todo <- paths[!file.exists(out$thumb)]
    for (chunk in split(todo, ceiling(seq_along(todo) / 200))) {
      suppressWarnings(exifr::exiftool_call(shQuote(c("-q", "-q", "-b", tag, "-w", pattern)), chunk,
                                            intern = TRUE, quiet = TRUE))
    }
  }
  out$thumb[!file.exists(out$thumb)] <- NA_character_

  info <- exifr::read_exif(paths, tags = c("FileType", "Orientation", "DateTimeOriginal", "CreateDate"),
                           quiet = TRUE)
  for (col in c("FileType", "Orientation", "DateTimeOriginal", "CreateDate")) {
    if (!col %in% names(info)) info[[col]] <- NA
  }
  info <- info[match(paths, info$SourceFile), ]
  out$orientation <- as.integer(info$Orientation)
  out$orientation[is.na(out$orientation)] <- 1L
  out$taken <- dplyr::coalesce(as.character(info$DateTimeOriginal), as.character(info$CreateDate))
  out$type <- as.character(info$FileType)
  out
}
