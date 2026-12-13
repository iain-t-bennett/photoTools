#' Append an existing exif data set with files that have been updated/added
#'
#' @param files_to_read A vector of files to read
#' @param existing_exif A tibble containing previously read exif data
#'
#' @return tibble of exif data for files_to_read, reusing existing_exif for
#' files that have not changed
#' @export
#'
#' @examples
#' \dontrun{
#' files <- pathtofiles("~/Pictures/library")
#' old_exif <- getExif(files)
#' # later, only read files that are new or changed
#' new_exif <- getNewExif(files_to_read = files, existing_exif = old_exif)
#' }
getNewExif <- function(files_to_read, existing_exif) {
  
  # get info on the files to read
  info.df <- tibble::tibble(
    SourceFile = files_to_read,
    PosixFileModifyDate = file.mtime(files_to_read),
    FileSize = file.size(files_to_read)
    )
  
  # find any existing exif data 
  valid_exif <- dplyr::inner_join(info.df, existing_exif, 
                                  by = c("SourceFile", "FileSize")) %>%
    dplyr::filter(substr(as.character(PosixFileModifyDate.x),1,19) == 
                  substr(as.character(PosixFileModifyDate.y),1,19)) %>%
    dplyr::select(-PosixFileModifyDate.x) %>%
    dplyr::rename(PosixFileModifyDate = PosixFileModifyDate.y)
  
  # add any new data needed
  needed_files <- files_to_read[which(!files_to_read  %in% valid_exif$SourceFile)]
  
  needed_exif <- getExif(needed_files)
  
  # combine and return
  exif_data <- dplyr::bind_rows(valid_exif, needed_exif)
  
  return(exif_data)
}