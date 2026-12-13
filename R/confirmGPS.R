# helpers for confirming GPS stamps that came with the photo
# used by shnyExifFixGPSLocal

# TRUE for files that already have usable coordinates
# a latitude of 0 is treated as missing

hasGPS <- function(exif_data){
  !is.na(exif_data$GPSLatitude) & 
    !is.na(exif_data$GPSLongitude) & 
    exif_data$GPSLatitude != 0
}

# moves files to target_path with their GPS stamps unchanged
# names are appended with G for original GPS
# a file that can not be moved does not stop the others
# returns a tibble of SourceFile, Target and Error (NA if moved)

confirmGPS <- function(exif_data, target_path){
  
  new_names <- gsub(".", "_G.", exif_data$FileName, fixed = TRUE)
  
  errors <- vapply(seq_len(nrow(exif_data)), function(i){
    old_exif <- dplyr::slice(exif_data, i)
    new_exif <- dplyr::mutate(old_exif, 
                              Directory = target_path, 
                              FileName = new_names[i])
    tryCatch({
      modifyExif(original_exif = old_exif, new_exif = new_exif)
      NA_character_
    }, error = function(e) conditionMessage(e))
  }, character(1))
  
  tibble::tibble(SourceFile = exif_data$SourceFile,
                 Target = file.path(target_path, new_names),
                 Error = errors)
}
