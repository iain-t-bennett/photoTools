
#' Helper function that converts a vector of paths to a vector of files in those directories
#'
#' Stops if any directory is missing, for example when a drive is not connected.
#'
#' @param paths_to_read a vector of directories
#'
#' @return a vector of files in the given paths
#' @export
#'
#' @examples
#' \dontrun{
#' files <- pathtofiles(c("~/Pictures/import", "~/Pictures/video"))
#' }
pathtofiles <- function(paths_to_read){
  missing_paths <- paths_to_read[!dir.exists(paths_to_read)]
  if (length(missing_paths) > 0){
    stop("Directory not found (is the drive connected?): ",
         paste(missing_paths, collapse = ", "))
  }
  
  # get the list of files to consider
  files_list <- list()
  for (i in 1:length(paths_to_read)){
    files_list[[i]] = list.files(paths_to_read[i], recursive = TRUE, full.names = TRUE)  
  }
  files_to_read <- unlist(files_list)
  return(files_to_read)
}