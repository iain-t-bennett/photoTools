#' Compare source directories with their backups
#'
#' Files are matched by relative path and size. Nothing is changed.
#'
#' Stops if a directory and its parent are both missing, as this usually means
#' a drive is not connected. If only the directory itself is missing it is
#' treated as empty, for example a folder for a new year.
#'
#' @param sources A vector of directories to back up
#' @param targets A vector of backup directories, one for each source
#'
#' @return tibble with one row per file. Action is one of
#' \itemize{
#'   \item "none": backed up
#'   \item "copy": not in the backup
#'   \item "recopy": the backup is smaller than the source, so may be incomplete
#'   \item "conflict": the backup is larger than the source
#'   \item "target only": not in the source
#' }
#' @export
#'
#' @examples
#' \dontrun{
#' status <- backupStatus(sources = "~/Pictures/2026",
#'                        targets = "/Volumes/Backup/Pictures/2026")
#' dplyr::count(status, Action)
#' }
backupStatus <- function(sources, targets){
  
  assertthat::assert_that(
    length(sources) == length(targets),
    msg = "sources and targets must be the same length"
  )
  
  all_dirs <- c(sources, targets)
  unavailable <- all_dirs[!dir.exists(all_dirs) & !dir.exists(dirname(all_dirs))]
  if (length(unavailable) > 0){
    stop("Directory not found (is the drive connected?): ",
         paste(unavailable, collapse = ", "))
  }
  
  list_sizes <- function(path){
    files <- list.files(path, recursive = TRUE)
    tibble::tibble(FileName = files, Size = file.size(file.path(path, files)))
  }
  
  compare_dirs <- function(source, target){
    dplyr::full_join(list_sizes(source), list_sizes(target),
                     by = "FileName", suffix = c("Source", "Target")) %>%
      dplyr::transmute(
        SourceDir = source,
        TargetDir = target,
        FileName,
        SizeSource,
        SizeTarget,
        Action = dplyr::case_when(
          is.na(SizeSource) ~ "target only",
          is.na(SizeTarget) ~ "copy",
          SizeTarget < SizeSource ~ "recopy",
          SizeTarget > SizeSource ~ "conflict",
          TRUE ~ "none"
        )
      )
  }
  
  dplyr::bind_rows(Map(compare_dirs, sources, targets))
}

#' Back up files that are missing or incomplete
#'
#' Copies the files marked "copy" or "recopy" by \code{backupStatus}. Files
#' marked "conflict" or "target only" are never changed. Each file is copied
#' under a temporary name and only renamed once its size has been checked, so
#' an interrupted copy does not look like a finished one.
#'
#' A missing TargetDir is only created if its parent exists, the same rule as
#' \code{backupStatus}. So if a drive is disconnected during the backup, the
#' remaining files fail rather than being written to a new folder elsewhere.
#'
#' @param status A tibble from \code{backupStatus}
#'
#' @return the rows of status that needed copying, with a logical column Copied
#' @export
#'
#' @examples
#' \dontrun{
#' status <- backupStatus("~/Pictures/2026", "/Volumes/Backup/Pictures/2026")
#' result <- backupFiles(status)
#' }
backupFiles <- function(status){
  
  to_copy <- dplyr::filter(status, Action %in% c("copy", "recopy"))
  
  copy_one <- function(from, to, target_dir){
    partial <- paste0(to, ".partial")
    on.exit(unlink(partial))
    
    target_ok <- dir.exists(target_dir) ||
      (dir.exists(dirname(target_dir)) && dir.create(target_dir))
    
    ok <- target_ok &&
      (dir.exists(dirname(to)) || 
         dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)) &&
      file.copy(from, partial, overwrite = TRUE) &&
      isTRUE(file.size(partial) == file.size(from)) &&
      file.rename(partial, to)
    
    cat(to, "-", ok, "\n")
    ok
  }
  
  to_copy$Copied <- vapply(seq_len(nrow(to_copy)), function(i){
    copy_one(from = file.path(to_copy$SourceDir[i], to_copy$FileName[i]),
             to = file.path(to_copy$TargetDir[i], to_copy$FileName[i]),
             target_dir = to_copy$TargetDir[i])
  }, logical(1))
  
  if (any(!to_copy$Copied)){
    warning(sum(!to_copy$Copied), " file(s) could not be backed up")
  }
  
  to_copy
}
