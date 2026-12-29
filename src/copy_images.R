#' @title Copy workflow images for the bookdown
#'
#' @description
#' Copies files into a bookdown image folder, overwriting previous versions, and
#' returns the paths of the copies so that {targets} can track them
#' (`format = "file"`).
#'
#' @param from character vector of file paths to copy
#' @param to_dir folder to copy the files to
#'
#' @returns character vector of the paths of the copied files. Stops if there are
#' no files to copy, or if a file could not be copied.
#'
#'
copy_images <- function(from, to_dir) {

  if (length(from) == 0) {
    stop("There are no files to copy to ", to_dir, ".", call. = FALSE)
  }

  copied <- file.copy(from = from, to = to_dir, overwrite = TRUE)
  if (any(!copied)) {
    stop("Could not copy to ", to_dir, ": ",
         paste(basename(from)[!copied], collapse = ", "), call. = FALSE)
  }

  file.path(to_dir, basename(from))

}
