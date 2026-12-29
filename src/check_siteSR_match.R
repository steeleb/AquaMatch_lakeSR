#' @title Check that the siteSR files used in the bookdown are from the same run
#'
#' @description
#' The bookdown uses two siteSR files that are listed in separate Drive id files:
#' the site-grouping examples (`c_crosswalk_examples`) and the site information
#' file (`d_site_info`). If only one of them was updated, the numbers in the
#' bookdown would describe two different sets of sites. This compares the number
#' of RS-visible sites and extraction sites in each, and stops if they differ.
#'
#' @param crosswalk_examples list; siteSR target `c_crosswalk_examples`, with the
#' element `summary` (containing `n_sites` and `n_extraction`)
#' @param site_info data frame; the siteSR site information file, with the
#' columns `flag_RS_visible` and `extraction_siteSR_id`
#'
#' @returns TRUE if the files match. Stops with an error if they do not.
#'
#'
check_siteSR_match <- function(crosswalk_examples, site_info) {

  visible <- site_info[site_info$flag_RS_visible == 1, ]
  info <- c(nrow(visible), length(unique(visible$extraction_siteSR_id)))
  examples <- c(crosswalk_examples$summary$n_sites,
                crosswalk_examples$summary$n_extraction)

  if (!isTRUE(all.equal(info, examples))) {
    stop("The siteSR site information file and site-grouping examples are from ",
         "different siteSR runs: the site information file has ", info[1],
         " RS-visible sites and ", info[2], " extraction sites, and the examples ",
         "have ", examples[1], " and ", examples[2], ". Check that the siteSR ",
         "repository is up to date and that both files were sent to Drive for ",
         "the latest run.",
         call. = FALSE)
  }

  TRUE

}
