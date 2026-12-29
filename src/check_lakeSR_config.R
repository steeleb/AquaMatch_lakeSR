#' @title Check the general configuration settings
#'
#' @description
#' Stops with an informative message if the general configuration settings in
#' `config.yml` are missing, retired, or combined in a way that would produce
#' inconsistent data. This is run when the pipeline is defined (in
#' `_targets.R`), so problems are caught before any target runs. It also checks
#' that the version settings are dates, and that there is a Drive id file in this
#' repository for each version that would be downloaded.
#'
#' @param cfg list; the general configuration settings, from `config::get()`.
#'
#' @returns `cfg`, invisibly. Stops with an error if a check fails.
#'
#'
check_lakeSR_config <- function(cfg) {

  # all on/off settings must be TRUE or FALSE
  switches <- c("calculate_centers", "run_GEE", "run_QA", "share_to_Drive",
                "update_bookdown")
  is_set <- vapply(switches,
                   function(s) isTRUE(cfg[[s]]) || isFALSE(cfg[[s]]),
                   logical(1))
  if (any(!is_set)) {
    stop("These settings in `config.yml` must be TRUE or FALSE: ",
         paste0("`", switches[!is_set], "`", collapse = ", "),
         call. = FALSE)
  }

  # version labels must be dates
  versions <- c("centers_version", "collated_version", "qa_version")
  is_date <- vapply(versions,
                    function(v) is.character(cfg[[v]]) && length(cfg[[v]]) == 1 &&
                      grepl("^\\d{4}-\\d{2}-\\d{2}$", cfg[[v]]),
                    logical(1))
  # `collated_version` is not used (and can be left out) if GEE is re-run
  is_date["collated_version"] <- is_date["collated_version"] || isTRUE(cfg$run_GEE)
  if (any(!is_date)) {
    stop("These settings in `config.yml` must be dates formatted YYYY-MM-DD: ",
         paste0("`", versions[!is_date], "`", collapse = ", "),
         ". If `run_QA` is TRUE, `qa_version` is the label of the QA'd files ",
         "you are creating.",
         call. = FALSE)
  }

  # new centers change every `lakeSR_id`, so the Landsat data must be
  # re-acquired
  if (cfg$calculate_centers && !cfg$run_GEE) {
    stop("To re-calculate centers for lakeSR, `run_GEE` must be TRUE in ",
         "`config.yml` (new centers change every `lakeSR_id`, so the Landsat ",
         "data must be re-acquired).",
         call. = FALSE)
  }

  # new Landsat data must be QA'd locally, otherwise the published QA'd data
  # (which do not match the new Landsat data) would be downloaded
  if (cfg$run_GEE && !cfg$run_QA) {
    stop("To re-run GEE for lakeSR, `run_QA` must be TRUE in `config.yml`, so ",
         "the new Landsat data are QA'd (otherwise the published QA'd data, ",
         "which do not match the new Landsat data, would be downloaded).",
         call. = FALSE)
  }

  # the bookdown uses figures made in the QA steps
  if (cfg$update_bookdown && !cfg$run_QA) {
    stop("To render the bookdown, `run_QA` must be TRUE in `config.yml` to ",
         "make the QA figures used in the bookdown.",
         call. = FALSE)
  }

  # published files are downloaded for the groups that are not run, using the
  # Drive id file for that version
  downloads <- list(
    list(use = !cfg$calculate_centers, setting = "centers_version",
         id_file = "a_Calculate_Centers/out/poi_flagged_drive_ids"),
    list(use = !cfg$run_GEE, setting = "collated_version",
         id_file = "b_pull_Landsat_SRST_poi/out/yml_drive_ids"),
    list(use = !cfg$run_GEE && cfg$run_QA, setting = "collated_version",
         id_file = "c_collate_Landsat_data/out/raw_collated_files_drive_ids"),
    list(use = !cfg$run_QA, setting = "qa_version",
         id_file = "d_qa_filter_sort/out/Landsat_metadata_export_drive_ids"),
    list(use = !cfg$run_QA, setting = "qa_version",
         id_file = "d_qa_filter_sort/out/Landsat_QA_feather_files_drive_ids")
  )
  for (d in downloads) {
    id_file <- paste0(d$id_file, "_v", cfg[[d$setting]], ".csv")
    if (d$use && !file.exists(id_file)) {
      stop("In this configuration, published files are downloaded from Drive ",
           "for `", d$setting, "` (", cfg[[d$setting]], "), but there is no ",
           "Drive id file for that version (", id_file, "). Check `", d$setting,
           "` in `config.yml`.",
           call. = FALSE)
    }
  }

  # with every setting FALSE, the pipeline only downloads published files and
  # recalculates the handoffs, both of which AquaMatchr provides
  if (!any(vapply(switches, function(s) cfg[[s]], logical(1)))) {
    message("All on/off settings in `config.yml` are FALSE: this pipeline ",
            "will only download the published lakeSR files and recalculate ",
            "the handoff coefficients. The AquaMatchr package ",
            "(https://github.com/AquaSat/AquaMatchr) provides both.")
  }

  invisible(cfg)

}
