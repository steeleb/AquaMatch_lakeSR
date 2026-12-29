# Render bookdown -----------------------------

# check to see if rendering bookdown
if (config::get(config = general_config)$update_bookdown) {
  
  z_render_bookdown <- list(
    # track files for changes
    tar_file(name = index,
             command = "bookdown/index.Rmd"),
    tar_file(name = background,
             command = "bookdown/01-Background.Rmd"),
    tar_file(name = locations,
             command = "bookdown/02-Data_Acquisition_Locations.Rmd"),
    tar_file(name = settings,
             command = "bookdown/03-Acquisition_Software_Settings.Rmd"), 
    tar_file(name = landsat_background,
             command = "bookdown/04-Landsat_C2_SRST.Rmd"),
    tar_file(name = srst_pull,
             command = "bookdown/05-lakeSR_LS_C2_SRST.Rmd"),
    tar_file(name = post_hoc_qa,
             command = "bookdown/06-post_hoc_qa.Rmd"),
    tar_file(name = handoffs,
             command = "bookdown/07-intermission_handoffs.Rmd"),
    tar_file(name = refs,
             command = "bookdown/z-Refs.Rmd"),
    
    # knitr::include_graphics() is not working in the context of targets and the
    # bookdown, so the next few targets manually move images created in the 
    # workflow to reference in the bookdown. The copies are tracked as files, so
    # that the bookdown is rendered again when an image changes.
    tar_target(
      name = move_lakeSR_drop_images,
      command = {
        # the figures are made with the lakeSR files
        d_lakeSR_files
        # Define source and destination directories
        source_dir <- "d_qa_filter_sort/out/"
        lake_dir <- "bookdown/images/lakeSR/"
        dir.create(lake_dir, recursive = T, showWarnings = FALSE)
        # Get list of files to copy
        files_to_copy <- list.files(source_dir, pattern = "\\.png$", full.names = TRUE)
        # Copy files
        copy_images(files_to_copy, lake_dir)
      },
      format = "file",
      cue = tar_cue("always")
    ),
    
    tar_target(
      name = move_siteSR_drop_images,
      command = {
        # Define source and destination directories
        # the siteSR QA files are in a folder for each `qa_version`; use the same
        # version as the site information file (`d_site_info`)
        siteSR_version <- d_site_info_Drive_id %>% 
          filter(grepl("^siteSR_site_information_v", name)) %>% 
          pull(name) %>% 
          str_sub(-14, -5) %>% 
          max()
        source_dir <- file.path(config_siteSR_directory, "d_qa_stack/qa", siteSR_version)
        site_dir <- "bookdown/images/siteSR/"
        dir.create(site_dir, recursive = TRUE, showWarnings = FALSE)
        # Get list of files to copy: the QA summary charts (.png) and the record
        # counts behind them (.csv: `*_drop_summary.csv`, `*_published_rows.csv`),
        # which the siteSR captions in bookdown/06-post_hoc_qa.Rmd cite
        files_to_copy <- list.files(source_dir, pattern = "\\.(png|csv)$", full.names = TRUE)
        # Copy files
        copy_images(files_to_copy, site_dir)
      },
      format = "file",
      packages = "tidyverse",
      cue = tar_cue("always")
    ),
    
    tar_target(
      name = move_gardner_DSWE1_images,
      command = {
        # the figures are made by these targets
        e_calculate_gardner_LS5_to_LS7
        e_calculate_gardner_LS8_to_LS7
        e_calculate_gardner_LS7_to_LS8
        # Define source and destination directories
        source_dir <- "e_calculate_handoffs/gardner/"
        handoff_dir <- "bookdown/images/gardner/handoffs/"
        resid_dir <- "bookdown/images/gardner/residuals/"
        dir.create(handoff_dir, recursive = T, showWarnings = FALSE)
        dir.create(resid_dir, recursive = T, showWarnings = FALSE)
        # Get list of files to copy
        handoff_to_copy <- list.files(source_dir, full.names = TRUE) %>% 
          .[grepl("DSWE1_", .)] %>% 
          .[grepl("handoff.jpg", .)]
        resid_to_copy <- list.files(source_dir, full.names = TRUE) %>% 
          .[grepl("DSWE1_", .)] %>% 
          .[grepl("residual", .)] 
        # Copy files
        c(copy_images(handoff_to_copy, handoff_dir),
          copy_images(resid_to_copy, resid_dir))
      },
      format = "file",
      cue = tar_cue("always")
    ),
    
    tar_target(
      name = move_roy_dem_DSWE1_images,
      command = {
        # the figures are made by these targets
        e_Roy_LS5_to_LS7_DSWE1_handoff
        e_Roy_LS8_to_LS7_DSWE1_handoff
        e_Roy_LS7_to_LS8_DSWE1_handoff
        # Define source and destination directories
        source_dir <- "e_calculate_handoffs/roy/"
        handoff_dir <- "bookdown/images/roy/handoffs/"
        resid_dir <- "bookdown/images/roy/residuals/"
        dir.create(handoff_dir, recursive = T, showWarnings = FALSE)
        dir.create(resid_dir, recursive = T, showWarnings = FALSE)
        # Get list of files to copy
        handoff_to_copy <- list.files(source_dir, full.names = TRUE) %>% 
          .[grepl("DSWE1_", .)] %>% 
          .[grepl("handoff.jpg", .)]
        resid_to_copy <- list.files(source_dir, full.names = TRUE) %>% 
          .[grepl("DSWE1_", .)] %>% 
          .[grepl("residual", .)] %>% 
          .[grepl("deming", .)]
        # Copy files
        c(copy_images(handoff_to_copy, handoff_dir),
          copy_images(resid_to_copy, resid_dir))
      },
      format = "file",
      cue = tar_cue("always")
    ),
    
    # render bookdown, add req's of the above files in command prompt 
    tar_target(name = render_bookdown,
               command = {
                 # needed for row drop figs (made with the lakeSR files)
                 move_siteSR_drop_images
                 move_lakeSR_drop_images
                 # needed for the siteSR site information (locations chapter)
                 d_site_info
                 # needed for site-grouping examples
                 c_crosswalk_examples
                 # stops if these two siteSR files are from different runs
                 y_check_siteSR_match
                 # needed for dense-record handoff example
                 d_lakeSR_files
                 d_qa_version_identifier
                 # needed for correction figs
                 e_calculate_gardner_LS5_to_LS7
                 e_calculate_gardner_LS8_to_LS7
                 e_calculate_gardner_LS7_to_LS8
                 e_Roy_LS5_to_LS7_DSWE1_handoff
                 e_Roy_LS8_to_LS7_DSWE1_handoff
                 e_Roy_LS7_to_LS8_DSWE1_handoff 
                 e_Roy_LS5_to_LS7_DSWE1a_handoff
                 e_Roy_LS8_to_LS7_DSWE1a_handoff
                 e_Roy_LS7_to_LS8_DSWE1a_handoff 
                 # needed for the Landsat 8 and 9 comparison
                 e_Roy_LS9_to_LS8_DSWE1_handoff
                 e_LS89_DSWE1_matches
                 # needed for the number of Landsat 4 and 5 matches
                 e_LS45_DSWE1_matches
                 move_gardner_DSWE1_images
                 move_roy_dem_DSWE1_images
                 # list chapters
                 index
                 background
                 locations
                 settings
                 landsat_background
                 srst_pull
                 post_hoc_qa
                 handoffs
                 refs
                 render_book(input = "bookdown/",
                             params = list(
                               poi = a_poi_with_flags,
                               locs_run_date = d_gee_version_identifier,
                               crosswalk_examples = c_crosswalk_examples,
                               LS5_for57 = e_LS5_forLS57corr_quantiles,
                               LS7_for57 = e_LS7_forLS57corr_quantiles,
                               LS7_for78 = e_LS7_forLS78corr_quantiles,
                               LS8_for78 = e_LS8_forLS78corr_quantiles,
                               LS57_match = e_LS57_DSWE1_matches,
                               LS78_match = e_LS78_DSWE1_matches,
                               coefficients = e_collated_handoffs
                             ))
               },
               packages = c("tidyverse", "bookdown", "sf", "tigris",
                            "tmap", "googledrive", "arrow", "kableExtra", "cowplot",
                            "ggthemes", "USA.state.boundaries"),
               deployment = "main")
  )
  
} else {
  
  z_render_bookdown <- list(
    NULL
  )
  
}
