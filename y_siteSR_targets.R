# Grab files from siteSR for bookdown -----------------------------

# This {targets} group pulls information from the siteSR workflow to use in the 
# Bookdown. If the configuration setting `update_bookown` is set to FALSE, this 
# list will be empty.

# check to see if bookdown should be updated, 
# otherwise these targets are not needed
if (config::get(config = general_config)$update_bookdown) {
  
  y_siteSR_list <- list(
    
    # Grab location of the local {targets} siteSR pipeline OR error if
    # the location doesn't exist yet
    tar_target(
      name = config_siteSR_directory,
      command = if(dir.exists(lakeSR_config$siteSR_repo_directory)) {
        lakeSR_config$siteSR_repo_directory
      } else {
        #Throw an error if the pipeline does not exist
        stop("The siteSR pipeline is not at the location specified in the
             config.yml file. Check the location specified as `siteSR_repo_directory`
             in the config.yml file and rerun the pipeline.")
      },
      cue = tar_cue("always")
    ), 
    
    # spatial data for the site-grouping examples in the bookdown (made in the 
    # siteSR workflow, target `c_crosswalk_examples`, only created if the siteSR 
    # workflow was run with `run_GEE: TRUE`)
    tar_file_read(
      name = c_crosswalk_examples_Drive_id,
      command = latest_siteSR_id_file(config_siteSR_directory, 
                                      "c_siteSR_stack/out/crosswalk_examples_drive_id"),
      read = read_csv(!!.x),
      cue = tar_cue("always")
    ),
    
    tar_target(
      name = c_crosswalk_examples,
      command = {
        most_recent <- c_crosswalk_examples_Drive_id %>% 
          arrange(desc(name)) %>% 
          slice(1)
        retrieve_target(target = "c_crosswalk_examples",
                        id_df = most_recent, 
                        local_folder = "y_siteSR_targets/out/", 
                        google_email = lakeSR_config$google_email,
                        version_date = str_sub(most_recent$name, -14 , -5),
                        file_type = ".rds")
      },
      packages = c("tidyverse", "googledrive"),
      cue = tar_cue("always")
    ),
    
    # Lines are commented out to pull the patched site data instead of the data 
    # stored in drive due to a HUC8 naming issue from the NHD that created NAs
    # in the flag_HUC8 column -- see issue #
    #
    # The siteSR site information file travels with the siteSR data: it is made
    # in siteSR's -d- group (`d_site_info`), sent to Drive with the final siteSR
    # files, and its Drive id is listed in the -d- group feather-file id file. 
    # Once the siteSR run that adds the file to that id file is complete, these 
    # targets can replace the patched-file read below.
    
    # tar_file_read(
    #   name = d_site_info_Drive_id,
    #   command = latest_siteSR_id_file(config_siteSR_directory, 
    #                                   "d_qa_stack/out/siteSR_Landsat_QA_feather_files_drive_ids"),
    #   read = read_csv(!!.x),
    #   cue = tar_cue("always")
    # ),
    
    # tar_target(
    #   name = d_site_info,
    #   command = {
    #     # get the site info file from the list
    #     most_recent <- d_site_info_Drive_id %>% 
    #       filter(grepl("^siteSR_site_information_v", name)) %>% 
    #       arrange(desc(name)) %>% 
    #       slice(1)
    #     retrieve_target(target = "siteSR_site_information",
    #                     id_df = most_recent, 
    #                     local_folder = "y_siteSR_targets/out/", 
    #                     google_email = lakeSR_config$google_email,
    #                     version_date = str_sub(most_recent$name, -14 , -5),
    #                     file_type = ".csv",
    #                     # keep identifiers as characters (leading zeros)
    #                     col_types = cols(.default = col_guess(),
    #                                      org_id = col_character(),
    #                                      loc_id = col_character(),
    #                                      site_tp_cd = col_character(),
    #                                      HUCEightDigitCode = col_character(),
    #                                      assigned_HUC = col_character(),
    #                                      huc2 = col_character(),
    #                                      wb_nhd_id = col_character(),
    #                                      wb_gnis_id = col_character(),
    #                                      fl_nhd_id = col_character(),
    #                                      fl_gnis_id = col_character()))
    #   },
    #   packages = c("tidyverse", "googledrive"),
    #   cue = tar_cue("always")
    # ),
   
    # Instead, we read the updated file directly from the siteSR repository
    # object) so that the bookdown describes the published file, which includes
    # the HUC8 patch (`d_site_info_patch.Rmd` in siteSR: empty-string
    # `HUCEightDigitCode` set to NA, `flag_HUC8` recalculated).
    tar_file_read(
      name = d_site_info,
      command = {
        file.path(config_siteSR_directory,
          "d_qa_stack/out/siteSR_site_information_v2026-10-29_patched.csv")
      },
      read = read_csv(!!.x,
                      col_types = cols(.default = col_guess(),
                                       org_id = col_character(),
                                       loc_id = col_character(),
                                       site_tp_cd = col_character(),
                                       HUCEightDigitCode = col_character(),
                                       assigned_HUC = col_character(),
                                       wb_nhd_id = col_character(),
                                       wb_gnis_id = col_character(),
                                       fl_nhd_id = col_character(),
                                       fl_gnis_id = col_character()),
                      # write_csv() writes NA as "NA"; empty strings are real values 
                      na = "NA"),
      packages = "tidyverse",
      cue = tar_cue("always")
    )
    
  )
  
} else { # return an empty -y- list
  
  y_siteSR_list <- list(
    NULL
  )
  
}
