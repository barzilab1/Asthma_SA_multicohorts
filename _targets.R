# Created by use_targets().
# Follow the comments below to fill in this target script.
# Then follow the manual to check and run the pipeline:
#   https://books.ropensci.org/targets/walkthrough.html#inspect-the-pipeline

# Load packages required to define the pipeline:
library(targets)
# library(tarchetypes) # Load other packages as needed.

# TODO: Note/no task - it's redundant to list all of the individual tidyverse packages (you can just make a single call to tidyverse)
# tidyerse includes dplyr, purrr, readr, stringr, lubridate, and others
# Set target options:
tar_option_set(
  # packages that your targets need to run
  packages = c("tidyverse", "readxl",
               "arrow", #"missForest",
               "janitor",
               "cdcanthro", "data.table"), 
  format = "feather" # default format, unless specifically specified in targets 
  #
  # For distributed computing in tar_make(), supply a {crew} controller
  # as discussed at https://books.ropensci.org/targets/crew.html.
  # Choose a controller that suits your needs. For example, the following
  # sets a controller with 2 workers which will run as local R processes:
  #
  # , controller = crew::crew_controller_local(workers = 6)
  #
  
)


# Run the R scripts in the R/ folder with your custom functions:
tar_source("configurations")
tar_source("data organization")


# Replace the target list below with your own:
list(
  # load data
  tar_target(demographics_data, get_demographics(), format = "rds"),
  tar_target(abcd_general_data, get_abcd_general()),
  tar_target(merged_demographics_general_data, merge_demographics_general(demographics_data, abcd_general_data) ),
  
  tar_target(mental_health_data, get_mental_health(mental_health_tables)),
  tar_target(ksads_y_data, get_ksads_y(ksad_tables)),
  tar_target(suicide_y_data, get_suicide_y(ksad_tables)),
  tar_target(physical_health_data, get_physical_health(physical_health_tables)),
  
  # merge 
  tar_target(merged_data,
               merge_all_data(tp_include = tp_include
                              , merged_demographics_general_data 
                              , mental_health_data
                              , ksads_y_data
                              , suicide_y_data
                              , physical_health_data
               ),
             format = "file"),
  
  
  tar_target(wide_data, get_wide_data(merged_data), format = "file")
  
  # add genetics
  # tar_target(genetics, add_genetics_scores(genetics_list, merged_data, wide_data))
)
