# library(dplyr)
# library(readr)
# source("configurations/path_config.R")

get_calculated_scores <- function(calculated_scores, merged_demogrphics_general_data){
  
  datasets_list = list()

  ############################################################
  # Allostatic Load
  ############################################################
  if("AL" %in% calculated_scores){
    al_set <- read_csv(allostatic_load_files_path) %>%
      rename(sex = Sex,
             src_subject_id = ID,
             interview_age = Age,
             al_general = bifactor_general )
    
    al_set = merge(merged_demogrphics_general_data, al_set, all.x = T)
    
    datasets_list[["AL"]] = al_set
  }
  
  
  ############################################################
  # Exposome [Tyler]
  ############################################################
  if("exposome" %in% calculated_scores){
     exposome_set <- read_csv(file.path(e_factor_files_path, "ABCD_Exposome_bifactor_scores_16March2021.csv")) %>%
      mutate(ID = paste0("NDAR_", ID)) %>% # data at 1y FU
      select(src_subject_id = ID, exposome_score_1y = Adversity_General_Factor, everything())

    datasets_list[["exposome"]] = exposome_set
  }
  
  
  ############################################################
  ############################################################
  
  # check that all files were loaded
  if(length(calculated_scores) != length(datasets_list)){
    missing_files = setdiff(calculated_scores, names(datasets_list) )
    print(paste0("The following files weren't loaded: ", paste(missing_files, collapse = " ; ")))
  }
  
  # combine data
  combined_dataframe <- Reduce(\(x, y) merge(x, y, all = T), datasets_list)
  
  return(combined_dataframe)
}


add_genetics_scores <- function(genetics_list, long_data_path, wide_data_path){
  
  if(0 == length(genetics_list)){
    return()
  }
  
  genetics <- read_csv(abcd_genetics_file)
  data_long = read_csv(long_data_path)
  data_wide = read_csv(wide_data_path)
  
  genetics = genetics %>% select(matches(paste0(c(genetics_list, "src|genetic"), collapse = "|")))
  
  data_long = merge(data_long, genetics, all.x = T)
  data_wide = merge(data_wide, genetics, all.x = T)
  
  write_csv(data_long, file = "data/data_long.csv", na = "")  
  write_csv(data_wide, file = "data/data_wide.csv", na = "")  
  
  # return(genetics)
  
}
  

