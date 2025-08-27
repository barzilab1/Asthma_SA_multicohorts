# library(dplyr)
# library(readr)
# library(data.table)
# source("configurations/path_config.R")
# source("data organization/data_utility_fun.R")


get_physical_health <- function(files_list){
  
  datasets_list = list()

  ############################################################
  # Medical History [Parent]
  ############################################################
  if("ph_p_mhx" %in% files_list){
    mhx <- read_csv(file.path(abcd_core_physical_health_path, "ph_p_mhx.csv"), 
                    col_types = cols(.default = "n", "src_subject_id" = "c", "eventname" = "c"))
    
    cols_to_adjust = grep("_l$", colnames(mhx), value = T)
    mhx <- Reduce(coalesce_2var, cols_to_adjust, mhx)
    
    mhx = mhx %>% rename(asthma_doctor = medhx_2a_br)
    mhx = mhx %>% 
      select(matches("src|event|doctor"))
    
    datasets_list[["ph_p_mhx"]] = mhx
  }

  
  ############################################################
  # Youth Risk Behavior Survey Physical Activity [Youth]
  ############################################################
  if("ph_y_yrb" %in% files_list){
    yrb <- read_csv(file.path(abcd_core_physical_health_path, "ph_y_yrb.csv"))
    yrb <- yrb %>% select(-matches("admin"))
    
    yrb <- yrb %>% mutate(physical_activity_5ds = case_when(physical_activity1_y >= 5 ~ 1, physical_activity1_y < 5 ~ 0, TRUE ~ NA_real_))
    datasets_list[["ph_y_yrb"]] = yrb
  }
  
  ############################################################
  ############################################################
  
  # check that all files were loaded
  if(length(files_list) != length(datasets_list)){
    missing_files = setdiff(files_list, names(datasets_list) )
    print(paste0("The following files weren't loaded: ", paste(missing_files, collapse = " ; ")))
  }
  
  # combine data
  combined_dataframe <- Reduce(\(x, y) merge(x, y, all = T), datasets_list)
  
  # write_csv(combined_dataframe, "data/physical_health.csv", na = "")
  # return("data/physical_health.csv")
  return(combined_dataframe)

}
