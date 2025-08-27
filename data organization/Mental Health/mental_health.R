# library(dplyr)
# library(readr)
# library(janitor)
# source("configurations/path_config.R")


get_mental_health <- function(files_list){
  
  datasets_list = list()
  
  
  ############################################################
  # Cyberbullying [Youth]
  ############################################################
  if("mh_y_cbb" %in% files_list){
    cyber_bully <- read_csv(file.path(abcd_core_mental_health_path, "mh_y_cbb.csv"))
    cyber_bully[cyber_bully == 777 | cyber_bully == 999] = NA
    cyber_bully <- cyber_bully %>% select(matches("src|event|harm$"))
    
    
    datasets_list[["mh_y_cbb"]] = cyber_bully
  }
  
  
  ########################################################################
  # Peer Experiences Questionnaire [Youth]
  ########################################################################
  if("mh_y_peq" %in% files_list){
    peer_exp_y <- read_csv(file.path(abcd_core_mental_health_path, "mh_y_peq.csv"))
    peer_exp_y <- peer_exp_y %>% select(-matches("_(nm|nt|admin)$"))
    
    peer_exp_y <- peer_exp_y %>%
      mutate(
        bully_vic = peq_ss_relational_victim +peq_ss_reputation_victim +peq_ss_overt_victim,
        bully_aggs = peq_ss_relational_aggs+peq_ss_reputation_aggs+peq_ss_overt_aggression,
        
        # binary
        vic_90_q = quantile(bully_vic, probs = 0.9, na.rm = T),
        bully_vic_90_q = case_when(bully_vic > vic_90_q ~ 1, bully_vic <= vic_90_q ~ 0, TRUE ~ NA_real_),
        
        aggs_90_q = quantile(bully_aggs, probs = 0.9, na.rm = T),
        bully_aggs_90_q = case_when(bully_aggs > aggs_90_q ~ 1, bully_aggs <= aggs_90_q ~ 0, TRUE ~ NA_real_)
      )    
    
    peer_exp_y = peer_exp_y %>% select(matches("src|event|bully_"))
    
    datasets_list[["mh_y_peq"]] = peer_exp_y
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
  
  # write_csv(combined_dataframe, "data/mental_health.csv", na = "")
  # return("data/mental_health.csv")
  return(combined_dataframe)
  
  
}








