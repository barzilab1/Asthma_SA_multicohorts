# library(dplyr)
# library(readr)
# library(lubridate)
# library(janitor)
# source("data organization/data_utility_fun.R")


# some kids are missing demographics from 2 year fu onwards. copy the demographics base data to all time points  
merge_demographics_general <- function(demographics_data, abcd_general_data){
  
  data = merge(abcd_general_data, demographics_data$demo_baseline)
  data = merge(data, demographics_data$demographics_long, all.x = T)
  data = get_income_to_needs_ratio(data)
  
  data$age  = data$interview_age/12
  return(data)
  
}

merge_all_data <- function(..., tp_include = NULL){
  
  datasets = list(...)
  
  combined_datasets <- Reduce(\(x, y) { if(nrow(y) != 0) merge(x, y, all = T) else x }, datasets)
  
  if(!is.null(tp_include)){
    combined_datasets <- combined_datasets %>% filter(grepl(paste0(tp_include, collapse = "|"), eventname))
  }
  combined_datasets = remove_empty(combined_datasets, "cols") 
  
  if("anthroweightcalc" %in% colnames(combined_datasets)) {
    combined_datasets = get_BMI_percentiles(combined_datasets)
  }
  
  if("kbi_gender" %in% colnames(combined_datasets)) {
    combined_datasets = get_geneder_minority(combined_datasets)
  }
  
  write_csv(combined_datasets, file = "data/data_long.csv", na = "")
  return("data/data_long.csv")
  
}

# @param max_variables For these variables, the max value across all time points will be used, and not the mean.
get_wide_data = function(long_data_path, max_variables = NULL){
  
  data = as.data.frame(read_csv(long_data_path))
  sep = "____"
  max_variables = c(max_variables, "parents_high_edu")
  output_to_print = matrix(nrow = 0, ncol = 3, dimnames = list(c(), c("Type", "variable name", "Timepoints")))
  
  variables_not_for_ever = c("src_subject_id", "eventname", "interview_age", "interview_date",
                             "rel_family_id", "site_id_l_br",
                             "sex_br", "sex", "age",
                             grep("^race_|text_br$", colnames(data), value = T), "ethnicity_hisp",
                             "born_in_usa")
  
  # get the columns to work with 
  variables_for_ever = setdiff(colnames(data), variables_not_for_ever)
  
  # create timepoint feature for the wide dataset
  data$timepoint = sub("_(follow_up|year_1).*", "", data$eventname)
  data[, c("interview_date", "eventname")] = NULL
  
  # bug in the data: not all entries available in the general abcd (the 6 monthes FUs)
  data = data[!is.na(data$interview_age), ]
  
  data_wide = reshape(data, direction = "wide", idvar = "src_subject_id", timevar = "timepoint", sep = sep, 
                      v.names = c(variables_for_ever, "interview_age", "age" ,"site_id_l_br", "parents_high_edu_text_br")) # time-varying variables
  data_wide = remove_empty(data_wide)   
  
  for (var_name in variables_for_ever) {
    
    # get relevant columns from wide 
    cols_wide = grep(paste0("^",var_name, sep), colnames(data_wide), value = T)
    
    # if there is only one column, no need to update it
    if(length(cols_wide) == 1) {
      output_to_print = rbind(output_to_print, c("one timepoint", var_name, sub(".*__", "", cols_wide)))
      next
    }
    
    ## create the summary variable
    # 1. suicide is being handled differently 
    if(grepl("^S(A|I)_.*y$", var_name)){
      output_to_print = rbind(output_to_print, c("binary [suicide]", var_name, paste(sub(".*__", "", cols_wide), collapse = " , ")))
      new_col_name = paste0(var_name, "_ever")
      data_wide[,new_col_name] = apply(data_wide[,cols_wide], 1, \(r) any(r == 1)*1)
      
      # 2. check if max is required
    }else if(!is.null(max_variables) & var_name %in% max_variables){
      # max
      output_to_print = rbind(output_to_print, c("max", var_name, paste(sub(".*__", "", cols_wide), collapse = " , ")))
      new_col_name = paste0(var_name, "_max")
      data_wide[,new_col_name] = apply(data_wide[,cols_wide], 1, function(r){
        if(all(is.na(r))) {return(NA)}                            
        max(r, na.rm = T)
      })
    }else{
      # check range
      col_range_segment = range(data[,var_name], na.rm = T)
      col_range = col_range_segment[2]-col_range_segment[1]
      if(col_range == 1 ){
        # 3. binary
        # in case all NA --> NA
        # in case at least 1 is col_range_segment[2] --> 1
        # combination of 0 and NA --> 0
        output_to_print = rbind(output_to_print, c("binary", var_name, paste(sub(".*__", "", cols_wide), collapse = " , ")))
        new_col_name = paste0(var_name, "_ever")
        data_wide[,new_col_name] = apply(data_wide[,cols_wide], 1, function(r){
          if(all(is.na(r))) {return(NA)}                            
          any(r == col_range_segment[2], na.rm = T)*1 # in case the binary is not in the range 0-1, it will be converted to such
        })
      }else if(col_range != 0){
        # 4. continues 
        output_to_print = rbind(output_to_print, c("continues", var_name, paste(sub(".*__", "", cols_wide), collapse = " , ")))
        new_col_name = paste0(var_name, "_mean")
        data_wide[,new_col_name] = rowMeans(data_wide[,cols_wide], na.rm = T)
      }else{
        # 5. no range [col_range == 0], will be dropped out of data_wide
        output_to_print = rbind(output_to_print, c("no range", var_name, paste(sub(".*__", "", cols_wide), collapse = " , ")))
      }
    }
    
    # remove the time-varying variables
    data_wide[,cols_wide] = NULL
  }
  
  data_wide <- data_wide %>% 
    mutate(parents_high_edu_text_br_max = case_when(
      parents_high_edu_max <= 12 ~ "highschool_below",
      parents_high_edu_max <= 14 ~ "highschool_graduate",
      parents_high_edu_max < 18 ~ "post_highschooler_education",
      parents_high_edu_max == 18 ~ "bachelor",
      parents_high_edu_max > 18 ~ "master_above"
    ))
  
  # print(as.data.frame(output_to_print))
  
  write_csv(data_wide, file = "data/data_wide.csv", na = "")
  return("data/data_wide.csv")
  
}
