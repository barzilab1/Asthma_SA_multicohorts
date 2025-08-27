source("analysis/analysis_utility_fun.R")

data_wide = read_csv("data/data_wide.csv") %>% filter(!is.na(asthma_doctor_ever))

data_long <- read_csv("data/data_long.csv")
data_long <- create_ever_var(data = data_long, search_term = "^cybb_phenx_harm$|^bully_vic$", new_col_name = "any_bullied", NA0is0 = TRUE)
data_wide_add_bullying <- data_long %>% 
  select(src_subject_id, eventname, any_bullied) %>% 
  tidyr::pivot_wider(., id_cols = src_subject_id, names_from = eventname, values_from = any_bullied) %>% 
  janitor::remove_empty()
data_wide_add_bullying <- create_ever_var(data = data_wide_add_bullying, search_term = "year", new_col_name = "any_bullied_ever", NA0is0 = TRUE)

data_wide <- data_wide %>% 
  left_join(data_wide_add_bullying %>% select(-matches("year")))

cat_vars = c("sex_br", "race_black", "race_white", "ethnicity_hisp",
             "ksads_y_depression_diagnosis_ever", "SA_y_ever", "physical_activity_5ds_ever", "any_bullied_ever")

vars = c("age____3_year", cat_vars)

generate_table1(data = data_wide, event_name = NULL, strata = "asthma_doctor_ever", vars = vars, factor_vars = cat_vars, 
                                             nonnormal_vars = NULL, output_prefix = "ABCD_Table1_050725", digits = 2)

# Get missingness at each TP for SA
data_long <- read_csv("data/data_long.csv")
data_long %>%
  group_by(eventname) %>%
  select(SA_y) %>% 
  naniar::miss_var_summary()
                                             
