library(purrr)
library(psych)
library(tableone)
library(dplyr)
source("arcus_analysis/analysis_fun.R")

# Read data----
data_wide_added_over12y <- readRDS("data/data_wide_added_full_cohort_no_ccc.rds")

# age_diff_years is age_diff_years across visits
# Table 1----
across_visits_vars <- data_wide_added_over12y %>% select(matches("across_visits")) %>% names()
across_visits_vars <- across_visits_vars[across_visits_vars != "at_least_1ccc_across_visits"]
vars <- c("age_1", "age_diff_years", "sex", "race2_black", "race2_white", "ethnicity_hisp", "num_visits", across_visits_vars)

factor_vars <- c("sex", "race", "race2_black", "race2_white", "ethnicity_hisp", 
                 across_visits_vars[!across_visits_vars %in% c("age_across_visits", "depression_across_visits")])

generate_table1(data = data_wide_added_over12y, vars = vars, 
                factor_vars = factor_vars, 
                # time_point = NULL, 
                strata = "asthma_across_visits", nonnormal_vars = NULL, output_prefix = NULL, digits = 2)

