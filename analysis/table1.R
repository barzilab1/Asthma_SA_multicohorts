
highschool_2019 <- readRDS("data/highschool_2019_clean.rds")
middleschool_2019 <- readRDS("data/middleschool_2019_clean.rds")
source("analysis/analysis_utility_fun.R")


cat_vars = c("SEX", "race_white", "race_black", "hispanic",
             "SA_ever", "psychopathology")

vars = c("AGE_y", cat_vars)

generate_table1(data = highschool_2019, event_name = NULL, strata = "asthma_ever", vars = vars, factor_vars = cat_vars, 
                nonnormal_vars = NULL, output_prefix = "YRBSS_HS_Table1_050725", digits = 2)

generate_table1(data = middleschool_2019, event_name = NULL, strata = "asthma_ever", vars = setdiff(vars, "psychopathology"), 
                factor_vars = setdiff(cat_vars, "psychopathology"), 
                nonnormal_vars = NULL, output_prefix = "YRBSS_MS_Table1_050725", digits = 2)

