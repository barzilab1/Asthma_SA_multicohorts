library(lme4)
library(sjPlot)
library(dplyr)
source("arcus_analysis/analysis_fun.R")

## Load data
dataset_merged <- readRDS("data/dataset_merged_no_ccc_cohort.rds") # Main analysis
dataset_merged_sens <- readRDS("data/dataset_merged_cohort.rds") # Sens analysis

# Run for all age ≥12
fit_and_export_models(data = dataset_merged,
                      file_prefix = "results/whole_cohort_age_12over_glmer_cohortdesign_060325",
                      dv_label = "SA_lifetime")

fit_and_export_models(data = dataset_merged_sens,
                      file_prefix = "results/SENS_whole_cohort_age_12over_glmer_cohortdesign_060325",
                      dv_label = "SA_lifetime")

# Run for 12–14
# fit_and_export_models(dataset_merged,
#                       age_filter = "12to14years",
#                       # file_prefix = "results/whole_cohort_no_ccc_age_12to14years_glmer_cohortdesign_051025",
#                       file_prefix = "results/whole_cohort_age_12to14years_glmer_cohortdesign_060325",
#                       dv_label = "SA_lifetime")

# Run for 15–18
# fit_and_export_models(dataset_merged,
#                       age_filter = "15to18years",
#                       # file_prefix = "results/whole_cohort_no_ccc_age_15to18years_glmer_cohortdesign_051025",
#                       file_prefix = "results/whole_cohort_age_15to18years_glmer_cohortdesign_060325",
#                       dv_label = "SA_lifetime")



