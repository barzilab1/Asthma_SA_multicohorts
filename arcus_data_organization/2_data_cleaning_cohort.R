library(purrr)
library(stringr)
library(tidyr)
library(data.table)
library(dplyr)
# setwd("Asthma_SA_multicohorts_private")
source("arcus_data_organization/1_data_queries.R")

# 1. ASTHMA COHORT----
asthma_cohort <- load_data_sql(query_asthma)
asthma_cohort_df <- asthma_cohort %>% 
  mutate(asthma = 1) %>% 
  mutate(encounter_id = bit64::as.integer64(encounter_id)) %>% 
  distinct()
saveRDS(asthma_cohort_df, "data/asthma.rds")

# 2. COVARIATES----
## Patients
patient <- load_data_sql(query_patient)
patient_df <- patient %>%
  rename(ethnicity_hisp = "ethnicity") %>% 
  mutate(across(!pat_id, tolower)) %>%
  mutate(across(everything(), ~ case_when(.x %in% c("choose not to disclose", "asked but unknown", "refused", "unknown") ~ NA_character_, TRUE ~ as.character(.x)))) %>%
  mutate(
    sex = case_when(sex == "female" ~ 1, sex == "male" ~ 0, TRUE ~ NA_real_),
    ethnicity_hisp = case_when(ethnicity_hisp == "hispanic or latino" ~ 1, ethnicity_hisp == "non-hispanic or non-latino" ~ 0, TRUE ~ NA_real_)
  )
saveRDS(patient_df, "data/patient.rds")

## Covariates
### bullying, physical activity, screentime
covariates <- load_data_sql(query_covariates)

covariates_df <- covariates %>% 
  mutate(
    col_names = case_when(
      str_detect(quest_text, "TV") ~ "screen_time_2hrs",
      str_detect(quest_text, "being bullied") ~ "bullying",
      str_detect(quest_text, "physically active") ~ "physical_activity",
      TRUE ~ NA_character_
    )
  ) %>% 
  select(pat_id, encounter_id, col_names, numeric_answer, text_answer) %>% 
  # Remove duplicates
  distinct()

# Handle cases where same encounter but different answers for same question
covariates_df_dupid <- covariates_df[duplicated(covariates_df[c("pat_id", "encounter_id", "col_names")]), ] %>%
  select(-numeric_answer, -text_answer) %>% inner_join(covariates_df)

covariates_df_coalesced <- covariates_df_dupid %>% 
  group_by(pat_id, encounter_id, col_names) %>%
  fill(numeric_answer, .direction = "up") %>% # This is for NA values, not for encounter 9304967524985474 and 9304967524985474
  fill(text_answer, .direction = "up") %>%
  slice_head(n = 1) %>%  # Keep only the first row in each group # 9304967524985474 and 9304967524985474 with 2 different values!!! # If more data like that, need to think about better solution.
  ungroup()

covariates_df2 <- anti_join(covariates_df, anti_join(covariates_df_dupid, covariates_df_coalesced))

covariates_df_fin <- covariates_df2 %>% 
  pivot_wider(id_cols = c(pat_id, encounter_id), names_from = col_names, values_from = c(numeric_answer, text_answer)) %>%
  rename_with(~ gsub("numeric_answer_", "", .)) %>%
  # Use text answer # For physical activity, numeric_answer-1 = text_answer so use numeric_answer-1
  mutate(physical_activity = physical_activity - 1) %>% 
  mutate(phy_activity_5ds = case_when(physical_activity >= 5 ~ 1, physical_activity < 5 ~ 0, TRUE ~ NA_real_)) %>% 
  mutate(screen_time_2hrs_num = case_when(text_answer_screen_time_2hrs == "Yes" ~ 1,
                                          text_answer_screen_time_2hrs == "No" ~ 0,
                                          TRUE ~ NA_real_),
         
         bullying_num = case_when(text_answer_bullying == "Yes" ~ 1,
                                  text_answer_bullying == "No" ~ 0,
                                  TRUE ~ NA_real_)
  ) %>% 
  mutate(encounter_id = bit64::as.integer64(encounter_id))
  # select(pat_id:screen_time_2hrs)
saveRDS(covariates_df_fin, "data/covariates.rds")

### Age (merged with PHQ-9)
### Coverage
coverage <- load_data_sql(query_coverage)
coverage_df <- coverage %>% 
  mutate(payor_category = tolower(payor_category)) %>% 
  mutate(medicaid = (payor_category == "medicaid")*1) %>% 
  mutate(encounter_id = bit64::as.integer64(encounter_id)) # may not need this if using load_data_sql
saveRDS(coverage_df, "data/coverage.rds")

# 3. PHQ9----
# phq9_encounter <- load_data_sql(query_phq9_encounter)
phq9_encounter <- arcus_bq_table_download(query_phq9_encounter) # use this if load_data_sql gives error
saveRDS(phq9_encounter, "data/phq9_encounter.rds")

# 4. PAT_ID AT LEAST 1 CHRONIC DISEASES
pat_ccc <- load_data_sql(query_ccc)
saveRDS(pat_ccc, "data/pat_ccc.rds")


