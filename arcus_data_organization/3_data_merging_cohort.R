# install.packages("devtools")
# library(devtools)
# install.packages( 'https://raw.github.com/CDC-DNPAO/CDCAnthro/master/cdcanthro_0.1.3.tar.gz')

library(tidyr)
library(sjPlot)
library(stringr)
library(dplyr)
library(fastDummies)
# setwd("Asthma_SA_multicohorts_private")
source("arcus_analysis/analysis_fun.R")

# Create the cohort
## Exclude those who had chronic diseases from the controls and asthma cases in sensitivity analysis

# Read data----
asthma_df <- readRDS("data/asthma.rds")
patient_df <- readRDS("data/patient.rds") # sex 1 female
phq9_encounter <- readRDS("data/phq9_encounter.rds")
coverage_df <- readRDS("data/coverage.rds")
covariates_df <- readRDS("data/covariates.rds")
pat_ccc <- readRDS("data/pat_ccc.rds")  # List of IDs who had at least one chronic diseases
# length(unique(asthma_df$pat_id)) #73672
# length(unique(asthma_df$pat_id[!asthma_df$pat_id %in% unique(pat_ccc$pat_id)])) #40845
# 1. PHQ9----
### Suicide
phq9_SA <- phq9_encounter %>% 
  filter(str_detect(quest_text, "[sS]uicide")) %>% ## Have you EVER, in your WHOLE LIFE...
  mutate(SA_lifetime = case_when( 
    text_answer == "Yes" ~ 1,
    text_answer == "No" ~ 0,
    TRUE ~ NA_real_ # 119 spaces
  )) %>%
  filter(!is.na(SA_lifetime)) %>%
  select(-matches("quest|answer"))

### PHQ-9 total score
psychopathology <- phq9_encounter %>% 
  filter(str_detect(quest_text, "Total")) %>%
  #### Numeric and text answers are matched except for rows with missing in text # no data of scaled_numeric_answer
  mutate(depression_score = as.numeric(numeric_answer)) %>% 
  select(pat_id, encounter_id, depression_score)

phq9_df <- phq9_SA %>% 
  left_join(psychopathology) %>% 
  mutate(effective_age = as.numeric(effective_age)) %>%
  distinct()

phq9_df <- phq9_df %>% 
  left_join(patient_df) %>% 
  left_join(coverage_df)

phq9_df$age <- phq9_df$effective_age/365.25
phq9_df$age_month <- phq9_df$effective_age/30.44 # 365.25 days / 12 months

phq9_df$age_round <- round(phq9_df$age) # round age to years to capture kids 9.5 years as 10 # as we're using years (with no decimals)

phq9_df <- phq9_df %>%
  filter(age_round >= 12 & age_round <= 18)

#### Check duplicates in phq9_df----
## Duplicate encounters with different inputs of SA, depression etc.
# phq9_df %>%
#   group_by(across(c(pat_id, encounter_id))) %>%
#   filter(n() > 1) %>%
#   ungroup()


# saveRDS(phq9_merged, "data/phq9_df.rds")


### Create the controls
control_df <- phq9_df %>% 
  filter(!pat_id %in% asthma_df$pat_id) %>% 
  distinct(pat_id) %>% 
  mutate(asthma = 0)

### Asthma - control----
asthma <- asthma_df %>%
  right_join(phq9_df)

control <- control_df %>%
  right_join(phq9_df)

# 3. Merge data----
dataset <- bind_rows(asthma, control) %>% 
  filter(!is.na(SA_lifetime), !is.na(asthma)) %>% 
  select(matches("pat|enc|age$|round|sex|race|eth|medicaid|SA_|asth|school"), depression_score) # 103408 unique patients

# 4. Add more covariates----
covariates_df <- covariates_df %>% mutate(encounter_id = bit64::as.integer64(encounter_id))

dataset <- dataset %>% 
  left_join(covariates_df) %>% 
  distinct()

# 4. Further clean----
# Check duplicates
dataset %>%
  group_by(across(everything())) %>%
  # group_by(across(c(pat_id, encounter_id))) %>%
  filter(n() > 1) %>%
  ungroup() %>%
  arrange(pat_id, encounter_id) %>% View()

## Create time points from visits
dataset_merged <- dataset %>%
  group_by(pat_id) %>%
  arrange(age) %>%
  mutate(time_point = row_number()) %>%
  ungroup() 

dataset_merged <- dataset_merged %>% 
  mutate(race2 = word(race, 1)) # No need to use recode as don't use american indian or alaska native...
## Create dummies for race
dataset_merged <- dummy_cols(dataset_merged, select_columns = "race2", ignore_na = TRUE, remove_selected_columns = TRUE)

## Create interval between first and last visit for each participant
age_diff_df <- dataset_merged %>%
  arrange(pat_id, time_point) %>%
  group_by(pat_id) %>%
  summarise(
    num_visits = n(),
    first_age_days = first(na.omit(effective_age)),
    last_age_days = last(na.omit(effective_age)),
    age_diff_days = if_else(
      is.na(first_age_days) | is.na(last_age_days),
      as.numeric(NA),
      last_age_days - first_age_days
    ),
    .groups = "drop"
  ) %>% 
mutate(age_diff_years = age_diff_days/365.25)

dataset_merged <- dataset_merged %>% left_join(age_diff_df)

## Ages will be 12-14 and then 15-18
dataset_merged <- dataset_merged %>% 
  mutate(age_group = case_when(age_round <= 14 ~ "12to14years",
                               age_round >= 15 ~ "15to18years",
                               TRUE ~ NA_character_))

## Add covariate having at least one chronic diseases or not
dataset_merged <- dataset_merged %>% 
  mutate(at_least_1ccc = if_else(pat_id %in% pat_ccc$pat_id, 1, 0))

# saveRDS(dataset_merged, "data/dataset_merged_cohort.rds")

## Cohort with no ccc
dataset_merged_no_ccc <- dataset_merged %>% filter(at_least_1ccc == 0)
saveRDS(dataset_merged_no_ccc, "data/dataset_merged_no_ccc_cohort.rds")

## Create wide data----
## Function to generate wide data 
create_wide_data <- function(dataset_merged, NA0is0 = FALSE, ext = NULL) { # ext = "_sens"
  file_name <- "data_wide_added"
  file_name <- paste0(file_name, ext)
  
  data_wide <- dataset_merged %>%
    select(pat_id, sex, race, race2_black, race2_white, ethnicity_hisp,
           age, age_diff_years, asthma, SA_lifetime, 
           medicaid, depression_score, bullying_num, screen_time_2hrs_num, phy_activity_5ds, at_least_1ccc,
           time_point) %>%
    pivot_wider(
      id_cols = c(pat_id, sex, race, race2_black, race2_white, ethnicity_hisp),
      names_from = time_point,
      values_from = c(age:phy_activity_5ds)
    ) %>%
    janitor::remove_empty()
  
  num_visits <- dataset_merged %>%
    group_by(pat_id) %>%
    summarize(num_visits = n(), .groups = "drop")
  
  data_wide <- data_wide %>%
    left_join(num_visits, by = "pat_id")
  
  # data_wide_full <- data_wide %>%
  #     create_ever_var("asthma", "asthma_across_visits", NA0is0 = TRUE) %>%
  #     create_ever_var("SA_lifetime", "SA_lifetime_across_visits", NA0is0 = TRUE) %>%
  #     create_ever_var("medicaid", "medicaid_across_visits", NA0is0 = TRUE) %>% 
  #     create_ever_var("screen_time_2hrs_num", "screen_time_2hrs_num_across_visits", NA0is0 = TRUE) %>% 
  #     create_ever_var("bullying_num", "bullying_num_across_visits", NA0is0 = TRUE) %>% 
  #     create_ever_var("phy_activity_5ds", "phy_activity_5ds_across_visits", NA0is0 = TRUE) %>% 
  #     create_ever_var("at_least_1ccc", "at_least_1ccc_across_visits", NA0is0 = TRUE)
  
  
  split_indices <- list(
    1:30000,
    30001:60000,
    60001:90000,
    90001: 120000,
    120001:nrow(data_wide)
  )

  parts <- map(split_indices, ~ slice(data_wide, .x))
  part = parts[[5]]
  process_part <- function(part) {
    part %>%
      create_ever_var("asthma", "asthma_across_visits", NA0is0 = TRUE) %>%
      create_ever_var("SA_lifetime", "SA_lifetime_across_visits", NA0is0 = TRUE) %>%
      create_ever_var("medicaid", "medicaid_across_visits", NA0is0 = TRUE) %>% 
      create_ever_var("screen_time_2hrs_num", "screen_time_2hrs_num_across_visits", NA0is0 = TRUE) %>%
      create_ever_var("bullying_num", "bullying_num_across_visits", NA0is0 = TRUE) %>%
      create_ever_var("phy_activity_5ds", "phy_activity_5ds_across_visits", NA0is0 = TRUE) %>% 
      create_ever_var("at_least_1ccc", "at_least_1ccc_across_visits", NA0is0 = TRUE)
  }

  parts_processed <- map2(parts, c("p1", "p2", "p3", "p4", "p5"), function(part, suffix) {
    processed <- process_part(part)
    saveRDS(processed, file.path("data", paste0(file_name, "_", suffix, "_cohort.rds")))
    processed
  })

  data_wide_full <- bind_rows(parts_processed) %>%
    mutate(
      age_diff_years = rowMeans(select(., starts_with("age_diff_years")), na.rm = TRUE),
      age_across_visits = rowMeans(select(., starts_with("age_")), na.rm = TRUE),
      depression_across_visits = rowMeans(select(., starts_with("depression_score_")), na.rm = TRUE)
    )
  
  saveRDS(data_wide_full, file.path("data", paste0(file_name, "_full_cohort.rds")))
}

create_wide_data(dataset_merged = dataset_merged_no_ccc, NA0is0 = TRUE)



