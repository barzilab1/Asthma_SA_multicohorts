# library(psych)
library(tidyverse)
library(fastDummies)

highschool_2019 <- readRDS("data/yrbss_high_school_2019.rds")
middleschool_2019 <- readRDS("data/yrbss_middle_school_2019_state.rds")

# Select variables

# HIGH SCHOOL -----
highschool_2019 <- highschool_2019 %>%
  select(
    WEIGHT,
    STRATUM,
    PSU,
    AGE,
    SEX,
    RACE4,
    asthma_ever = QN87,
    SA_ever = QN28,
    psychopathology = QN25,
    elect_bullied = QN24,
    physical_activity_5ds = QN78
  )

# Turn 2 to 0 (No to 0) for binary variables
highschool_2019 <- highschool_2019 %>%
  mutate(across(
    c(SEX, asthma_ever, SA_ever, psychopathology, elect_bullied, physical_activity_5ds),
    ~ case_when(.x == 2 ~ 0, TRUE ~ as.numeric(.x))
  )) # 1 Female - 0 Male


# Age - Turn age group into years
highschool_2019 <- highschool_2019 %>%
  mutate(AGE_y = AGE + 11)

# Create dummies for RACE4
highschool_2019 <- dummy_cols(highschool_2019, select_columns = "RACE4")
highschool_2019 <- highschool_2019 %>% 
  rename(race_white = RACE4_1, race_black = RACE4_2, hispanic = RACE4_3) %>% 
  # select(-RACE4_4, -RACE4_NA)
  select(-any_of(c("RACE4_4", "RACE4_NA")))

highschool_2019 <- highschool_2019 %>% filter(!is.na(asthma_ever))

# MIDDLE SCHOOL -----
middleschool_2019 <- middleschool_2019 %>%
  select(
    WEIGHT,
    STRATUM,
    PSU,
    AGE,
    SEX,
    RACE4,
    asthma_ever = QN47,
    SA_ever = QN16,
    elect_bullied = QN13,
    physical_activity_5ds = QN41
  )

# Turn 2 to 0 (No to 0) for binary variables
middleschool_2019 <- middleschool_2019 %>%
  mutate(across(
    c(SEX, asthma_ever, SA_ever, elect_bullied, physical_activity_5ds),
    ~ case_when(.x == 2 ~ 0, TRUE ~ as.numeric(.x))
  )) # 1 Female - 0 Male

# Create dummies for RACE4
middleschool_2019 <- dummy_cols(middleschool_2019, select_columns = "RACE4")
middleschool_2019 <- middleschool_2019 %>%
  rename(race_white = RACE4_1,
         race_black = RACE4_2,
         hispanic = RACE4_3) %>%
  select(-any_of(c("RACE4_4", "RACE4_NA")))

# Age - Turn age group into years
middleschool_2019 <- middleschool_2019 %>%
  mutate(AGE_y = AGE + 9)

middleschool_2019 <- middleschool_2019 %>% filter(!is.na(asthma_ever))


saveRDS(highschool_2019, "data/highschool_2019_clean.rds")
saveRDS(middleschool_2019, "data/middleschool_2019_clean.rds")







