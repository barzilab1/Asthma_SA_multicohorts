library(SAScii)
library(dplyr)
source("data organization/paths.R", echo = TRUE)

# National high school
yrbss_high_school = read.SAScii ( 
  data_HS_path , 
  instructions_HS_path,
  zipped = F)

yrbss_high_school[yrbss_high_school == " "] = NA
yrbss_high_school_2019 <- yrbss_high_school %>% filter(YEAR == 2019)
saveRDS(yrbss_high_school_2019, "data/yrbss_high_school_2019.rds")


# Middle school
yrbss_middle_school_1 = read.SAScii (
  data_path_MS_1,
  instructions_MS_school,
  zipped = F)

yrbss_middle_school_2 = read.SAScii (
  data_path_MS_2,
  instructions_MS_school,
  zipped = F)

yrbss_middle_school <- bind_rows(yrbss_middle_school_1, yrbss_middle_school_2)

yrbss_middle_school_2019 <- yrbss_middle_school %>% filter(YEAR == 2019)

saveRDS(yrbss_middle_school_2019, "data/yrbss_middle_school_2019_state.rds")

