source("analysis/analysis_utility_fun.R")

highschool_2019 <- readRDS("data/highschool_2019_clean.rds")
middleschool_2019 <- readRDS("data/middleschool_2019_clean.rds")


# Models

# all 3 weights features
highschool_w3 <- svydesign(id = ~PSU, weight = ~WEIGHT, strata = ~STRATUM, data = highschool_2019, nest = TRUE)
middleschool_w3 <- svydesign(id = ~PSU, weight = ~WEIGHT, strata = ~STRATUM, data = middleschool_2019, nest = TRUE)

run_svy_mod(
  data = highschool_2019,
  svy_design_w3 = highschool_w3,
  file_name = "highschool_052725",
  school_type = "highschool"
)

run_svy_mod(
  data = middleschool_2019,
  svy_design_w3 = middleschool_w3,
  file_name = "middleschool_052725",
  school_type = "middleschool"
)
