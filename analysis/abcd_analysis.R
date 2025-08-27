library(readr)
library(dplyr)

source("analysis/analysis_utility_fun.R")

data_long <- read_csv("data/data_long.csv")

# Add ever bullied or cyberbullied
data_long <- create_ever_var(data = data_long, search_term = "^cybb_phenx_harm$|^bully_vic$", new_col_name = "any_bullied", NA0is0 = TRUE)

random_effects <- "(1 | site_id_l_br/rel_family_id/src_subject_id)"

covar_1 <- c("age", "age^2", "age^3", "sex_br", "race_black", "race_white", "ethnicity_hisp")
covar_2 <- c(covar_1, "ksads_y_depression_diagnosis")
covar_3 <- c(covar_1, "any_bullied")
covar_4 <- c(covar_1, "physical_activity_5ds")

list_covars <- list(covar_1, covar_2, covar_3, covar_4)

run_write_models(
  data = data_long,
  list_DVs = "SA_y",
  list_covars = list_covars,
  random_eff = random_effects,
  list_IVs = c("asthma_doctor", "asthma_doctor*age"),
  binary_DV = T,
  ext = "ABCD_060325"
)
mod_test <- glmer(SA_y ~ age + age^2 + age^3 + sex_br + race_black + race_white + ethnicity_hisp + physical_activity_5ds + (1 | site_id_l_br/rel_family_id/src_subject_id),
      data = data_long, family = binomial, nAGQ = 0)

