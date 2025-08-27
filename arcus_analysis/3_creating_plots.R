library(dplyr)
library(ggplot2)
source("arcus_analysis/analysis_fun.R")

# Figure 3: Forest plot MS and HS CHOP 
# Model 1 (age, age diff years, number of visits, sex, race, ethnicity).  1.26	1.13 – 1.41
# Model 2: depression 1.23	1.10 – 1.36
# Model 3: physical activities 1.28	1.10 – 1.49


df_fig <- data.frame(
  OR = c(1.26, 1.23, 1.28),
  low_CI = c(1.13, 1.10, 1.10),
  High_CI = c(1.41, 1.36, 1.49),
  Model = c("Model 1", "Model 2", "Model 3"),
  Dataset = rep("CHOP-EHR (High-school & Middle school)", 3)
)

model_labels <- c(
  "Model 1" = "Model 1: Covariates age, age difference,number of visits, sex, race, ethnicity",
  "Model 2" = "Model 2: Model 1 + psychopathology",
  "Model 3" = "Model 3: Model 1 + physical activity"
)

figure1 <- make_forest_plot_cust(df_fig, model_labels = model_labels, with_facet = FALSE)


ggsave("plots/Figure1_060325.png", figure1, dpi = 320, width = 14, height = 6)
ggsave("plots/Figure1_060325.pdf", figure1, dpi = 320, width = 12, height = 6)
