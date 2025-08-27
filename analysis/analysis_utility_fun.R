library(tableone)     # CreateTableOne
library(naniar)       # miss_var_summary
library(tidyverse)    # str_replace_all, left_join, select, mutate, map
library(survey)       # svyglm
library(sjPlot)       # tab_model

generate_table1 <- function(data, vars, strata, factor_vars = NULL, 
                            event_name = NULL, nonnormal_vars = NULL, 
                            output_prefix = NULL, digits = 2) {
  
  # if (!dir.exists("results")) dir.create("results")
  
  # Generate a Table 1 comparing groups with summary stats and p-values
  if (!is.null(event_name)) {
    data <- data %>% filter(eventname == event_name)
  }
  
  # Create summary table with missing data
  table <- CreateTableOne(
    data = data,
    strata = strata,
    vars = vars,
    factorVars = factor_vars,
    includeNA = TRUE,
    addOverall = TRUE
  )
  
  # Create p-value table (exclude missing for proper tests)
  table_p <- CreateTableOne(
    data = data,
    strata = strata,
    vars = vars,
    factorVars = factor_vars,
    includeNA = FALSE,
    addOverall = TRUE
  )
  
  # Convert to data frames
  table_df <- as.data.frame(print(
    table, missing = TRUE, #pDigits = digits,
    contDigits = digits, catDigits = digits,
    nonnormal = nonnormal_vars, printToggle = FALSE,
    minimally.significant.p = 0.001
  ))
  
  table_p_df <- as.data.frame(print(
    table_p, missing = TRUE, #pDigits = digits,
    contDigits = digits, catDigits = digits,
    nonnormal = nonnormal_vars, printToggle = FALSE,
    minimally.significant.p = 0.001
  ))
  
  # Format p-values: <0.001, .003, .03
  format_pval <- function(pval) {
    if (is.na(pval)) {
      return(NA)
    }
    pval_num <- suppressWarnings(as.numeric(pval))
    if (is.na(pval_num)) return(pval)  # already formatted like "<0.001"
    if (pval_num < 0.001) {
      return("<0.001")
    } else if (pval_num < 0.01) {
      return(sprintf("%.3f", pval_num))
    } else {
      return(sprintf("%.2f", pval_num))
    }
  }
  
  table_df$variable <- rownames(table_df)
  table_df$variable <- stringr::str_replace_all(table_df$variable, "^X...", "")
  table_df$variable <- trimws(stringr::str_replace_all(table_df$variable, "\\..*", " "))
  
  table_p_df$description <- rownames(table_p_df)
  table_p_df$variable <- trimws(stringr::str_replace_all(table_p_df$description, "( =|\\().*", ""))
  colnames(table_p_df)[colnames(table_p_df) == "p"] <- "p_value_no_na"
  
  # Format p-values
  table_df$p <- sapply(table_df$p, format_pval)
  table_p_df$p_value_no_na <- sapply(table_p_df$p_value_no_na, format_pval)
  
  # Merge tables
  table1 <- left_join(
    table_df,
    table_p_df[!is.na(table_p_df$description), c("variable", "description", "p_value_no_na")]
  )
  
  # Select relevant columns
  table1 <- table1[, c("variable", "description", "Overall", "0", "1", "p", "p_value_no_na", "test", "Missing")]
  
  # Short-circuit if digits < 2
  if (digits < 2) {
    write.csv(table1, paste0("results/table1_", output_prefix, ".csv"), row.names = FALSE)
    return()
  }
  
  # Add missing summary
  table_missing <- miss_var_summary(data %>% select(all_of(vars)), digits = digits)
  table_missing$pct_miss <- as.numeric(table_missing$pct_miss)
  
  # Clean variable names again and join
  table1$variable <- stringr::str_replace_all(table1$variable, "\\.[0-9]+", "")
  table1 <- left_join(table1, table_missing)
  
  # Final output
  write.csv(table1, paste0("results/table1_", output_prefix, ".csv"), na = "", row.names = FALSE)
}

# TODO: There's a discrepancy between the models in YRBSS and ABCD (elaborated in email)
# TODO: The interaction models are producing extremely high OR values that hint at issues in the model
# TODO: Where do you end up getting the adjusted R squared values? And why are they so large and negative?
# We might want to calculate them separately since the results are rather extreme
# summ(model) returns adjusted R2 (still the results appear to be negative, but not so insanely large)

run_svy_mod <- function(data, svy_design_w3, file_name, school_type = "highschool") {
  base_formula <- "SA_ever ~ asthma_ever"
  
  # Define additional covariate sets
  extra_vars <- list(
    c(),  # Model 1: Base
    c("SEX", "AGE_y"),  # Model 2
    c("SEX", "AGE_y", "race_white", "race_black", "hispanic"),  # Model 3
    c("SEX", "AGE_y", "race_white", "race_black", "hispanic", "psychopathology"),  # Model 4
    c("SEX", "AGE_y", "race_white", "race_black", "hispanic", "elect_bullied"),  # Model 4
    c("SEX", "AGE_y", "race_white", "race_black", "hispanic", "physical_activity_5ds"),  # Model 4
    c("AGE_y*asthma_ever"),  # Model 5: interaction only
    c("SEX", "AGE_y", "AGE_y*asthma_ever"),  # Model 6
    c("SEX", "AGE_y", "AGE_y*asthma_ever", "race_white", "race_black", "hispanic"),  # Model 7
    c("SEX", "AGE_y", "AGE_y*asthma_ever", "race_white", "race_black", "hispanic", "psychopathology"),  # Model 8
    c("SEX", "AGE_y", "AGE_y*asthma_ever", "race_white", "race_black", "hispanic", "elect_bullied"),  # Model 8
    c("SEX", "AGE_y", "AGE_y*asthma_ever", "race_white", "race_black", "hispanic", "physical_activity_5ds")  # Model 8
  )
  
  # For middle school, remove unavailable covariates
  if (school_type == "middleschool") {
    extra_vars <- lapply(extra_vars, function(vars) {
      setdiff(vars, "psychopathology")
    })
  }
  
  # Function to build full formula string
  create_formula <- function(vars) {
    if (length(vars) == 0) {
      base_formula
    } else {
      paste(base_formula, paste(vars, collapse = " + "), sep = " + ")
    }
  }
  
  # Fit models using svyglm with design_w3 only
  models_list <- map(extra_vars, ~{
    formula_str <- create_formula(.x)
    svyglm(as.formula(formula_str), design = svy_design_w3, family = binomial)
  })
  
  # Name the models: DV_SA_w3_1, ..., DV_SA_w3_8
  names(models_list) <- paste0("DV_SA_w3_", seq_along(models_list))
  
  # Output summary table
  print(tab_model(
    models_list,
    show.intercept = FALSE,
    file = paste0("results/", file_name, ".xls"),
    digits = 3,
    dv.labels = names(models_list)
  ))
  
  return(models_list)
}

