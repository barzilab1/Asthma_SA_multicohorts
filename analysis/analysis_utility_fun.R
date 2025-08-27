library(tidyverse)
library(lme4)
library(sjPlot)
library(tableone)
library(naniar)

get_model <- function(data, outcome, predictor, covariates = NULL, random_eff = "(1 | site_id_l_br/rel_family_id/src_subject_id)", control_model = FALSE, binary_DV = FALSE) {
  
  mod_formula <- stats::reformulate(c(covariates, predictor, random_eff), response = outcome)
  message("Final model formula: ", deparse(mod_formula))
  
  model <- tryCatch({
    if (binary_DV) {
      return(glmer(mod_formula, data = data, nAGQ = 0, family = "binomial"))
    } else{
      if (control_model) {
        # Use lmerControl with specified parameters
        control <- lmerControl(check.nobs.vs.nlev = "ignore",
                               check.nobs.vs.rankZ = "ignore",
                               check.nobs.vs.nRE = "ignore",
                               optimizer = "bobyqa",
                               optCtrl = list(maxfun = 2e5))
        return(lmer(mod_formula, data = data, control = control))
      } else {
        return(lmer(mod_formula, data = data))
      }
    } 
    
  }, warning = function(w) {
    if (grepl("failed to converge", w$message, ignore.case = TRUE)) {
      if(control_model){
        message("Warning: ", w$message, " - also with control_model = TRUE")
        return()
      }
      message("Warning: ", w$message, " - retrying with control_model = TRUE")
      return(get_model(data, outcome, predictor, covariates, random_eff, control_model = TRUE, binary_DV = binary_DV))
    }
  }, error = function(e){ return()})
  
  return(model)
}


run_write_models <- function(data,
                             list_DVs,
                             list_covars,
                             random_eff,
                             list_IVs,
                             binary_DV = FALSE,
                             ext = NULL,
                             CI_level = 0.95,
                             write_to_env = FALSE,
                             model_prefix = "mod_") {
  
  if (is.null(list_IVs)) {
    message("Warning: list_IVs is NULL, models will be run with DVs and covariates only (no IVs).")
  }
  
  model_counter <- 1
  
  # Create a global lookup list if it doesn't exist
  if (!exists("model_formula_lookup", envir = .GlobalEnv)) {
    assign("model_formula_lookup", list(), envir = .GlobalEnv)
  }
  
  all_models <- purrr::map(list_DVs, function(outcome) {
    
    # 1. Covariates-only models
    covar_only_models <- purrr::map(list_covars, function(covariate) {
      if (!is.character(covariate)) return(NULL)
      
      model <- get_model(data = data,
                         outcome = outcome,
                         predictor = NULL,
                         covariates = covariate,
                         random_eff = random_eff,
                         control_model = FALSE,
                         binary_DV = binary_DV)
      
      if (!is.null(model)) {
        model_name <- paste(outcome, paste(covariate, collapse = "_"), random_eff, "no_IV", sep = "__")
        mod_label <- paste0(model_prefix, model_counter)
        
        if (write_to_env) {
          assign(mod_label, model, envir = .GlobalEnv)
          cat(mod_label, "->", deparse(formula(model)), "\n")
        }
        
        # Store formula in the global lookup
        model_formula_lookup <- get("model_formula_lookup", envir = .GlobalEnv)
        model_formula_lookup[[mod_label]] <- formula(model)
        assign("model_formula_lookup", model_formula_lookup, envir = .GlobalEnv)
        
        model_counter <<- model_counter + 1
        return(setNames(list(model), model_name))
      }
      
      return(NULL)
    })
    
    # 2. IV-only models
    iv_only_models <- purrr::map(list_IVs, function(IV) {
      model <- get_model(data = data,
                         outcome = outcome,
                         predictor = IV,
                         covariates = NULL,
                         random_eff = random_eff,
                         control_model = FALSE,
                         binary_DV = binary_DV)
      
      if (!is.null(model)) {
        model_name <- paste(IV, "no_covariates", random_eff, sep = "__")
        mod_label <- paste0(model_prefix, model_counter)
        
        if (write_to_env) {
          assign(mod_label, model, envir = .GlobalEnv)
          cat(mod_label, "->", deparse(formula(model)), "\n")
        }
        
        model_formula_lookup <- get("model_formula_lookup", envir = .GlobalEnv)
        model_formula_lookup[[mod_label]] <- formula(model)
        assign("model_formula_lookup", model_formula_lookup, envir = .GlobalEnv)
        
        model_counter <<- model_counter + 1
        return(setNames(list(model), model_name))
      }
      
      return(NULL)
    })
    
    # 3. IV + covariates models
    iv_and_covar_models <- purrr::map(list_IVs, function(IV) {
      purrr::map(list_covars, function(covariate) {
        if (!is.character(covariate)) return(NULL)
        
        model <- get_model(data = data,
                           outcome = outcome,
                           predictor = IV,
                           covariates = covariate,
                           random_eff = random_eff,
                           control_model = FALSE,
                           binary_DV = binary_DV)
        
        if (!is.null(model)) {
          model_name <- paste(IV, paste(covariate, collapse = "_"), random_eff, sep = "__")
          mod_label <- paste0(model_prefix, model_counter)
          
          if (write_to_env) {
            assign(mod_label, model, envir = .GlobalEnv)
            cat(mod_label, "->", deparse(formula(model)), "\n")
          }
          
          model_formula_lookup <- get("model_formula_lookup", envir = .GlobalEnv)
          model_formula_lookup[[mod_label]] <- formula(model)
          assign("model_formula_lookup", model_formula_lookup, envir = .GlobalEnv)
          
          model_counter <<- model_counter + 1
          return(setNames(list(model), model_name))
        }
        
        return(NULL)
      })
    })
    
    all_outcome_models <- c(covar_only_models, iv_only_models, iv_and_covar_models)
    models <- unlist(all_outcome_models, recursive = TRUE)
    
    if (length(models) == 0) {
      message("No valid models created for DV: ", outcome)
      return(NULL)
    }
    
    file_path <- paste0("results/DV__", outcome)
    if (!is.null(ext)) {
      file_path <- paste0(file_path, "__", ext)
    }
    file_path <- paste0(file_path, ".xls")
    
    tryCatch({
      print(tab_model(models,
                      digits.rsq = 4,
                      auto.label = FALSE,
                      collapse.ci = FALSE,
                      file = file_path,
                      show.ci = CI_level))
    }, error = function(e) {
      message("Error in writing models to file: ", e$message)
    })
    
    return(setNames(list(models), outcome))
  })
  
  return(unlist(all_models, recursive = FALSE))
}


generate_table1 <- function(data, vars, strata, factor_vars = NULL, 
                            event_name = NULL, nonnormal_vars = NULL, 
                            output_prefix = NULL, digits = 2) {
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



create_ever_var <- function(data, search_term, new_col_name, NA0is0 = T) { # NA0is0 = F for like suicide
  matching_cols <- grepl(search_term, colnames(data))
  
  data_df <- data %>%
    mutate(!!new_col_name := as.integer(apply(data[, matching_cols], 1, \(x) any(x == 1))))
  
  if(NA0is0) {
    data_df <- data_df %>%
      mutate(!!new_col_name := ifelse(is.na(get(new_col_name)) & apply(data[, matching_cols], 1, \(x) any(x == 0)), 0, get(new_col_name)))
  }
  
  return(data_df)
}

