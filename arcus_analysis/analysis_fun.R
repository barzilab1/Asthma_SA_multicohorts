library(readr)
library(psych)
library(purrr)
library(sjPlot)
library(lme4)
library(dplyr)
library(naniar)


# Take the number of visits into account
create_ever_var <- function(data, search_term, new_col_name, NA0is0 = TRUE) {
  data <- data %>%
    rowwise() %>% 
    mutate(
      matching_cols = list(intersect(paste0(search_term, "_", 1:num_visits), colnames(data)))
    ) %>% 
    rowwise() %>%
    mutate(
      !!new_col_name := case_when(
        any(c_across(all_of(matching_cols)) == 1, na.rm = TRUE) ~ 1L,
        all(c_across(all_of(matching_cols)) == 0, na.rm = FALSE) ~ 0L,
        TRUE ~ NA_integer_
      )
    ) %>%
    ungroup()
  
  if (NA0is0) {
    data <- data %>%
      rowwise() %>% 
      mutate(
        !!new_col_name := ifelse(
          is.na(.data[[new_col_name]]) & 
            any(c_across(all_of(unlist(.$matching_cols))) == 0) &
            !all(is.na(c_across(all_of(unlist(.$matching_cols))))),
          0,
          .data[[new_col_name]]
        )
      ) %>%
      ungroup()
  }
  
  return(data)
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


fit_and_export_models <- function(data, age_filter = NULL, file_prefix = "results/model_output", 
                                  dv_label = "SA_lifetime") {
  # Subset by age group if specified
  if (!is.null(age_filter)) {
    data <- data %>% filter(age_group == age_filter)
  }
  
  # Base model
  mod0 <- glmer(SA_lifetime ~ asthma + age + age_diff_days + num_visits + sex + (1 | pat_id), 
                data = data, family = binomial, nAGQ = 0)
  
  # Expanded models
  mod1 <- update(mod0, ~ . + age * asthma)
  mod2 <- update(mod0, ~ . + race2_black + race2_white + ethnicity_hisp)
  mod3 <- update(mod2, ~ . + age * asthma)
  mod4 <- update(mod2, ~ . + depression_score)
  mod5 <- update(mod4, ~ . + age * asthma)
  mod6 <- update(mod2, ~ . + phy_activity_5ds)
  mod7 <- update(mod6, ~ . + age * asthma)
  mod8 <- update(mod2, ~ . + bullying_num)
  mod9 <- update(mod8, ~ . + age * asthma)
  
  model_list <- list(mod0, mod1, mod2, mod3, mod4, mod5, mod6, mod7, mod8, mod9)
  
  # Export results
  tab_model(
    model_list,
    file = paste0(file_prefix, ".xls"),
    dv.labels = paste0(dv_label, if (!is.null(age_filter)) paste0(" (", age_filter, ")") else ""),
    title = paste("GLMM models for", ifelse(is.null(age_filter), "all ages ≥12", age_filter))
  )
}



forest_theme <- function(with_facet = FALSE,
                         legend_font_size = 16,
                         legend_font_face = "bold",
                         legend_font_color = "black") {
  
  base_theme <- theme_bw(base_size = 20, base_family = "sans") +
    theme(
      axis.text.x = element_text(size = 20, face = "bold", color = "black"),
      axis.text.y = element_text(size = 20, face = "bold", color = "black"),
      axis.title.x = element_text(size = 22, face = "bold", margin = margin(t = 10)),
      axis.title.y = element_blank(),
      legend.position = "top",
      legend.box = "horizontal",
      legend.text = element_text(size = legend_font_size, face = legend_font_face, color = legend_font_color),
      legend.title = element_blank()
    )
  
  if (with_facet) {
    base_theme <- base_theme + theme(
      strip.text = element_text(size = 20, face = "bold", color = "blue")
    )
  }
  
  return(base_theme)
}


make_forest_plot_cust <- function(df, model_labels, with_facet = FALSE,
                                  legend_font_size = 18,
                                  legend_font_face = "bold",
                                  legend_font_color = "black") {
  
  # Ensure Model is a factor with correct order
  df <- df %>%
    mutate(
      Model = factor(Model, levels = names(model_labels)),
      Model_plot = factor(Model, levels = rev(names(model_labels))),  # for y-axis
      Model_legend = factor(Model, levels = names(model_labels)),     # for legend
      Dataset = factor(Dataset)
    )
  
  model_colors <- RColorBrewer::brewer.pal(n = length(model_labels), name = "Set1")
  names(model_colors) <- names(model_labels)
  
  p <- ggplot(df, aes(x = OR, y = Model_plot, color = Model_legend, fill = Model_legend)) +
    geom_errorbar(aes(xmin = low_CI, xmax = High_CI), width = 0.1, size = 1.5,
                  position = position_dodge(width = 0.6)) +
    geom_point(size = 9, position = position_dodge(width = 0.6)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "darkgreen", size = 1.2) +
    scale_x_continuous(
      name = "Odds Ratio (95% Confidence Interval)",
      breaks = seq(1.0, 2.3, by = 0.1),
      labels = scales::number_format(accuracy = 0.1)
    ) +
    scale_color_manual(
      values = model_colors,
      labels = model_labels,
      guide = guide_legend(nrow = 3)
    ) +
    scale_fill_manual(
      values = model_colors,
      labels = model_labels,
      guide = guide_legend(nrow = 3)
    ) +
    forest_theme(with_facet = with_facet,
                 legend_font_size = legend_font_size,
                 legend_font_face = legend_font_face,
                 legend_font_color = legend_font_color) +
    theme(
      legend.position = "top",
      legend.justification = "center"
    )
  
  if (with_facet) {
    p <- p + facet_wrap(~ Dataset, ncol = 1)
  }
  
  return(p)
}




