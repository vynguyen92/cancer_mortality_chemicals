create_statistics_on_variables <- function(df_unclean
                                           , df_covariates_info)
{
  subset_with_formula <- df_covariates_info %>%
    filter(!is.na(formula) == TRUE)
  # print(subset_with_formula)
  
  problematic_variables <- subset_with_formula %>%
    pull(variable_codename_use) %>%
    unique(.)
  # print(problematic_variables)
  
  num_problematic_variables <- length(problematic_variables)
  
  for(i in seq(num_problematic_variables))
  {
    problematic_variable_i <- problematic_variables[i]
    print(problematic_variable_i)
    
    subset_with_formula_i <- subset_with_formula %>%
      filter(variable_codename_use == problematic_variable_i)
    # print(subset_with_formula_i)
    
    formula_i <- subset_with_formula_i %>%
      pull(formula)
    print(formula_i)

    df_unclean <- df_unclean %>%
      mutate(problematic_variable_i = eval(parse(text = formula_i)))
    View(df_unclean %>%
           select(problematic_variable_i, RHQ060, RHQ010) %>%
           unique(.))
    
  }
}