remove_refused_or_dont_know_categories <- function(df_unclean
                                                   , df_covariates_info)
{
  subset_convert_to_na <- df_covariates_info %>%
    filter(!is.na(convert_to_NA) == TRUE)
  # print(subset_convert_to_na)
  
  problematic_variables <- subset_convert_to_na %>%
    pull(variable_codename_use) %>%
    unique(.)
  
  num_problematic_variables <- length(problematic_variables)
  
  for(i in seq(num_problematic_variables))
  {
    problematic_variable_i <- problematic_variables[i]
    # print(problematic_variable_i)
    
    subset_convert_to_na_i <- subset_convert_to_na %>%
      filter(variable_codename_use == problematic_variable_i)
    # print(subset_convert_to_na_i)
    
    value_of_categories_to_na <- subset_convert_to_na_i %>%
      pull(convert_to_NA) %>%
      strsplit(.
              , split = ", ") %>%
      unlist(.) %>%
      as.numeric(.)
    # print(value_of_categories_to_na)
    
    index_values_to_na <- which(df_unclean[,problematic_variable_i] %in% value_of_categories_to_na)
    
    # print(unique(df_unclean[index_values_to_na,problematic_variable_i] ))
    df_unclean[index_values_to_na,problematic_variable_i] <- NA
    # print(unique(df_unclean[index_values_to_na,problematic_variable_i] ))
  }
  
  df_cleaner <- df_unclean
  
  return(df_cleaner)
}