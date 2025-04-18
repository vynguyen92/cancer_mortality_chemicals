treat_variables_with_zeros <- function(df_unclean
                                       , df_covariates_info)
{
  subset_convert_to_na <- df_covariates_info %>%
    filter(!is.na(treatment_of_zeros) == TRUE)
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
    
    value_to_add <- subset_convert_to_na_i %>%
      pull(treatment_of_zeros)
    
    
    if(value_to_add == "NA")
    {
      index_values_to_na <- which(df_unclean[,problematic_variable_i] == 0)
      
      # print(unique(df_unclean[index_values_to_na,problematic_variable_i]))
      df_unclean[index_values_to_na,problematic_variable_i] <- NA
      # print(unique(df_unclean[index_values_to_na,problematic_variable_i]))
      
    } else {
      
      value_to_add <- value_to_add %>%
        as.numeric(.)
      # print(value_to_add)
      
      index_values_to_na <- which(df_unclean[,problematic_variable_i] == 0)
      # print(unique(df_unclean[index_values_to_na,problematic_variable_i]))
      df_unclean[,problematic_variable_i] <- df_unclean[,problematic_variable_i] + value_to_add
      # print(unique(df_unclean[index_values_to_na,problematic_variable_i]))
    }
  }
  
  df_cleaner <- df_unclean
  
  return(df_cleaner)
}