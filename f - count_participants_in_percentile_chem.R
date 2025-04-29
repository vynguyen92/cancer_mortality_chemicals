count_participants_in_percentile_chem <- function(dataset_merged
                                                  , outcome_variables
                                                  , vector_covariates
                                                  , vector_chemicals)
{
  count_partcipants_for_each_measurement <- function(chemical_name
                                                     , vector_covariates
                                                     , outcome_variables
                                                     , dataset_merged)
  {
    print(chemical_name)
    
    relevant_colnames <- c(chemical_name
                           , vector_covariates
                           , outcome_variables) %>%
      unique(.)
    
    subset_chem <- dataset_merged %>%
      select(all_of(relevant_colnames)) %>%
      na.omit(.)
    # print(str(subset_chem))
    
    chemical_measurements <- subset_chem %>%
      pull(all_of(chemical_name))
    # print(str(chemical_measurements))
    
    df_counts <- data.frame("measurements" = chemical_measurements) %>%
        count(measurements
              , name = "count")
    # View(df_counts)
    
    ecdf_function <- ecdf(chemical_measurements)
    # print(ecdf_function)

    unique_measurements <- chemical_measurements %>%
      unique(.) %>%
      sort(.)
    
    percentile_measurements <- ecdf_function(unique_measurements)*100 
    # print(percentile_measurements)
    
    
    df_measurement_above_threshold_perc <- data.frame("measurements" = unique_measurements
                                                      , "percentile" = percentile_measurements) %>%
      full_join(.
                , df_counts
                , by = "measurements") %>%
      mutate(variable_codename_use = chemical_name) %>%
      relocate(variable_codename_use)
    # View(df_measurement_above_threshold_perc)
    
    # perc_interest <- quantile(x = chemical_measurements
    #                       , probs = percentile/100
    #                       , names = FALSE)
    # # print(perc_interest)
    
    
    
    # index_above_threshold <- which(chemical_measurements > perc_interest)
    # 
    # num_participants_greater_perc <- length(index_above_threshold)
    # # print(num_participants_greater_perc)
    #   
    # chemical_measurements_above_threshold <- chemical_measurements[index_above_threshold]
    # # print(chemical_measurements_above_threshold %>%
    # #         sort(.))
    # # print(table(chemical_measurements_above_threshold))
    # 
    # df_counts <- data.frame("measurements" = chemical_measurements_above_threshold) %>%
    #   count(measurements
    #         , name = "count")
    # # print(df_counts)
    # 
    # unique_chemical_measurements_above_threshold <- chemical_measurements_above_threshold %>%
    #   unique(.) %>%
    #   sort(.)
    # # print(chemical_measurements_above_threshold)
    # 
    # ecdf_function <- ecdf(chemical_measurements)
    # # print(ecdf_function)
    # 
    # 
    # percentile_measurements_above_threshold <- ecdf_function(unique_chemical_measurements_above_threshold)*100
    # # print(percentile_measurements_above_threshold)
    # 
    # df_measurement_above_threshold_perc <- data.frame("measurements" = unique_chemical_measurements_above_threshold
    #                                                   , "percentile" = percentile_measurements_above_threshold) %>%
    #   full_join(.
    #             , df_counts
    #             , by = "measurements") %>%
    #   mutate(variable_codename_use = chemical_name) %>%
    #   relocate(variable_codename_use)
    # # print(df_measurement_above_threshold_perc)
    # 
    return(df_measurement_above_threshold_perc)
    
  }
  
  df_counts_by_measurement <- vector_chemicals %>%
    map(.
        , count_partcipants_for_each_measurement
        , vector_covariates
        , outcome_variables
        , dataset_merged) %>%
    bind_rows(.)
  
  return(df_counts_by_measurement)
}