run_full_model_chemicals <- function(dataset_merged
                                     , outcome_variables 
                                     , vector_covariates 
                                     , vector_chemicals
                                     , type_models 
                                     , distribution_restrictions)
{
  library(furrr)
  library(tidyverse)
  library(parallel)
  
  # Set up parallel backend
  # plan(multisession)
  plan(sequential)
  
  combinations <- expand.grid(vector_chemicals
                              , type_models
                              , distribution_restrictions
                              , stringsAsFactors = FALSE)
  
  colnames(combinations) <- c("variable_codename_use", "type_models", "distribution_restrictions")
  View(combinations)
  
  run_individual_model <- function(variable_codename_use
                                   , type_models
                                   , distribution_restrictions
                                   , dataset_merged
                                   , vector_covariates
                                   , outcome_variables)
  {
    print(paste(variable_codename_use
                , type_models
                , distribution_restrictions))
    
    # # Use the information of the sensitivity analysis to determine the minimum and maximum percentiles
    range_percentiles <- strsplit(distribution_restrictions
                                  , "_") %>%
      unlist(.) %>%
      as.numeric(.)
    # print(range_percentiles)
    
    # Determine the minimum percentile for the sensitivity analyses
    min_perc <- range_percentiles[1]
    # print(min_perc)

    # Determine the maximum percentile for the sensitivity analysis
    max_perc <- range_percentiles[2]
    # print(max_perc)
  
    relevant_colnames <- c(variable_codename_use
                           , vector_covariates
                           , outcome_variables) %>%
      unique(.)
    # print(relevant_colnames)
    
    subset_i <- dataset_merged %>%
      select(all_of(relevant_colnames)) %>%
      na.omit(.)
    # View(subset_i)
    
    # Determine the physiological measurement corresponding to the minimum percentile for the sensitivity
    # analysis
    min_conc_perc <- quantile(subset_i[,variable_codename_use]
                              , probs = min_perc/100
                              , names = FALSE)
    # print(min_conc_perc)

    # Determine the physiological measurement corresponding to the maximum percentile for the sensitivity
    # analysis
    max_conc_perc <- quantile(subset_i[,variable_codename_use]
                              , probs = max_perc/100
                              , names = FALSE)
    # print(max_conc_perc)
    
    subset_i <- subset_i %>%
      filter(!!sym(variable_codename_use) >= min_conc_perc
             & !!sym(variable_codename_use) <= max_conc_perc)
    # print(range(subset_i[,variable_codename_use]))
    
    conc_values <- subset_i %>%
      pull(variable_codename_use)
    
    list_updated_dataset_and_transformed_columns <- transform_contin(values_of_contin = conc_values
                                                                     , dataset = subset_i
                                                                     , treatment_of_contin = type_models
                                                                     , variable_codename_use = variable_codename_use
                                                                     , df_refs = NA)
    
    # Extract the updated dataset
    updated_dataset <- list_updated_dataset_and_transformed_columns[["dataset"]]
    View(updated_dataset)
    
    # Extract the treatment pattern to be used for extract the column vectors pertaining to the transformed
    # variable 
    pattern_treated_pi <- list_updated_dataset_and_transformed_columns[["treatment_pattern"]]
    print(pattern_treated_pi)
    
  }
  
  list_regression <- future_pmap(combinations[4,]
                                 , run_individual_model
                                 , dataset_merged = dataset_merged
                                 , vector_covariates = vector_covariates
                                 , outcome_variables = outcome_variables)
  # View(list_regression)
}