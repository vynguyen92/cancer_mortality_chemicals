count_covariates_with_cancer_mort <- function(dataset_merged
                                              , dataset_covariates
                                              , dataset_dictionary
                                              , cancer_mort_variable)
{
  library(sjlabelled)
  library(tidyverse)
  
  covariates <- dataset_covariates %>%
    pull(variable_codename_use)
  # print(covariates)
  
  subset_merged <- dataset_merged %>%
    select(all_of(covariates)
           , all_of(cancer_mort_variable))
  # print(str(subset_merged))
  
  count_num_measurements <- function(x
                                     , dataset_merged)
  {
    
    name_i <- x
    print(name_i)
    
    subset_i <- dataset_merged %>%
      select(all_of(x)
             , all_of(cancer_mort_variable)) %>%
      na.omit(.)
    # print(nrow(subset_i))
    
    num_measurements <- nrow(subset_i)

    df_chem_cycles <- dataset_merged %>%
      select(all_of(x)
             , all_of(cancer_mort_variable)
             , SDDSRVYR) %>%
      na.omit(.)
    # View(df_chem_cycles)

    cycles_unique <- unique(df_chem_cycles$SDDSRVYR) %>%
      sort(.)
    # print(cycles_unique)

    num_cycles <- length(cycles_unique)

    cycles_unique_string <- toString(cycles_unique)

    df_stats <- data.frame("variable_codename_use" = name_i
                           , "num_measurements" = num_measurements
                           , "cycles_unique" = cycles_unique_string
                           , "num_cycles" = num_cycles)
    
    return(df_stats)
  }
  
  df_all_statistics <- covariates %>%
    map(.
        , count_num_measurements
        , subset_merged) %>%
    bind_rows %>%
    left_join(.
              , dataset_covariates %>%
                select(variable_codename_use
                       , variable_description_use) %>%
                unique(.) %>%
                filter(variable_description_use != "")) %>%
    relocate(variable_description_use
             , .after = variable_codename_use)
  
  df_all_statistics[which(df_all_statistics$variable_codename_use == "HEI2015_ALL")
                    , "variable_description_use"] <- "Healthy Eating Index 2015"
  
  return(df_all_statistics)
}