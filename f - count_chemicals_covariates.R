count_chemicals_covariates <- function(dataset_merged
                                       , df_chemicals_original
                                       , outcome_variables
                                       , vector_covariates
                                       , dataset_dictionary)
{
  library(sjlabelled)
  library(tidyverse)
  
  chemicals <- colnames(df_chemicals_original) %>%
    intersect(.
              , colnames(dataset_merged)) %>%
    .[!(. %in% c("SEQN", "SEQN_new", "SDDSRVYR"))]
  # print(chemicals)
  # View(chemicals)
  
  subset_merged <- dataset_merged %>%
    select(all_of(vector_covariates)
           , all_of(outcome_variables)
           , all_of(chemicals))

  count_num_measurements <- function(x
                                     , dataset_merged)
  {
    codename_i <- x
    print(codename_i)

    subset_chem_covariates <- dataset_merged %>%
      select(all_of(codename_i)
             , all_of(outcome_variables)
             , all_of(vector_covariates)) %>%
      na.omit(.)
    # print(colnames(subset_chem_covariates))
    
    df_unique_value_per_covariates <- subset_chem_covariates %>%
      map_int(~ n_distinct(.)) 
    # print(df_unique_value_per_covariates)
    
    num_unique_values <- df_unique_value_per_covariates[codename_i] %>%
      as.numeric(.)
    # print(num_unique_values)
    
    index_codenames_less_than_2_unique_values <- which(df_unique_value_per_covariates < 2) %>%
      as.numeric(.)
    
    is_empty <- ifelse(length(index_codenames_less_than_2_unique_values) == 0
                       , TRUE
                       , FALSE)
    
    if(is_empty == TRUE) 
    {
      vector_covariates <- vector_covariates
      
    } else {
      
      # print(index_codenames_less_than_2_unique_values)
      # print(names(df_unique_value_per_covariates))
      problematic_codenames <- names(df_unique_value_per_covariates)[index_codenames_less_than_2_unique_values]
      # print(problematic_codenames)
      
      vector_covariates <- discard(vector_covariates
                                   , ~ .x %in% problematic_codenames)
      # print(vector_covariates)
      
    }
    
    name_i <- get_label(dataset_merged[,codename_i])
    # print(name_i)
    
    num_measurements <- nrow(subset_chem_covariates)

    cycles_unique <- unique(subset_chem_covariates$SDDSRVYR) %>%
      sort(.) 
    # print(cycles_unique)

    num_cycles <- length(cycles_unique)
    # print(num_cycles)

    cycles_unique_string <- toString(cycles_unique)
    
    num_deaths <- subset_chem_covariates %>%
      filter(VNCANCERMOR == 1) %>%
      nrow(.)
    # print(num_deaths)

    proportion_deaths <- num_deaths/num_measurements
    
    variance_chem <- var(subset_chem_covariates[,codename_i])
    
    chem_regression_formula <- paste(codename_i
                                     , " ~ "
                                     , paste(vector_covariates
                                             , collapse = " + ")
                                     , sep = "")
    # print(chem_regression_formula)
    
    no_covariates <- ifelse(length(vector_covariates) == 0
                            , TRUE
                            , FALSE)
    
    if(no_covariates == TRUE)
    {
      r.squared <- NA
      
    } else {
      chem_model <- lm(formula = chem_regression_formula
                       , data = subset_chem_covariates)
      # print(summary(chem_model))
      
      r.squared <- summary(chem_model)$r.squared
      
    }
    
    range_hazard_ratios <- seq(from = 1
                               , to = 3
                               , by = 0.01)
    
    power_calculations <- powerEpiCont.default(n = num_measurements
                                               , theta = range_hazard_ratios
                                               , sigma2 = variance_chem
                                               , psi = proportion_deaths
                                               , rho2 = r.squared
                                               , alpha = 0.05)
    
    hazard_ratio_at_least_80_power <- which(power_calculations > 0.8) %>%
      min(.) %>%
      range_hazard_ratios[.]
    # print(hazard_ratio_at_least_80_power)
    
    hazard_ratio_at_least_90_power <- which(power_calculations > 0.9) %>%
      min(.) %>%
      range_hazard_ratios[.]
    
    power_at_hazard_ratio_3 <- power_calculations[length(power_calculations)]
    
    df_stats <- data.frame("variable_codename_use" = codename_i
                           , "variable_description_use" = name_i
                           , "num_unique_values" = num_unique_values
                           , "num_measurements" = num_measurements
                           , "cycles_unique" = cycles_unique_string
                           , "num_deaths" = num_deaths
                           , "proportion_deaths" = proportion_deaths
                           , "num_cycles" = num_cycles
                           , "variance_chem" = variance_chem
                           , "r.squared" = r.squared
                           , "chem_regression_formula" = chem_regression_formula
                           , "range_hazard_ratios" = range_hazard_ratios %>%
                             toString(.)) %>%
      mutate(power = power_calculations %>%
               toString(.)) %>%
      mutate(hazard_ratio_at_least_80_power = hazard_ratio_at_least_80_power) %>%
      mutate(hazard_ratio_at_least_90_power = hazard_ratio_at_least_90_power) %>%
      mutate(power_at_hazard_ratio_3 = power_at_hazard_ratio_3)
    
    return(df_stats)
    # return(df_unique_value_per_covariates)
  }

  df_statistics <- chemicals %>%
    map(.
        , count_num_measurements
        , dataset_merged) %>%
    bind_rows
  View(df_statistics)

  return(df_statistics)
}