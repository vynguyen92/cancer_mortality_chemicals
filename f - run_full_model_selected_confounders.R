run_full_model_selected_confounders <- function(dataset_merged
                                                , dataset_covariates
                                                , dataset_dictionary
                                                , cancer_mort_variable)
{
  library(tidyverse)
  library(survival)
  library(broom)
  library(splines)
  library(purrr)
  
  print(colnames(dataset_covariates))
  
  df_selected_covariates <- dataset_covariates %>%
    filter(include_for_voe == "yes") 
  # print(df_selected_covariates)
  
  selected_covariates <- df_selected_covariates %>%
    pull(variable_codename_use)
  # print(selected_covariates)
  
  subset_merged <- dataset_merged %>%
    select(all_of(selected_covariates)
           , all_of(cancer_mort_variable)) %>%
    na.omit(.)
  # print(dim(subset_merged))
  
  num_selected_covariates <- length(selected_covariates)
  
  list_novemtiles <- list()
  
  for(i in seq(num_selected_covariates))
  {
    selected_covariate_i <- selected_covariates[i]
    print(selected_covariate_i)
    
    df_covariate_i <- df_selected_covariates %>%
      filter(variable_codename_use == selected_covariate_i)
    # print(df_covariate_i)
    
    transform_i <- df_covariate_i %>%
      pull(transform)
    # print(transform_i)
    
    measurements_variable_i <- subset_merged[,selected_covariate_i]
    
    if(transform_i == "linear")
    {
      is_numeric <- is.numeric(measurements_variable_i)
      # print(is_numeric)
      
      if(is_numeric == TRUE) {
        
      } else {
        
        subset_merged[,selected_covariate_i] <- as.numeric(measurements_variable_i)
      
      }
      
    } else if(transform_i == "categorical") {
      
      is_factor <- is.factor(measurements_variable_i)
      # print(is_factor)
      
      if(is_factor == TRUE)
      {
        
        unique_values <- unique(measurements_variable_i) %>% 
          sort(.) %>%
          as.character()
        # print(unique_values)
        
        levels_variable <- levels(measurements_variable_i)
        # print(levels_variable)
        
        are_values_and_levels_the_same <- identical(unique_values
                                                    , levels_variable)
        
        if(are_values_and_levels_the_same == FALSE) 
        {
          subset_merged[,selected_covariate_i] <- measurements_variable_i %>%
            as.character(.) %>%
            factor(.
                   , levels = unique_values)
          # print(levels(subset_merged[,selected_covariate_i]))
        }
        
      } else {
        subset_merged[,selected_covariate_i] <- as.factor(measurements_variable_i)
      }
      
    } else if(transform_i == "log10") {
      
      # print(unique(subset_merged[,selected_covariate_i]))
      subset_merged[,selected_covariate_i] <- log10(measurements_variable_i)
      # print(unique(subset_merged[,selected_covariate_i]))
      
    } else if(transform_i == "novemtiles") {
      
      step_size <- 1/9
      
      ntile_labels <- paste0("_", seq(9))
      
      ntiles_contin <- unique(quantile(measurements_variable_i
                                       , na.rm = TRUE
                                       , probs = seq(0, 1, by = step_size)
                                       , names = FALSE))
      # print(ntiles_contin)
      
      lower_bound_novemtiles <- ntiles_contin[1:(length(ntiles_contin)-1)]
      upper_bound_novemtiles <- ntiles_contin[2:length(ntiles_contin)]
      # Adjust the lower bound to ensure inclusion
      ntiles_contin[1] <- min(ntiles_contin, na.rm = TRUE) - 1
      # print(ntiles_contin)
      
      # Adjust labels if the number of quantile boundaries is less than expected
      ntile_labels <- ntile_labels[seq_along(ntiles_contin) - 1]
      # print(ntile_labels)
      
      list_novemtiles[[selected_covariate_i]] <- data.frame(x = ntile_labels
                                                            , lower_bound_novemtiles = lower_bound_novemtiles
                                                            , upper_bound_novemtiles = upper_bound_novemtiles)
      
      novemtile_contin <- cut(measurements_variable_i
                              , breaks = ntiles_contin
                              , labels = ntile_labels)
      
      # View(unique(cbind(measurements_variable_i, novemtile_contin)))
      subset_merged[,selected_covariate_i] <- novemtile_contin %>%
        relevel(., ref = "_5")
      
    } else {
      
      print("Not applicable transformation for variable")
      
    }
  }
  
  # View(list_novemtiles)
  
  list_coxph <- coxph(formula = Surv(time = PERMTH_INT, event = VNCANCERMOR) ~ .
                      , data = subset_merged)

  coxph_tidy <- list_coxph %>%
    tidy(.) %>%
    mutate(hazard_ratio = exp(estimate)) %>%
    relocate(hazard_ratio
             , .after = estimate)
  # View(coxph_tidy)

  coxph_glance <- list_coxph %>%
    glance(.)
  # View(coxph_glance)
  
  coxph_termplot <- list_coxph %>%
    termplot(.
             , se = TRUE
             , plot = FALSE) %>%
    merge_termplot_together(.
                            , df_covariates = df_selected_covariates
                            , list_novemtiles = list_novemtiles
                            , df_tidy = coxph_tidy
                            , df_glance = coxph_glance) %>%
    left_join(.
              , dataset_covariates %>%
                select(variable_codename_use
                       , variable_description_use
                       , transform)) %>%
    relocate(variable_description_use
             , .after = variable_codename_use) %>%
    mutate(hazard_ratio = exp(y_centered))
  # View(coxph_termplot)
  
  list_regression_all <- list("tidy" = coxph_tidy
                              , "glance" = coxph_glance
                              , "termplot" = coxph_termplot)
  
  return(list_regression_all)
}