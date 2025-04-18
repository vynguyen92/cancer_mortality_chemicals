run_regressions_all_confounders <- function(dataset_merged
                                            , dataset_covariates
                                            , vector_confounders
                                            , dataset_dictionary
                                            , cancer_mort_variable)
{
  library(tidyverse)
  library(survival)
  library(broom)
  library(splines)
  library(purrr)
  
  list_stats <<- list()
  list_stats[["glance"]] <- list()
  list_stats[["tidy"]] <- list()
  list_stats[["termplot"]] <- list()
  
  run_model <- function(x
                        , df_nhanes_merged
                        , dataset_covariates
                        , cancer_mort_variable
                        , vector_confounders)
  {
    library(splines)
    
    combination_i <- x %>%
      strsplit(.
               , split = ", ") %>%
      unlist(.)
    print(combination_i)
    
    treatment_i <- combination_i[1]
    # print(treatment_i)
    
    name_i <- combination_i[2]
    # print(name_i)
    
    

    
    if(name_i == "HEI2015_ALL")
    {
      variable_needed <- c(name_i
                           , vector_confounders
                           , "DRXTKCAL"
                           , cancer_mort_variable) %>%
        unique(.)
      
    } else if(name_i == "RIDRETH3") {
      
      vector_confounders <- vector_confounders[-which(vector_confounders == "RIDRETH1")]
      
      variable_needed <- c(name_i
                           , vector_confounders
                           , cancer_mort_variable) %>%
        unique(.)
      
    } else {
      
      variable_needed <- c(name_i
                           , vector_confounders
                           , cancer_mort_variable) %>%
        unique(.)
    }
    # print(variable_needed)
    
    subset_i <- df_nhanes_merged %>%
      select(all_of(variable_needed)) %>%
      na.omit(.)
    
    updated_vector_confounders <- discard(variable_needed, ~ .x %in% c(name_i
                                                                       , cancer_mort_variable))
    # print(updated_vector_confounders)
    
    if(name_i == "DRXT_A_DRINKS")
    {
      subset_i[,name_i] <- log(subset_i[,name_i])
    }
    
    if(treatment_i == "linear")
    {
      regression_formula <- paste("Surv(time = PERMTH_INT, event = VNCANCERMOR) ~ "
                                  , name_i
                                  , sep = "")
      
    } else if(treatment_i == "novemtiles") {
      
      step_size <- 1/9
      
      ntile_labels <- paste0("_", seq(9))
      
      values_of_contin <- subset_i %>%
        pull(all_of(name_i))
      
      ntiles_contin <- unique(quantile(values_of_contin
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
      
      novemtile_contin <- cut(values_of_contin
                              , breaks = ntiles_contin
                              , labels = ntile_labels)
      # View(novemtile_contin)
      
      subset_i[,name_i] <- novemtile_contin
      
      regression_formula <- paste("Surv(time = PERMTH_INT, event = VNCANCERMOR) ~ "
                                  , name_i
                                  , sep = "")
      
    } else if(treatment_i == "splines") {
      
      # Define for the number of cut-off points 
      step_size <- 1/4
      
      values_of_contin <- subset_i %>%
        pull(all_of(name_i))
      
      # Cut the continous variables into quartiles to determine the cut-off points or knots
      ntiles_contin <- quantile(values_of_contin
                                , na.rm = TRUE
                                , probs = seq(0, 1, by = step_size)
                                , names = FALSE)
      
      # Define a vector to contain the cut-off points, which is all boundaries except the minimum and 
      # maximum ones
      ntiles_contin <- ntiles_contin[2:((1/step_size))]
      # print(ntiles_contin)
      
      spline_motif <- paste("bs(x = "
                            , name_i
                            , ", knots = c("
                            , ntiles_contin %>%
                              paste0(., collapse = ", ")
                            , ")"
                            , ", degree = 3)"
                            , sep = "")
      # print(spline_motif)
      
      regression_formula <- paste("Surv(time = PERMTH_INT, event = VNCANCERMOR) ~ "
                                  , spline_motif
                                  , sep = "")
    }
    
    regression_formula <- paste(regression_formula
                                , " + "
                                , paste(updated_vector_confounders
                                        , collapse = " + ")
                                , sep = "")
    
    simple_regression_formula <- paste("cancer mortality ~ "
                                       , name_i 
                                       , " + "
                                       , paste(updated_vector_confounders
                                               , collapse = " + ")
                                       , sep = "")
    # print(regression_formula)
    
    list_coxph <- coxph(formula = as.formula(regression_formula)
                        , data = subset_i)
    # View(list_coxph)
    
    coxph_tidy <- list_coxph %>%
      tidy(.)
    # View(coxph_tidy)
    
    coxph_glance <- list_coxph %>%
      glance(.)
    # View(coxph_glance)
    
    coxph_termplot <- list_coxph %>%
      termplot(.
               , se = TRUE
               , plot = FALSE) %>%
      .[[name_i]]
    # View(coxph_termplot)
    
    variable_type <- dataset_covariates %>%
      filter(variable_codename_use == name_i) %>%
      pull(variable_type)
    # print(variable_type)
    
    if(variable_type == "continuous" & treatment_i %in% c("linear", "splines"))
    {
      center <- coxph_termplot %>%
        filter(x == min(coxph_termplot$x)) %>%
        pull(y)
      # print(center)
      
      coxph_termplot <- coxph_termplot %>%
        mutate(y_centered = y - center)
      
    } else if(variable_type == "continuous" & treatment_i == "novemtiles") {
      
      coxph_termplot <- coxph_termplot %>%
        mutate(lower_bound_novemtiles = lower_bound_novemtiles) %>%
        mutate(upper_bound_novemtiles = upper_bound_novemtiles) %>%
        mutate(y_centered = y) %>%
        relocate(lower_bound_novemtiles
                 , .after = x) %>%
        relocate(upper_bound_novemtiles
                 , .after = lower_bound_novemtiles)
      
      
    } else if(variable_type == "categorical") {
      coxph_termplot <- coxph_termplot %>%
        mutate(y_centered = y)
    }
    # View(coxph_termplot)
    
    coxph_termplot <- coxph_termplot %>%
      mutate(x = as.character(x)) %>%
      mutate(y_centered_lower_CI = y_centered - 1.96*se) %>%
      mutate(y_centered_upper_CI = y_centered + 1.96*se) %>%
      mutate(statistic = ifelse(y_centered == 0 & se == 0
                                , NA
                                , y_centered/se))
    
    degrees_of_freedom <- coxph_glance$nobs - nrow(coxph_tidy)
    # print(degrees_of_freedom)
    
    coxph_termplot <- coxph_termplot %>%
      mutate(p.value = 2*pt(-abs(statistic)
                            , df = degrees_of_freedom))
    # View(coxph_termplot)
    
    list_stats[["tidy"]][[x]] <<- coxph_tidy %>%
      mutate(regression_formula = regression_formula) %>%
      mutate(variable_codename_use = name_i) %>%
      mutate(model_type = treatment_i) %>%
      mutate(simple_regression_formula = simple_regression_formula)
    # View(list_stats[["tidy"]][[name_i]])
    
    list_stats[["glance"]][[x]] <<- coxph_glance %>%
      mutate(regression_formula = regression_formula) %>%
      mutate(variable_codename_use = name_i) %>%
      mutate(model_type = treatment_i) %>%
      mutate(simple_regression_formula = simple_regression_formula)
    
    list_stats[["termplot"]][[x]] <<- coxph_termplot %>%
      mutate(regression_formula = regression_formula) %>%
      mutate(variable_codename_use = name_i) %>%
      mutate(model_type = treatment_i) %>%
      mutate(simple_regression_formula = simple_regression_formula)
    
    # View(list_stats[["termplot"]][[name_i]])
    
    return(list_stats)
    
  }
  
  models_types <- c("linear"
                    , "novemtiles"
                    , "splines")
  
  covariates <- dataset_covariates %>%
    pull(variable_codename_use)
  # print(covariates)
  
  combination_models_covariates <- expand.grid(models_types
                                               , covariates) %>%
    rename(models_types = Var1) %>%
    rename(variable_codename_use = Var2) %>%
    left_join(.
              , dataset_covariates %>%
                select(variable_codename_use
                       , variable_type)) %>%
    mutate(remove = ifelse(models_types %in% c("splines", "novemtiles") 
                           & variable_type == "categorical"
                           , "yes"
                           , "no")) %>%
    filter(remove == "no") %>%
    select(-remove) %>%
    mutate(combination = paste(models_types
                               , variable_codename_use
                               , sep = ", "))
  
  list_regression_statistics <- combination_models_covariates %>%
    pull(combination) %>%
    # .[c(1:8)] %>%
    map(.
        , run_model
        , dataset_merged
        , dataset_covariates
        , cancer_mort_variable
        , vector_confounders)
  # View(list_regression_statistics)
  
  df_all_glance <- list_stats[["glance"]] %>%
    reduce(.
           , full_join) %>%
    relocate(variable_codename_use) %>%
    left_join(.
              , dataset_covariates %>%
                select(variable_codename_use
                       , variable_description_use)) %>%
    relocate(variable_description_use
             , .after = variable_codename_use) %>%
    relocate(model_type
             , .after = variable_description_use)
  
  df_all_tidy <- list_stats[["tidy"]] %>%
    reduce(.
           , full_join) %>%
    mutate(hazard_ratio = exp(estimate)) %>%
    relocate(hazard_ratio
             , .after = estimate) %>%
    relocate(variable_codename_use) %>%
    left_join(.
              , dataset_covariates %>%
                select(variable_codename_use
                       , variable_description_use)) %>%
    relocate(variable_description_use
             , .after = variable_codename_use) %>%
    relocate(model_type
             , .after = variable_description_use)
  # View(df_all_tidy)
  
  df_all_termplot <- list_stats[["termplot"]] %>%
    reduce(.
           , full_join) %>%
    mutate(hazard_ratio = exp(y_centered)) %>%
    relocate(variable_codename_use) %>%
    left_join(.
              , dataset_covariates %>%
                select(variable_codename_use
                       , variable_description_use)) %>%
    relocate(variable_description_use
             , .after = variable_codename_use) %>%
    relocate(model_type
             , .after = variable_description_use)
  
  list_regression_all <- list("tidy" = df_all_tidy
                              , "glance" = df_all_glance
                              , "termplot" = df_all_termplot)
  
  return(list_regression_all)
}