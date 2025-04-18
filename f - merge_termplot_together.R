merge_termplot_together <- function(list_termplot
                                    , df_covariates
                                    , list_novemtiles
                                    , df_tidy
                                    , df_glance)
{
  num_variables <- length(list_termplot)
  # print(num_variables)
  
  variable_names <- names(list_termplot)
  
  list_stats <- list()
  
  for(i in seq(num_variables))
  {
    variable_i <- variable_names[i]
    print(variable_i)
    
    coxph_termplot <- list_termplot %>%
      .[[variable_i]]
    # print(str(coxph_termplot))
    
    df_covariates_i <- df_covariates %>%
      filter(variable_codename_use == variable_i)
    # print(df_covariates_i)
    
    treatment_i <- df_covariates_i %>%
      pull(transform)
    print(treatment_i)
    
    if(treatment_i == "log10")
    {
      coxph_termplot <- coxph_termplot %>%
        mutate(x = 10^x) 
      
      center <- coxph_termplot %>%
        filter(x == min(coxph_termplot$x)) %>%
        pull(y)
      # print(center)
      
      coxph_termplot <- coxph_termplot %>%
        mutate(y_centered = y - center)
      # print(str(coxph_termplot))
      
    } else if(treatment_i == "linear") {
      
      center <- coxph_termplot %>%
        filter(x == min(coxph_termplot$x)) %>%
        pull(y)
      # print(center)
      
      coxph_termplot <- coxph_termplot %>%
        mutate(y_centered = y - center)
      
    } else if(treatment_i == "categorical") {
      
      coxph_termplot <- coxph_termplot %>%
        mutate(y_centered = y)
      
    } else if(treatment_i == "novemtiles") {
      
      df_novemtiles_bounds <- list_novemtiles %>%
        .[[variable_i]]
      # print(df_novemtiles_bounds)
  
      coxph_termplot <- coxph_termplot %>%
        full_join(.
                  , df_novemtiles_bounds
                  , by = "x") %>%
        mutate(y_centered = y) %>%
        relocate(lower_bound_novemtiles
                 , .after = x) %>%
        relocate(upper_bound_novemtiles
                 , .after = lower_bound_novemtiles)
      # print(coxph_termplot)
    }
    
    coxph_termplot <- coxph_termplot %>%
      mutate(x = as.character(x)) %>%
      mutate(y_centered_lower_CI = y_centered - 1.96*se) %>%
      mutate(y_centered_upper_CI = y_centered + 1.96*se) %>%
      mutate(statistic = ifelse(y_centered == 0 & se == 0
                                , NA
                                , y_centered/se)) %>%
      mutate(variable_codename_use = variable_i) %>%
      relocate(variable_codename_use)
    
    degrees_of_freedom <- df_glance$nobs - nrow(df_tidy)
    # print(degrees_of_freedom)
    
    coxph_termplot <- coxph_termplot %>%
      mutate(p.value = 2*pt(-abs(statistic)
                            , df = degrees_of_freedom))
    
    list_stats[[variable_i]] <- coxph_termplot
    
  }
  
  df_coxph_termplot_all <- list_stats %>%
    reduce(.
           , full_join)
  
  return(df_coxph_termplot_all)
}