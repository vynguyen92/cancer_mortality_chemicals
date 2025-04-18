assortment_plots <- function(list_regression 
                             , dataset_merged 
                             , outcome_variables 
                             , vector_confounders = NULL
                             , current_directory 
                             , name_of_folder)
{
  # Determine all file names in the current working directory
  all_files_in_current_directory <- list.files()
  
  # Make a new folder if the folder doesn't exist
  if(name_of_folder %in% all_files_in_current_directory)
  {
    
  } else {
    dir.create(name_of_folder)
  }
  
  # Define a string for the working directory for the new folder
  new_working_directory <- paste(current_directory
                                 , name_of_folder
                                 , sep = "/")
  
  # Set the working directory to this new folder
  setwd(new_working_directory)
  
  df_glance <- list_regression[["glance"]]
  
  df_tidy <- list_regression[["tidy"]]
  
  df_termplot <- list_regression[["termplot"]]
  
  unique_variables <- df_termplot %>%
    pull(variable_codename_use) %>%
    unique(.)
  print(unique_variables)
  
  num_variables <- length(unique_variables)
  # print(num_variables)
  
  subset_merged <- dataset_merged %>%
    select(all_of(outcome_variables)
           , all_of(vector_confounders)) %>%
    na.omit(.)
  
  regression_formula <- paste("cancer mortality ~ "
                              , paste(unique_variables
                                      , collapse = " + ")
                              , sep = "")
  # print(regression_formula)
  
  for(i in seq(num_variables))
  {
    variable_codename_i <- unique_variables[i]
    print(variable_codename_i)
    
    subset_termplot_i <- df_termplot %>%
      filter(variable_codename_use == variable_codename_i)
    
    variable_type <- subset_termplot_i %>%
      pull(transform) %>%
      unique(.)
    # print(variable_type)
    
    variable_description_i <- subset_termplot_i %>%
      pull(variable_description_use) %>%
      unique(.)
    
    if(variable_type == "categorical")
    {
      subset_stats_i <- subset_merged %>%
        group_by(across(all_of(variable_codename_i))) %>%
        summarise(num_participants = n()) %>%
        ungroup(.) %>%
        rename(x = all_of(variable_codename_i))
      # print(subset_stats_i)
      
      subset_termplot_i <- subset_termplot_i %>%
        left_join(.
                  , subset_stats_i
                  , by = "x") %>%
        mutate(label = paste("HR = "
                             , hazard_ratio %>%
                               round(., digits = 2)
                             , "\n"
                             , "p-value = "
                             , p.value %>%
                               sprintf("%.2e", .)
                             , "\n"
                             , "N = "
                             , num_participants
                             , sep = "")) %>%
        arrange(hazard_ratio)
      # print(subset_termplot_i)
      
      if(variable_codename_i %in% c("SDDSRVYR"))
      {
        # print(subset_termplot_i$x)
        
        ordered_categories <- subset_termplot_i$x %>%
          gsub("\\s", "", .) %>%
          as.numeric(.) %>%
          sort(.) %>%
          as.character(.) %>%
          paste(" "
                , .
                , sep = "")
        # print(ordered_categories)
        
      } else if(variable_codename_i == "VNPARITY") {
        
        ordered_categories <- subset_termplot_i$x %>%
          sort(.)
        
      } else {
        ordered_categories <- subset_termplot_i$x
        
      }
      
      subset_termplot_i <- subset_termplot_i %>%
        mutate(x = factor(x
                          , levels = ordered_categories))
      
      plot_i <- ggplot(data = subset_termplot_i) +
        geom_hline(yintercept = 1) +
        geom_point(mapping = aes(x = x
                                 , y = hazard_ratio
                                 , color = x)
                   , size = 4) +
        geom_errorbar(mapping = aes(x = x
                                    , ymin = exp(y_centered_lower_CI)
                                    , ymax = exp(y_centered_upper_CI)
                                    , color = x)
                      , width = 0.2) +
        geom_text(mapping = aes(x = x
                                , y = hazard_ratio
                                , label = label)
                  , size = 3
                  , nudge_y = 0.08) +
        ylab("Hazard Ratios for Cancer Mortality") +
        ggtitle(regression_formula) +
        guides(color = "none") +
        xlab(variable_description_i) +
        theme(axis.text = element_text(size = 10)
              , axis.title = element_text(size = 14)
              , plot.title = element_text(size = 14
                                          , hjust = 0.5))
      
      
      plot_motif <- "forest_plot"
  
    } else if(variable_type %in% c("linear", "log10")) {
      
      subset_termplot_i <- subset_termplot_i %>%
        mutate(x = as.numeric(x))
      # View(subset_termplot_i)
      
      plot_i <- ggplot(data = subset_termplot_i) +
        geom_hline(yintercept = 1) +
        geom_rug(data = subset_merged
                 , aes(x = subset_merged %>%
                         pull(all_of(variable_codename_i))
                       , y = rep(1, nrow(subset_merged)))
                 , size = 0.2
                 , sides = "b"
                 , alpha = 0.5) +
        geom_ribbon(data = subset_termplot_i
                    , aes(x = x
                          , ymin = exp(y_centered_lower_CI)
                          , ymax = exp(y_centered_upper_CI))
                    , fill = "grey"
                    , alpha = 0.7) +
        geom_line(data = subset_termplot_i
                  , aes(x = x
                        , y = hazard_ratio)
                  , inherit.aes = FALSE
                  , linetype = "solid"
                  , size = 1.0) +
        scale_y_log10() +
        ylab("Hazard Ratios for Cancer Mortality") +
        xlab(variable_description_i) +
        ggtitle(regression_formula) +
        theme_bw() +
        theme(legend.position = "top"
              , legend.direction = "horizontal"
              , legend.box = "vertical"
              , legend.text = element_text(size = 11)
              , legend.title = element_text(size = 12)
              , axis.title = element_text(size = 12)
              , axis.text.y = element_text(size = 11))
      
      plot_motif <- "line_plot"
      
    } else if(variable_type == "novemtiles") {
      
      subset_termplot_novemtiles_i <- subset_termplot_i %>%
        mutate(mean_bounds = sqrt(lower_bound_novemtiles*upper_bound_novemtiles)) %>%
        mutate(label = gsub("_", "", x))
      # View(subset_termplot_novemtiles_i)
      
      plot_i <- ggplot(data = subset_termplot_i) +
        geom_hline(yintercept = 1) +
        geom_rug(data = subset_merged
                 , aes(x = subset_merged %>%
                         pull(all_of(variable_codename_i))
                       , y = rep(1, nrow(subset_merged)))
                 , size = 0.2
                 , sides = "b"
                 , alpha = 0.5) +
        geom_rect(data = subset_termplot_novemtiles_i
                  , mapping = aes(xmin = lower_bound_novemtiles
                                  , xmax = upper_bound_novemtiles
                                  , ymin = exp(y_centered_lower_CI)
                                  , ymax = exp(y_centered_upper_CI)
                                  , fill = p.adjust(p.value
                                                    , method = "fdr"))
                  , color = "black"
                  , alpha = 0.8) +
        geom_text(data = subset_termplot_novemtiles_i
                  , mapping = aes(x = mean_bounds
                                  , y = hazard_ratio
                                  , label = label)
                  , color = "black"
                  , size = 5) +
        scale_y_log10() +
        scale_fill_gradientn(colors = c("gray10", "gray50", "gray85", "gray95")
                             , limits = c(0, 1)
                             , breaks = c(0.01, 0.05, 0.1, 1)
                             , values = c(0, 0.01
                                          , 0.011, 0.05
                                          , 0.051, 0.1
                                          , 0.101, 1)) +
        guides(fill = guide_colorbar(title = "FDR-adjusted p-values"
                                       , barwidth = 30
                                       , label.theme = element_text(size = 7)
                                       , nbin = 200
                                       , order = 2)) +
        # ggtitle(regression_formula_i) +
        ylab("Hazard Ratios for Cancer Mortality") +
        xlab(variable_description_i) +
        ggtitle(regression_formula) +
        theme_bw() +
        theme(legend.position = "top"
              , legend.direction = "horizontal"
              , legend.box = "vertical"
              , legend.text = element_text(size = 11)
              , legend.title = element_text(size = 12)
              , axis.title = element_text(size = 12)
              , axis.text.y = element_text(size = 11))
      
      plot_motif <- "stairway_plot"
      
    } else {
      
      print("Error: variable type is neither categorical nor continuous.")
      
    }
    
    plot_name.png <- paste(plot_motif
                           , "_"
                           , variable_codename_i
                           , "_"
                           , "fully_adjusted"
                           , ".png"
                           , sep = "")
    
    plot_name.pdf <- paste(plot_motif
                           , "_"
                           , variable_codename_i
                           , "_"
                           , "fully_adjusted"
                           , ".pdf"
                           , sep = "")
    
    print(plot_name.png)
    ggsave(filename = plot_name.png
           , plot = plot_i
           , width = 14
           , height = 9
           , units = "in")
    print(plot_name.pdf)
    ggsave(filename = plot_name.pdf
           , plot = plot_i
           , width = 14
           , height = 9
           , units = "in")
  }
  
  # Set the directory to the folder containing the function and main scripts
  setwd(current_directory)
  
  # plot_i
}