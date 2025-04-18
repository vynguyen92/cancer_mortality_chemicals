stairway_plot <- function(list_regression 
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
  
  unique_variables <- df_glance %>%
    pull(variable_codename_use) %>%
    unique(.)
  # print(unique_variables)
  
  num_variables <- length(unique_variables)
  # print(num_variables)
  
  for(i in seq(num_variables))
  {
    variable_codename_i <- unique_variables[i]
    print(variable_codename_i)
    
    subset_glance_i <- df_glance %>%
      filter(variable_codename_use == variable_codename_i)
    # print(subset_glance_i)
    
    variable_type <- ifelse(nrow(subset_glance_i) == 1
                            , "categorical"
                            , "continuous")
    # print(variable_type)
    
    variable_description_i <- subset_glance_i %>%
      pull(variable_description_use) %>%
      unique(.)
    
    subset_termplot_i <- df_termplot %>%
      filter(variable_codename_use == variable_codename_i) 
    
    regression_formula_i <- subset_termplot_i %>%
      pull(regression_formula) %>%
      unique(.)
    
    simple_regression_formula_i <- subset_termplot_i %>%
      pull(simple_regression_formula) %>%
      unique(.)
    print(simple_regression_formula_i)
    
    if(is.null(vector_confounders) == TRUE)
    {
      needed_variables <- c(outcome_variables
                            , variable_codename_i) %>%
        unique(.)
      
    } else {
      
      needed_variables <- c(outcome_variables
                            , variable_codename_i
                            , vector_confounders) %>%
        unique(.)
    }
    
    if(variable_codename_i == "HEI2015_ALL")
    {
      needed_variables <- needed_variables %>%
        append(.
               , "DRXTKCAL")
      
    } else if(variable_codename_i == "RIDRETH3") {
      
      needed_variables <- needed_variables[-which(needed_variables == "RIDRETH1")]
      
    }
    
    # print(needed_variables)
    
    subset_nhanes_i <- dataset_merged %>%
      select(all_of(needed_variables)) %>%
      na.omit(.)
    # print(str(subset_nhanes_i))

    # If variable is categorical, make a forest plot
    if(variable_type == "categorical")
    {
      subset_stats_i <- subset_nhanes_i %>%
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
      # View(subset_termplot_i)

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
      # View(subset_termplot_i)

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
        ggtitle(regression_formula_i) +
        guides(color = "none") +
        xlab(variable_description_i) +
        theme(axis.text = element_text(size = 10)
              , axis.title = element_text(size = 14)
              , plot.title = element_text(size = 14
                                          , hjust = 0.5))


      plot_motif <- "forest_plot"

    # If variable is continuous, make a stairway plot
    } else if(variable_type == "continuous") {

      # View(subset_termplot_i)
      # print(colnames(subset_termplot_i))

      subset_termplot_novemtiles_i <- subset_termplot_i %>%
        filter(model_type == "novemtiles") %>%
        mutate(mean_bounds = sqrt(lower_bound_novemtiles*upper_bound_novemtiles)) %>%
        mutate(label = gsub("_", "", x))
      # View(subset_termplot_novemtiles_i)

      subset_termplot_linear_spline_i <- subset_termplot_i %>%
        filter(model_type %in% c("linear", "splines")) %>%
        mutate(x = as.numeric(x))

      # print(quantile(subset_nhanes_i %>%
      #                  pull(all_of(variable_codename_i))
      #                , probs = c(0,0.1,0.25,0.5,0.75,0.9,1)
      #                , names = FALSE))

      plot_i <- ggplot(data = subset_termplot_i) +
        geom_hline(yintercept = 1) +
        geom_rug(data = subset_nhanes_i
                 , aes(x = subset_nhanes_i %>%
                         pull(all_of(variable_codename_i))
                       , y = rep(1, nrow(subset_nhanes_i)))
                 , size = 0.2
                 , sides = "b"
                 , alpha = 0.5) +
        geom_rect(data = subset_termplot_novemtiles_i
                  , mapping = aes(xmin = lower_bound_novemtiles
                                  , xmax = upper_bound_novemtiles
                                  , ymin = exp(y_centered_lower_CI)
                                  , ymax = exp(y_centered_upper_CI)
                                  , color = model_type
                                  , fill = p.adjust(p.value
                                                    , method = "fdr"))
                  , alpha = 0.8) +
        geom_text(data = subset_termplot_novemtiles_i
                  , mapping = aes(x = mean_bounds
                                  , y = hazard_ratio
                                  , label = label)
                  , color = "black"
                  , size = 5) +
        geom_line(data = subset_termplot_linear_spline_i
                  , aes(x = x
                        , y = hazard_ratio
                        , group = model_type
                        , color = model_type)
                  , inherit.aes = FALSE
                  , linetype = "solid"
                  , size = 1.0) +
        scale_x_log10(breaks = quantile(subset_nhanes_i %>%
                                          pull(all_of(variable_codename_i))
                                        , probs = c(0,0.1,0.25,0.5,0.75,0.9,1)
                                        , names = FALSE) %>%
                        signif(., 3)) +
        scale_y_log10() +
        scale_fill_gradientn(colors = c("gray10", "gray50", "gray85", "gray95")
                             , limits = c(0, 1)
                             , breaks = c(0.01, 0.05, 0.1, 1)
                             , values = c(0, 0.01
                                          , 0.011, 0.05
                                          , 0.051, 0.1
                                          , 0.101, 1)) +
        guides(color = guide_legend(title = "Model Type"
                                    , order = 1)
               , fill = guide_colorbar(title = "FDR-adjusted p-values"
                                       , barwidth = 30
                                       , label.theme = element_text(size = 7)
                                       , nbin = 200
                                       , order = 2)) +
        ggtitle(regression_formula_i) +
        ylab("Hazard Ratios for Cancer Mortality") +
        xlab(variable_description_i) +
        scale_color_manual(values = c("#CC0000"
                                      , "#F0B707"
                                      , "#000080")) +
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
                           , simple_regression_formula_i %>%
                             gsub(" ~ "
                                  , "_"
                                  , .) %>%
                             gsub(" "
                                  , "_"
                                  , .) %>%
                             gsub("\\+"
                                  , ""
                                  , .)
                           , ".png"
                           , sep = "")

    plot_name.pdf <- paste(plot_motif
                           , "_"
                           , simple_regression_formula_i %>%
                             gsub(" ~ "
                                  , "_"
                                  , .) %>%
                             gsub(" "
                                  , "_"
                                  , .) %>%
                             gsub("\\+"
                                  , ""
                                  , .)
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