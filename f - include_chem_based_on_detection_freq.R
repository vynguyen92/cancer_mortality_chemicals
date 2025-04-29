include_chem_based_on_detection_freq <- function(df_stats
                                                 , threshold)
{
  df_stats_include <- df_stats %>%
    filter(perc_above_lod > threshold) %>%
    filter(grepl("replicate", variable_description_use) == FALSE)
  # View(df_stats_include)
  
  return(df_stats_include)
}