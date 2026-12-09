server <- function(input, output, session) {
  
  ##############################################################################
  # 1. DATA SOURCES AND DATA INGESTION
  ##############################################################################
  data <- register_data(input, output)
  raw_df <- data$raw_df
  
  ##############################################################################
  # 2. QUESTION METADATA AND FILTERS
  ##############################################################################
  question_metadata <- data$question_metadata
  
  ###############################################################################
  # 3. ANALYSIS ENGINE
  ###############################################################################
  analysis     <- register_analysis(input, raw_df, question_metadata)
  results      <- analysis$results
  plot_results <- analysis$plot_results
  
  ##############################################################################
  # 4. VISUALIZATION
  ##############################################################################
  plots <- register_plots(input, output, results, plot_results, raw_df)
  
  ###############################################################################
  # 5. SUMMARYS AND REPORTING
  ###############################################################################
  register_reports(input, output, results, plot_results)
  
  ###############################################################################
  # 6. DOWNLOADS AND EXPORTS
  ###############################################################################
  register_downloads(input, output, results, raw_df,
                     plots$build_expert_estimates_plot,
                     plots$build_density_panel_plot,
                     plots$build_cdf_panel_plot)
  
}
