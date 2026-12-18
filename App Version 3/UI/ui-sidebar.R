sidebar_ui <- function() {
  sidebarPanel(
    width = 3,
    div(class = "run-bar",
        actionButton("run", icon = icon("play"), "Run / Refresh Analysis",
                     class = "btn-primary btn-lg", width = "100%")),
    conditionalPanel(
      condition = "input.main_tab == 'expert'",
      sidebar_section("Data", "database", open = TRUE,
                      radioButtons("data_source", "Data source",
                                   choices = c("Demo data" = "demo",
                                               "Upload CSV" = "csv",
                                               "Google Sheets" = "google"),
                                   selected = "demo"),
                      conditionalPanel(
                        condition = "input.data_source == 'csv'",
                        fileInput("csv_file", "Upload Expert Responses",
                                  accept = c(".csv", "text/csv")),
                        downloadButton("download_template",
                                       "Download Template & Example Data",
                                       class = "btn-default btn-sm"),
                        br(),
                        helpText(tags$small(tags$b("Note: "),
                                            "Question_Text is optional but recommended. When provided, the question is displayed within the application when a single question is selected."))),
                      conditionalPanel(
                        condition = "input.data_source == 'google'",
                        actionButton("refresh_sheet", strong("Get Latest Expert Responses"),
                                     class = "btn-primary btn-sm")))),
    
    sidebar_section("Questions", "list-check", open = TRUE,
                    uiOutput("question_filter_ui"),
                    uiOutput("round_filter_ui")),
    
    conditionalPanel(
      condition = "input.main_tab != 'expert' && input.main_tab != 'summary' && output.show_display_options",
      sidebar_section("Display Options", "sliders", open = TRUE,
                      checkboxInput("show_individual", "Show individual expert curves", TRUE),
                      div(style = "display:flex; align-items:center; margin-bottom:10px;",
                          checkboxInput("show_AC_mix",
                                        "Show assessment confidence-weighted mixture", TRUE),
                          div(style = "margin-left:6px; margin-top:-8px;",
                              info_tip("Displays pooled distributions and summary statistics weighted according to participant assessment confidence scores."))),
                      tags$details(
                        tags$summary(
                          style = "cursor: pointer; font-weight: 600; user-select:none;",
                          "Advanced analysis settings"),
                        br(),
                        tagList(tags$label("PERT shape (lambda)",
                                           info_tip("Controls how strongly the PERT distribution concentrates around the best guess estimate. Larger values place greater weight on the best guess.")),
                                numericInput("lambda", NULL, value = 4, min = 1, step = 1)),
                        tagList(tags$label("Mixture draws",
                                           info_tip("Number of Monte Carlo samples used when estimating summary statistics from the pooled distributions. Larger values reduce simulation variability.")),
                                numericInput("Nsim", NULL, value = 10000, min = 1000, step = 1000)),
                        tagList(tags$label("Simulation seed",
                                           info_tip("Use the same seed, data, and settings to reproduce simulated summaries.")),
                                numericInput("simulation_seed", NULL, value = 12345,
                                             min = 0, max = 2147483647, step = 1)
                        )))),
    
    conditionalPanel(
      condition = "input.main_tab == 'expert'",
      sidebar_section("Column Mapping", "gear",
                      helpText("Change these settings only if the input data columns are not detected correctly."),
                      uiOutput("colmap_ui"))),
    
    sidebar_section("Downloads", "download",
                    downloadButton("download_participants_png", "Expert Estimates (PNG)", class = "w-100 mb-2"),
                    downloadButton("download_density_png",      "Pooled Estimates (PNG)", class = "w-100 mb-2"),
                    downloadButton("download_cdf_png",          "CDFs (PNG)",             class = "w-100 mb-2"),
                    tags$hr(),
                    downloadButton("download_pdf_report",       "PDF Report",             class = "w-100 mb-2"),
                    downloadButton("download_summary",          "Elicitation Summaries (ZIP)", class = "w-100 mb-2"),
                    downloadButton("download_all_plots_zip",    "Analysis Plots (ZIP)",        class = "w-100")),
    
    br(),
    div(style = "color: #6c757d; font-size: 12px; border-top:1px solid #dee2e6;
                 margin-top:20px; padding-top:12px; padding-bottom:12px;",
        tags$strong("Expert Elicitation Application"), tags$br(),
        "Developed by Karl Lamothe, Fisheries and Oceans Canada", tags$br(),
        "Version 3.0.0", " | Last updated: December 2026")
  )
}