# Card helper
card_box <- function(...) {
  div(style = "background: white;
      border-top: 4px solid #1F5A7A;
      border-left: 1px solid #dee2e6;
      border-right: 1px solid #dee2e6;
      border-bottom: 1px solid #dee2e6;
      border-radius: 8px;
      padding: 12px;
      margin-bottom: 10px;
      box-shadow: 0 2px 6px rgba(0,0,0,0.15);",...)
  }

title_card <- function(title, subtitle) {
  div(style = "background:#f8f9fa;
      border:1px solid #dee2e6;
      border-left:4px solid #1F5A7A;
      border-radius:8px;
      padding:12px;
      margin-top:10px;
      margin-bottom:15px;",
      h3(title, style = "margin-top:0; margin-bottom:5px;"),
      p(subtitle, style = "margin-bottom:0;"))}

############################################################################# 
# User interface
############################################################################
ui <- fluidPage(
  tags$head(tags$style(HTML("
  .nav-link.active {
  font-weight: 700 !important;
  font-size: 1.05em;}
  .nav-pills .nav-link {
  color: #1F5A7A !important;
  }
  .nav-pills .nav-link:hover {
  background-color: #eef4f7;
  }
  .nav-pills .nav-link.active {
  background-color: #1F5A7A !important;
  color: white !important;
  }
  .result-card {
    background-color: #ffffff;
    border: 1px solid #d9d9d9;
    transition: box-shadow 0.2s ease;
    border-left: 6px solid #2c7fb8;
    border-radius: 8px;
    padding: 20px;
    margin-bottom: 25px;
    box-shadow: 0 2px 6px rgba(0, 0, 0, 0.08);
  }
  .result-card.yesno-card {
  background-color: #fcfffc;
  }
  .result-card.ranking-card {
  background-color: #fdfbff;
  }
  .result-card h4 {
    margin-top: 0;
    margin-bottom: 8px;
    font-weight: 600;
  }
  .result-card p {
    color: #666666;
    margin-bottom: 15px;
  }
  .yesno-card {
    border-left-color: #41ab5d;
  }
  .ranking-card {
    border-left-color: #984ea3;
  }
  .result-card table {
  width: 100%;
  border-collapse: collapse;
  margin-top: 10px;
  }
  .result-card th {
  background-color: #f5f5f5;
  font-weight: 600;
  padding: 10px 12px;
  border-bottom: 2px solid #d9d9d9;
  text-align: center;
  }
  .result-card td {
  padding: 8px 12px;
  border-bottom: 1px solid #ececec;
  }
  .result-card tbody tr:hover {
  background-color: #eef6fc !important;
  }
  .result-card tbody tr:nth-child(even) {
  background-color: #fafafa;}
  .details-card {
  border-left-color: #6c757d;}
  details summary {
  padding: 4px 0;
  }
  details summary:hover {
  color: #1F5A7A;
  }
  details[open] summary {
  margin-bottom: 15px;}
  .details-card table {
  font-size: 0.9rem;}
  .details-card th {
  position: sticky;
  top: 0;}"))),
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1F5A7A",
                   secondary = "#6C757D", success = "#4C956C"),
  
  div(style = "
    background-color: #f5f5f5;
    border:1px solid #dee2e6;
    border-radius:8px;
    padding:15px;
    margin-bottom:15px;
    margin-top:15px;
  ",
    
    h2("Expert Elicitation Application", style = "margin-top:0; margin-bottom:5px;"),
    p(class = "text-muted",
      "Visualize expert estimates, pooled distributions, and elicitation results.",
      style = "margin-bottom:0;")),
  
  sidebarLayout(sidebarPanel(
    width=3,
    conditionalPanel(
      condition = "input.main_tab == 'expert'",
      card_box(tags$details(
        open = TRUE,
        tags$summary(style = "cursor:pointer; font-weight:600; 
                     font-size:18px; user-select:none;",
                     icon("database"), " Data"),
        br(),
        radioButtons("data_source", "Data source",
                     choices = c("Demo data" = "demo",
                                 "Upload CSV" = "csv",
                                 "Google Sheets" = "google"),
                     selected = "demo"),
        conditionalPanel(condition = "input.data_source == 'csv'",
                         fileInput("csv_file", "Upload Expert Responses",
                                   accept = c(".csv", "text/csv")),
                         downloadButton("download_template",
                                        "Download Template & Example Data",
                                        class = "btn-default btn-sm"),
                         br(),
                         helpText(tags$small(tags$b("Note: "),
                           "Question_Text is optional but recommended. When provided, the question is displayed within the application when a single question is selected."))),
        conditionalPanel(condition = "input.data_source == 'google'",
                         actionButton("refresh_sheet",
                                      strong("Get Latest Expert Responses"),
                                      class = "btn-primary btn-sm"))))),
    
    # ============================================================
    # QUESTIONS
    # ============================================================
    card_box(tags$details(open = TRUE,
        tags$summary(style = "cursor:pointer; font-weight:600; 
          font-size:18px; user-select:none;",
          icon("list-check"), " Questions"),
        br(),
        uiOutput("question_filter_ui"),
        uiOutput("round_filter_ui"))),
    
    # ============================================================
    # ANALYSIS OPTIONS
    # ============================================================
    conditionalPanel(
      condition = "input.main_tab != 'expert' && input.main_tab != 'summary' &&
      output.show_display_options",
    card_box(tags$details(
      open = TRUE,
      tags$summary(
      style = "cursor: pointer; font-weight: 600; 
      font-size: 18px; user-select:none;",
      icon("sliders"), "Display Options"),
      br(),
      conditionalPanel(condition = "input.main_tab != 'hist'",
                       checkboxInput("show_individual", "Show individual expert curves", TRUE)),
      
      div(style = "display:flex; align-items:center; margin-bottom:10px;",
          checkboxInput("show_AC_mix", "Show assessment confidence-weighted mixture",TRUE),
          div(style = "margin-left:6px; margin-top:-8px;",
              bslib::tooltip(icon("circle-info"),
                             "Displays pooled distributions and summary statistics weighted according to participant assessment confidence scores."))),

      tags$details(tags$summary(
        style = "cursor: pointer; font-weight: 600; user-select:none;", "Advanced analysis settings"),
        br(),
        tagList(tags$label("PERT shape (lambda)",
                           bslib::tooltip(icon("circle-info"),
                                          "Controls how strongly the PERT distribution concentrates around the best guess estimate. Larger values place greater weight on the best guess.")),
                numericInput("lambda", NULL, value = 4, min = 1, step = 1)),
        tagList(tags$label("Mixture draws", bslib::tooltip(icon("circle-info"),
                                                           "Number of Monte Carlo samples used when estimating summary statistics from the pooled distributions. Larger values reduce simulation variability.")),                                      
                numericInput("Nsim", NULL, value = 10000, min = 1000, step = 1000))
        )))),
    
    # ============================================================
    # ADVANCED COLUMN MAPPING
    # ============================================================
    conditionalPanel(condition = "input.main_tab == 'expert'",
                     card_box(tags$details(tags$summary(
      style = "cursor: pointer; font-weight: 600; font-size: 18px; user-select:none;",
      icon("gear"),"Column Mapping"),
      br(),
      helpText(
        "Change these settings only if the input data columns are not detected correctly."),
      uiOutput("colmap_ui")))),
    
    # ============================================================
    # DOWNLOADS
    # ============================================================
    card_box(tags$details(tags$summary(
      style = "cursor: pointer; font-weight: 600; 
      font-size: 18px; user-select:none;", icon("download"),"Downloads"),
      tags$div(style = "margin-bottom: 6px;"),
      downloadButton("download_participants_png", "Expert Estimates (PNG)", width = "100%"),
      tags$div(style = "margin-bottom: 6px;"),
      downloadButton("download_density_png", "Pooled Estimates (PNG)", width = "100%"),
      tags$div(style = "margin-bottom: 6px;"),
      downloadButton("download_cdf_png", "CDFs (PNG)", width = "100%"),
      tags$hr(),      
      tags$div(style = "margin-bottom: 6px;"),
      downloadButton("download_summary", "Elicitation Summaries (ZIP)", width="100%"),
      tags$div(style = "margin-bottom: 6px;"),
      downloadButton("download_all_plots_zip", "Analysis Plots (ZIP)", width="100%"))),
    
    actionButton("run", icon = icon("play"), "Run / Refresh Analysis",
                 class = "btn-primary btn-lg", width = "100%"),
    br(),
    div(style = "color: #6c757d;
    font-size: 12px;
    border-top:1px solid #dee2e6;
    margin-top:20px;
    padding-top:12px;
    padding-bottom:12px;",
        tags$strong("Expert Elicitation Application"),
        tags$br(),
        "Developed by Karl Lamothe, Fisheries and Oceans Canada",
        tags$br(),
        "Version 3.0.0",
        " | Last updated: December 2026")),
    
    ############################################################################
    ############################################################################
    # main panel
    ############################################################################
    ############################################################################
    mainPanel(width=9, tabsetPanel(
      id = "main_tab",type="pills",
      tabPanel(tagList(icon("users"),"Expert Estimates"), value='expert',
               title_card("Individual Expert Responses",
                          "Displays individual expert responses and estimates for each question and elicitation round."),
               uiOutput("question_panel_expert"),
               uiOutput("plot_participants_container")),
      
      tabPanel(tagList(icon("chart-area"),"Pooled Estimates"),
               title_card("Pooled Expert Estimates",
                          paste("Displays pooled group results derived from expert responses.")),
               uiOutput("question_panel_density"),
               uiOutput("plot_density_ui")),
      
      tabPanel(tagList(icon("chart-line"),"CDF"),
               title_card("Cumulative Probability",
                          "Displays cumulative pooled results where applicable."),
               uiOutput("question_panel_cdf"),
               uiOutput("plot_cdf_ui")),
      
      tabPanel(tagList(icon("clipboard-list"),"Summary"),
               value="summary",
               title_card("Elicitation Summary",
                          paste("Summary statistics and pooled results for each question and elicitation round.",
                                "For multi-round elicitations, changes represent Round 2 minus Round 1.")),
               uiOutput("question_panel_summary"),
               uiOutput("summary_dashboard"),
               uiOutput("round_comparison_ui"),
               uiOutput("yesno_results_ui"),
               uiOutput("ranking_results_ui"),
               div(class = "result-card details-card",
                   tags$details(tags$summary(
                     style = "cursor: pointer;font-weight: 600;font-size: 20px;","Detailed Results" ),
                     p("Question-level results for all respondents, rounds, and elicitation statistics."),
                     div(style = "font-size: 15px;", 
                         tableOutput("summary_table")))),
               tags$hr(),
               h4("Definitions"),
               tags$ul(tags$li(
                 tags$b("Equal-weight mean (EqW): "),
                 "Pooled estimate calculated by giving all experts equal influence."),
                
                 tags$li(tags$b("Assessment confidence (AC): "),
                        "A participant's self-reported confidence in their response."),

                tags$li(tags$b(
                  "Confidence-weighted mean: "),
                  "Pooled estimate calculated by weighting participant responses according to their reported assessment confidence."),
                
                tags$li(tags$b("Average assessment confidence: "),
                        "Mean confidence reported by participating experts."),
                
                tags$li(tags$b("Δ Equal-weight mean: "),
                        "Change in the equal-weight pooled estimate betwee rounds (Round 2 minus Round 1)."),
                
                tags$li(tags$b("Δ Confidence-weighted mean: "),
                        "Change in the confidence-weighted pooled estimate between rounds (Round 2 minus Round 1)."),
                
                tags$li(tags$b("Δ Assessment confidence: "),
                        "Change in average assessment confidence between rounds (Round 2 minus Round 1)."),
                
                tags$li(tags$b("Equal-weight Yes (%): "),
                        "Percentage of experts selecting 'Yes' when all experts contribute equally."),
                
                tags$li(tags$b("Confidence-weighted Yes (%): "),
                        "Percentage support for 'Yes' after weighting responses by reported assessment confidence."),
                
                tags$li(tags$b("Mean rank: "),
                        "Average ranking assigned to an option across all experts. Lower values indicate higher preference."),
                
                tags$li(tags$b("First-place votes: "),
                        "Number of experts who ranked an option first."),
                
                tags$li(tags$b("Δ Rank: "),
                        "Change in an option's ranking position between rounds (Round 2 minus Round 1)."),
                
                tags$li(tags$b("Δ Mean rank: "),
                        "Change in an option's average rank between rounds (Round 2 minus Round 1)."),
                
                tags$li(tags$b("Δ First-place votes: "),
                        "Change in the number of first-place rankings received between rounds (Round 2 minus Round 1).")))))))
