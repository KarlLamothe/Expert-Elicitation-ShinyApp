tab_summary_ui <- function() {
  tabPanel(
    tagList(icon("clipboard-list"), "Summary"),
    value = "summary",
    title_card(
      "Elicitation Summary",
      paste("Summary statistics and pooled results for each question and elicitation round.",
            "For multi-round elicitations, changes represent Round 2 minus Round 1.")),
    uiOutput("question_panel_summary"),
    uiOutput("summary_dashboard"),
    uiOutput("round_comparison_ui"),
    uiOutput("yesno_results_ui"),
    uiOutput("ranking_results_ui"),
    div(class = "result-card details-card",
        tags$details(
          tags$summary(
            style = "cursor: pointer;font-weight: 600;font-size: 20px;",
            "Detailed Results"),
          p("Question-level results for all respondents, rounds, and elicitation statistics."),
          div(style = "font-size: 15px;",
              uiOutput("summary_tables_ui")))),
    tags$hr(),
    definitions_ui()
  )
}