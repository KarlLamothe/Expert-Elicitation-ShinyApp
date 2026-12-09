tab_cdf_ui <- function() {
  tabPanel(tagList(icon("chart-line"),"CDF"),
           title_card("Cumulative Probability",
                      "Displays cumulative pooled results where applicable."),
           uiOutput("question_panel_cdf"),
           uiOutput("plot_cdf_ui"))
}