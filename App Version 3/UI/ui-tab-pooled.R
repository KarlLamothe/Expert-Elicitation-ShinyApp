tab_pooled_ui <- function() {
  tabPanel(tagList(icon("chart-area"),"Pooled Estimates"),
           title_card("Pooled Expert Estimates",
                      paste("Displays pooled group results derived from expert responses.")),
           uiOutput("question_panel_density"),
           uiOutput("plot_density_ui"))
}