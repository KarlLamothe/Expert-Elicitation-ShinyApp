tab_expert_ui <- function() {
  tabPanel(tagList(icon("users"),"Expert Estimates"), value='expert',
           title_card("Individual Expert Responses",
                      "Displays individual expert responses and estimates for each question and elicitation round."),
           uiOutput("question_panel_expert"),
           uiOutput("plot_participants_container"))
}