ui <- fluidPage(useShinyjs(),
                tags$head(includeCSS("www/styles.css")),
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1F5A7A",
                   secondary = "#6C757D", success = "#4C956C"),
  
  div(style = "...",
      h2("Expert Elicitation Application", 
         style = "margin-top:0; margin-bottom:5px;"),
      p(class = "text-muted", "Visualize expert estimates, pooled distributions, and elicitation results.",
        style = "margin-bottom:0;")),
  
  sidebarLayout(sidebar_ui(),
                mainPanel(width = 9,
                          tabsetPanel(id = "main_tab", type = "pills",
                          tab_expert_ui(),
                          tab_pooled_ui(),
                          tab_cdf_ui(),
                          tab_summary_ui()))))