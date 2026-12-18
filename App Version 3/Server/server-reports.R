register_reports <- function(input, output, results, plot_results) {
  
  # Visual summary cards
  output$summary_dashboard <- renderUI({
    req(plot_results())
    s <- plot_results()$summaries
    q_type <- unique(na.omit(as.character(s$Question_Type)))
    
    if (length(q_type) == 0) {
      return(NULL)
    }
    q_type <- q_type[1]
    
    # Summary cards are intended for a single selected question
    n_questions <- length(unique(s$Question))
    if (n_questions != 1) {
      return(div(style = "background-color: #f5f5f5;
      border-left: 4px solid #888888;
      padding: 12px;
      border-radius: 6px;
      margin-bottom: 15px;",
                 tags$strong("Multiple questions selected"),
                 tags$br(),
                 tags$span(style = "color: #666666;",
                           "Select a single question to display the visual summary.")))
    }
    
    if (q_type == "yesno")   return(yesno_cards(s))
    if (q_type == "ranking") return(ranking_cards(plot_results()$ranking_summary_all, s))
    
    single_round_view <- !is.null(input$round_filter) && input$round_filter != "All"
    
    if (!single_round_view &&
        "Round" %in% names(s) &&
        all(c("1", "2") %in% as.character(s$Round))) {
      multi_round <- TRUE
      s1 <- s %>% filter(as.character(Round) == "1")
      s2 <- s %>% filter(as.character(Round) == "2")
    } else {
      multi_round <- FALSE
      s1 <- s
      s2 <- s
    }
    
    delta_colour <- function(x) {
      if (is.na(x)) {
        "#595959"
      } else if (x > 0) {
        "#4C956C"   # green
      } else if (x < 0) {
        "#D55E00"   # orange/red
      } else {
        "#245674"   # blue
      }
    }
    
    # Reusable card styles
    card_style <- "background-color: #f7f9fa;
    border: 1px solid #dddddd;
    border-radius: 8px;
    padding: 18px 8px;
    text-align: center;
    margin-bottom: 12px;
    min-height: 110px;"
    
    value_style <- function(colour) {
      paste0("
      font-size: 28px; font-weight: 600; color: ", colour,  ";")
    }
    label_style <- "color: #666666; font-size: 13px; margin-top: 5px;"
    
    # Use Round 2 metrics in cards for now
    if (multi_round) {
      s <- s2
      eqw_delta <- s2$EqW_Mean - s1$EqW_Mean
      AC_delta <- s2$ACW_Mean - s1$ACW_Mean
      conf_delta <- s2$Mean_AC - s1$Mean_AC
      
      fluidRow(
        # Pooled mean
        column(4, div(style = card_style,
                      div(style = value_style(delta_colour(eqw_delta)),
                          sprintf("%+.3f", eqw_delta)),
                      div(style = label_style, "Δ Equal-weight mean"))),
        
        # AC weighted mean
        column(4, div(style = card_style, div(
          style = value_style(delta_colour(AC_delta)),
          sprintf("%+.3f", AC_delta)),
          div(style = label_style, "Δ AC-weighted mean"))),
        
        # Mean Assessment confidence
        column(4, div(style = card_style,
                      div(style = value_style(delta_colour(conf_delta)),
                          paste0(sprintf("%+.1f", conf_delta), " points")),
                      div(style = label_style, "Δ Assessment confidence"))),
        
        # Equal-weight means across rounds
        column(4, div(style = card_style,
                      div(style = value_style("#245674"),
                          paste0(sprintf("%.3f", s1$EqW_Mean)," \u2192 ",
                                 sprintf("%.3f", s2$EqW_Mean))),
                      div(style = label_style, "Equal-weight mean (R1 \u2192 R2)"))),
        
        # AC-weighted means across rounds
        column(4, div(
          style = card_style,
          div(style = value_style("#245674"),
              paste0(sprintf("%.3f", s1$ACW_Mean)," \u2192 ",
                     sprintf("%.3f", s2$ACW_Mean))),
          div(style = label_style,"AC-weighted mean (R1 \u2192 R2)"))),
        
        # Number of experts
        column(4,div(style = card_style,
                     div(
                       style = value_style("#245674"), s$N_Participants),
                     div(style = label_style,"Experts"))))
    } else {
      s <- s1
      fluidRow(column(3,
                      div(style = card_style,
                          div(style = value_style("#245674"),
                              sprintf("%.3f", s$EqW_Mean)),
                          div(style = label_style, "Equal-weight mean"))),
               column(3,
                      div(style = card_style,
                          div(style = value_style("#245674"),
                              sprintf("%.3f", s$ACW_Mean)),
                          div(style = label_style, "AC-weighted mean"))),
               column(3,
                      div(style = card_style,
                          div(style = value_style("#245674"),
                              fmt_ac(s$Mean_AC)),
                          div(style = label_style, "Average assessment confidence"))),
               column(3, 
                      div(style = card_style,
                          div(style = value_style("#245674"),
                              s$N_Participants),
                          div(style = label_style, "Experts"))))
    }})
  
  ###############################################################################
  # REPORTING
  # Summary dashboards and tables
  ###############################################################################
  output$round_comparison_ui <- renderUI({
    req(results())
    summ <- results()$summaries %>%
      filter(Question_Type %in% c("probability", "numeric"))
    
    if (nrow(summ) == 0) {
      return(NULL)
    }
    div(class = "result-card",
        tagList( h4("Round Comparison"),
                 p("Changes in pooled estimates and assessment confidence between Round 1 and Round 2 for probability or numeric style questions."),
                 tableOutput("round_comparison_table")))
  })
  
  output$round_comparison_table <- renderTable({
    req(results())
    if (!is.null(input$round_filter) && input$round_filter != "All") {
      return(NULL)
    }
    build_round_comparison(results()$summaries)
  })
  
  output$yesno_results_ui <- renderUI({
    req(results())
    yesno_tbl <- results()$summaries %>%
      filter(Question_Type == "yesno")
    if (nrow(yesno_tbl) == 0) {
      return(NULL)
    }
    div(class = "result-card yesno-card",
        tagList(h4("Yes/No Results"),
                p("Pooled response proportions and assessment confidence."),
                tableOutput("yesno_summary_table")))
  })
  
  output$yesno_summary_table <- renderTable({
    req(plot_results())
    yesno_tbl <- plot_results()$summaries %>%
      filter(Question_Type == "yesno")
    if (nrow(yesno_tbl) == 0) {
      return(NULL)
    }
    yesno_tbl %>%
      mutate(EqW_Yes = round(100 * EqW_Yes, 1),
             EqW_No = round(100 * EqW_No, 1),
             ACW_Yes = round(100 * ACW_Yes, 1),
             ACW_No = round(100 * ACW_No, 1),
             Mean_AC = round(Mean_AC, 1)) %>%
      select(Question, any_of("Round"), 
             Experts = N_Participants,
             `Yes responses` = Yes_Count, 
             `No responses` = No_Count,
             `Equal-weight Yes (%)` = EqW_Yes,
             `Equal-weight No (%)` = EqW_No,
             `AC-weighted Yes (%)` = ACW_Yes,
             `AC-weighted No (%)` = ACW_No,
             `Mean Assessment Confidence (%)` = Mean_AC)
  })
  
  output$ranking_results_ui <- renderUI({
    req(plot_results())
    ranking_tbl <- plot_results()$ranking_summary_all
    if (is.null(ranking_tbl) || nrow(ranking_tbl) == 0) {
      return(NULL)
    }
    has_two_rounds <-"Round" %in% names(ranking_tbl) &&
      length(unique(as.character(ranking_tbl$Round))) > 1
    
    if (has_two_rounds) {
      div(class = "result-card ranking-card",
          tagList(h4("Ranking Changes Between Rounds"),
                  p("Changes in rankings and first-place support between Round 1 and Round 2."),
                  tableOutput("ranking_comparison_table")))
      
    } else {
      div(class = "result-card ranking-card",
          tagList(h4("Ranking Results"),
                  p("Equal-weight and assessment-confidence-weighted mean ranks; lower ranks indicate higher priority."),
                  tableOutput("ranking_summary_table")))
    }
  })
  
  output$ranking_comparison_table <- renderTable({
    req(results())
    if (!is.null(input$round_filter) && input$round_filter != "All") {
      return(NULL)
    }
    build_ranking_comparison(results()$ranking_summary_all)
  })
  
  output$ranking_summary_table <- renderTable({
    req(plot_results())
    ranking_tbl <- plot_results()$ranking_summary_all
    
    if (is.null(ranking_tbl) || nrow(ranking_tbl) == 0) {
      return(NULL)
    }
    
    ranking_tbl %>%
      group_by(Question, across(any_of("Round"))) %>%
      mutate(
        Equal_Weight_Rank = min_rank(Mean_Rank),
        AC_Weighted_Rank = if (all(is.na(ACW_Mean_Rank))) {
          NA_integer_
        } else {
          min_rank(ACW_Mean_Rank)
        }
      ) %>%
      ungroup() %>%
      mutate(
        Mean_Rank = round(Mean_Rank, 2),
        ACW_Mean_Rank = round(ACW_Mean_Rank, 2)
      ) %>%
      select(
        Question, any_of("Round"), Option,
        `Equal-weight rank` = Equal_Weight_Rank,
        `Equal-weight mean rank` = Mean_Rank,
        `AC-weighted rank` = AC_Weighted_Rank,
        `AC-weighted mean rank` = ACW_Mean_Rank,
        `First-place votes` = First_Place_Votes
      )
  })
  
  # Summary table & download
  summary_tables <- reactive({
    req(plot_results())
    plot_results()$summaries %>%
      filter(Question_Type %in% c("probability", "numeric", "yesno")) %>%
      split_summary_tables()
  })
  
  # One renderTable per column group (names are fixed, so this is registered once)
  for (i in seq_along(summary_groups)) {
    local({
      grp <- names(summary_groups)[i]
      id  <- paste0("summary_table_", i)
      output[[id]] <- renderTable(summary_tables()[[grp]], digits = 3)
    })
  }
  
  output$summary_tables_ui <- renderUI({
    tbls <- summary_tables()
    tagList(lapply(names(tbls), function(grp) {
      i <- match(grp, names(summary_groups))
      tagList(h5(grp, style = "margin-top:16px;"),
              tableOutput(paste0("summary_table_", i)))
    }))
  })
  
  output$hasRankingResults <- reactive({
    req(results())
    !is.null(results()$ranking_summary_all) &&
      nrow(results()$ranking_summary_all) > 0
  })
  
  outputOptions(output, "hasRankingResults", suspendWhenHidden = FALSE)
}