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
    
    if (q_type == "ranking") {
      return(NULL)
    }
    
    if (q_type == "yesno") {
      return(NULL)
    }
    
    single_round_view <- !is.null(input$round_filter) && input$round_filter != "All"
    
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
                              paste0(round(s$Mean_AC, 1), "/10")),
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
                 p("Changes in pooled estimates and assessment confidence between Round 1 and Round 2."),
                 tableOutput("round_comparison_table")))
  })
  
  output$round_comparison_table <- renderTable({
    req(results())
    
    # Round comparison only makes sense when viewing all rounds
    if (!is.null(input$round_filter) &&
        input$round_filter != "All") {
      return(NULL)
    }
    
    summ <- results()$summaries %>%
      filter(Question_Type %in% c("probability", "numeric"))
    
    if (is.null(summ) || nrow(summ) == 0) {
      return(NULL)
    }
    
    # Only build comparison if Round exists
    if (!"Round" %in% names(summ)) {
      return(NULL)
    }
    # Require at least two rounds
    if (!all(c("1", "2") %in% unique(as.character(summ$Round)))) {
      return(NULL)
    }
    r1 <- summ %>%
      filter(as.character(Round) == "1") %>%
      select(Question, EqW_Mean_R1 = EqW_Mean, ACW_Mean_R1 = ACW_Mean, Mean_AC_R1 = Mean_AC)
    
    r2 <- summ %>%
      filter(as.character(Round) == "2") %>%
      select(Question, EqW_Mean_R2 = EqW_Mean, ACW_Mean_R2 = ACW_Mean, Mean_AC_R2 = Mean_AC)
    
    left_join(r1, r2, by = "Question") %>%
      mutate(`Δ Equal-weight mean` = EqW_Mean_R2 - EqW_Mean_R1,
             `Δ AC-weighted mean` = ACW_Mean_R2 - ACW_Mean_R1,
             `Δ Assessment confidence` = Mean_AC_R2 - Mean_AC_R1) %>%
      
      rename(`Equal-weight mean (R1)` = EqW_Mean_R1,
             `Equal-weight mean (R2)` = EqW_Mean_R2,
             `AC-weighted mean (R1)` = ACW_Mean_R1,
             `AC-weighted mean (R2)` = ACW_Mean_R2,
             `Average Assessment confidence (R1)` = Mean_AC_R1,
             `Average Assessment confidence (R2)` = Mean_AC_R2) %>%
      
      mutate(across(where(is.numeric), ~ round(.x, 2)))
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
                  p("Overall ranking of alternatives based on pooled expert responses."),
                  tableOutput("ranking_summary_table")))
    }
  })
  
  output$ranking_comparison_table <- renderTable({
    req(results())
    # Only show when viewing all rounds
    if (!is.null(input$round_filter) &&
        input$round_filter != "All") {
      return(NULL)
    }
    
    ranking_tbl <- results()$ranking_summary_all
    if (is.null(ranking_tbl) || nrow(ranking_tbl) == 0) {
      return(NULL)
    }
    
    # Require Round column
    if (!"Round" %in% names(ranking_tbl)) {
      return(NULL)
    }
    
    # Require at least two rounds
    if (!all(c("1", "2") %in% unique(as.character(ranking_tbl$Round)))) {
      return(NULL)
    }
    
    # Determine rank position within each round
    ranking_tbl <- ranking_tbl %>%
      arrange(Question, Round, Mean_Rank) %>%
      group_by(Question, Round) %>%
      mutate(Rank_Position = row_number()) %>%
      ungroup()
    
    r1 <- ranking_tbl %>%
      filter(as.character(Round) == "1") %>%
      select(Question, Option, Rank_R1 = Rank_Position,
             Mean_Rank_R1 = Mean_Rank, First_Place_R1 = First_Place_Votes)
    
    r2 <- ranking_tbl %>%
      filter(as.character(Round) == "2") %>%
      select(Question, Option, Rank_R2 = Rank_Position,
             Mean_Rank_R2 = Mean_Rank, First_Place_R2 = First_Place_Votes)
    
    left_join(r1, r2, by = c("Question", "Option")) %>%
      mutate(`Δ Rank` = case_when(
        Rank_R2 < Rank_R1 ~ paste0("↑", Rank_R1 - Rank_R2),
        Rank_R2 > Rank_R1 ~ paste0("↓", Rank_R2 - Rank_R1), TRUE ~ "-"),
        `Δ Mean Rank (R2-R1)` = round(Mean_Rank_R2 - Mean_Rank_R1, 2),
        `Δ First Place Votes` = First_Place_R2 - First_Place_R1) %>%
      select(Question, Option, 
             `Rank (R1)` = Rank_R1,
             `Rank (R2)` = Rank_R2,
             `Δ Rank`,
             `Mean Rank (R1)` = Mean_Rank_R1,
             `Mean Rank (R2)` = Mean_Rank_R2,
             `Δ Mean Rank (R2-R1)`,
             `1st Place Votes (R1)` = First_Place_R1,
             `1st Place Votes (R2)` = First_Place_R2,
             `Δ First Place Votes`) %>%
      arrange(Question, `Rank (R2)`)
  })
  
  output$ranking_summary_table <- renderTable({
    req(plot_results())
    ranking_tbl <- plot_results()$ranking_summary_all
    
    if (is.null(ranking_tbl) || nrow(ranking_tbl) == 0) {
      return(NULL)
    }
    
    ranking_tbl %>%
      group_by(Question, across(any_of("Round"))) %>%
      arrange(Mean_Rank, .by_group = TRUE) %>%
      mutate(Rank = row_number()) %>%
      ungroup() %>%
      mutate(Mean_Rank = round(Mean_Rank, 2)) %>%
      select(Question, any_of("Round"), Rank, Option,
             `Mean Rank` = Mean_Rank,
             `First Place Votes` = First_Place_Votes)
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