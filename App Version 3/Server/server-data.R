register_data <- function(input, output) {
  
  sheet_data     <- reactiveVal(NULL)
  last_refresh   <- reactiveVal(NULL)
  n_participants <- reactiveVal(NULL)   # only keep if used; grep suggests it isn't
  
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  # GOOGLE SHEETS RETRIEVAL
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  observeEvent(input$refresh_sheet, {
    tryCatch({
      dat <- read_sheet(sheet_url, sheet = "Facilitator")
      sheet_data(dat)
      last_refresh(Sys.time())
      showNotification(
        paste("Retrieved", nrow(dat), "rows from Google Sheets."),
        type = "message", duration = 4)}, error = function(e) {showNotification(
          paste("Could not retrieve Google Sheet:", e$message),
          type = "error",duration = NULL)
        })
  })
  
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  # Download response template
  # Provides an example dataset illustrating the recommended structure
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  output$download_template <- downloadHandler(
    filename = function() {
      "expert_elicitation_response_template.csv"
    },
    content = function(file) {
      template <- demo_df
      write.csv(template, file, row.names = FALSE, na = "")
    },
    contentType = "text/csv"
  )
  
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  # DATA STATUS INDICATOR
  # Displays whether expert responses have been loaded
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  output$refresh_status <- renderUI({
    if (is.null(last_refresh())) {
      div(style = "
      background-color: #f5f5f5;
      border-left: 4px solid #999999;
      padding: 12px;
      border-radius: 6px;
      margin-bottom: 10px;
      ",
          tags$strong("Waiting for data"),
          tags$br(),
          tags$span(
            style = "color: #666666;",
            "Expert responses have not been retrieved."))
    } else {
      
      # Number of unique participants, if ID column is available
      n_exp <- NULL
      if (!is.null(input$col_id) &&
          input$col_id %in% names(sheet_data())) {
        n_exp <- dplyr::n_distinct(
          sheet_data()[[input$col_id]],
          na.rm = TRUE)}
      div(style = "
        background-color: #eef7f1;
        border-left: 4px solid #3c8c5a;
        padding: 12px;
        border-radius: 6px;
        margin-bottom: 10px;
      ",
          tags$div(style = "font-weight: 600; color: #267044;",
                   "● Expert responses loaded"),
          if (!is.null(n_exp)) {
            tags$div(style = "margin-top: 5px;",
                     paste(n_exp, "experts"))
          },
          tags$div(style = "font-size: 12px; color: #666666; margin-top: 3px;",
                   paste("Updated",format(last_refresh(), "%I:%M:%S %p"))))
    }
  })
  
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  # ACTIVE DATA SOURCE
  # Returns the currently selected dataset regardless of source
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  # Part 1: just loads the data. Does NOT read any column-mapping inputs.
  source_df <- reactive({
    req(input$data_source)
    if (identical(input$data_source, "demo")) {
      demo_df
    } else if (identical(input$data_source, "csv")) {
      req(input$csv_file)
      read.csv(input$csv_file$datapath, stringsAsFactors = FALSE, check.names = FALSE)
    } else if (identical(input$data_source, "google")) {
      req(sheet_data())
      sheet_data()
    } else {
      NULL
    }
  })
  
  # Part 2: applies the question-type column on top of the loaded data.
  raw_df <- reactive({
    df <- source_df()
    req(df)
    qt <- input$col_question_type
    if (!is.null(qt) && qt != "<none>" && qt %in% names(df)) {
      if (qt != "Question_Type") {
        df$Question_Type <- NULL            # drop any existing one first
        names(df)[names(df) == qt] <- "Question_Type"
      }
    } else if (!"Question_Type" %in% names(df)) {
      df$Question_Type <- infer_question_types(df, input)
    }
    qt_clean <- tolower(trimws(as.character(df$Question_Type)))
    qt_clean[qt_clean == ""] <- NA
    df$Question_Type <- qt_clean
    df
  })
  
  ##############################################################################
  # 2. QUESTION METADATA AND FILTERS
  ##############################################################################
  question_metadata <- reactive({
    df <- raw_df()
    req(df)
    if (is.null(input$col_question) ||
        input$col_question == "<none>") {
      # Single-question file: analysis labels it "Q1" (server-analysis.R)
      return(tibble::tibble(
        Question = "Q1",
        Question_Type = unique(df$Question_Type)[1]))
    }
    q_col <- input$col_question
    df %>% distinct(Question = .data[[q_col]], Question_Type = Question_Type)
  })
  
  # Extract question text from input data
  selected_question_text <- reactive({
    req(length(input$question_multi) == 1)
    df <- raw_df()
    if (!"Question_Text" %in% names(df)) {
      return(NULL)
    }
    q_selected <- input$question_multi
    if (is.null(input$col_question) || identical(input$col_question, "<none>")) {
      # No question column: show the text only if the file has just one
      txt <- unique(na.omit(as.character(df$Question_Text)))
      return(if (length(txt) == 1) txt else NULL)
    }
    txt <- df %>%
      dplyr::filter(as.character(.data[[input$col_question]]) ==
                      as.character(q_selected)) %>%
      dplyr::pull(Question_Text) %>%
      unique()
    if (length(txt) == 0) {
      return(NULL)
    }
    txt[1]
  })
  
  # Render question panels for analysis tabs
  question_panel_ui <- reactive({
    req(length(input$question_multi) == 1)
    txt <- selected_question_text()
    if (is.null(txt)) {
      return(NULL)
    }
    div(
      style = "
      background:#f8f9fa;
      border-top: 4px solid #1F5A7A;
      border-left:4px solid #1f5a7a;
      border-right: 1px solid #dee2e6;
      border-bottom: 1px solid #dee2e6;
      padding:8px 12px;
      border-radius:4px;
      margin-bottom:12px;
      font-size:0.9em;
      width:85%;
      line-height:1.5;",
      tags$span(style = "font-weight:600;color:#1f5a7a;", strong("Question:")),
      tags$span(style = "margin-left:6px;", txt))
  })
  
  output$question_panel_expert  <- renderUI(question_panel_ui())
  output$question_panel_density <- renderUI(question_panel_ui())
  output$question_panel_cdf     <- renderUI(question_panel_ui())
  output$question_panel_summary <- renderUI(question_panel_ui())
  
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  # Analysis Question Display
  # Displays the full elicitation question when a single question is selected.
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  output$show_display_options <- reactive({
    req(raw_df())
    df <- raw_df()
    # No question selected yet
    if (is.null(input$question_multi)) {
      return(TRUE)
    }
    # Filter to selected questions
    sel <- setdiff(input$question_multi, "All")
    if (length(sel) > 0) {
      df <- df %>%
        filter(as.character(.data[[input$col_question]]) %in%
                 as.character(sel))
    }
    # Backwards compatibility
    if (!"Question_Type" %in% names(df)) {
      return(TRUE)
    }
    any(df$Question_Type %in% c("probability", "numeric"))
  })
  outputOptions(output, "show_display_options", suspendWhenHidden = FALSE)

  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  # INPUT COLUMN MAPPING
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  output$colmap_ui <- renderUI({
    req(source_df())
    df <- source_df()
    cols <- names(df)
    default_question <- best_question_col(df)
    tagList(selectInput("col_question", "Question identifier column",
                        choices = c("<none>", cols),
                        selected = if (default_question %in% cols)
                          default_question else "<none>"),
            selectInput("col_question_type", "Question type column",
                        choices = c("<none>", cols), selected = {
                          hit <- grep("^Question_Type$|Question.*Type",
                                      cols, ignore.case = TRUE, value = TRUE)
                          if (length(hit) > 0) hit[1] else "<none>"
                        }),
            selectInput("col_question_text", "Question text column (optional)",
                        choices = c("<none>", cols),
                        selected = {
                          hit <- grep("^Question_Text$|Question.*Text",
                                      cols,ignore.case = TRUE, value = TRUE)
                          if (length(hit) > 0) hit[1] else "<none>"
                        }),
            selectInput("col_response", "Response column (Yes/No questions)",
                        choices = c("<none>", cols), selected = {
                          hit <- grep("^Response$|Answer|Vote", cols,
                                      ignore.case = TRUE, value = TRUE)
                          if (length(hit) > 0) hit[1] else "<none>"
                        }),
            selectInput("col_option", "Ranking option column",
                        choices = c("<none>", cols), selected = {
                          hit <- grep("Option|Alternative|Item|Category", cols,
                                      ignore.case = TRUE, value = TRUE)
                          if (length(hit) > 0) hit[1] else "<none>"
                        }),
            selectInput("col_rank", "Rank column", choices = c("<none>", cols),
                        selected = {
                          hit <- grep("^Rank$", cols, ignore.case = TRUE,
                                      value = TRUE)
                          if (length(hit) > 0) hit[1] else "<none>"
                        }),
            selectInput("col_id", "Participant identifier column",
                        choices = cols,
                        selected = if ("Participant" %in% cols)
                          "Participant" else cols[1]),
            selectInput("col_lpp", "Lowest plausible (LPP)",
                        choices = c("<none>", cols),
                        selected = {
                          hit <- grep("Lowest|LPP", cols, ignore.case = TRUE, value = TRUE)
                          if (length(hit) > 0) hit[1] else "<none>"}),
            selectInput("col_hpp", "Highest plausible (HPP)",
                        choices = c("<none>", cols),
                        selected = {
                          hit <- grep("Highest|HPP", cols, ignore.case = TRUE, value = TRUE)
                          if (length(hit) > 0) hit[1] else "<none>"}),
            selectInput("col_bgp", "Best guess (BGP)",
                        choices = c("<none>", cols),
                        selected = {
                          hit <- grep("Best|BGP", cols, ignore.case = TRUE, value = TRUE)
                          if (length(hit) > 0) hit[1] else "<none>"}),
            selectInput("col_AC","Assessment confidence (AC; optional)",
                        choices = c("<none>", cols),
                        selected = {
                          hit <- grep("Assessment.*Confidence|Confidence|Belief|DoB",
                                      cols,ignore.case = TRUE, value = TRUE)
                          if (length(hit) > 0) hit[1] else "<none>"}),
            selectInput("col_round", "Elicitation round (optional)",
                        choices = c("<none>", cols),
                        selected = {
                          hit <- grep("^Round$|Elicitation.*Round|Response.*Round",
                                      cols, ignore.case = TRUE,value = TRUE)
                          if (length(hit) > 0) hit[1] else "<none>"}))
  })
  
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  # QUESTION SELECTION
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  output$question_filter_ui <- renderUI({
    req(raw_df(), input$col_question)
    if (identical(input$col_question, "<none>")) {
      return(NULL)
    }
    qs <- sort_questions(raw_df()[[input$col_question]])
    question_choices <- setNames(qs, paste("Question", qs))
    shinyWidgets::virtualSelectInput(
      inputId = "question_multi",
      label = "Questions to display",
      choices = question_choices,
      selected = NULL,
      multiple = TRUE,
      search = FALSE,
      selectAll = TRUE)
  })
  
  output$round_filter_ui <- renderUI({
    req(raw_df())
    if (is.null(input$col_round) ||
        identical(input$col_round, "<none>")) {
      return(NULL)
    }
    rounds <- sort(unique(raw_df()[[input$col_round]]))
    selectInput("round_filter", "Round", 
                choices = c("All", rounds),
                selected = "All")
  })
  
  list(raw_df = raw_df, question_metadata = question_metadata)
}