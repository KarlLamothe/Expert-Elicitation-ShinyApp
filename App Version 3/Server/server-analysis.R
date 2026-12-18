register_analysis <- function(input, raw_df, question_metadata) {
  
  observe({
    has_data <- tryCatch(!is.null(raw_df()), error = function(e) FALSE)
    if (has_data) shinyjs::enable("run") else shinyjs::disable("run")
  })
  
  results <- eventReactive(input$run, {
    
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
    # Retrieve and validate source data
    # Standardize question handling and ensure all required columns are
    # available before analysis begins.
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
    df <- raw_df()
    validate(need(!is.null(df), "No data available. Please upload data or select a data source."))
    req(input$col_id)
    
    if (!identical(input$col_question, "<none>") &&
        length(setdiff(input$question_multi, "All")) == 0) {
      showNotification("Select at least one question to analyze.", type = "warning")
      return(NULL)
    }
    
    # Backwards compatibility:
    # permit analysis of datasets that contain only a single question by
    # creating a temporary question identifier.
    has_q <- !identical(input$col_question, "<none>")
    if (!has_q) {
      df <- df %>% mutate(`__Question__` = "Q1")
    }
    q_col <- if (has_q) input$col_question else "__Question__"
    
    if (has_q && !is.null(input$question_multi)) {
      sel <- setdiff(input$question_multi, "All")
      if (length(sel) > 0) {
        df <- df %>% filter(.data[[q_col]] %in% sel)
      }
    }
    
    missing_cols <- missing_mapped_columns(df, input)
    if (length(missing_cols) > 0) {
      showModal(modalDialog(
        title = "Column mapping incomplete",
        tags$p("The selected questions need columns that are not mapped:"),
        tags$ul(lapply(missing_cols, tags$li)),
        footer = modalButton("Close"), easyClose = TRUE))
      return(NULL)
    }
    
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
    # Input Validation
    #
    # Verify:
    #   • Required columns exist
    #   • Elicitation bounds are valid
    #   • Question-type-specific requirements are satisfied
    #   • Optional Assessment Confidence and Round columns are consistent
    #
    # Analysis stops if validation fails.
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
    AC_col_val <- if (
      !is.null(input$col_AC) &&
      !identical(input$col_AC, "<none>")) {
      input$col_AC
    } else {
      NULL
    }
    
    round_col_val <- if (
      !is.null(input$col_round) &&
      !identical(input$col_round, "<none>")) {
      input$col_round
    } else {
      NULL
    }
    
    validation <- validate_elicitation_data(
      df = df,
      id_col = input$col_id,
      question_col = q_col,
      lpp_col = input$col_lpp,
      bgp_col = input$col_bgp,
      hpp_col = input$col_hpp,
      response_col = input$col_response,
      option_col = input$col_option,
      rank_col = input$col_rank,
      AC_col = AC_col_val,
      round_col = round_col_val)
    
    if (!validation$valid) {
      
      showModal(
        modalDialog(
          title = "Input Data Validation Failed",
          tags$p("The analysis was not run because problems were detected in the input data."),
          tags$p("Please correct the following issue(s) and run the analysis again:"),
          tags$ul(lapply(
            validation$problems, function(problem) {
              tags$li(problem)})),
          footer = modalButton("Close"), easyClose = TRUE, size = "l"))
      return(NULL)
    }

    qs <- sort_questions(df[[q_col]])
    
    seed <- input$simulation_seed
    seed_ok <- length(seed) == 1L && !is.na(seed) && is.finite(seed) &&
      seed == floor(seed) && seed >= 0 && seed <= .Machine$integer.max
    
    validate(need(seed_ok,
                  "Simulation seed must be a whole number from 0 to 2147483647."))
    
    # Lookup table used to dispatch each question to the appropriate
    # analysis workflow (probability, numeric, yes/no, ranking).
    question_types <- question_metadata()
    
    #############################################################################
    # Single-Round Analysis
    # Each question is analyzed independently.
    # Workflow:
    #   Question
    #      ↓
    #   Detect question type
    #      ↓
    #   Run appropriate summarization routine
    #      ↓
    #   Store standardized result object
    #############################################################################
    if (is.null(round_col_val)) {
      res_list <- lapply(qs, function(q) {
        
        q_type <- get_question_type(as.character(q), question_types)
        df_q <- df %>%
          filter(.data[[q_col]] == q)
        
        # Dispatch analysis according to question type.
        # Each summarization function returns a common result structure
        # used later for reporting and visualization.
        if (q_type == "yesno") {
          
          summarize_question_yesno(
            df_q,
            id_col = input$col_id,
            response_col = input$col_response,
            AC_col = AC_col_val,
            question_label = as.character(q),
            question_type = q_type)
          
        } else if (q_type == "ranking") {
          
          summarize_question_ranking(
            df_q,
            id_col = input$col_id,
            option_col = input$col_option,
            rank_col = input$col_rank,
            AC_col = AC_col_val,
            question_label = as.character(q),
            question_type = q_type)
          
        } else {
          
          summarize_question_pert(
            df_q,
            id_col = input$col_id,
            lpp_col = input$col_lpp,
            bgp_col = input$col_bgp,
            hpp_col = input$col_hpp,
            AC_col = AC_col_val,
            lambda = input$lambda,
            Nsim = input$Nsim,
            seed = as.integer(seed),
            question_label = as.character(q),
            question_type = q_type)
          
        }
      })
      names(res_list) <- as.character(qs)
      
      #############################################################################
      # Multi-Round Analysis
      # Structure:
      #   Question
      #      └── Round 1
      #      └── Round 2
      #      └── ...
      # Each round is analyzed independently while preserving its association
      # with the parent question.
      #############################################################################
    } else {
      
      res_list <- lapply(qs, function(q) {
        q_type <- get_question_type(as.character(q), question_types)
        df_q <- df %>%
          filter(.data[[q_col]] == q)
        rounds_q <- sort(unique(df_q[[round_col_val]]))
        round_results <- lapply(rounds_q, function(r) {
          # Isolate responses for a single question-round combination.
          df_qr <- df_q %>%
            filter(.data[[round_col_val]] == r)
          
          if (q_type == "yesno") {
            
            summarize_question_yesno(
              df_qr,
              id_col = input$col_id,
              response_col = input$col_response,
              AC_col = AC_col_val,
              question_label = as.character(q),
              question_type = q_type)
            
          } else if (q_type == "ranking") {
            
            summarize_question_ranking(
              df_qr,
              id_col = input$col_id,
              option_col = input$col_option,
              rank_col = input$col_rank,
              AC_col = AC_col_val,
              question_label = as.character(q),
              question_type = q_type)
            
          } else {
            
            summarize_question_pert(
              df_qr,
              id_col = input$col_id,
              lpp_col = input$col_lpp,
              bgp_col = input$col_bgp,
              hpp_col = input$col_hpp,
              AC_col = AC_col_val,
              lambda = input$lambda,
              Nsim = input$Nsim,
              seed = as.integer(seed),
              question_label = as.character(q),
              question_type = q_type)
            
          }
          
        }
        )
        names(round_results) <- as.character(rounds_q)
        round_results
      })
      names(res_list) <- as.character(qs)
    }
    
    #############################################################################
    # Assessment Confidence Diagnostics
    # Determine whether confidence-weighted pooling can be calculated.
    # Weighting is unavailable when:
    #   • fewer than two experts report Assessment Confidence
    #   • all reported confidence values are zero
    # Equal-weight results remain available regardless.
    #############################################################################
    
    # Only assess AC availability when an AC column was supplied
    if (!is.null(AC_col_val)) {
      affected_fewer_than_two <- character(0)
      affected_all_zero <- character(0)
      if (is.null(round_col_val)) {
        
        # Evaluate Assessment Confidence availability for single-round analyses.
        for (q in names(res_list)) {
          result_q <- res_list[[q]]
          if (!isTRUE(result_q$AC_available)) {
            if (identical(
              result_q$AC_unavailable_reason, "fewer_than_two")) {
              affected_fewer_than_two <- c(affected_fewer_than_two,
                                           paste0("Question ", q))
            } else if (identical(
              result_q$AC_unavailable_reason,"all_zero")) {
              affected_all_zero <- c(affected_all_zero, paste0("Question ", q))
            }
          }
        }
        
      } else {
        
        # Evaluate Assessment Confidence availability separately for each
        # Question × Round combination.
        for (q in names(res_list)) {
          for (r in names(res_list[[q]])) {
            result_qr <- res_list[[q]][[r]]
            if (!isTRUE(result_qr$AC_available)) {
              label <- paste0("Question ", q, " (Round ", r, ")")
              if (identical(result_qr$AC_unavailable_reason, "fewer_than_two")) {
                affected_fewer_than_two <- c(affected_fewer_than_two, label)
              } else if (identical(result_qr$AC_unavailable_reason, "all_zero")) {
                affected_all_zero <- c(affected_all_zero, label)}
            }
          }
        }
      }
      
      #############################################################################
      # User Notifications
      # Inform users when Assessment Confidence-weighted results cannot be
      # be calculated for one or more analyses.
      #############################################################################
      if (length(affected_fewer_than_two) > 0) {
        showNotification(paste0(
          "Assessment Confidence-weighted results are unavailable for ",
          paste(affected_fewer_than_two, collapse = ", "),
          " because fewer than two participants provided Assessment Confidence. ",
          "Equal-weight results remain available."),  type = "warning",
          duration = 10)
      }
      
      if (length(affected_all_zero) > 0) {
        showNotification(
          paste0("Assessment Confidence-weighted results are unavailable for ",
                 paste(affected_all_zero, collapse = ", "),
                 " because all reported Assessment Confidence values are 0. ",
                 "Equal-weight results remain available."),
          type = "warning", duration = 10)
      }
    }
    
    ###############################################################################
    # RESULTS ASSEMBLY
    # Convert nested analysis outputs into flat data frames used throughout
    # the application:
    #   Question -> Result
    #   Question -> Round -> Result
    #
    # Outputs include:
    #   - summary statistics
    #   - pooled distributions
    #   - individual distributions
    #   - cumulative distributions
    #   - simulation samples
    ###############################################################################
    
    if (is.null(round_col_val)) {
      
      # Flatten Question -> Result outputs into plotting and reporting tables.
      summary_all <- bind_rows(lapply(res_list, `[[`, "summary"))
      ranking_summary_all <- bind_rows(lapply(names(res_list), function(q) {
        obj <- res_list[[q]]
        if (is.null(obj$option_summary)) {
          return(NULL)
        }
        obj$option_summary %>%
          mutate(Question = q)}))
      dens_mix_all <- bind_rows(
        lapply(res_list, function(r) r$facet$mixture))
      dens_mix_w_all <- bind_rows(
        lapply(res_list, function(r) r$facet$mixture_w))
      dens_ind_all <- bind_rows(
        lapply(res_list, function(r) r$facet$individual))
      cdf_mix_all <- bind_rows(
        lapply(res_list, function(r) r$facet$cdf_mixture))
      cdf_mix_w_all <- bind_rows(
        lapply(res_list, function(r) r$facet$cdf_mixture_w))
      cdf_emp_all <- bind_rows(
        lapply(res_list, function(r) r$facet$cdf_emp))
      cdf_emp_w_all <- bind_rows(
        lapply(res_list, function(r) r$facet$cdf_emp_w))
      cdf_ind_all <- bind_rows(
        lapply(res_list, function(r) r$facet$cdf_individual))
      samples_all <- bind_rows(
        lapply(names(res_list), function(q) {
          tibble(Question = q, samples = res_list[[q]]$samples)
        }))
    } else {
      
      # Flatten nested Question -> Round -> Result outputs while preserving
      # round information for faceting, reporting, and round comparisons.
      dens_mix_all   <- bind_facet(res_list, "mixture")
      dens_mix_w_all <- bind_facet(res_list, "mixture_w")
      dens_ind_all   <- bind_facet(res_list, "individual")
      cdf_mix_all    <- bind_facet(res_list, "cdf_mixture")
      cdf_mix_w_all  <- bind_facet(res_list, "cdf_mixture_w")
      cdf_emp_all    <- bind_facet(res_list, "cdf_emp")
      cdf_emp_w_all  <- bind_facet(res_list, "cdf_emp_w")
      cdf_ind_all    <- bind_facet(res_list, "cdf_individual")
      
      summary_all <- bind_question_rounds(res_list, function(obj, rnd, q) {
        obj$summary %>% mutate(Round = rnd, .after = Question)
      })
      
      ranking_summary_all <- bind_question_rounds(res_list, function(obj, rnd, q) {
        if (is.null(obj$option_summary)) return(NULL)
        obj$option_summary %>% mutate(Question = q, Round = rnd)
      })
      
      samples_all <- bind_question_rounds(res_list, function(obj, rnd, q) {
        tibble(Question = q, Round = rnd, samples = obj$samples)
      })
      
      # Create descriptive Question × Round labels used across all
      # multi-round visualizations.
      plot_objects <- c("dens_mix_all", "dens_mix_w_all", "dens_ind_all",
                        "cdf_mix_all", "cdf_mix_w_all", "cdf_emp_all",
                        "cdf_emp_w_all", "cdf_ind_all")
      
      for (obj in plot_objects) {
        tmp <- get(obj)
        if (all(c("Facet_Label", "Round") %in% names(tmp))) {
          tmp <- tmp %>%
            mutate(Facet_Label_Round = paste0( Facet_Label, "\nRound ", Round) )
          assign(obj, tmp)
        }
      }
      
      samples_all <- bind_rows(
        lapply(names(res_list), function(q) {
          bind_rows(lapply(names(res_list[[q]]), function(rnd) {
            tibble(Question = q,
                   Round = rnd,
                   samples = res_list[[q]][[rnd]]$samples)}))}))
      
      # Construct a stable facet ordering:
      # Question 1  Round 1
      # Question 1  Round 2
      # Question 2  Round 1
      # Question 2  Round 2
      # This keeps Delphi rounds visually grouped within each question.
      questions_order <- unique(as.character(summary_all$Question))
      rounds_order <- sort(unique(as.character(summary_all$Round)))
      n_facet_cols <- choose_round_facet_cols(length(questions_order))
      
      question_round_levels <- unlist(
        lapply(seq(1,length(questions_order),by = n_facet_cols),
               function(i) {
                 qs_block <- questions_order[
                   i:min(i + n_facet_cols - 1, length(questions_order))]
                 unlist(lapply(rounds_order,
                               function(rnd) {
                                 paste0("Question ", qs_block, "\nRound ", rnd)}))}))
      
      add_question_round <- function(df, levels) {
        if (is.null(df) ||
            nrow(df) == 0 ||
            !all(c("Question", "Round") %in% names(df))) {
          return(df)
        }
        
        df %>%
          mutate(Question_Round = factor(paste0(
            "Question ", Question, "\nRound ", Round), levels = levels))
      }
      
      cdf_mix_all   <- add_question_round(cdf_mix_all, question_round_levels)
      cdf_mix_w_all <- add_question_round(cdf_mix_w_all, question_round_levels)
      cdf_emp_all   <- add_question_round(cdf_emp_all, question_round_levels)
      cdf_emp_w_all <- add_question_round(cdf_emp_w_all, question_round_levels)
      cdf_ind_all   <- add_question_round(cdf_ind_all, question_round_levels)
      dens_mix_all  <- add_question_round(dens_mix_all, question_round_levels)
      dens_mix_w_all <- add_question_round(dens_mix_w_all, question_round_levels)
      dens_ind_all  <- add_question_round(dens_ind_all, question_round_levels)
    }
    
    summary_all <- summary_all %>%
      mutate(Seed = as.integer(seed), .before = 1)
    
    #############################################################################
    # Return standardized analysis object.
    # All downstream plotting, reporting, and export functions operate
    # exclusively on this object.
    #############################################################################
    list(
      summaries      = summary_all,
      ranking_summary_all = ranking_summary_all,
      dens_mix_all   = dens_mix_all,
      dens_mix_w_all = dens_mix_w_all,
      dens_ind_all   = dens_ind_all,
      cdf_mix_all    = cdf_mix_all,
      cdf_mix_w_all  = cdf_mix_w_all,
      cdf_emp_all    = cdf_emp_all,
      cdf_emp_w_all  = cdf_emp_w_all,
      cdf_ind_all    = cdf_ind_all,
      samples_all    = samples_all)}, ignoreInit = TRUE)
  
  filter_round <- function(df, selected_round) {
    if (is.null(df) ||
        nrow(df) == 0 ||
        !"Round" %in% names(df)) {
      return(df)
    }
    df %>%
      filter(as.character(Round) == selected_round)
  }
  
  plot_results <- reactive({
    req(results())
    r <- results()
    if (is.null(input$round_filter) ||
        input$round_filter == "All") {
      return(r)
    }
    selected_round <- as.character(input$round_filter)
    if ("Round" %in% names(r$summaries)) {
      
      r$summaries <- r$summaries %>%
        filter(as.character(Round) == selected_round)
      
      r$dens_mix_all   <- filter_round(r$dens_mix_all, selected_round)
      r$dens_mix_w_all <- filter_round(r$dens_mix_w_all, selected_round)
      r$dens_ind_all   <- filter_round(r$dens_ind_all, selected_round)
      
      r$cdf_mix_all    <- filter_round(r$cdf_mix_all, selected_round)
      r$cdf_mix_w_all  <- filter_round(r$cdf_mix_w_all, selected_round)
      
      r$cdf_emp_all    <- filter_round(r$cdf_emp_all, selected_round)
      r$cdf_emp_w_all  <- filter_round(r$cdf_emp_w_all, selected_round)
      
      r$cdf_ind_all    <- filter_round(r$cdf_ind_all, selected_round)
      
      r$samples_all    <- filter_round(r$samples_all, selected_round)
      r$ranking_summary_all <- filter_round(r$ranking_summary_all, selected_round)
      
    }
    r
  })
  
  list(results = results, plot_results = plot_results)
}