register_plots <- function(input, output, results, plot_results, raw_df) {
  
  ##############################################################################
  # Dynamic Plot Layout
  # When a single question is selected, reduce the plot container width to
  # improve readability and avoid excessive horizontal whitespace. When
  # multiple questions are displayed, plots expand to the full available width.
  ############################################################################
  plot_container_ui <- function(plot_id) {
    n_questions <- length(unique(plot_results()$summaries$Question))
    single_round_view <-
      !is.null(input$round_filter) &&
      input$round_filter != "All"
    width_style <- if (n_questions == 1) {
      "width:35%;"
    } else {
      "width:100%;"
    }
    height <- if (single_round_view) {
      "400px"
    } else {
      "650px"
    }
    div(style = width_style,
        shinycssloaders::withSpinner(plotOutput(plot_id, height = height),
                                     color = "#1F5A7A"))
  }
  
  output$plot_participants_container <- renderUI({
    plot_container_ui("plot_participants")
  })
  
  output$plot_density_ui <- renderUI({
    plot_container_ui("plot_density")
  })
  
  output$plot_cdf_ui <- renderUI({
    plot_container_ui("plot_cdf")
  })
  
  ############################################################################
  # Individual Expert Estimates Plot
  # Displays lowest plausible, best guess, and highest plausible estimates
  # for each participant, optionally filtered to a selected elicitation round.
  ###########################################################################
  # helper first
  build_expert_estimates_plot <- function(export = FALSE) {
    round_col <- if (!is.null(input$col_round) && input$col_round != "<none>") {
      input$col_round
    } else {
      NULL
    }
    
    df_plot <- raw_df()
    if (!is.null(input$round_filter) &&
        input$round_filter != "All" &&
        !is.null(round_col)) {
      df_plot <- df_plot %>%
        filter(as.character(.data[[round_col]]) ==
                 as.character(input$round_filter))
    }
    has_q <- !identical(input$col_question, "<none>")
    q_col <- if (has_q) input$col_question else "__Question__"
    if (!has_q) df_plot[[q_col]] <- "Q1"
    
    df_plot <- filter_selected_questions(df_plot, input$question_multi, q_col)
    question_list <- split(df_plot, as.character(df_plot[[q_col]]))
    plots <- list()
    
    for (q in sort_questions(names(question_list))) {
      df_q <- question_list[[q]]
      q_type <- if ("Question_Type" %in% names(df_q)) {
        unique(df_q$Question_Type)[1]
      } else {
        "probability"
      }
      
      mapped <- function(x) {
        !is.null(x) && x != "<none>" && x %in% names(df_q)
      }
      has_cols <- switch(
        q_type,
        probability = ,
        numeric = mapped(input$col_lpp) && mapped(input$col_bgp) &&
          mapped(input$col_hpp),
        yesno   = mapped(input$col_response),
        ranking = mapped(input$col_option) && mapped(input$col_rank),
        FALSE)
      if (!has_cols) next
      
      p <- switch(
        q_type,
        probability = build_probability_individuals_plot(
          df = df_q,
          id_col = input$col_id,
          lpp_col = input$col_lpp,
          bgp_col = input$col_bgp,
          hpp_col = input$col_hpp,
          export = export,
          question_col = q_col,
          round_col = round_col),
        numeric = build_numeric_individuals_plot(
          df = df_q,
          id_col = input$col_id,
          lpp_col = input$col_lpp,
          bgp_col = input$col_bgp,
          hpp_col = input$col_hpp,
          question_col = q_col,
          export = export,
          round_col = round_col),
        yesno = {
          build_yesno_individuals_plot(
          df = df_q,
          id_col = input$col_id,
          response_col = input$col_response,
          export = export,
          round_col = round_col)},
        ranking = build_ranking_individuals_plot(
          df = df_q,
          id_col = input$col_id,
          option_col = input$col_option,
          rank_col = input$col_rank,
          export = export,
          round_col = round_col), NULL)
      
      if (!is.null(p)) {
        plots[[length(plots) + 1]] <- p
      }
    }
    
    validate(need(length(plots) > 0,
                  "No plots to show for the selected questions and columns."))
    patchwork::wrap_plots(plots, ncol = length(plots)) +
      patchwork::plot_layout(guides = "collect")
  }
  
  output$plot_participants <- renderPlot({
    req(results())
    build_expert_estimates_plot()
  })
  
  #######################################################
  # Shared Plot Helpers
  #######################################################
  
  filter_questions <- function(df, sel) {
    if (is.null(df) ||
        nrow(df) == 0 ||
        !"Question" %in% names(df)) {
      return(df)
    }
    df %>%
      filter(as.character(Question) %in% as.character(sel))
  }
  
  filter_question <- function(df, q) {
    if (is.null(df) ||
        nrow(df) == 0 ||
        !"Question" %in% names(df)) {
      return(df)
    }
    df %>%
      filter(as.character(Question) == q)
  }
  
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ # 
  # Plots: Mixture density
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ # 
  # helper
  build_density_panel_plot <- function(export=FALSE) {
    r <- plot_results()
    plots <- list()
    
    # Filter selected questions
    if (!is.null(input$question_multi)) {
      sel <- setdiff(input$question_multi, "All")
      
      if (length(sel) > 0) {
        r$summaries <- r$summaries %>%
          filter(as.character(Question) %in% as.character(sel))
        
        r$samples_all    <- filter_questions(r$samples_all, sel)
        r$dens_mix_all   <- filter_questions(r$dens_mix_all, sel)
        r$dens_mix_w_all <- filter_questions(r$dens_mix_w_all, sel)
        r$dens_ind_all   <- filter_questions(r$dens_ind_all, sel)
      }
    }
    
    questions <- unique(as.character(r$summaries$Question))
    for (q in questions) {
      if (nrow(r$summaries %>%
               filter(as.character(Question) == q)) == 0) {
        next
      }
      
      q_type <- r$summaries %>%
        filter(as.character(Question) == q) %>%
        pull(Question_Type) %>%
        unique() %>%
        .[1]
      
      if (is.na(q_type)) {
        next
      }
      dens_mix_q   <- filter_question(r$dens_mix_all, q)
      dens_mix_w_q <- drop_if_all_na(filter_question(r$dens_mix_w_all, q), "density")
      dens_ind_q   <- filter_question(r$dens_ind_all, q)
      
      if (q_type == "probability") {
        plots[[length(plots) + 1]] <-
          build_probability_density_plot(
            df_mix = dens_mix_q,
            df_mix_w = dens_mix_w_q,
            df_ind = dens_ind_q,
            show_individual = isTRUE(input$show_individual),
            show_AC_mix = isTRUE(input$show_AC_mix),
            export = export)
        
      } else if (q_type == "numeric") {
        plots[[length(plots) + 1]] <-
          build_numeric_density_plot(
            df_mix = dens_mix_q,
            df_mix_w = dens_mix_w_q,
            df_ind = dens_ind_q,
            show_individual = isTRUE(input$show_individual),
            show_AC_mix = isTRUE(input$show_AC_mix),
            export = export)
        
      } else if (q_type == "yesno") {
        
        summary_q <- r$summaries %>%
          filter(as.character(Question) == q)
        plots[[length(plots) + 1]] <-build_yesno_plot(summary_q, export = export)
        
      } else if (q_type == "ranking") {
        
        ranking_q <- r$ranking_summary_all %>%
          filter(as.character(Question) == q)
        plots[[length(plots) + 1]] <- build_ranking_pooled_plot(ranking_q, export = export)
        
      }
    }
    
    if (length(plots) == 0) {
      return(ggplot() + annotate("text", x = 1, y = 1,
                                 label = paste(
                                   "No distribution-based visualizations\nare available",
                                   "for the selected question type."),
                                 size = 6) + theme_void())
    }
    patchwork::wrap_plots(plots, ncol = length(plots)) 
  }
  
  output$plot_density <- renderPlot({
    req(plot_results())
    build_density_panel_plot()
  })
  
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ # 
  # Plots: CDF comparison (faceted by full label)
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ # 
  build_cdf_panel_plot <- function(export=FALSE) {
    r <- plot_results()
    plots <- list()
    if (!is.null(input$question_multi)) {
      sel <- setdiff(input$question_multi, "All")
      if (length(sel) > 0) {
        r$summaries <- r$summaries %>%
          filter(as.character(Question) %in% as.character(sel))
        r$samples_all   <- filter_questions(r$samples_all, sel)
        r$cdf_mix_all   <- filter_questions(r$cdf_mix_all, sel)
        r$cdf_mix_w_all <- filter_questions(r$cdf_mix_w_all, sel)
        r$cdf_ind_all   <- filter_questions(r$cdf_ind_all, sel)
      }
    }
    
    questions <- unique(as.character(r$summaries$Question))
    
    for (q in questions) {
      
      if (nrow(r$summaries %>%
               filter(as.character(Question) == q)) == 0) {
        next
      }
      
      q_type <- r$summaries %>%
        filter(as.character(Question) == q) %>%
        pull(Question_Type) %>%
        unique() %>%
        .[1]
      
      if (is.na(q_type)) {
        next
      }
      
      cdf_mix_q   <- filter_question(r$cdf_mix_all, q)
      cdf_mix_w_q <- drop_if_all_na(filter_question(r$cdf_mix_w_all, q), "cdf")
      cdf_ind_q   <- filter_question(r$cdf_ind_all, q)
      
      if (q_type == "probability") {
        
        plots[[length(plots) + 1]] <-
          build_probability_cdf_plot(
            df_mix = cdf_mix_q,
            df_mix_w = cdf_mix_w_q,
            df_ind = cdf_ind_q,
            show_individual = isTRUE(input$show_individual),
            show_AC_mix = isTRUE(input$show_AC_mix),
            export = export)
        
      } else if (q_type == "numeric") {
        
        plots[[length(plots) + 1]] <-
          build_numeric_cdf_plot(
            df_mix = cdf_mix_q,
            df_mix_w = cdf_mix_w_q,
            df_ind = cdf_ind_q,
            show_individual = isTRUE(input$show_individual),
            show_AC_mix = isTRUE(input$show_AC_mix),
            export = export)
        
      } else if (q_type %in% c("yesno", "ranking")) {
        next
      }
    }
    
    if (length(plots) == 0) {
      
      return(ggplot() + annotate("text", x = 1, y = 1,
                                 label = paste(
                                   "No distribution-based visualizations\nare available",
                                   "for the selected question type."),
                                 size = 6) + theme_void())
    }
    patchwork::wrap_plots(plots, ncol = length(plots)) 
  }
  
  output$plot_cdf <- renderPlot({
    req(plot_results())
    build_cdf_panel_plot()
  })
  
  # Downloads need the builders
  list(build_expert_estimates_plot = build_expert_estimates_plot,
       build_density_panel_plot    = build_density_panel_plot,
       build_cdf_panel_plot        = build_cdf_panel_plot)
}