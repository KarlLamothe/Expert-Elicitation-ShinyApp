register_downloads <- function(input, output, results, raw_df,
                               build_expert_estimates_plot,
                               build_density_panel_plot,
                               build_cdf_panel_plot) {
  
  download_ids <- c("download_participants_png", "download_density_png",
                    "download_cdf_png", "download_summary",
                    "download_all_plots_zip")
  
  observe({
    has_results <- tryCatch(!is.null(results()), error = function(e) FALSE)
    for (id in download_ids) {
      if (has_results) shinyjs::enable(id) else shinyjs::disable(id)
    }
  })
  
  # Single PNG downloads (use current selections in results()) 
  # Determine export dimensions from the number of displayed questions
  export_dimensions <- function(r) {
    # Count unique questions, not Question x Round rows
    n_questions <- length(unique(r$summaries$Question))
    # Determine whether this is a multi-round analysis
    has_round <- "Round" %in% names(r$summaries) &&
      length(unique(r$summaries$Round)) > 1
    if (has_round) {
      # Multi-round plots:
      # one column per question, with rounds stacked vertically
      n_cols <- n_questions
      n_rounds <- length(unique(r$summaries$Round))
      n_rows <- n_rounds
      list(facet_cols = n_cols,
           width = max(8, 2.8 * n_cols),
           height = max(5.5, 3.0 * n_rows))
    } else {
      # Single-round plots:
      # retain the original maximum of four columns
      n_cols <- min(4, n_questions)
      n_rows <- ceiling(n_questions / n_cols)
      list(facet_cols = n_cols,
           width = max(8, 2.8 * n_cols),
           height = max(4.5, 3.0 * n_rows))}
  }
  
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  # Expert participant scores
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  output$download_participants_png <- downloadHandler(
    filename = function() {
      paste0("expert_estimates_", format(Sys.time(), "%Y%m%d_%H%M"), ".png")
    },
    content = function(file) {
      req(results())
      save_png(file, build_expert_estimates_plot(export = TRUE),
               export_dimensions(results()))
    }
  )
  
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  # Density plots
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  output$download_density_png <- downloadHandler(
    filename = function() {
      paste0("density_", format(Sys.time(), "%Y%m%d_%H%M"), ".png")
    },
    content = function(file) {
      req(results())
      save_png(file, build_density_panel_plot(export = TRUE),
               export_dimensions(results()))
    }
  )
  
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  # cumulative distribution function
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  output$download_cdf_png <- downloadHandler(
    filename = function() {
      paste0("cdf_", format(Sys.time(), "%Y%m%d_%H%M"), ".png")
    },
    content = function(file) {
      req(results())
      save_png(file, build_cdf_panel_plot(export = TRUE),
               export_dimensions(results()))
    }
  )
  
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  # ZIP files
  # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
  output$download_all_plots_zip <- downloadHandler(
    filename = function() {
      paste0("elicitation_plots_", format(Sys.time(), "%Y%m%d_%H%M"), ".zip")
    },
    content = function(file) {
      req(results())
      r <- results()
      dims <- export_dimensions(r)
      
      outdir <- tempfile("plots_")
      dir.create(outdir, showWarnings = FALSE)
      
      f1 <- file.path(outdir, paste0("density_",     Sys.Date(), ".png"))
      f3 <- file.path(outdir, paste0("cdf_",         Sys.Date(), ".png"))
      f4 <- file.path(outdir, paste0("individuals_", Sys.Date(), ".png"))
      
      # Build plots (respecting current toggle states) and save them
      save_png(f1, build_density_panel_plot(export = TRUE),      dims)
      save_png(f3, build_cdf_panel_plot(export = TRUE),          dims)
      save_png(f4, build_expert_estimates_plot(export = TRUE),   dims)
      
      f_summary_csv <- file.path(outdir, paste0("summary_", Sys.Date(), ".csv"))
      write_csv(format_summary_columns(r$summaries), f_summary_csv)
      zip_files <- c(f1, f3, f4, f_summary_csv)
      
      if (!is.null(r$ranking_summary_all) &&
          nrow(r$ranking_summary_all) > 0) {
        f_ranking_csv <- file.path(outdir,
                                   paste0("ranking_summary_", Sys.Date(), ".csv"))
        write_csv(format_ranking_columns(r$ranking_summary_all), f_ranking_csv)
        zip_files <- c(zip_files, f_ranking_csv)
      }
      
      oldwd <- setwd(outdir)
      on.exit(setwd(oldwd), add = TRUE)
      zip(zipfile = file, files = basename(zip_files))
    }
  )
  
  output$download_summary <- downloadHandler(
    filename = function() {
      paste0("elicitation_summaries_", format(Sys.time(), "%Y%m%d_%H%M"), ".zip")
    },
    content = function(file) {
      req(results())
      outdir <- tempfile("summaries_")
      dir.create(outdir)
      
      add_text <- function(df) {
        add_question_text(df, raw_df(), input$col_question, input$col_question_text)
      }
      
      out <- add_text(results()$summaries) %>% format_summary_columns()
      write_csv(out, file.path(outdir, "detailed_results.csv"))
      
      ranking_tbl <- results()$ranking_summary_all
      if (!is.null(ranking_tbl) && nrow(ranking_tbl) > 0) {
        write_csv(format_ranking_columns(ranking_tbl), file.path(outdir, "ranking_results.csv"))
      }
      
      # Yes/No question results ------------------------------------------------
      yesno_export <- results()$summaries %>%
        filter(Question_Type == "yesno")
      
      if (nrow(yesno_export) > 0) {
        yesno_export <- yesno_export %>%
          add_text() %>%
          transmute(Question, across(any_of(c("Question_Text", "Round"))),
                    Experts = N_Participants,
                    `Yes responses` = Yes_Count, `No responses` = No_Count,
                    `Equal-weight Yes (%)`           = round(100 * EqW_Yes, 1),
                    `Equal-weight No (%)`            = round(100 * EqW_No, 1),
                    `Confidence-weighted Yes (%)`    = round(100 * ACW_Yes, 1),
                    `Confidence-weighted No (%)`     = round(100 * ACW_No, 1),
                    `Average assessment confidence`  = round(Mean_AC, 1),
                    `Simulation seed`                = Seed) %>%
          rename(any_of(c("Question text" = "Question_Text")))
        write_csv(yesno_export, file.path(outdir, "yesno_results.csv"))
      }
      
      oldwd <- setwd(outdir)
      on.exit(setwd(oldwd), add = TRUE)
      zip(zipfile = file, files = list.files(outdir))
    }
  )
  
  output$download_pdf_report <- downloadHandler(
    filename = function() paste0("elicitation_report_", format(Sys.time(), "%Y%m%d_%H%M"), ".pdf"),
    content = function(file) {
      req(results())
      r    <- results()
      dims <- export_dimensions(r)
      
      withProgress(message = "Building PDF report...", value = 0.2, {
        report <- list(
          metadata = list(
            generated = format(Sys.time(), "%Y-%m-%d %H:%M"),
            version   = "3.0.0",
            lambda    = r$summaries$Lambda[!is.na(r$summaries$Lambda)][1],
            nsim      = r$summaries$Nsim[!is.na(r$summaries$Nsim)][1]),
          seed      = as.integer(input$simulation_seed),
          summaries = r$summaries,
          ranking   = r$ranking_summary_all,
          dims      = dims,
          plots     = list(
            density = build_density_panel_plot(export = TRUE),
            cdf     = build_cdf_panel_plot(export = TRUE),
            experts = build_expert_estimates_plot(export = TRUE)))
        incProgress(0.4)
        tryCatch(
          render_report(report, file),
          error = function(e) {
            showNotification(paste("Report failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            stop(e)
          })
      })
    })
  
}