# Reporting/Report_data.R
build_report_data <- function(results_obj){
  summary_tbl_raw <- results_obj$summaries
  print(names(summary_tbl_raw))
  summary_tbl <- format_summary_columns(results_obj$summaries)
  n_questions <- length(unique(summary_tbl$Question))
  
  n_rounds <- if ("Round" %in% names(summary_tbl_raw)) {
    length(unique(summary_tbl_raw$Round))
  } else {
    1
  }
  
  participation <- tibble::tibble(
    Metric = c("Questions", "Rounds", "Mean Participants", "Mean AC Response Rate"),
    Value = c(n_questions, n_rounds,
              round(mean(summary_tbl_raw$N_Participants), 1),
              round(mean(summary_tbl_raw$AC_Response_Rate, na.rm = TRUE) * 100, 1)))
  
  revision_tbl <- calculate_revision_summary(summary_tbl_raw)
  ac_change_tbl <- calculate_ac_change_summary(summary_tbl_raw)
  stability_tbl <- calculate_stability_summary(summary_tbl_raw)
  spread_tbl <- calculate_spread_summary(summary_tbl_raw)
  participation_change_tbl <- calculate_participation_summary(summary_tbl_raw)
  question_summary_tbl <- calculate_question_summary(summary_tbl_raw)
  list(metadata = list(generated = format(Sys.time(), "%Y-%m-%d %H:%M"),
                       app_version = "2.2"),
    participation = participation,
    summary = summary_tbl,
    summary_raw = summary_tbl_raw,
    revision = revision_tbl,
    stability = stability_tbl,
    ac_change = ac_change_tbl,
    spread = spread_tbl,
    participation_change = participation_change_tbl,
    question_summary = question_summary_tbl,
    results = results_obj
  )
}