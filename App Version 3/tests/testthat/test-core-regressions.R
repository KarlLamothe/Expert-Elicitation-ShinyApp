testthat::test_that("existing validation rejects invalid confidence values", {
  yesno <- data.frame(
    Question = "Q1", Question_Type = "yesno",
    Participant = "P1", Response = "Yes", AC = "11"
  )
  
  result <- validate_elicitation_data(
    yesno, "Participant", "Question",
    "<none>", "<none>", "<none>",
    response_col = "Response", AC_col = "AC"
  )
  
  testthat::expect_false(result$valid)
  testthat::expect_match(
    paste(result$problems, collapse = "\n"),
    "Assessment confidence must be between 0 and 10"
  )
  
  ranking <- data.frame(
    Question = c("Q1", "Q1"), Question_Type = "ranking",
    Participant = c("P1", "P1"), Option = c("A", "B"),
    Rank = c(1, 2), AC = c("not-a-number", "5")
  )
  
  result <- validate_elicitation_data(
    ranking, "Participant", "Question",
    "<none>", "<none>", "<none>",
    option_col = "Option", rank_col = "Rank", AC_col = "AC"
  )
  
  testthat::expect_false(result$valid)
  testthat::expect_match(
    paste(result$problems, collapse = "\n"),
    "Assessment confidence must be numeric"
  )
})

testthat::test_that("Yes/No weighting handles zero and blank confidence", {
  zero_weights <- summarize_question_yesno(
    data.frame(
      Participant = c("P1", "P2"),
      Response = c("Yes", "No"),
      AC = c(0, 0)
    ),
    id_col = "Participant", response_col = "Response", AC_col = "AC"
  )
  
  testthat::expect_false(zero_weights$AC_available)
  testthat::expect_true(is.na(zero_weights$summary$ACW_Yes))
  testthat::expect_identical(zero_weights$AC_unavailable_reason, "all_zero")
  
  blank_is_ten <- summarize_question_yesno(
    data.frame(
      Participant = c("P1", "P2", "P3"),
      Response = c("Yes", "No", "Yes"),
      AC = c(0, 0, NA_real_)
    ),
    id_col = "Participant", response_col = "Response", AC_col = "AC"
  )
  
  testthat::expect_true(blank_is_ten$AC_available)
  testthat::expect_equal(blank_is_ten$summary$N_AC, 2)
  testthat::expect_equal(blank_is_ten$summary$ACW_Yes, 1)
})

testthat::test_that("PERT summaries repeat with the same seed", {
  data <- data.frame(
    Participant = c("P1", "P2", "P3"),
    Low = c(0.1, 0.2, 0.4),
    Best = c(0.3, 0.5, 0.6),
    High = c(0.6, 0.8, 0.9),
    AC = c(2, 8, 5)
  )
  
  run <- function() {
    summarize_question_pert(
      data, id_col = "Participant",
      lpp_col = "Low", bgp_col = "Best", hpp_col = "High",
      AC_col = "AC", lambda = 4, Nsim = 2000, seed = 12345,
      question_label = "Q1", question_type = "probability"
    )
  }
  
  first <- run()
  second <- run()
  
  testthat::expect_identical(first$samples, second$samples)
  testthat::expect_identical(first$summary, second$summary)
})

testthat::test_that("pooled Yes/No plots handle missing rounds and zero labels", {
  single_round <- data.frame(
    Question = "Q1",
    EqW_Yes = 1, EqW_No = 0,
    ACW_Yes = 1, ACW_No = 0
  )
  
  plot <- build_yesno_plot(single_round)
  built <- ggplot2::ggplot_build(plot)
  
  testthat::expect_length(unique(built$layout$layout$PANEL), 1)
  testthat::expect_false("0%" %in% built$data[[2]]$label)
  
  multi_round <- data.frame(
    Question = c("Q1", "Q1"), Round = c("1", "2"),
    EqW_Yes = c(1, 0.5), EqW_No = c(0, 0.5),
    ACW_Yes = c(1, 0.5), ACW_No = c(0, 0.5)
  )
  
  built <- ggplot2::ggplot_build(build_yesno_plot(multi_round))
  testthat::expect_length(unique(built$layout$layout$PANEL), 2)
})

testthat::test_that("summary CSV retains the simulation seed", {
  formatted <- format_summary_columns(data.frame(Seed = 12345))
  
  csv <- tempfile(fileext = ".csv")
  utils::write.csv(formatted, csv, row.names = FALSE)
  result <- utils::read.csv(csv, check.names = FALSE)
  unlink(csv)
  
  testthat::expect_equal(result[["Simulation seed"]], 12345)
})

testthat::test_that("ranking summaries include equal and AC-weighted mean ranks", {
  ranking <- data.frame(
    Participant = c("P1", "P1", "P2", "P2"),
    Option = c("A", "B", "A", "B"),
    Rank = c(1, 2, 2, 1),
    AC = c(9, 9, 1, 1)
  )
  
  result <- summarize_question_ranking(
    ranking,
    id_col = "Participant",
    option_col = "Option",
    rank_col = "Rank",
    AC_col = "AC"
  )
  options <- result$option_summary
  
  testthat::expect_equal(
    options$Mean_Rank[options$Option == "A"], 1.5
  )
  testthat::expect_equal(
    options$ACW_Mean_Rank[options$Option == "A"], 1.1
  )
  testthat::expect_equal(
    options$ACW_Mean_Rank[options$Option == "B"], 1.9
  )
})