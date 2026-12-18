#############################################################################
# Choose a reasonable default for Question identifier column
#############################################################################
# best_question_col()
# Guesses which column holds the question ID so the "Question" dropdown has a
# sensible default. Prefers an exact "Question" column, then names like
# Question_ID / QID / Q (excluding text/description columns). If several match,
# picks the most populated one. Returns "<none>" when nothing fits.
best_question_col <- function(df) {
  cols <- names(df)
  
  if ("Question" %in% cols) {
    return("Question")
  }
  # Look for columns named Question, Question_ID, QuestionID, etc.
  cand_idx <- grep("^question$|^question[_ ]?id$|^qid$|^q$", cols, ignore.case = TRUE)
  
  # Remove Question_Text and similar descriptive fields
  if (length(cand_idx) > 0) {
    cand <- cols[cand_idx]
    cand <- cand[!grepl("text|description|label", cand,ignore.case = TRUE)]
    
  } else {
    cand <- character(0)
  }
  
  # No candidate found
  if (length(cand) == 0) {
    return("<none>")
  }
  
  # Only one candidate found
  if (length(cand) == 1) {
    return(cand)
  }
  
  # Multiple candidates:
  # Prefer the one with the most populated and unique values
  score <- sapply(cand, function(cc) {
    v <- df[[cc]]
    sum(!is.na(v)) + 0.001 * length(unique(na.omit(v)))
  })
  cand[which.max(score)]
}

# validate_elicitation_data()
# Checks the mapped data before analysis and collects every problem found,
# rather than stopping at the first one.
# Returns list(valid = TRUE/FALSE, problems = character vector).
#
# Steps:
#   1. Build check_df: a standardized copy of the mapped columns. Unmapped
#      columns become NA through col_or_na().
#   2. Check each row according to its Question_Type:
#        yesno       -> response is present and recognizable (then skip)
#        ranking     -> rank is a positive whole number (then skip)
#        probability -> three estimates present, numeric, within range
#        numeric     -> three estimates present, numeric, non-negative
#        all of these -> LPP < HPP and BGP lies between them
#      Assessment confidence is checked for every type, if mapped.
#   3. Check for duplicate participant/question/round responses
#      (ranking is excluded because it uses one row per option).
#   4. Ranking-only checks: complete rank sequence starting at 1, no repeated
#      options and no repeated ranks per participant.

validate_elicitation_data <- function(df, id_col, question_col, lpp_col, bgp_col,
                                      hpp_col, response_col = NULL,
                                      option_col = NULL, rank_col = NULL,
                                      AC_col = NULL, round_col = NULL) {
  problems <- character(0)
  # -------------------------------------------------------------------------
  # Extract and standardize mapped columns
  # -------------------------------------------------------------------------
  check_df <- data.frame(
    Question = df[[question_col]],
    Question_Type = if ("Question_Type" %in% names(df)) {
      df$Question_Type
    } else {
      "probability"
    },
    
    Option = if (!is.null(option_col) && option_col %in% names(df)) {
      as.character(df[[option_col]])
    } else {
      NA_character_
    },
    
    Rank = if (!is.null(rank_col) && rank_col %in% names(df)) {
      suppressWarnings(as.numeric(df[[rank_col]]))
    } else {
      NA_real_
    },
    
    Response = if (!is.null(response_col) && !identical(response_col, "<none>") &&
                   response_col %in% names(df)) {df[[response_col]]
      } else {
      NA_character_
    },
    
    Participant = df[[id_col]],
    LPP = suppressWarnings(as.numeric(col_or_na(df, lpp_col))),
    BGP = suppressWarnings(as.numeric(col_or_na(df, bgp_col))),
    HPP = suppressWarnings(as.numeric(col_or_na(df, hpp_col))),
    stringsAsFactors = FALSE)
  
  # Optional Assessment Confidence
  if (!is.null(AC_col) &&
      !identical(AC_col, "<none>") &&
      AC_col %in% names(df)) {
    check_df$AC_raw <- df[[AC_col]]
    check_df$AC <- suppressWarnings(as.numeric(df[[AC_col]]))
  } else {
    check_df$AC_raw <- NA
    check_df$AC <- NA_real_
  }
  
  # Optional Round
  if (!is.null(round_col) &&
      !identical(round_col, "<none>") &&
      round_col %in% names(df)) {
    check_df$Round <- df[[round_col]]
  } else {
    check_df$Round <- 1
  }
  
  # Preserve original probability values so we can distinguish
  # missing values from non-numeric entries
  check_df$LPP_raw <- col_or_na(df, lpp_col)
  check_df$BGP_raw <- col_or_na(df, bgp_col)
  check_df$HPP_raw <- col_or_na(df, hpp_col)
  
  # -------------------------------------------------------------------------
  # Helper for readable response identifiers
  # -------------------------------------------------------------------------
  
  response_label <- function(i) {
    q <- as.character(check_df$Question[i])
    r <- as.character(check_df$Round[i])
    # +1 because the first row of a CSV contains column headings
    file_row <- i + 1
    if (!is.null(round_col) &&
        !identical(round_col, "<none>")) {
      paste0("Question ", q, ", Round ", r, ", row ", file_row)
    } else {
      paste0("Question ", q, ", row ", file_row)
    }
  }
  
  # -------------------------------------------------------------------------
  # Validate each submitted response
  # -------------------------------------------------------------------------
  
  for (i in seq_len(nrow(check_df))) {
    label <- response_label(i)
    question_type <- tolower(as.character(check_df$Question_Type[i]))
    
    if (is.na(question_type) ||
        !question_type %in% c("probability", "numeric", "yesno", "ranking")) {
      problems <- c(problems, paste0(label,
                                     ": Question type must be probability, numeric, yesno, or ranking."))
      next
    }
    
    # Required identifiers
    if (is.na(check_df$Question[i]) ||
        trimws(as.character(check_df$Question[i])) == "") {
      problems <- c(problems, paste0("Row ", i, ": Question is missing."))
    }
    
    if (is.na(check_df$Participant[i]) ||
        trimws(as.character(check_df$Participant[i])) == "") {
      problems <- c(problems, paste0("Row ", i, ": Participant ID is missing."))
    }
    
    # Round is required only when a Round column is supplied
    if (!is.null(round_col) &&
        !identical(round_col, "<none>") &&
        (is.na(check_df$Round[i]) ||
         trimws(as.character(check_df$Round[i])) == "")) {
      problems <- c(problems, paste0(label, ": Elicitation round is missing."))
    }

    if (!is.null(AC_col) &&
        !identical(AC_col, "<none>") &&
        AC_col %in% names(df)) {
      AC_raw <- check_df$AC_raw[i]
      AC <- check_df$AC[i]
      if (!is.na(AC_raw) &&
          trimws(as.character(AC_raw)) != "") {
        if (is.na(AC)) {
          problems <- c(problems, paste0(
            label, ": Assessment confidence must be numeric or left blank."))
        } else if (AC < 0 || AC > 10) {
          problems <- c(problems, paste0(
            label, ": Assessment confidence must be between 0 and 10."))
        }
      }
    }
    
    # Yes/No questions
    if (question_type == "yesno") {
      response <- trimws(tolower(as.character(check_df$Response[i])))
      valid_responses <- c("yes", "y", "no", "n","true", "false","1", "0")
      if (is.na(response) || response == "") {
        problems <- c(problems, paste0( label, ": Response is missing."))
      } else if (!(response %in% valid_responses)) {
        problems <- c(problems, paste0( label, ": Response must be Yes or No." ))
      }
      next
    }
    
    # Ranking questions
    if (question_type == "ranking") {
      
      rank_val <- suppressWarnings(as.numeric(check_df$Rank[i]))
      if (is.na(rank_val)) {
        problems <- c(problems, paste0( label, ": Rank is missing or non-numeric."))
      } else {
        if (rank_val <= 0 || rank_val != floor(rank_val)) {
          problems <- c(problems, paste0( label, ": Rank must be a positive integer."))
        }
      }
      next
    }
    # -----------------------------------------------------------------------
    # Missing probability estimates
    # -----------------------------------------------------------------------
    
    if (is.na(check_df$LPP_raw[i]) ||
        trimws(as.character(check_df$LPP_raw[i])) == "") {
      problems <- c(problems, paste0(label,": Lowest plausible probability is missing."))
    }
    
    if (is.na(check_df$BGP_raw[i]) ||
        trimws(as.character(check_df$BGP_raw[i])) == "") {
      problems <- c(problems, paste0(label,": Best-guess probability is missing."))
    }
    
    if (is.na(check_df$HPP_raw[i]) ||
        trimws(as.character(check_df$HPP_raw[i])) == "") {
      problems <- c(problems, paste0(label, ": Highest plausible probability is missing."))
    }
    
    # -----------------------------------------------------------------------
    # Non-numeric probability estimates
    # -----------------------------------------------------------------------
    
    if (!is.na(check_df$LPP_raw[i]) &&
        trimws(as.character(check_df$LPP_raw[i])) != "" &&
        is.na(check_df$LPP[i])) {
      problems <- c(problems, paste0(label, ": Lowest plausible probability must be numeric."))
    }
    
    if (!is.na(check_df$BGP_raw[i]) &&
        trimws(as.character(check_df$BGP_raw[i])) != "" &&
        is.na(check_df$BGP[i])) {
      problems <- c(problems, paste0(label,": Best-guess probability must be numeric."))
    }
    
    if (!is.na(check_df$HPP_raw[i]) &&
        trimws(as.character(check_df$HPP_raw[i])) != "" &&
        is.na(check_df$HPP[i])) {
      problems <- c(problems, paste0(label, ": Highest plausible probability must be numeric." ))
    }
    
    # Continue probability checks only if all three are numeric
    if (all(is.finite(c(
      check_df$LPP[i],
      check_df$BGP[i],
      check_df$HPP[i]
    )))) {
      
      lpp <- check_df$LPP[i]
      bgp <- check_df$BGP[i]
      hpp <- check_df$HPP[i]
      
      # -------------------------------------------------------------------
      # Probability questions
      # -------------------------------------------------------------------
      if (question_type == "probability") {
        
        # LPP must be strictly above zero
        if (lpp <= 0) {
          problems <- c(problems, paste0( label,
              ": Lowest plausible probability must be greater than 0."))
        }
        
        # HPP must be strictly below one
        if (hpp >= 1) {
          problems <- c(problems, 
                        paste0(label, 
                               ": Highest plausible probability must be less than 1."))
        }
        
        # BGP must fall within 0–1
        if (bgp < 0 || bgp > 1) {
          problems <- c(problems, paste0(label,
                               ": Best-guess probability must be between 0 and 1."))
        }
      }
      
      if (question_type == "numeric") {
        if (lpp < 0) {
          problems <- c(problems, paste0(label,
                               ": Lowest plausible value must be greater than or equal to 0."))
        }
        
        if (bgp < 0) {
          problems <- c(problems, paste0(label,
                               ": Best-guess value must be greater than or equal to 0."))
        }
        
        if (hpp < 0) {
          problems <- c(problems, paste0(label,
                               ": Highest plausible value must be greater than or equal to 0."))
        }
      }
      
      # -----------------------------------------------------------------------
      # Checks that apply to both probability and numeric questions
      # -----------------------------------------------------------------------
      
      if (lpp >= hpp) {
        problems <- c(problems, paste0(
          label, ": Lowest plausible value must be less than highest plausible value."))
      } else {
        if (bgp < lpp || bgp > hpp) {
          problems <- c(problems,
                        paste0(label, ": Best-guess value (",
                               bgp, ") must fall between the lowest plausible value (",
                               lpp, ") and highest plausible value (", hpp,")."))
        }
      }
    }
  }
  
  # -------------------------------------------------------------------------
  # Duplicate response detection
  # -------------------------------------------------------------------------
  
  duplicate_rows <- tolower(as.character(check_df$Question_Type)) != "ranking"
  duplicate_key <- paste(check_df$Question, check_df$Round, check_df$Participant, sep = " | ")
  duplicated_responses <- duplicate_rows &
    (duplicated(duplicate_key) | duplicated(duplicate_key, fromLast = TRUE))
  
  if (any(duplicated_responses)) {
    duplicate_values <- unique(duplicate_key[duplicated_responses])
    for (dup in duplicate_values) {
      problems <- c(problems, paste0("Duplicate response detected for ", dup,
          ". Each participant should have only one response ",
          "per question and elicitation round."))
    }
  }
  # -------------------------------------------------------------------------
  # Ranking-specific validation
  # -------------------------------------------------------------------------
  
  ranking_df <- check_df %>%
    filter(tolower(as.character(Question_Type)) == "ranking")
  
  if (nrow(ranking_df) > 0) {
  
    rank_sequences <- ranking_df %>%
      group_by(Question, Round, Participant) %>%
      summarise(ranks = list(sort(Rank)), .groups = "drop")
    
    bad_sequence <- sapply(
      rank_sequences$ranks, function(x) {
        x <- sort(as.numeric(x))
        expected <- seq_along(x)
        !all(x == expected)
      }
    )
    
    if (any(bad_sequence)) {
      bad_groups <- rank_sequences[bad_sequence, ]
      for (j in seq_len(nrow(bad_groups))) {
        problems <- c(problems, paste0(
          "Invalid ranking sequence for Question ", bad_groups$Question[j],
          ", Round ", bad_groups$Round[j], ", Participant ",
            bad_groups$Participant[j],
            ". Ranks must form a complete sequence beginning at 1."))
      }
    }
    
    #duplicate options
    dup_options <- ranking_df %>%
      group_by(Question, Round, Participant, Option) %>%
      summarise(n = n(), .groups = "drop") %>%
      filter(n > 1)
    
    if (nrow(dup_options) > 0) {
      problems <- c(problems,
        "Ranking questions contain duplicated options for one or more participants.")
    }
    
    # duplicate ranks
    dup_ranks <- ranking_df %>%
      group_by(Question, Round, Participant, Rank) %>%
      summarise(n = n(), .groups = "drop") %>%
      filter(n > 1)
    
    if (nrow(dup_ranks) > 0) {
      problems <- c(problems, "A participant cannot assign the same rank more than once.")
    }
    
    if (!is.null(AC_col) &&
        !identical(AC_col, "<none>") &&
        AC_col %in% names(df)) {
      inconsistent_ac <- ranking_df %>%
        mutate(AC_effective = ifelse(
          is.na(AC_raw) | trimws(as.character(AC_raw)) == "",
          10,
          AC
        )) %>%
        group_by(Question, Round, Participant) %>%
        summarise(
          n_values = n_distinct(AC_effective),
          .groups = "drop"
        ) %>%
        filter(n_values > 1)
      
      if (nrow(inconsistent_ac) > 0) {
        problems <- c(
          problems,
          paste(
            "Assessment confidence must be the same on every option row",
            "for each participant, question, and round."
          )
        )
      }
    }
    
  }
    
  # Return validation result
  list(valid = length(problems) == 0, problems = unique(problems))
}

# choose_round_facet_cols()
# Number of facet columns used for Delphi plots: one column per question, with
# rounds stacked as rows.
choose_round_facet_cols <- function(n_questions) {
  n_questions
}

# filter_selected_questions()
# Keeps only rows whose question is in the user's selection. "All" is ignored,
# and an empty selection leaves the data unfiltered.
filter_selected_questions <- function(df, selected_questions, question_col) {
  sel <- setdiff(selected_questions, "All")
  if (length(sel) > 0) {
    df <- df %>%
      filter(as.character(.data[[question_col]]) %in%
          as.character(sel))
  }
  df
}

# standardize_yesno()
# Converts yes/y/true/1 -> 1 and no/n/false/0 -> 0 (case-insensitive).
# Anything else becomes NA, which validation reports separately.
standardize_yesno <- function(x) {
  x <- trimws(tolower(as.character(x)))
  case_when(
    x %in% c("yes","y","true","1") ~ 1,
    x %in% c("no","n","false","0") ~ 0,
    TRUE ~ NA_real_
  )
}

# extract_facet()
# Pulls one named plot table (e.g. "mixture") from a result object and adds
# the Round column. Returns NULL if the table doesn't exist.
extract_facet <- function(obj, facet_name, rnd) {
  if (is.null(obj$facet)) {
    return(NULL)
  }
  x <- obj$facet[[facet_name]]
  if (is.null(x)) {
    return(NULL)
  }
  x %>%
    mutate(Round = rnd, .after = Question)
}

# bind_question_rounds()
# Applies fn(result, round, question) to every Question x Round result in a
# nested list and row-binds the outputs. Used to flatten multi-round results.
bind_question_rounds <- function(res_list, fn) {
  bind_rows(lapply(names(res_list), function(q) {
    bind_rows(lapply(names(res_list[[q]]), function(rnd) {
      fn(res_list[[q]][[rnd]], rnd, q)
    }))
  }))
}

# bind_facet()
# Shortcut: stacks one facet table across all questions and rounds.
bind_facet <- function(res_list, facet_name) {
  bind_question_rounds(res_list, function(obj, rnd, q) {
    extract_facet(obj, facet_name, rnd)
  })
}

# save_png()
# Saves a ggplot at 600 dpi on a white background using the plot dimensions
# returned by export_dimensions().
save_png <- function(file, plot, dims) {
  ggsave(filename = file, plot = plot,
         width = dims$width, height = dims$height,
         dpi = 600, units = "in", bg = "white", limitsize = FALSE)
}

# add_question_text()
# Adds a Question_Text column to a results table by looking up each question's
# first text value in the raw data. No-op when no text column is mapped.
add_question_text <- function(df, raw_df, question_col, text_col) {
  if (is.null(text_col) || identical(text_col, "<none>")) return(df)
  lookup <- raw_df %>%
    group_by(Question = as.character(.data[[question_col]])) %>%
    summarise(Question_Text = first(.data[[text_col]]), .groups = "drop")
  df %>%
    mutate(Question = as.character(Question)) %>%
    left_join(lookup, by = "Question") %>%
    relocate(Question_Text, .after = Question)
}

# get_question_type()
# Looks up a question's type in the metadata table. Defaults to "probability"
# when the question isn't found.
get_question_type <- function(question_id, metadata) {
  idx <- match(question_id, metadata$Question)
  if (is.na(idx)) {
    return("probability")
  }
  metadata$Question_Type[idx]
}

# summary_labels
# Lookup of display names for the summary columns, written as
# "Clean label" = "internal_name". Edit this one place to rename a column
# everywhere it appears (app tables, CSV/ZIP downloads, PDF).
summary_labels <- c(
  "Question type"                                   = "Question_Type",
  "Question text"                                   = "Question_Text",
  "Number of participants"                          = "N_Participants",
  
  "Equal-weight mean"                               = "EqW_Mean",
  "Equal-weight median"                             = "EqW_Median",
  "Equal-weight 5th percentile"                     = "EqW_5th",
  "Equal-weight 95th percentile"                    = "EqW_95th",
  
  "Confidence-weighted mean"                        = "ACW_Mean",
  "Confidence-weighted median"                      = "ACW_Median",
  "Confidence-weighted 5th percentile"              = "ACW_5th",
  "Confidence-weighted 95th percentile"             = "ACW_95th",
  "Effect of confidence weighting"                  = "ACW_Effect",
  
  "Average assessment confidence"                   = "Mean_AC",
  "Median assessment confidence"                    = "Median_AC",
  "Minimum assessment confidence"                   = "Min_AC",
  "Maximum assessment confidence"                   = "Max_AC",
  "Assessment confidence available"                 = "AC_available",
  "Assessment confidence responses"                 = "N_AC",
  "Assessment confidence response rate"             = "AC_Response_Rate",
  "Assessment confidence unavailable reason"        = "AC_unavailable_reason",
  
  "Yes responses"                                   = "Yes_Count",
  "No responses"                                    = "No_Count",
  "Equal-weight Yes (proportion)"                   = "EqW_Yes",
  "Equal-weight No (proportion)"                    = "EqW_No",
  "Confidence-weighted Yes (proportion)"            = "ACW_Yes",
  "Confidence-weighted No (proportion)"             = "ACW_No",
  
  "Lowest plausible estimate (any expert)"          = "Hard_Union_LPP",
  "Highest plausible estimate (any expert)"         = "Hard_Union_HPP",
  "PERT lambda"                                     = "Lambda",
  "Simulations"                                     = "Nsim",
  "Simulation seed"                                 = "Seed")

# ranking_labels
# Same idea for the ranking summary table.
ranking_labels <- c(
  "Equal-weight mean rank" = "Mean_Rank",
  "AC-weighted mean rank" = "ACW_Mean_Rank",
  "Median rank" = "Median_Rank",
  "Rank SD" = "Rank_SD",
  "First-place votes" = "First_Place_Votes",
  "Last-place votes" = "Last_Place_Votes",
  "Assessment confidence available" = "AC_available",
  "Participants reporting confidence" = "N_AC",
  "Assessment confidence response rate" = "AC_Response_Rate",
  "Confidence weighting unavailable reason" = "AC_unavailable_reason"
)

# format_summary_columns() / format_ranking_columns()
# Apply the lookups with rename(any_of()). Columns that aren't in the data
# are ignored, so these are safe for any question type.
format_summary_columns <- function(df) df %>% rename(any_of(summary_labels))
format_ranking_columns <- function(df) df %>% rename(any_of(ranking_labels))

# summary_groups
# Defines which internal columns belong in each table of the split Detailed
# Results view. A column not listed here is not displayed there.
summary_groups <- list(
  "Equal-weight pooled estimates"             = c("EqW_Mean", "EqW_Median", "EqW_5th", "EqW_95th"),
  "Confidence-weighted pooled estimates"      = c("ACW_Mean", "ACW_Median", "ACW_5th", "ACW_95th", "ACW_Effect"),
  "Assessment confidence"                     = c("Mean_AC", "Median_AC", "Min_AC", "Max_AC",
                                                  "N_AC", "AC_Response_Rate", "AC_available",
                                                  "AC_unavailable_reason"),
  "Yes / No responses"                        = c("Yes_Count", "No_Count", "EqW_Yes", "EqW_No",
                                                  "ACW_Yes", "ACW_No"),
  "Elicitation settings"                      = c("Hard_Union_LPP", "Hard_Union_HPP", "Lambda", "Nsim", "Seed"))

# split_summary_tables()
# Splits the wide summary into one table per group in summary_groups. Each
# table keeps the identifier columns, drops all-NA rows (for example Yes/No
# columns for a probability question), and gets clean labels.
# Returns a named list; groups with no data are dropped.
split_summary_tables <- function(df,
                                 id_cols = c("Question", "Round", "Question_Type", "N_Participants")) {
  ids <- intersect(id_cols, names(df))
  tbls <- lapply(summary_groups, function(cols) {
    cols <- intersect(cols, names(df))
    if (!length(cols)) return(NULL)
    tbl <- df %>%
      select(all_of(ids), all_of(cols)) %>%
      filter(if_any(all_of(cols), ~ !is.na(.x)))
    if (nrow(tbl) == 0) return(NULL)
    format_summary_columns(tbl)
  })
  Filter(Negate(is.null), tbls)
}

# col_or_na()
# Returns df[[col]], or a column of NA when col is NULL, "<none>" or not in
# the data. Lets code read an optional mapped column without special-casing.
col_or_na <- function(df, col) {
  if (is.null(col) || identical(col, "<none>") || !col %in% names(df)) {
    rep(NA, nrow(df))
  } else df[[col]]
}

# missing_mapped_columns()
# Lists the columns a dataset needs but the user hasn't mapped, based on which
# question types are present (estimates for probability/numeric, Response for
# yes/no, Option and Rank for ranking). Used for the "Column mapping
# incomplete" message.
missing_mapped_columns <- function(df, input) {
  est  <- c("Lowest plausible" = "col_lpp", "Best guess" = "col_bgp",
            "Highest plausible" = "col_hpp")
  need <- list(probability = est, numeric = est,
               yesno   = c("Response" = "col_response"),
               ranking = c("Ranking option" = "col_option", "Rank" = "col_rank"))
  types <- unique(tolower(as.character(df$Question_Type)))
  msgs <- character(0)
  for (t in intersect(types, names(need))) {
    for (lbl in names(need[[t]])) {
      v <- input[[need[[t]][[lbl]]]]
      if (is.null(v) || identical(v, "<none>") || !v %in% names(df)) {
        msgs <- c(msgs, paste0("Map the '", lbl, "' column: it is required for ",
                               t, " questions."))
      }
    }
  }
  unique(msgs)
}

# sort_questions()
# Sorts question labels numerically when all are numbers (7 before 12),
# otherwise alphabetically. Always returns unique character values.
sort_questions <- function(x) {
  x <- unique(as.character(x))
  num <- suppressWarnings(as.numeric(x))
  if (all(!is.na(num))) x[order(num)] else sort(x)
}

# infer_question_types()
# Used when there is no Question_Type column. Decides each question's type
# from which mapped columns contain data: ranking (option and rank filled),
# yes/no (response filled, no estimates) or probability (default). Numeric
# can't be inferred, so it needs a Question_Type column.
infer_question_types <- function(df, input) {
  filled <- function(col) {
    if (is.null(col) || identical(col, "<none>") || !col %in% names(df)) {
      return(rep(FALSE, nrow(df)))
    }
    x <- df[[col]]
    !is.na(x) & trimws(as.character(x)) != ""
  }
  q <- input$col_question
  grp <- if (is.null(q) || identical(q, "<none>") || !q %in% names(df)) {
    rep("all", nrow(df))
  } else as.character(df[[q]])
  
  est  <- filled(input$col_lpp) | filled(input$col_bgp) | filled(input$col_hpp)
  rank <- filled(input$col_option) & filled(input$col_rank)
  yn   <- filled(input$col_response)
  
  by_q <- vapply(split(seq_len(nrow(df)), grp), function(i) {
    if (any(rank[i])) "ranking"
    else if (any(yn[i]) && !any(est[i])) "yesno"
    else "probability"
  }, character(1))
  unname(by_q[grp])
}

# build_round_comparison()
# Builds the Round 1 vs Round 2 table for probability/numeric questions,
# including changes in pooled means and assessment confidence.
# Returns NULL unless rounds "1" and "2" both exist.
build_round_comparison <- function(summ) {
  summ <- summ %>% filter(Question_Type %in% c("probability", "numeric"))
  if (nrow(summ) == 0 || !"Round" %in% names(summ)) return(NULL)
  if (!all(c("1", "2") %in% unique(as.character(summ$Round)))) return(NULL)
  
  r1 <- summ %>% filter(as.character(Round) == "1") %>%
    select(Question, EqW_Mean_R1 = EqW_Mean, ACW_Mean_R1 = ACW_Mean, Mean_AC_R1 = Mean_AC)
  r2 <- summ %>% filter(as.character(Round) == "2") %>%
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
}

# build_ranking_comparison()
# Builds the Round 1 vs Round 2 table for ranking questions: rank position,
# mean rank and first-place votes, with the change in each. Returns NULL
# unless rounds "1" and "2" both exist.
build_ranking_comparison <- function(ranking_tbl) {
  if (is.null(ranking_tbl) || nrow(ranking_tbl) == 0 ||
      !"Round" %in% names(ranking_tbl)) {
    return(NULL)
  }
  
  if (!all(c("1", "2") %in% unique(as.character(ranking_tbl$Round)))) {
    return(NULL)
  }
  
  ranking_tbl <- ranking_tbl %>%
    arrange(Question, Round, Mean_Rank) %>%
    group_by(Question, Round) %>%
    mutate(
      EqW_Position = min_rank(Mean_Rank),
      ACW_Position = if (all(is.na(ACW_Mean_Rank))) {
        NA_integer_
      } else {
        min_rank(ACW_Mean_Rank)
      }
    ) %>%
    ungroup()
  
  r1 <- ranking_tbl %>%
    filter(as.character(Round) == "1") %>%
    select(
      Question, Option,
      EqW_Rank_R1 = EqW_Position,
      EqW_Mean_Rank_R1 = Mean_Rank,
      ACW_Rank_R1 = ACW_Position,
      ACW_Mean_Rank_R1 = ACW_Mean_Rank,
      First_Place_R1 = First_Place_Votes
    )
  
  r2 <- ranking_tbl %>%
    filter(as.character(Round) == "2") %>%
    select(
      Question, Option,
      EqW_Rank_R2 = EqW_Position,
      EqW_Mean_Rank_R2 = Mean_Rank,
      ACW_Rank_R2 = ACW_Position,
      ACW_Mean_Rank_R2 = ACW_Mean_Rank,
      First_Place_R2 = First_Place_Votes
    )
  
  left_join(r1, r2, by = c("Question", "Option")) %>%
    mutate(
      `Δ Equal-weight rank` = case_when(
        EqW_Rank_R2 < EqW_Rank_R1 ~ paste0("↑", EqW_Rank_R1 - EqW_Rank_R2),
        EqW_Rank_R2 > EqW_Rank_R1 ~ paste0("↓", EqW_Rank_R2 - EqW_Rank_R1),
        TRUE ~ "-"
      ),
      `Δ AC-weighted rank` = case_when(
        is.na(ACW_Rank_R1) | is.na(ACW_Rank_R2) ~ "Unavailable",
        ACW_Rank_R2 < ACW_Rank_R1 ~ paste0("↑", ACW_Rank_R1 - ACW_Rank_R2),
        ACW_Rank_R2 > ACW_Rank_R1 ~ paste0("↓", ACW_Rank_R2 - ACW_Rank_R1),
        TRUE ~ "-"
      ),
      `Δ Equal-weight mean rank (R2-R1)` =
        round(EqW_Mean_Rank_R2 - EqW_Mean_Rank_R1, 2),
      `Δ AC-weighted mean rank (R2-R1)` =
        round(ACW_Mean_Rank_R2 - ACW_Mean_Rank_R1, 2),
      `Δ First Place Votes` = First_Place_R2 - First_Place_R1
    ) %>%
    select(
      Question, Option,
      `Equal-weight rank (R1)` = EqW_Rank_R1,
      `Equal-weight rank (R2)` = EqW_Rank_R2,
      `Δ Equal-weight rank`,
      `AC-weighted rank (R1)` = ACW_Rank_R1,
      `AC-weighted rank (R2)` = ACW_Rank_R2,
      `Δ AC-weighted rank`,
      `Equal-weight mean rank (R1)` = EqW_Mean_Rank_R1,
      `Equal-weight mean rank (R2)` = EqW_Mean_Rank_R2,
      `Δ Equal-weight mean rank (R2-R1)`,
      `AC-weighted mean rank (R1)` = ACW_Mean_Rank_R1,
      `AC-weighted mean rank (R2)` = ACW_Mean_Rank_R2,
      `Δ AC-weighted mean rank (R2-R1)`,
      `First-place votes (R1)` = First_Place_R1,
      `First-place votes (R2)` = First_Place_R2,
      `Δ First Place Votes`
    ) %>%
    arrange(Question, `Equal-weight rank (R2)`)
}

# Removes rows where the weighted curve is NA (AC weighting unavailable for
# that question or round). Returns NULL if nothing is left, so the plot
# builders skip the AC-weighted line.
drop_if_all_na <- function(df, col) {
  if (is.null(df) || nrow(df) == 0) return(NULL)
  df <- df[!is.na(df[[col]]), , drop = FALSE]
  if (nrow(df) == 0) NULL else df
}

# summary_card()
# One stat card in the same style as the probability/numeric cards.
summary_card <- function(value, label, colour = "#245674", width = 3, size = 28) {
  column(width,
         div(style = "background-color:#f7f9fa; border:1px solid #dddddd;
                      border-radius:8px; padding:18px 8px; text-align:center;
                      margin-bottom:12px; min-height:110px;",
             div(style = paste0("font-size:", size, "px; font-weight:600; color:",
                                colour, ";"), value),
             div(style = "color:#666666; font-size:13px; margin-top:5px;", label)))
}

# round_heading()
# Small bold label above a row of cards. NULL when there is no Round column.
round_heading <- function(r) {
  if (is.null(r)) return(NULL)
  tags$p(style = "font-weight:600; color:#1f5a7a; margin:6px 0 4px;",
         paste("Round", r))
}

fmt_ac <- function(x) if (is.na(x)) "n/a" else paste0(round(x, 1), "/10")

# yesno_cards()
# One row of cards per round for a single yes/no question. Later rounds show
# the change in equal-weight Yes versus the previous round.
yesno_cards <- function(s) {
  rounds <- if ("Round" %in% names(s)) sort_questions(s$Round) else NULL
  rows_for <- if (is.null(rounds)) list(NULL) else as.list(rounds)
  
  get_row <- function(r) {
    d <- if (is.null(r)) s else s[as.character(s$Round) == r, ]
    d[1, ]
  }
  
  rows <- lapply(seq_along(rows_for), function(i) {
    r    <- rows_for[[i]]
    cur  <- get_row(r)
    prev_r <- if (i > 1) rows_for[[i - 1]] else NULL
    prev <- if (!is.null(prev_r)) get_row(prev_r) else NULL
    
    yes <- cur$EqW_Yes
    verdict <- if (yes > 0.5) "Yes" else if (yes < 0.5) "No" else "Tied"
    verdict_col <- c(Yes = "#4C956C", No = "#D55E00", Tied = "#245674")[[verdict]]
    
    yes_label <- "Equal-weight Yes"
    if (!is.null(prev)) {
      yes_label <- paste0(yes_label, " (",
                          sprintf("%+.0f", 100 * (yes - prev$EqW_Yes)),
                          " pts vs Round ", prev_r, ")")
    }
    
    tagList(
      round_heading(r),
      fluidRow(
        summary_card(verdict,
                     paste0(cur$Yes_Count, " of ", cur$Yes_Count + cur$No_Count,
                            " experts said Yes"), verdict_col),
        summary_card(sprintf("%.0f%%", 100 * yes), yes_label),
        summary_card(if (is.na(cur$ACW_Yes)) "n/a" else sprintf("%.0f%%", 100 * cur$ACW_Yes),
                     "AC-weighted Yes"),
        summary_card(fmt_ac(cur$Mean_AC),
                     "Average assessment confidence")))
  })
  do.call(tagList, rows)
}

# ranking_cards()
# One row of cards per round for a single ranking question. Later rounds note
# whether the top option changed from the previous round.
ranking_cards <- function(rank_tbl, s) {
  rank_tbl <- rank_tbl[as.character(rank_tbl$Question) ==
                         as.character(s$Question[1]), ]
  rounds <- if ("Round" %in% names(rank_tbl)) sort_questions(rank_tbl$Round) else NULL
  rows_for <- if (is.null(rounds)) list(NULL) else as.list(rounds)
  
  ordered <- function(r) {
    d <- if (is.null(r)) rank_tbl else rank_tbl[as.character(rank_tbl$Round) == r, ]
    d[order(d$Mean_Rank), ]
  }
  
  rows <- lapply(seq_along(rows_for), function(i) {
    r   <- rows_for[[i]]
    top <- ordered(r)[1, ]
    n   <- if (is.null(r)) s$N_Participants[1] else
      s$N_Participants[as.character(s$Round) == r][1]
    
    tagList(
      round_heading(r),
      fluidRow(
        summary_card(top$Option, "Top-ranked option (equal-weight)", size = 22),
        summary_card(sprintf("%.2f", top$Mean_Rank),
          "Equal-weight mean rank of top option (1 = best)"),
        summary_card(paste0(top$First_Place_Votes, " of ", n), "First-place votes"),
        summary_card(n, "Experts")))
  })
  do.call(tagList, rows)
}

