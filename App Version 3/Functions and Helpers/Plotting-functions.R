################################################################################
# Rbuild the ggplots from results() and inputs
################################################################################
################################################################################
split_questions <- function(df, question_col) {
  split(df, as.character(df[[question_col]]))
}

################################################################################
################################################################################
# build individuals plots
################################################################################
################################################################################
#             Probability

build_probability_individuals_plot <- function(df,
                                               id_col,
                                               lpp_col, 
                                               bgp_col, 
                                               hpp_col,
                                               question_col,
                                               round_col,
                                               export = FALSE){
  
  df <- df %>%
    mutate(Facet_Label = if (!is.null(round_col) && round_col != "<none>") {
          paste0("Question ", .data[[question_col]],"\nRound ", .data[[round_col]] )
        } else {
          paste0("Question ", .data[[question_col]])
        })
  
  n_rounds <- if (!is.null(round_col) && round_col != "<none>") {
    length(unique(df[[round_col]]))
  } else {
    1
  }
  
  # Long form for 3 raw points (LPP, BGP, HPP)
  df_long <- df %>%
    pivot_longer(cols = c(Lowest_Plausible_Pr, Best_Guess_Pr, Highest_Plausible_Pr),
                 names_to = "Measure", values_to = "Value") %>%
    mutate(Measure = recode(Measure,
                            Lowest_Plausible_Pr  = "LPP",
                            Best_Guess_Pr        = "BGP",
                            Highest_Plausible_Pr = "HPP"))
  
  p<- ggplot() + geom_linerange(data = df, aes(x = Participant,
                                            ymin = Lowest_Plausible_Pr,
                                            ymax = Highest_Plausible_Pr),
                            linewidth = 0.8, colour = "grey55") +
    
    # LPP and HPP endpoints
    geom_point(data = df_long %>% filter(Measure != "BGP"),
               aes(x = Participant, y = Value, shape = Measure),
               size = 2.5, colour = "grey35") +
    
    # BGP gets visual emphasis
    geom_point(data = df_long %>% filter(Measure == "BGP"),
               aes(x = Participant, y = Value, shape = Measure),
               size = 3.5, colour = "#245674") +
    
    scale_shape_manual(name = NULL, 
                       values = c("LPP" = 21,"BGP" = 19, "HPP" = 24),
                       breaks = c("LPP", "BGP", "HPP"),
                       labels = c("Lowest plausible", "Best guess","Highest plausible")) +
    
    coord_flip() +
    scale_y_continuous(limits = c(0,1), breaks = seq(0,1,0.2)) +
    labs(x = NULL, y = "Probability")+
    facet_wrap(
      ~ Facet_Label,
      ncol = if (n_rounds > 1) 1 else min(4, length(unique(df$Facet_Label))),
      scales = "fixed") +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  
  if (export) {
    p <- p + theme_export_estimate
  }
  p
}

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
#                 numeric
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #

build_numeric_individuals_plot <- function(df, 
                                           id_col, 
                                           lpp_col, 
                                           bgp_col, 
                                           hpp_col,
                                           question_col,
                                           round_col,
                                           export = FALSE) {
  
  df <- df %>%
    mutate(Facet_Label = if (!is.null(round_col) && round_col != "<none>") {
        paste0("Question ", .data[[question_col]], "\nRound ", .data[[round_col]])
      } else {
        paste0("Question ", .data[[question_col]])
      })
  
  n_rounds <- if (!is.null(round_col) &&
                  round_col != "<none>") {
    length(unique(df[[round_col]]))
  } else {
    1
  }
  
  # Long form for 3 raw points (LPP, BGP, HPP)
  df_long <- df %>%
    pivot_longer(cols = c(Lowest_Plausible_Pr, Best_Guess_Pr, Highest_Plausible_Pr),
                 names_to = "Measure", values_to = "Value") %>%
    mutate(Measure = recode(Measure,
                            Lowest_Plausible_Pr  = "LPP",
                            Best_Guess_Pr        = "BGP",
                            Highest_Plausible_Pr = "HPP"))
  
  p <-ggplot() + geom_linerange(data = df, aes(x = Participant,
                                            ymin = Lowest_Plausible_Pr,
                                            ymax = Highest_Plausible_Pr),
                            linewidth = 0.8, colour = "grey55") +
    
    # LPP and HPP endpoints
    geom_point(data = df_long %>% filter(Measure != "BGP"),
               aes(x = Participant, y = Value, shape = Measure),
               size = 2.5, colour = "grey35") +
    
    # BGP gets visual emphasis
    geom_point(data = df_long %>% filter(Measure == "BGP"),
               aes(x = Participant, y = Value, shape = Measure),
               size = 3.5, colour = "#245674") +
    
    scale_shape_manual(name = NULL, 
                       values = c("LPP" = 21,"BGP" = 19, "HPP" = 24),
                       breaks = c("LPP", "BGP", "HPP"),
                       labels = c("Lowest plausible", "Best guess","Highest plausible")) +
    
    coord_flip() +
    labs(x = NULL, y = "Estimate")+
    facet_wrap(~ Facet_Label, ncol = if (n_rounds > 1) 1 else min(4, length(unique(df$Facet_Label))))+
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  
  if (export) {
    p <- p + theme_export_estimate
  }
  p
}
################################################################################
################################################################################
# build density plots
################################################################################
################################################################################
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
# probability
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #

build_probability_density_plot <- function(df_mix,
                                           df_mix_w = NULL,
                                           df_ind = NULL,
                                           show_individual = TRUE,
                                           show_AC_mix = TRUE,
                                           export=FALSE) {
  
  p <- ggplot() + 

    geom_line(data = df_mix, aes(x = p, y = density,
                                 colour = "Equal-weight mixture"), linewidth = 0.8) +
    scale_x_continuous(limits = c(0,1), breaks = seq(0,1,0.2)) +
    labs(x = "Probability", y = "Density") +
    scale_colour_manual(name = NULL,
      breaks = c("Equal-weight mixture", "AC-weighted mixture"),
      values = c("Equal-weight mixture" = "black", "AC-weighted mixture" = "#D55E00")) +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  
  if (show_individual && !is.null(df_ind)) {
    p <- p + geom_line(data = df_ind, aes(x = p, y = density, group = interaction(id, Question_Round)),
                       alpha = 0.4,colour = "grey60",  linewidth = 0.4)
  }
  
  if (show_AC_mix && !is.null(df_mix_w)) {
    p <- p + geom_line( data = df_mix_w, aes(x = p, y = density,
                                             colour = "AC-weighted mixture"), linewidth = 0.8)
  }
  
  if ("Question_Round" %in% names(df_mix)) {
    p <- p + facet_wrap(~ Question_Round, ncol = 1,scales = "free_y")
  }
  
  if (export) {
    p <- p + theme_export_estimate
  }
  p
}

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
# Numeric
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ #

build_numeric_density_plot <- function(df_mix,
                                       df_mix_w = NULL,
                                       df_ind = NULL,
                                       show_individual = TRUE,
                                       show_AC_mix = TRUE,
                                       export=FALSE) {
  
  p <- ggplot() + 
    scale_colour_manual(name = NULL, breaks = c("Equal-weight mixture",
                                                "AC-weighted mixture"),
                        values = c("Equal-weight mixture" = "black",
                                   "AC-weighted mixture" = "#D55E00")) +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank()) +
    labs(x = "Estimate", y = "Density")
  
  if (show_individual && !is.null(df_ind)) {
    p <- p + geom_line(data = df_ind, aes(x = p,y = density, group = interaction(id, Question_Round)),
                       alpha = 0.4,colour = "grey60") 
  }
  
  p <- p + geom_line(data = df_mix, aes(x = p,y = density, colour = "Equal-weight mixture"),
      linewidth = 0.8) 
  
  if (show_AC_mix && !is.null(df_mix_w)) {
    p <- p + geom_line(data = df_mix_w, aes(x = p, y = density, colour = "AC-weighted mixture"), linewidth = 0.8) 
  }

    if ("Question_Round" %in% names(df_mix)) {
    p <- p + facet_wrap( ~ Question_Round, ncol = 1) 
  }
  
  if (export) {
    p <- p + theme_export_estimate
  }
  p
}

################################################################################
################################################################################
# build cdf plots
################################################################################
################################################################################
build_probability_cdf_plot <- function(df_mix,
                                       df_mix_w = NULL,
                                       df_ind = NULL,
                                       show_individual = TRUE,
                                       show_AC_mix = TRUE,
                                       export=FALSE) {
  
  p <- ggplot() + geom_line(data = df_mix, aes(x = p, y = cdf,
                                               colour = "Equal-weight mixture"),
                            linewidth = 0.8) +
    scale_x_continuous(limits = c(0,1), breaks = seq(0,1,0.2)) +
    labs(x = "Probability", y = "Cumulative probability") +
    scale_colour_manual(name = NULL, breaks = c("Equal-weight mixture",
                                                "AC-weighted mixture"),
                        values = c("Equal-weight mixture" = "black",
                                   "AC-weighted mixture" = "#D55E00"))
  
  if (show_individual && !is.null(df_ind)) {
    p <- p + geom_line(data = df_ind, aes(x = p, y = cdf, group = interaction(id, Question_Round)),
                       alpha = 0.4, colour = "grey60")
  }
  
  if (show_AC_mix && !is.null(df_mix_w)) {
    p <- p + geom_line(data = df_mix_w, aes(x = p, y = cdf,
                                            colour = "AC-weighted mixture"), linewidth = 0.8)
  }
  
  if ("Question_Round" %in% names(df_mix)) {
    p <- p + facet_wrap(~ Question_Round, ncol = 1,  scales = "fixed")
  }
  
  if (export) {
    p <- p + theme_export_cdf
  }
  p
}

################################
# Numeric
################################
build_numeric_cdf_plot <- function(df_mix,
                                   df_mix_w = NULL,
                                   df_ind = NULL,
                                   show_individual = TRUE,
                                   show_AC_mix = TRUE,
                                   export=FALSE) {
  
  p <- ggplot() + scale_colour_manual(name = NULL, 
                                      breaks = c("Equal-weight mixture",
                                                 "AC-weighted mixture"),
                                      values = c("Equal-weight mixture" = "black",
                                                 "AC-weighted mixture" = "#D55E00")) +
    labs(x = "Estimate", y = "Cumulative probability") 
  
  if (show_individual && !is.null(df_ind)) {
    p <- p + geom_line(data = df_ind, aes(x = p,  y = cdf, group = interaction(id, Question_Round)),
                       alpha = 0.4,  colour = "grey60")}
  
  p <- p + geom_line(data = df_mix, aes(x = p, y = cdf,
                                        colour = "Equal-weight mixture"), linewidth = 0.8)
  
  if (show_AC_mix && !is.null(df_mix_w)) {
    p <- p + geom_line(data = df_mix_w, aes(x = p, y = cdf,
                                            colour = "AC-weighted mixture"),
                       linewidth = 0.8)
  }
  
  if ("Question_Round" %in% names(df_mix)) {
    p <- p + facet_wrap(~ Question_Round, ncol = 1)
  }
  if (export) {
    p <- p + theme_export_cdf
  }
  p
}

###############################################################################
###############################################################################
# Yes / No Expert Estimates
###############################################################################
###############################################################################
build_yesno_individuals_plot <- function(df,id_col, 
                                         response_col, 
                                         round_col = NULL,
                                         export = FALSE) {
  if (is.null(response_col) || !response_col %in% names(df)) {
    return(ggplot() + theme_void() +
             annotate("text", x = 0, y = 0,
                      label = "Select a Response column to display this plot."))
  }
  
  df_plot <- df %>%
    transmute(Participant = .data[[id_col]],
              Response = factor(.data[[response_col]],levels = c("No", "Yes")),
              Question = .data[["Question"]],
              Round = if (!is.null(round_col))
                .data[[round_col]] else 1) %>%
    mutate(Round_Label = paste0("Question ", Question, "\nRound ", Round))
  
  p <- ggplot(df_plot, aes(x = 1, y = Participant, fill = Response)) +
    geom_tile(colour = "white", linewidth = 0.5) +
    geom_text(aes(label = Response), colour = "white", 
              fontface = "bold", size = 5) +
    scale_fill_manual(values = c("Yes" = "#245674", "No"  = "#A65E00")) +
    labs(x = NULL, y = NULL, fill = NULL) +
    theme(axis.text.x = element_blank(),
          axis.ticks.x = element_blank(),
          panel.grid = element_blank(),
          axis.text.y = element_blank(), 
          axis.ticks.y = element_blank(),
          legend.position = 'none')
  
  if (!is.null(round_col)) {
    p <- p + facet_wrap(~ Round_Label, ncol = 1)
  }
  
  if (export) {
    p <- p + theme_export_yesno
  }
  p
}


###############################################################################
###############################################################################
# Yes / No pooled plot
###############################################################################
###############################################################################

build_yesno_plot <- function(summary_df,
                             export = FALSE) {
  
  if (!"Round" %in% names(summary_df)) {
    summary_df <- summary_df %>%
      mutate(Round = "1")
  }
  
  df_plot <- summary_df %>%
    select(Question, Round, EqW_Yes, EqW_No, ACW_Yes, ACW_No) %>%
    tidyr::pivot_longer(cols = c(EqW_Yes, EqW_No, ACW_Yes, ACW_No),
                        names_to = "Metric", values_to = "Proportion") %>%
    mutate(Method = ifelse(grepl("^EqW", Metric), "Equal-weight","AC-weighted"),
           Response = ifelse(grepl("Yes$", Metric),"Yes", "No"),
           Round_Label = paste0("Question ", Question,"\nRound ",Round))%>%
    mutate(Method = factor(Method, levels = c("Equal-weight", "AC-weighted")))
  
  p <- ggplot(df_plot, aes(x = Method, y = Proportion, fill = Response)) +
    geom_col(width = 0.7, position = "fill") +
    geom_text(aes(label = ifelse(Proportion > 0,
                                 scales::percent(Proportion, accuracy = 1),"")),
              position = position_stack(vjust = 0.5), colour = "white",
              fontface = "bold", size=5)+
    scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
    scale_fill_manual(values = c("Yes" = "#245674", "No" = "#D55E00")) +
    labs(x = NULL, y = "Proportion", fill = NULL) +
    facet_wrap(~ Round_Label, ncol = 1)
  
  if (export) {
    p <- p + theme_export_yesno_combined
  }
  p
}

###############################################################################
###############################################################################
# Ranking Expert Estimates
###############################################################################
###############################################################################

build_ranking_individuals_plot <- function(df,id_col,option_col,
                                           rank_col,round_col = NULL,
                                           export = FALSE) {
  
  df_plot <- df %>%
    transmute(
      Participant = .data[[id_col]],
      Option = .data[[option_col]],
      Rank = as.numeric(.data[[rank_col]]),
      Question = .data[["Question"]],
      Round = .data[[round_col]]) %>%
    mutate(Round_Label = paste0("Question ", Question,"\nRound ", Round))%>%
    mutate(Rank = factor(Rank))
  
  n_ranks <- length(unique(df_plot$Rank))
  
  p <- ggplot(df_plot, aes(y = Participant, x = Option, fill = Rank)) +
    geom_tile(colour = "white", linewidth = 0.5) +
    geom_text(aes(label = Rank),colour = "black", fontface = "bold",size = 5) +
    labs(y = NULL, x = NULL, fill = "Rank") +
    scale_fill_manual(values = setNames(colorRampPalette(c("#245674", "#D6EAF2"))(n_ranks),levels(df_plot$Rank)))+
    facet_wrap(~ Round_Label,ncol = 1) +
    theme(#axis.text.x = element_text(angle = 45, hjust = 1),
          axis.text.y = element_blank(), 
          axis.ticks.y = element_blank(),
          legend.title = element_blank())
  
  if (export) {
    p <- p + theme_export_rank
  }
  p
}

###############################################################################
# Ranking pooled
###############################################################################
build_ranking_pooled_plot <- function(df_summary, export = FALSE) {
  if (!"Round" %in% names(df_summary)) {
    df_summary$Round <- "1"
  }
  
  option_order <- df_summary %>%
    arrange(Mean_Rank) %>%
    pull(Option) %>%
    unique()
  
  df_plot <- df_summary %>%
    mutate(
      Option = factor(Option, levels = option_order),
      Question_Round = paste0("Question ", Question, "\nRound ", Round)
    ) %>%
    select(Question_Round, Option, Mean_Rank, ACW_Mean_Rank) %>%
    tidyr::pivot_longer(
      cols = c(Mean_Rank, ACW_Mean_Rank),
      names_to = "Method",
      values_to = "Rank_Value"
    ) %>%
    filter(!is.na(Rank_Value)) %>%
    mutate(
      Method = factor(
        Method,
        levels = c("Mean_Rank", "ACW_Mean_Rank"),
        labels = c("Equal-weight", "AC-weighted")
      )
    )
  
  p <- ggplot(df_plot, aes(x = Rank_Value, y = Option, fill = Method)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.7) +
    geom_text(aes(x = Rank_Value / 2, label = sprintf("%.2f", Rank_Value)),
              position = position_dodge(width = 0.8),
              colour = "white", fontface = "bold", size = 4) +
    scale_fill_manual(values = c("Equal-weight" = "#245674", 
                                 "AC-weighted" = "#D55E00")) +
    labs(x = "Mean rank (lower is higher priority)", y = NULL, fill = NULL) +
    coord_flip() +
    facet_wrap(~ Question_Round, ncol = 1)
  
  if (export) {
    p <- p + theme_export_rank
  }
  
  p
}