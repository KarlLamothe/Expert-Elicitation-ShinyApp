definitions_ui <- function() {
  defs <- list(
    "Equal-weight mean (EqW)" =
      "Pooled estimate calculated by giving all experts equal influence.",
    "Assessment confidence (AC)" =
      "A participant's self-reported confidence in their response.",
    "Confidence-weighted mean" =
      "Pooled estimate calculated by weighting participant responses according to their reported assessment confidence.",
    "Average assessment confidence" =
      "Mean confidence reported by participating experts.",
    "Δ Equal-weight mean" =
      "Change in the equal-weight pooled estimate between rounds (Round 2 minus Round 1).",
    "Δ Confidence-weighted mean" =
      "Change in the confidence-weighted pooled estimate between rounds (Round 2 minus Round 1).",
    "Δ Assessment confidence" =
      "Change in average assessment confidence between rounds (Round 2 minus Round 1).",
    "Equal-weight Yes (%)" =
      "Percentage of experts selecting 'Yes' when all experts contribute equally.",
    "Confidence-weighted Yes (%)" =
      "Percentage support for 'Yes' after weighting responses by reported assessment confidence.",
    "Mean rank" =
      "Average ranking assigned to an option across all experts. Lower values indicate higher preference.",
    "First-place votes" =
      "Number of experts who ranked an option first.",
    "Δ Rank" =
      "Change in an option's ranking position between rounds (Round 2 minus Round 1).",
    "Δ Mean rank" =
      "Change in an option's average rank between rounds (Round 2 minus Round 1).",
    "Δ First-place votes" =
      "Change in the number of first-place rankings received between rounds (Round 2 minus Round 1)."
  )
  
  tagList(
    h4("Definitions"),
    tags$ul(lapply(names(defs), function(term) {
      tags$li(tags$b(paste0(term, ": ")), defs[[term]])
    }))
  )
}