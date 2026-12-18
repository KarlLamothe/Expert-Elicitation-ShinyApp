suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(ggplot2)
  library(scales)
})

app_root <- normalizePath(
  testthat::test_path("..", ".."),
  mustWork = TRUE
)

source(file.path(app_root, "Functions and Helpers", "Helper-function.R"))
source(file.path(app_root, "Functions and Helpers", "Summarize-Pert.R"))
source(file.path(app_root, "Functions and Helpers", "Plotting-functions.R"))