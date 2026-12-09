render_report <- function(report, output_file) {
  work <- tempfile("report_"); dir.create(work)
  file.copy("Reporting/Report-v3.Rmd", file.path(work, "report.Rmd"))
  out <- rmarkdown::render(
    file.path(work, "report.Rmd"),
    output_file = file.path(work, "report.pdf"),
    params      = list(report = report),
    envir       = new.env(parent = globalenv()),
    quiet       = TRUE)
  file.copy(out, output_file, overwrite = TRUE)
}