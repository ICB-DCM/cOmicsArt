## log function
# Appends `message` to the report of the module `session`, in its
# report_dir(). Lines of modules outside a Dataset (Upload, Selection) go into
# the session's report and into every Dataset's report, so that a Dataset's
# report holds them in click order, too.
fun_LogIt <- function(session, message = ""){
  reports <- file.path(report_dir(session), "Report.md")
  if (is.null(module_dataset(session))) {
    reports <- c(reports, file.path(dataset_dirs(session), "Report.md"))
  }
  # a blank line after each, so that markdown keeps the lines apart
  for (report in reports) write(paste0(message, "\n"), file = report, append = TRUE)
}
