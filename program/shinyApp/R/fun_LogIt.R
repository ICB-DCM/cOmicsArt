## log function
# Appends `message` to the report of the module `session`, in its
# report_dir(). Lines of modules outside a Dataset (Upload, Selection) go into
# the session's report and into every Dataset's report, so that a Dataset's
# report holds them in click order, too.
fun_LogIt <- function(session, message = ""){
  dir <- report_dir(session)
  reports <- file.path(dir, "Report.md")
  if (dir == session_dir(session)) {
    reports <- c(reports, Sys.glob(file.path(session_dir(session), "dataset_*", "Report.md")))
  }
  # a blank line after each, so that markdown keeps the lines apart
  for (report in reports) write(paste0(message, "\n"), file = report, append = TRUE)
}
