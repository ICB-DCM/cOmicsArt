## log function
# Appends `message` to the report of the module `session`, in its
# report_dir(): the report of the Dataset the module is in. A Dataset's
# report starts with its Upload's lines and its Selection
# (create_dataset_dir()).
fun_LogIt <- function(session, message = ""){
  # a blank line after each, so that markdown keeps the lines apart
  write(paste0(message, "\n"), file = file.path(report_dir(session), "Report.md"), append = TRUE)
}
