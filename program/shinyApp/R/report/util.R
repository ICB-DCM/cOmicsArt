add_notes_report <- function(notes) {
  # Add notes to the report
  # Parameters:
  #   notes: character vector of notes to add to the report
  html_notes <- NOTES_BASE_HTML
  # find "__notes_placeholder__" in the html_notes and replace it with the notes
  html_notes <- gsub("__notes_placeholder__", notes, html_notes)
  return(html_notes)
}

# The merged report ----
# The Datasets' reports in one: the header (report_header()), then a tab per
# Dataset; inside a tab its report, its sections one heading level down.

# `lines` with each markdown heading one level down ("## PCA" becomes
# "### PCA"), outside code blocks
shift_headings <- function(lines){
  in_code <- cumsum(grepl("^\\s*(```|~~~)", lines)) %% 2 == 1
  heading <- !in_code & grepl("^#{1,5} ", lines)
  lines[heading] <- paste0("#", lines[heading])
  lines
}

# The lines of the merged report of `reports`, each list(name, lines): a
# Dataset's name and its report's lines; a tab each, in the order given
merged_report_lines <- function(reports){
  tabs <- lapply(reports, function(report) {
    c(paste("##", report$name), "", shift_headings(report$lines))
  })
  c(report_header(), "", "# Datasets {.tabset}", "", unlist(tabs))
}

# Writes the merged report of `datasets` (registry entries, see
# dataset_registry(); id and name are read) into the session's folder, from
# the Report.md in each Dataset's folder; returns its path. Named like its
# download, download_name("report", ".md", <the Dataset's name when only one
# goes in>), so that each report keeps its own file.
write_merged_report <- function(session, datasets){
  reports <- lapply(datasets, function(dataset) list(
    name = dataset$name,
    lines = readLines(file.path(dataset_dir(session, dataset$id), "Report.md"))
  ))
  dataset_name <- if (length(datasets) == 1) datasets[[1]]$name
  file <- file.path(session_dir(session), download_name("report", ".md", dataset_name = dataset_name))
  writeLines(merged_report_lines(reports), file)
  file
}
