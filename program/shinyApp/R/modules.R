# Every module's id and title (issue 62). The id names the module in the
# code: its folder R/<id>/, its functions (<id>_ui, <id>_server, ...), its
# namespace, its entry in a Dataset's results() and its section in the R code
# (parameters$<id>). The title is what users see: the tab, the report and,
# without spaces, the download names. Changing a title or an id is one line
# here; the strings below are derived from it.
MODULES <- c(
  upload = "Upload",
  selection = "Selection",
  preprocessing = "Pre-processing",
  sample_correlation = "Sample Correlation",
  pca = "PCA",
  ml = "ML Classification",
  differential = "Differential Analysis",
  heatmap = "Heatmap",
  single_entity = "Single Entity",
  enrichment = "Enrichment Analysis",
  # no tab of their own (dataset, report) or a tab outside the numbering
  dataset = "Dataset",
  help = "Welcome to cOmicsArt",
  report = "Report"
)

# The modules with a numbered tab of their own, in tab order; their numbers
# start at 2, after the "Data selection" tab of Upload and Selection
MODULE_TABS <- c(
  "preprocessing", "sample_correlation", "pca", "ml", "differential",
  "heatmap", "single_entity", "enrichment"
)

module_title <- function(id){
  if (!id %in% names(MODULES)) stop("Unknown module '", id, "'", call. = FALSE)
  MODULES[[id]]
}

# The tab's value (tabsetPanel's showTab()/hideTab() target and the CSS
# a[data-value=...] in www/styles.css) and its label, e.g. "4. PCA"
module_tab_value <- function(id) module_title(id)
module_tab_title <- function(id){
  number <- match(id, MODULE_TABS)
  if (is.na(number)) stop("Module '", id, "' has no numbered tab", call. = FALSE)
  paste0(number + 1, ". ", module_title(id))
}

# The CSS class of the module's sidebar (www/styles.css), e.g. "sidebar-sample-correlation"
module_sidebar_class <- function(id) paste0("sidebar-", gsub("_", "-", id))

# The module in download names (download_name()): the title without spaces
# or other non-alphanumerics, e.g. "SampleCorrelation", "Preprocessing"
module_download_label <- function(id) gsub("[^A-Za-z0-9]", "", module_title(id))

# The start of the module's report lines, e.g. "**PCA**"
module_report_prefix <- function(id) paste0("**", module_title(id), "**")
# A report line of the module: its prefix, " - " and the pasted `...`
module_report_line <- function(id, ...) paste0(module_report_prefix(id), " - ", ...)
# A section heading of the report, e.g. report_heading(module_title("pca")):
# its subsections (### Info, ### Publication Snippet) become tabs
report_heading <- function(title) paste0("## ", title, " {.tabset .tabset-fade}")

# A help file of the module (helpfiles/<id>_<topic>.md), as shinyhelper's
# `content`, e.g. module_help("pca", "choices"). An unknown module or a
# missing file is an error, so that no help link is empty.
module_help <- function(id, topic){
  module_title(id)
  help_file(paste0(id, "_", topic))
}
# A help file every module shows (helpfiles/shared_<topic>.md), e.g.
# shared_help("downloads")
shared_help <- function(topic) help_file(paste0("shared_", topic))
# The help files (helpfiles/<name>.md), by name; read once when the app code
# loads (in the app folder), so that modules building UI later, from any
# working directory, check against it
HELP_FILES <- sub("\\.md$", "", list.files("helpfiles", pattern = "\\.md$"))
# `name` after checking that helpfiles/<name>.md exists
help_file <- function(name){
  if (!name %in% HELP_FILES) {
    stop("No help file helpfiles/", name, ".md", call. = FALSE)
  }
  name
}
