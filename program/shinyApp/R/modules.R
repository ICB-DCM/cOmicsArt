# Every module's id and title (issue 62). The id names the module in the
# code: its folder R/<id>/, its functions (<id>_ui, <id>_server, ...), its
# namespace, its entry in a Dataset's results() and its section in the R code
# (parameters$<id>). The title is what users see: the tab, the report and,
# without spaces, the download names. Changing a title or an id is one line
# here; the strings below are derived from it.
# The tabbed modules are in tab order: Upload and Selection share the first
# tab ("Data selection"), so the tab number is the position minus one.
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

# The modules with a numbered tab of their own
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

# A help file of the module (helpfiles/<id>_<topic>.md), as shinyhelper's
# `content`, e.g. module_help("pca", "choices")
module_help <- function(id, topic){
  module_title(id)
  paste0(id, "_", topic)
}
