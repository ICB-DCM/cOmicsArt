# Every module's id, title and tab (issues 62, 65). The id names the module
# in the code: its folder R/<id>/, its functions (<id>_ui, <id>_server, ...),
# its namespace, its entry in a Dataset's results(), its section in the R code
# (parameters$<id>) and its tab's value (tabsetPanel's showTab()/hideTab()
# target and the CSS a[data-value=...] in www/styles.css). The title is what
# users see: the tab, the report and, without spaces, the download names. `tab`
# is the module's place among a Dataset's tabs, NA for modules without one
# there. Changing a title, an id or the order is one line here; the strings
# below are derived from it.
# The last three are the Dataset itself, the welcome tab and the report link.
MODULES <- data.frame(
  id = c(
    "upload", "selection", "preprocessing", "sample_correlation", "pca", "ml",
    "differential", "heatmap", "single_entity", "enrichment",
    "dataset", "help", "report"
  ),
  title = c(
    "Upload", "Selection", "Pre-processing", "Sample Correlation", "PCA", "ML Classification",
    "Differential Analysis", "Heatmap", "Single Entity", "Enrichment Analysis",
    "Dataset", "Welcome to cOmicsArt", "Report"
  ),
  tab = c(
    NA, NA, 1, 2, 3, 4,
    5, 6, 7, 8,
    NA, NA, NA
  )
)

# The modules with a tab in a Dataset, in tab order
DATASET_TABS <- MODULES$id[!is.na(MODULES$tab)][order(MODULES$tab[!is.na(MODULES$tab)])]

module_title <- function(id){
  if (!id %in% MODULES$id) stop("Unknown module '", id, "'", call. = FALSE)
  MODULES$title[MODULES$id == id]
}

# The label of the module's tab in a Dataset, e.g. "III. PCA"
module_tab_title <- function(id){
  title <- module_title(id)
  number <- MODULES$tab[MODULES$id == id]
  if (is.na(number)) stop("Module '", id, "' has no tab in a Dataset", call. = FALSE)
  paste0(as.character(utils::as.roman(number)), ". ", title)
}

# The module's tab in a Dataset: its value is the id, its label the
# numbered title; the module's title as heading over its `sidebar` and `main`
module_tab_panel <- function(id, sidebar, main){
  tabPanel(
    title = tagList(tags$span(module_tab_title(id))),
    value = id,
    h4(module_title(id)),
    sidebar,
    main
  )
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
