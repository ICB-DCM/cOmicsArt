### Dataset registry
# The Datasets of a session. Each "Add as Dataset" adds a Dataset
# with the id dataset_<k>: its folder (create_dataset_dir()), its top-level tab
# in "tabsetPanel1" (dataset_ui()) and its module scope (dataset_server()).
# Removing one destroys its scope with every module in it (session$destroy()),
# its tab and its folder, and drops it from the registry, which keeps a record
# of it as text (no data). k counts the
# Datasets of the session; an id is never reused, a name may be.

# A Dataset's default name, <omic type>_<k>
dataset_name <- function(omic_type, k) paste0(omic_type, "_", k)

# The Datasets' colours, by k (dataset_colour()): apart from the module
# colours (www/styles.css) and the logo's (its red #EC0014 and magenta
# #EF0089 are left out)
DATASET_COLOURS <- c("#00897B", "#3F51B5", "#6D4C41", "#9E9D24", "#455A64")

# The colour of the Dataset dataset_<k>; beyond DATASET_COLOURS they repeat
dataset_colour <- function(k) DATASET_COLOURS[(k - 1) %% length(DATASET_COLOURS) + 1]

# The registry of the root `session`. Returns
#   add(origin, replace = NULL): adds a Dataset of the origin
#     (new_dataset_origin()) and opens its tab; then removes the Datasets
#     `replace` (ids), noting by which one. Returns the new Dataset's entry
#   remove(id, note = NULL): removes the Dataset `id`, with an optional note
#     on why
#   open(tab): opens the top-level tab `tab`, a Dataset's id or "upload"
#   datasets(): reactive, the Datasets by id, in the order they were added;
#     each list(id, name, colour, origin, handle, settings) with its colour
#     (dataset_colour()), handle (dataset_handle()) and Pre-processing
#     controls (settings(), preprocessing_server()'s)
#   removed(): reactive, the removed Datasets in the order they were removed,
#     each list(id, name, colour, omic_type, selection, note); `selection` is
#     selection_summary() of its Selection, `note` NULL without one
#   current(): reactive, the id of the open Dataset, else of the last one
#     added; NULL without a Dataset
#   current_dataset(): reactive, the entry of current() in datasets(); NULL
#     without a Dataset
dataset_registry <- function(session = getDefaultReactiveDomain()){
  datasets <- reactiveVal(list())
  removed <- reactiveVal(list())
  k <- 0

  # the id of the last Dataset added, NULL without one
  last <- function(){
    ids <- names(datasets())
    if (length(ids)) ids[length(ids)]
  }

  add <- function(origin, replace = NULL){
    k <<- k + 1
    id <- paste0("dataset_", k)
    name <- dataset_name(origin$upload$omic_type, k)
    colour <- dataset_colour(k)
    create_dataset_dir(session, id, dataset_report_lines(origin))
    # the tab first: dataset_server() hides its analysis tabs on start
    insertTab("tabsetPanel1", dataset_ui(id, name, colour), select = TRUE, session = session)
    started <- dataset_server(id, name, origin)
    dataset <- list(
      id = id, name = name, colour = colour, origin = origin,
      handle = started$handle, settings = started$settings
    )
    datasets(c(datasets(), setNames(list(dataset), id)))
    for (replaced in replace) remove(replaced, note = paste("Replaced by", name))
    invisible(dataset)
  }

  remove <- function(id, note = NULL){
    dataset <- datasets()[[id]]
    if (is.null(dataset)) return(invisible())
    removeTab("tabsetPanel1", id, session = session)
    session$destroy(id)
    remove_dataset_dir(session, id)
    datasets(datasets()[names(datasets()) != id])
    record <- list(
      id = id, name = dataset$name, colour = dataset$colour,
      omic_type = dataset$origin$upload$omic_type,
      selection = selection_summary(dataset$origin$selection$params),
      note = note
    )
    removed(c(removed(), list(record)))
    open(last() %||% "upload")
  }

  open <- function(tab) updateTabsetPanel(session, "tabsetPanel1", selected = tab)

  current <- reactive({
    open <- session$input$tabsetPanel1
    if (isTRUE(open %in% names(datasets()))) open else last()
  })

  current_dataset <- reactive({
    id <- current()
    if (!is.null(id)) datasets()[[id]]
  })

  list(
    add = add, remove = remove, open = open, datasets = reactive(datasets()),
    removed = reactive(removed()), current = current,
    current_dataset = current_dataset
  )
}
