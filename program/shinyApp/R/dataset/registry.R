### Dataset registry
# The Datasets of a session. Each "Add as Dataset" adds a Dataset
# with the id dataset_<k>: its folder (create_dataset_dir()), its top-level tab
# in "tabsetPanel1" (dataset_ui()) and its module scope (dataset_server()).
# Removing one destroys its scope with every module in it (session$destroy()),
# its tab and its folder. k counts the Datasets of the session; an id is never
# reused, a name may be.
# The registry outlives its Datasets: of a removed one it keeps plain values
# only, as its reactives can't be read once destroyed.

# The soft cap: with this many Datasets, "Add as Dataset" warns first. 1 until
# the multi-Dataset UI is done; the option cOmicsArt.max_datasets
# sets it (the tests: 5).
MAX_DATASETS <- 1
max_datasets <- function() getOption("cOmicsArt.max_datasets", MAX_DATASETS)

# A Dataset's default name, <omic type>_<k>
dataset_name <- function(omic_type, k) paste0(omic_type, "_", k)

# The warning beyond the soft cap, with `n` Datasets; its inputs are
# add_anyway and dataset_cap_dont_show
dataset_cap_modal <- function(n, max){
  modalDialog(
    title = "More Datasets than recommended",
    sprintf(paste(
      "You already have %d Dataset%s; more than %d can slow the app down, as",
      "each Dataset keeps its data and results in memory."
    ), n, if (n == 1) "" else "s", max),
    radioButtons("dataset_cap_dont_show", NULL, choices = c(
      "Show this warning again" = "no",
      "Don't show again in this session" = "session",
      "Don't show again" = "always"
    )),
    footer = tagList(modalButton("Cancel"), actionButton("add_anyway", "Add anyway"))
  )
}

# The registry of the root `session`. Returns
#   add(origin): adds a Dataset of the origin (new_dataset_origin()), after
#     the warning when there are max_datasets() or more
#   remove(id): removes the Dataset `id`
#   live(): reactive, the live Datasets by id, in the order they were added
#   all(): reactive, every Dataset of the session by id, also the removed ones
# A Dataset is list(id, name, omic_type, selection, handle, removed); its
# handle (dataset_handle()) is NULL once it is removed.
dataset_registry <- function(session = getDefaultReactiveDomain()){
  input <- session$input
  datasets <- reactiveVal(list())
  k <- 0
  # the origin waiting for "Add anyway"
  pending <- NULL
  # "Don't show again": this session, or for good (a cookie the page reads
  # into input$skip_dataset_cap, javascript_functions.js)
  skip_warning <- FALSE

  live <- reactive(Filter(function(dataset) !dataset$removed, datasets()))

  set <- function(id, dataset){
    all <- datasets()
    all[[id]] <- dataset
    datasets(all)
  }

  create <- function(origin){
    k <<- k + 1
    id <- paste0("dataset_", k)
    name <- dataset_name(origin$omic_type, k)
    create_dataset_dir(session, id, dataset_report_lines(origin))
    insertTab("tabsetPanel1", dataset_ui(id, name), select = TRUE, session = session)
    handle <- dataset_server(id, origin)
    set(id, list(
      id = id, name = name, omic_type = origin$omic_type, selection = origin$selection,
      handle = handle, removed = FALSE
    ))
  }

  add <- function(origin){
    n <- length(live())
    if (n < max_datasets() || skip_warning || isTRUE(input$skip_dataset_cap)) {
      create(origin)
    } else {
      pending <<- origin
      showModal(dataset_cap_modal(n, max_datasets()))
    }
  }
  observeEvent(input$add_anyway, {
    removeModal()
    # a second click: the origin is added already
    req(pending)
    dont_show <- input$dataset_cap_dont_show %||% "no"
    if (dont_show != "no") skip_warning <<- TRUE
    if (dont_show == "always") shinyjs::runjs("setCookie('skipDatasetCapWarning', 'true', 3650)")
    create(pending)
    pending <<- NULL
  })

  remove <- function(id){
    dataset <- datasets()[[id]]
    if (is.null(dataset) || dataset$removed) return(invisible())
    removeTab("tabsetPanel1", id, session = session)
    session$destroy(id)
    remove_dataset_dir(session, id)
    dataset$handle <- NULL
    dataset$removed <- TRUE
    set(id, dataset)
    rest <- names(live())
    updateTabsetPanel(session, "tabsetPanel1", selected = if (length(rest)) rest[length(rest)] else "upload")
  }

  list(add = add, remove = remove, live = live, all = reactive(datasets()))
}
