### Datasets of the same Upload
# "Add as Dataset" of an Upload that other Datasets are of asks first: those
# Datasets, each with a checkbox (none ticked), and Replace (adds the new
# Dataset, then removes the ticked ones without asking again) or Keep both.
# Keeping Datasets to compare is fine for a while, but each one costs memory.
# "Don't show again" skips the prompt (Keep both) for the session, or for
# good (skippable_prompt()).

DATASET_SOURCE_ID <- "dataset_source"

# The prompt for the Datasets `others` (registry entries) of the same
# Upload, in the module's namespace `ns`
dataset_source_modal <- function(ns, others){
  names <- vapply(others, function(dataset) dataset$name, character(1))
  modalDialog(
    title = "Datasets of the same Upload",
    p(paste(
      if (length(others) == 1) "This Dataset is" else "These Datasets are",
      "of the same Upload. Tick the ones the new Dataset replaces."
    )),
    checkboxGroupInput(
      ns("replace"), NULL,
      choices = setNames(names(others), names), selected = character(0)
    ),
    p(paste(
      "Keeping Datasets to compare them is fine for a while, but every Dataset",
      "keeps its data and results in memory and slows the app down."
    )),
    dont_show_input(ns, skipped = " (Keep both)"),
    footer = tagList(
      actionButton(ns("cancel"), "Cancel"),
      actionButton(ns("keep"), "Keep both"),
      actionButton(ns("replace_ticked"), "Replace", class = "btn-danger")
    )
  )
}

# The gate between "Add as Dataset" and the soft cap.
# Arguments:
#   datasets: reactive, the registry's datasets()
#   requested: reactive, the origin (new_dataset_origin()) of each
#     "Add as Dataset"
# Returns a reactive, list(origin, replace) for each Dataset to add (NULL
# before the first): `replace` the ids of the Datasets it replaces, empty for
# none; it fires for every one, also for the same origin twice
dataset_source_server <- function(id, datasets, requested){
  moduleServer(id, function(input, output, session){
    # the origin waiting for Replace or Keep both
    pending <- NULL
    prompt <- skippable_prompt(input, session)
    passed <- event_stream()
    pass <- function(origin, replace = character(0)){
      passed$emit(list(origin = origin, replace = replace))
    }

    observeEvent(requested(), {
      origin <- requested()
      others <- datasets_of_upload(datasets(), origin$upload$key)
      if (!length(others) || prompt$skipped()) {
        pass(origin)
      } else {
        pending <<- origin
        showModal(dataset_source_modal(session$ns, others))
      }
    })

    # Replace or Keep both: the waiting origin, with the ticked Datasets
    # still there
    answer <- function(replace){
      removeModal()
      # a second click: the origin is passed already
      req(pending)
      prompt$remember()
      pass(pending, intersect(replace, names(datasets())))
      pending <<- NULL
    }
    observeEvent(input$replace_ticked, answer(input$replace %||% character(0)))
    observeEvent(input$keep, answer(character(0)))
    observeEvent(input$cancel, {
      removeModal()
      pending <<- NULL
    })

    passed$event
  })
}
