### Soft cap on Datasets
# Beyond the soft cap, "Add as Dataset" warns first.

# The soft cap: with this many Datasets, "Add as Dataset" warns; the option
# cOmicsArt.max_datasets sets it.
MAX_DATASETS <- 5
max_datasets <- function() getOption("cOmicsArt.max_datasets", MAX_DATASETS)

# The warning with `n` Datasets, in the module's namespace `ns`
dataset_cap_modal <- function(ns, n, max){
  modalDialog(
    title = "More Datasets than recommended",
    sprintf(paste(
      "You already have %d Dataset%s; more than %d can slow the app down, as",
      "each Dataset keeps its data and results in memory."
    ), n, if (n == 1) "" else "s", max),
    dont_show_input(ns, again = "Show this warning again"),
    footer = tagList(actionButton(ns("cancel"), "Cancel"), actionButton(ns("add_anyway"), "Add anyway"))
  )
}

# The gate between "Add as Dataset" (after dataset_source_server()) and the
# registry. Below max_datasets() Datasets, not counting the ones a request
# replaces, it passes at once; from there on only after the warning's
# "Add anyway".
# "Don't show again" skips the warning for the session, or for good
# (skippable_prompt()).
# Arguments:
#   n: reactive, the number of Datasets
#   requested: reactive, each request list(origin, replace) of
#     dataset_source_server()
# Returns a reactive, each request to add (NULL before the first); it fires
# for every one, also for the same request twice
dataset_cap_server <- function(id, n, requested){
  moduleServer(id, function(input, output, session){
    # the request waiting for "Add anyway"
    pending <- NULL
    prompt <- skippable_prompt(input, session)
    confirmed <- event_stream()

    observeEvent(requested(), {
      n_after <- n() - length(requested()$replace)
      if (n_after < max_datasets() || prompt$skipped()) {
        confirmed$emit(requested())
      } else {
        pending <<- requested()
        showModal(dataset_cap_modal(session$ns, n(), max_datasets()))
      }
    })
    observeEvent(input$add_anyway, {
      removeModal()
      # a second click: the request is added already
      req(pending)
      prompt$remember()
      confirmed$emit(pending)
      pending <<- NULL
    })
    observeEvent(input$cancel, {
      removeModal()
      pending <<- NULL
    })

    confirmed$event
  })
}
