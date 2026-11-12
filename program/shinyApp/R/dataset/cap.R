### Soft cap on Datasets
# Beyond the soft cap, "Add as Dataset" warns first.

# The soft cap: with this many Datasets, "Add as Dataset" warns. 1 until the
# multi-Dataset UI is done; the option cOmicsArt.max_datasets sets it.
MAX_DATASETS <- 1
max_datasets <- function() getOption("cOmicsArt.max_datasets", MAX_DATASETS)

# The warning with `n` Datasets, in the module's namespace `ns`
dataset_cap_modal <- function(ns, n, max){
  modalDialog(
    title = "More Datasets than recommended",
    sprintf(paste(
      "You already have %d Dataset%s; more than %d can slow the app down, as",
      "each Dataset keeps its data and results in memory."
    ), n, if (n == 1) "" else "s", max),
    radioButtons(ns("dont_show"), NULL, choices = c(
      "Show this warning again" = "no",
      "Don't show again in this session" = "session",
      "Don't show again" = "always"
    )),
    footer = tagList(modalButton("Cancel"), actionButton(ns("add_anyway"), "Add anyway"))
  )
}

# The gate between "Add as Dataset" and the registry. Below max_datasets() an
# origin passes at once; from there on only after the warning's "Add anyway".
# "Don't show again" skips the warning for the session, or for good: a cookie
# the page reads into input$skip on start (javascript_functions.js).
# Arguments:
#   n: reactive, the number of Datasets
#   requested: reactive, the origin (new_dataset_origin()) of each
#     "Add as Dataset"
# Returns a reactive, the origin of each Dataset to add (NULL before the
# first); it fires for every one, also for the same origin twice
dataset_cap_server <- function(id, n, requested){
  moduleServer(id, function(input, output, session){
    # the origin waiting for "Add anyway"
    pending <- NULL
    skip_warning <- FALSE
    confirmed <- reactiveVal(0)
    origin <- NULL
    confirm <- function(added){
      origin <<- added
      confirmed(confirmed() + 1)
    }

    observeEvent(requested(), {
      if (n() < max_datasets() || skip_warning || isTRUE(input$skip)) {
        confirm(requested())
      } else {
        pending <<- requested()
        showModal(dataset_cap_modal(session$ns, n(), max_datasets()))
      }
    })
    observeEvent(input$add_anyway, {
      removeModal()
      # a second click: the origin is added already
      req(pending)
      dont_show <- input$dont_show %||% "no"
      if (dont_show != "no") skip_warning <<- TRUE
      if (dont_show == "always") shinyjs::runjs("setCookie('skipDatasetCapWarning', 'true', 3650)")
      confirm(pending)
      pending <<- NULL
    })

    eventReactive(confirmed(), origin)
  })
}
