### Removing a Dataset
# "Remove Dataset" in a Dataset's header (dataset_ui()) asks first; the
# confirmation takes an optional note on why. After "Remove" the registry
# removes the Dataset, a toast says so, and the Upload tab lists it with its
# Selection and the note (dataset_remove_ui()). The list keeps text only, not
# the Dataset's data.

# The Selection of a Dataset's `origin` (new_dataset_origin()) in words, e.g.
# "Samples by diet: CD_CD_HFD, HFD_HFD_CD; entities by class: all"
dataset_selection_text <- function(origin){
  params <- origin$selection$params
  sprintf(
    "Samples by %s: %s; entities by %s: %s",
    params$sample_type, paste(params$sample_values, collapse = ", "),
    params$row_type, paste(params$row_values, collapse = ", ")
  )
}

# The confirmation for the Dataset `name`, in the module's namespace `ns`
dataset_remove_modal <- function(ns, name){
  modalDialog(
    title = paste0("Remove ", name, "?"),
    p(paste(
      "Removing", name, "discards its Selection, Pre-processing and analyses.",
      "This can't be undone."
    )),
    textAreaInput(
      ns("note"), "Why do you remove it? (optional, kept in the Upload tab)",
      value = "", width = "100%", rows = 2
    ),
    footer = tagList(
      modalButton("Cancel"),
      actionButton(ns("confirm"), "Remove", class = "btn-danger")
    )
  )
}

# The Upload tab's list of removed Datasets
dataset_remove_ui <- function(id) uiOutput(NS(id, "removed"))

# One removed Dataset in the list
dataset_removed_item <- function(removed){
  tags$li(
    dataset_dot(removed$colour),
    strong(removed$name), " (", removed$omic_type, ") - ", removed$selection,
    if (!is.null(removed$note)) tagList(br(), em("Note: ", removed$note))
  )
}

# The removal; the root input <id>-request (the header's button) names the
# Dataset to remove.
# Arguments:
#   registry: dataset_registry()
# Returns a reactive, the removed Datasets in the order they were removed,
# each list(id, name, colour, omic_type, selection, note); `selection` is
# dataset_selection_text(), `note` NULL without one
dataset_remove_server <- function(id, registry){
  moduleServer(id, function(input, output, session){
    removed <- reactiveVal(list())
    # the Dataset waiting for "Remove"
    pending <- NULL

    observeEvent(input$request, {
      dataset <- registry$datasets()[[input$request]]
      req(dataset)
      pending <<- dataset
      showModal(dataset_remove_modal(session$ns, dataset$name))
    })

    observeEvent(input$confirm, {
      removeModal()
      # a second click: the Dataset is removed already
      req(pending)
      dataset <- pending
      pending <<- NULL
      note <- trimws(input$note %||% "")
      entry <- list(
        id = dataset$id, name = dataset$name, colour = dataset$colour,
        omic_type = dataset$origin$omic_type,
        selection = dataset_selection_text(dataset$origin),
        note = if (nzchar(note)) note
      )
      registry$remove(dataset$id)
      removed(c(removed(), list(entry)))
      show_toast(
        title = paste("Removed", dataset$name),
        type = "success", position = "top", timerProgressBar = FALSE
      )
    })

    output$removed <- renderUI({
      req(length(removed()))
      div(
        class = "removed-datasets",
        h4("Removed Datasets"),
        tags$ul(lapply(removed(), dataset_removed_item))
      )
    })

    reactive(removed())
  })
}
