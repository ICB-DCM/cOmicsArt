### Removing a Dataset
# "Remove Dataset" in a Dataset's header (dataset_remove_button()) asks
# first; the confirmation takes an optional note on why. After "Remove" the
# registry removes the Dataset and keeps its record (dataset_registry()'s
# removed()), a toast says so, and the Upload tab lists the removed Datasets
# (dataset_remove_ui()).

# The removal's module id: the header buttons send <id>-request
DATASET_REMOVE_ID <- "dataset_remove"

# "Remove Dataset" in the header of the Dataset `dataset_id`; its element id
# is <dataset_id>-remove. The Datasets' scopes are made by the registry, which
# the removal reads, so the button sends the root input
# <DATASET_REMOVE_ID>-request instead of an input of its own.
dataset_remove_button <- function(dataset_id){
  tags$button(
    id = NS(dataset_id, "remove"), type = "button",
    class = "btn btn-danger btn-sm dataset-remove",
    onclick = sprintf(
      "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
      NS(DATASET_REMOVE_ID, "request"), dataset_id
    ),
    icon("trash"), "Remove Dataset"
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

# One removed Dataset (dataset_registry()'s removed()) in the list
dataset_removed_item <- function(removed){
  tags$li(
    dataset_dot(removed$colour),
    strong(removed$name), " (", removed$omic_type, ") - ",
    "Samples by ", removed$selection[["samples"]],
    "; entities by ", removed$selection[["entities"]],
    if (!is.null(removed$note)) tagList(br(), em("Note: ", removed$note))
  )
}

# The removal: the root input <id>-request (dataset_remove_button()) names
# the Dataset to remove; after the confirmation registry$remove(id, note),
# the note NULL when left empty. Lists registry$removed() for the Upload tab.
# Arguments:
#   registry: dataset_registry()
dataset_remove_server <- function(id, registry){
  moduleServer(id, function(input, output, session){
    # the id of the Dataset waiting for "Remove"
    pending <- NULL

    observeEvent(input$request, {
      dataset <- registry$datasets()[[input$request]]
      req(dataset)
      pending <<- dataset$id
      showModal(dataset_remove_modal(session$ns, dataset$name))
    })

    observeEvent(input$confirm, {
      removeModal()
      # not there after a second click: removed already
      dataset <- if (!is.null(pending)) registry$datasets()[[pending]]
      req(dataset)
      note <- trimws(input$note %||% "")
      registry$remove(dataset$id, note = if (nzchar(note)) note)
      show_toast(
        title = paste("Removed", dataset$name),
        type = "success", position = "top", timerProgressBar = FALSE
      )
    })

    output$removed <- renderUI({
      req(length(registry$removed()))
      div(
        class = "removed-datasets",
        h4("Removed Datasets"),
        tags$ul(lapply(registry$removed(), dataset_removed_item))
      )
    })
  })
}
