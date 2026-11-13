### "New Dataset from this one"
# A button in a Dataset's header (dataset_derive_button()) starts a new
# Dataset of the same Upload: the Upload tab gets the Dataset's Upload with
# its Selection, and the next "Add as Dataset" of that Upload starts from the
# Dataset's Pre-processing controls (dataset_derivation()). When the Upload
# tab holds an Upload no Dataset uses yet, the user confirms discarding it
# first.

# The module id: the header buttons send <id>-request
DATASET_DERIVE_ID <- "dataset_derive"

# "New Dataset from this one" in the header of the Dataset `dataset_id`; its
# element id is <dataset_id>-derive (dataset_request_button())
dataset_derive_button <- function(dataset_id){
  dataset_request_button(
    dataset_id, "derive", DATASET_DERIVE_ID, "New Dataset from this one",
    icon("code-branch"), "btn-default dataset-derive"
  )
}

# The confirmation before the Upload tab's unused Upload is replaced by the
# Upload of the Dataset `name`, in the module's namespace `ns`
dataset_derive_modal <- function(ns, name){
  modalDialog(
    title = "Discard the current Upload?",
    p(paste0(
      "No Dataset uses the Upload in the Upload tab yet. A new Dataset from ",
      name, " replaces it with the Upload of ", name, "."
    )),
    footer = tagList(
      modalButton("Cancel"),
      actionButton(ns("confirm"), "Discard and go on")
    )
  )
}

# What a Dataset from the Dataset `parent` (a registry entry,
# dataset_registry()) starts with: the key of its Upload and its
# Pre-processing controls as they are now
dataset_derivation <- function(parent){
  list(upload_key = parent$origin$upload$key, preprocessing = parent$settings())
}

# The origin (new_dataset_origin()) of an "Add as Dataset" of the Selection
# `selected` of the Upload `upload` (upload_server()'s current()): with the
# derivation's Pre-processing controls (dataset_derivation(), NULL for none)
# while it is of this Upload
derived_origin <- function(selected, upload, derivation){
  same_upload <- identical(derivation$upload_key, upload$key)
  new_dataset_origin(selected, upload, preprocessing = if (same_upload) derivation$preprocessing)
}

# TRUE when the Upload `upload` (upload_server()'s current()) is one that
# none of the `datasets` (the registry's datasets()) is of
upload_unused <- function(upload, datasets){
  !is.null(upload) && !length(datasets_of_upload(datasets, upload$key))
}

# "New Dataset from this one": the root input <id>-request
# (dataset_derive_button()) names the Dataset. With an Upload in the Upload
# tab that no Dataset uses, only after the confirmation. Then the Upload tab
# opens with the Dataset's Upload and Selection, and the next Dataset of that
# Upload starts from the Dataset's Pre-processing controls: one Dataset, the
# first one added of that Upload.
# Arguments:
#   registry: dataset_registry()
#   upload: upload_server()'s returns (current(), restore())
#   selection: selection_server()'s returns (restore())
# Returns list(origin): origin(selected, upload) is the origin of an
# "Add as Dataset" (derived_origin()) with the waiting derivation
dataset_derive_server <- function(id, registry, upload, selection){
  moduleServer(id, function(input, output, session){
    # the id of the Dataset waiting for the confirmation
    pending <- NULL
    # the derivation (dataset_derivation()) waiting for its Dataset, with
    # `before`, the ids of the Datasets of its Upload when it was made; NULL
    # for none
    derivation <- NULL

    derive <- function(parent){
      key <- parent$origin$upload$key
      upload$restore(parent$origin$upload, parent$name)
      selection$restore(parent$origin$selection$params, key)
      derivation <<- c(
        dataset_derivation(parent),
        list(before = names(datasets_of_upload(registry$datasets(), key)))
      )
      registry$open("upload")
    }

    observeEvent(input$request, {
      dataset <- registry$datasets()[[input$request]]
      req(dataset)
      if (upload_unused(upload$current(), registry$datasets())) {
        pending <<- dataset$id
        showModal(dataset_derive_modal(session$ns, dataset$name))
      } else {
        derive(dataset)
      }
    })

    observeEvent(input$confirm, {
      removeModal()
      # not there after a second click, or removed meanwhile
      dataset <- if (!is.null(pending)) registry$datasets()[[pending]]
      pending <<- NULL
      req(dataset)
      derive(dataset)
    })

    # the first new Dataset of the derivation's Upload is its Dataset
    observeEvent(registry$datasets(), {
      req(derivation)
      of_upload <- names(datasets_of_upload(registry$datasets(), derivation$upload_key))
      if (length(setdiff(of_upload, derivation$before))) derivation <<- NULL
    })

    list(origin = function(selected, upload) derived_origin(selected, upload, derivation))
  })
}
