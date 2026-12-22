### Dataset module UI

# A dot in the Dataset's colour, in its tab label, header and the Upload
# tab's list of removed Datasets
dataset_dot <- function(colour) span(class = "dataset-dot", style = paste0("background-color: ", colour, ";"))

# The Dataset's top-level tab: its label a dot in its `colour` and its
# `name`; a light tint of the colour over the whole Dataset. On top its
# header: the path "<name> / <open tab>" (the tab's title is
# dataset_server()'s <id>-tab_title), "New Dataset from this one"
# (dataset_derive_button()) and "Remove Dataset" (dataset_remove_button()).
# Below a nested tabset (input id <id>-tabs) with the tab of every module of
# DATASET_TABS, in their order, each in the Dataset's namespace
# (<id>-<module>), as dataset_server() runs them.
dataset_ui <- function(id, name, colour){
  ns <- NS(id)
  tabPanel(
    title = tagList(dataset_dot(colour), name),
    value = id,
    div(
      class = "dataset-area",
      style = paste0("--dataset-colour: ", colour, ";"),
      div(
        class = "dataset-header",
        dataset_dot(colour),
        span(class = "dataset-path", paste(name, "/"), textOutput(ns("tab_title"), inline = TRUE)),
        div(class = "dataset-actions", dataset_derive_button(id), dataset_remove_button(id))
      ),
      do.call(tabsetPanel, c(
        list(id = ns("tabs")),
        lapply(DATASET_TABS, function(module) match.fun(paste0(module, "_ui"))(ns(module)))
      ))
    )
  )
}
