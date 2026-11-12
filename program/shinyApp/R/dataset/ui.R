### Dataset module UI
# The Dataset's top-level tab, labelled `title`: a nested tabset (input id
# <id>-tabs) with the tab of every module of DATASET_TABS, in their order,
# each in the Dataset's namespace (<id>-<module>), as dataset_server() runs
# them.
dataset_ui <- function(id, title){
  ns <- NS(id)
  tabPanel(
    title = title,
    value = id,
    do.call(tabsetPanel, c(
      list(id = ns("tabs")),
      lapply(DATASET_TABS, function(module) match.fun(paste0(module, "_ui"))(ns(module)))
    ))
  )
}
