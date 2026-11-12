### Selection module UI
# The Selection block of the Upload tab, below the Upload's part
# of the main panel: the entity and sample choices and, at the end of the
# tab, "Add as Dataset". Hidden until the first Upload.

selection_ui <- function(id){
  ns <- NS(id)
  div(id = ns("mainPanel_other"),
  hr(style = "border-top: 1px solid #858585;"),
  fluidRow(
    column(5,
           div(class = "DataSelection",
               h4("Row selection - biochemical entities"),
               uiOutput(ns("providedRowAnnotationTypes_ui")),
               uiOutput(ns("row_selection_ui"))
           )),
    column(6,
           div(class = "SampleSelection",
               h4("Sample selection") %>% helper(type = "markdown", content = module_help("selection", "rows")),
               uiOutput(ns("providedSampleAnnotationTypes_ui")),
               uiOutput(ns("sample_selection_ui"))
           ))
  ),
  hr(style = "border-top: 1px solid #858585;"),
  fluidRow(column(5,
    actionButton(
      ns("add_dataset"), "Add as Dataset",
      width = "100%",
      icon = icon("plus"),
      style = "
      background-color: #70BF4F47;
      color: black;
      border: 2px solid darkgrey;
      font-size: 15px;
      font-weight: bold;
      box-shadow: 3px 3px 5px rgba(255, 0, 0, 0.2);
      padding: 5px 5px;
      border-radius: 10px;"
    )
  ))
  )
}
