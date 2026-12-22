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
      icon = icon("rocket"),
      style = STYLE_STEP_BUTTON
    )
  ))
  )
}
