sample_correlation_sidebar_ui <- function(ns){
  sidebarPanel(
    id = ns("sidebar"),
    class = module_sidebar_class("sample_correlation"),
    h4("Sample Correlation") %>% helper(type = "markdown", content = module_help("sample_correlation", "choices")),
    uiOutput(outputId = ns("UseBatch_ui")),
    selectInput(
      inputId = ns("corrMethod"),
      label = "Choose the correlation method",
      choices = c("pearson", "kendall", "spearman"),
      selected = "pearson"
    ),
    actionButton(
      inputId = ns("Do_SampleCorrelation"),
      label = "Get Sample Correlation",
      icon("fas fa-mouse-pointer")
    ),
    hr(style = "border-top: 1px solid #000000;"),
    uiOutput(outputId = ns("SampleAnnotationChoice_ui")) %>% helper(type = "markdown", content = module_help("sample_correlation", "color")),
  )
}


sample_correlation_main_ui <- function(ns){
  mainPanel(
  id = ns("main_panel"),
  textOutput(outputId = ns("SampleCorr_Info"), container = pre),
  hidden(div(id = ns("div_main_panel"),
    splitLayout(
      style = "border: 1px solid silver:", cellWidths = c("100%"),
      plotOutput(
        outputId = ns("SampleCorrelationPlot")
      )
    ),
    splitLayout(
      style = "border: 1px solid silver:", cellWidths = c("70%", "30%"),
      NULL,
      div(
        style = "margin-top: 5px; margin-bottom: 5px;",
        actionButton(
          inputId = ns("only2Report_SampleCorrelation"),
          label = "Send only to Report",
          class = "btn-info"
        )
      )
    ) %>% helper(type = "markdown", content = module_help("help", "downloads")),
    splitLayout(
      style = "border: 1px solid silver:", cellWidths = c("70%", "30%"),
      NULL,
      div(
        style = "margin-bottom: 5px;",
        downloadButton(
          outputId = ns("getR_SampleCorrelation"),
          label = "Get underlying R code and data",
          icon = icon(name = "code")
        )
      )
    ),
    splitLayout(
      style = "border: 1px solid silver:", cellWidths = c("70%", "30%"),
      NULL,
      div(
        style = "display: flex; justify-content: flex-start; gap: 5px; margin-bottom: 5px;",
        downloadButton(
          outputId = ns("SavePlot_SampleCorrelation"),
          label = "Save plot",
          class = "btn-info"
        ),
        clipboard_button(
          inputId = ns("copy_SampleCorrelationPlot"),
          plot_id = ns("SampleCorrelationPlot")
        )
      )
    ),
    splitLayout(
      style = "border: 1px solid silver:", cellWidths = c("70%", "30%"),
      NULL,
      radioGroupButtons(
        inputId = ns("file_ext_SampleCorrelation"), 
        label = "File Type:",
        choices = c(".png", ".tiff", ".svg", ".pdf"),
        selected = ".png"
      )
    ),
    splitLayout(
      style = "border: 1px solid silver:", cellWidths = c("50%", "50%"),
      cellArgs = list(style = "padding: 15px"),
      div(textAreaInput(
        inputId = ns("NotesSampleCorrelation"),
        label = "Notes:",
        placeholder = NOTES_PlACEHOLDER,
        width = "1000px"
      ) %>% helper(type = "markdown", content = module_help("help", "notes")),
      helpText(NOTES_HELP)),
      NULL
    ),
  ))
)
}


sample_correlation_ui <- function(id){
  ns <- NS(id)
  
  tabPanel(
    title = tagList(tags$span(module_tab_title("sample_correlation"))),
    value = module_tab_value("sample_correlation"),
    id = ns("tab"),
    fluid = T,
    h4(module_title("sample_correlation")),
    sample_correlation_sidebar_ui(ns),
    sample_correlation_main_ui(ns),
  )
}