single_entity_sidebar_ui<- function(ns){
  sidebarPanel(
    id = ns("sidebar"),
    class = module_sidebar_class("single_entity"),
    uiOutput(outputId = ns("type_of_data_gene_ui")) %>% helper(type = "markdown", content = module_help("single_entity", "options")),
    uiOutput(outputId = ns("type_of_visualisation_ui")),
    uiOutput(outputId = ns("Select_GeneAnno_ui")),
    uiOutput(outputId = ns("Select_Gene_ui")),

    actionButton(
      inputId = ns("singleEntityGo"), 
      label = "Get Single Entity Visualisation",
      icon = icon("fas fa-mouse-pointer")
      ),
    hr(style = "border-top: 1px solid #858585;"),
    uiOutput(outputId = ns("across_condition_ui")) %>% helper(type = "markdown", content = module_help("single_entity", "select"))
  )
}

single_entity_main_ui <- function(ns){
  mainPanel(
    id = ns("main_panel"),
    textOutput(outputId = ns("SingleEntity_Info"), container = pre),
      hidden(div(id = ns("SingleEntity_div"),
      splitLayout(
        style = "border: 1px solid silver:",
        cellWidths = c("50%", "50%"),
        plotlyOutput(outputId = ns("SingleEntityPlot")),
        textOutput(outputId = ns("InfoText"))
      ),
      #h5(HTML("Note, that you only see boxplots if you have more than 3 samples per group")),
      uiOutput(outputId = ns("chooseComparisons_ui")),
      splitLayout(
        style = "border: 1px solid silver:",
        cellWidths = c("70%", "30%"),
        NULL,
        actionButton(
          inputId = ns("only2Report_SingleEntity"),
          label = "Send only to Report",
          class = "btn-info"
        )
      ) %>% helper(type = "markdown", content = module_help("help", "downloads")),
      splitLayout(
        style = "border: 1px solid silver:",
        cellWidths = c("70%", "30%"),
        NULL,
        downloadButton(
          outputId = ns("getR_Code_SingleEntity"),
          label = "Get underlying R code and data",
          icon = icon("code")
        )
      ),
      splitLayout(
        style = "border: 1px solid silver:",
        cellWidths = c("70%", "30%"),
        NULL,
        div(
          style = "display: flex; justify-content: flex-start; gap: 5px; margin-bottom: 5px;",
          downloadButton(
            outputId = ns("SavePlot_singleEntity"),
            label = "Save plot",
            class = "btn-info"
          ),
          clipboard_button(
            inputId = ns("copy_SingleEntityPlot"),
            plot_id = ns("SingleEntityPlot")
          )
        )
      ),
      splitLayout(
        style = "border: 1px solid silver:", cellWidths = c("70%", "30%"),
        NULL,
        radioGroupButtons(
          inputId = ns("file_ext_singleEntity"),
          label = "File Type:",
          choices = c(".png", ".tiff", ".svg", ".pdf"),
          selected = ".png"
        )
      ),
      splitLayout(
        style = "border: 1px solid silver:", cellWidths = c("50%", "50%"),
        cellArgs = list(style = "padding: 15px"),
        div(textAreaInput(
          inputId = ns("NotesSingleEntity"),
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


single_entity_ui <- function(id){
  ns <- NS(id)
  single_entity_panel <- tabPanel(
    title = tagList(tags$span(module_tab_title("single_entity"))), 
    value = module_tab_value("single_entity"),
    id = ns("tab"),
    fluid = TRUE,
    h4(module_title("single_entity")),
    #########################################
    # Single Entity
    #########################################
    single_entity_sidebar_ui(ns),
    single_entity_main_ui(ns)
  )
}
