### Selection module server
# Which entities and samples of the Upload a Dataset keeps.
# Arguments:
#   upload: reactive, the current Upload (upload_server()'s current()), NULL
#     before a successful one
# Returns reactives:
#   selected: the Selection for the current choices (resolve_selection())
#   inputs: the choices as made (row_type, row_selection, sample_type,
#     sample_selection), NULL for controls never shown
#   add: changes on "Add as Dataset" (the session makes the Dataset)
# and the function restore(params, key): the controls show the Selection
# `params` (resolve_selection()'s params) whenever the Upload `key` is the
# current one, e.g. after "New Dataset from this one"; other Uploads show the
# defaults
selection_server <- function(id, upload){
  moduleServer(id, function(input, output, session){
    ns <- session$ns
    raw <- reactive(upload()$raw)

    # the Selection the controls show for the Upload `key`
    preset <- reactiveVal(NULL)
    restore <- function(params, key) preset(list(key = key, params = params))
    # the preset's params while its Upload is the current one, else NULL
    shown <- reactive({
      if (identical(preset()$key, upload()$key)) preset()$params
    })

    # the annotation column chosen in the input `input_id` is one of the
    # Upload's for `side` ("entities" or "samples"); after a new Upload the
    # input holds the old column until the browser has the new choices
    current_column <- function(input_id, side){
      isTRUE(input[[input_id]] %in% selection_annotation_columns(raw(), side))
    }

    output$providedRowAnnotationTypes_ui <- renderUI({
      req(upload())
      shinyWidgets::virtualSelectInput(
        inputId = ns("providedRowAnnotationTypes"),
        label = "Which annotation type do you want to select on?",
        choices = selection_annotation_columns(raw(), "entities"),
        selected = one_of(shown()$row_type, selection_annotation_columns(raw(), "entities")),
        multiple = F,
        search = T,
        showSelectedOptionsFirst = T
      )
    })
    output$row_selection_ui <- renderUI({
      req(upload(), current_column("providedRowAnnotationTypes", "entities"))
      choices <- entity_choices(raw(), input$providedRowAnnotationTypes)
      selected <- restored_values(
        input$providedRowAnnotationTypes, shown()$row_type, shown()$row_values, choices$values
      )
      if(choices$numeric){
        selectInput(
          inputId = ns("row_selection"),
          label = "Which entities to use? (Your input category is numeric, selection is currently only supported for categorical data!)",
          choices = choices$values,
          selected = selected,
          multiple = T
        )
      } else {
        shinyWidgets::virtualSelectInput(
          inputId = ns("row_selection"),
          label = "Which entities to use? (Will be the union if multiple selected)",
          choices = choices$values,
          selected = selected,
          multiple = T,
          search = T,
          showSelectedOptionsFirst = T
        )
      }
    })
    output$providedSampleAnnotationTypes_ui <- renderUI({
      req(upload())
      selectInput(
        inputId = ns("providedSampleAnnotationTypes"),
        label = "Which annotation type do you want to select on?",
        choices = selection_annotation_columns(raw(), "samples"),
        selected = one_of(
          shown()$sample_type, selection_annotation_columns(raw(), "samples"),
          selection_annotation_columns(raw(), "samples")[1]
        ),
        multiple = F
      )
    })
    output$sample_selection_ui <- renderUI({
      req(upload(), current_column("providedSampleAnnotationTypes", "samples"))
      choices <- sample_choices(raw(), input$providedSampleAnnotationTypes)
      selected <- restored_values(
        input$providedSampleAnnotationTypes, shown()$sample_type, shown()$sample_values, choices
      )
      selectInput(
        inputId = ns("sample_selection"),
        label = "Which entities to use? (Will be the union if multiple selected)",
        choices = choices,
        selected = selected,
        multiple = T
      )
    })

    inputs <- reactive({
      list(
        row_type = input$providedRowAnnotationTypes,
        row_selection = input$row_selection,
        sample_type = input$providedSampleAnnotationTypes,
        sample_selection = input$sample_selection
      )
    })
    selected <- reactive({
      req(upload())
      resolve_selection(raw(), inputs())
    })

    list(
      selected = selected,
      inputs = inputs,
      add = reactive(input$add_dataset),
      restore = restore
    )
  })
}
