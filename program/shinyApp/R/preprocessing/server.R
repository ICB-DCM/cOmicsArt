### Pre-processing module server
# Runs the Pre-processing on the Dataset's Selection and shows, saves and
# reports it.
# Arguments:
#   origin: the Dataset's origin (new_dataset_origin()), fixed for its
#     lifetime: a run pre-processes its Selection's data with its omic type
#     and keeps its raw data and organism; the controls offer choices for it
#     and start from its `preprocessing` settings (PREPROCESSING_SETTINGS),
#     without running them.
#   dataset_name: the Dataset's name, for the download names
# Returns reactives:
#   result: the current run (new_preprocessing_run()): NULL before a run and
#     after a failed run; set once at the end of a successful run, so a new
#     run is the done event
#   failed: counts up after each run that failed
#   settings: the controls as they are, by input id (PREPROCESSING_SETTINGS)
preprocessing_server <- function(id, origin, dataset_name){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    result <- reactiveVal(NULL)
    console_output <- reactiveVal(NULL)
    warnings <- reactiveVal(NULL)
    failed <- reactiveVal(NULL)

    # the plots and their buttons show while there is a run
    observe(shinyjs::toggleElement(id = "data_summary", condition = !is.null(result())))

    react_mean_sd_plot <- reactiveVal(NULL)

    # the Selection's data the controls offer choices for
    selection_data <- origin$selection$data
    omic_type <- origin$upload$omic_type
    raw <- origin$upload$raw
    # the start value of the control `id`: its inherited value
    # (origin$preprocessing) if it is one of `choices` (any with `choices`
    # NULL), else `default`
    inherited <- function(id, default = NULL, choices = NULL){
      value <- origin$preprocessing[[id]]
      if (is.null(choices)) value %||% default else one_of(value, choices, default)
    }

## UI section ----
    output$processing_type_ui <- renderUI({
      selectInput(
        inputId = ns("processing_type"),
        label = "Choose Processing Type",
        choices = PROCESSING_TYPES,
        selected = inherited("processing_type", choices = PROCESSING_TYPES),
        multiple = FALSE
      ) %>% helper(type = "markdown", content = module_help("preprocessing", "procedures"))
    })
    # Dynamically update second dropdown based on Processing Type
    output$dynamic_options_ui <- renderUI({
      req(input$processing_type)  # Ensure input exists
      choices <- procedure_choices(input$processing_type)
      tagList(
      if(choices$filtering){
        div(style = "margin-left: 15px;",
            selectInput(
              inputId = ns("preprocessing_filtering"),
              label = "Choose Filtering",
              choices = c("global Filtering" = "filterOnly",
                          "sample-wise Filtering" = "filterPerSample"),
              selected = inherited(
                "preprocessing_filtering", choices = c("filterOnly", "filterPerSample")
              ),
              multiple = FALSE
            )
        )
      },
      div(style = "margin-left: 15px;",
        selectInput(
          inputId = ns("preprocessing_procedure"),
          label = "Choose Processing Option",
          choices = choices$procedures,
          selected = inherited("preprocessing_procedure", choices = choices$procedures),
          multiple = FALSE
        )
      )
      )
    })
    # Show additional numeric input if "Omic-specific filtering" is chosen
    output$additional_inputs_filter_ui <- renderUI({
      req(input$preprocessing_procedure)
      filter <- filter_inputs(
        input$preprocessing_procedure, input$preprocessing_filtering,
        omic_type, ncol(selection_data)
      )
      if (is.null(filter)) return(NULL)
      if (filter$kind == "global") {
        tagList(
          div(style = "margin-left: 30px;",
            numericInput(
              inputId = ns("filter_threshold"),
              label = "Specifcy the minimum sum of counts/concentration across all samples for an entity to be kept in the analysis.",
              value = inherited("filter_threshold", filter$threshold),
              min = 0
            )
          )
        )
      } else {
        tagList(
          div(style = "margin-left: 30px;",
          numericInput(
              inputId = ns("filter_threshold_samplewise"),
              label = "Specifcy theFiltering threshold of counts/concentration for an entity",
              value = inherited("filter_threshold_samplewise", filter$threshold)
            ),
          numericInput(
              inputId = ns("filter_samplesize"),
              label = "Number of Samples that need to pass the Filtering threshold",
              value = min(inherited("filter_samplesize", filter$samplesize), filter$max_samplesize),
              min = 1,
              max = filter$max_samplesize,
              step = 1
            ),
          helpText(paste0("Note: This number should not exceed ", filter$max_samplesize, "(the number of samples in your data set)")
          )
          )
        )
      }
    })

    # Update the batch effect UI based on the available columns
    output$batch_effect_ui <- renderUI({
      choices <- batch_column_choices(
        raw, input$preprocessing_procedure, input$deseq_factors
      )
      selectInput(
        inputId = ns("batch_column"),
        label = "[optional] Select Batch Effect Column",
        choices = choices,
        selected = inherited("batch_column", "NULL", unlist(choices))
      )
    })
    output$formula_sub_ui <- renderUI({
      req(input$preprocessing_procedure)
      design <- design_inputs(selection_data, input$preprocessing_procedure)
      if (is.null(design)) return(NULL)
      if(design$kind == "deseq"){
        div(style = "margin-left: 30px;",
          selectInput(
            inputId = ns("deseq_factors"),
            label = paste0(
              "Choose factors to account for ",
              "(App might crash if your factor has only 1 sample per level)"
            ),
            choices = design$choices,
            multiple = T,
            selected = inherited("deseq_factors", design$selected, unlist(design$choices))
          )) %>% helper(type = "markdown", content = module_help("preprocessing", "deseq"))
      }else{
        div(style = "margin-left: 30px;",
          tagList(
            # add a radiobutton whether one wants an intercept or not
            radioButtons(
              inputId = ns("limma_intercept"),
              label = "Include Intercept?",
              choices = c("Yes" = "TRUE", "No" = "FALSE"),
              selected = inherited("limma_intercept", "TRUE", c("TRUE", "FALSE"))
            ),
          selectInput(
            inputId = ns("limma_formula"),
            label = paste0(
              "Choose the design formula for limma voom"
            ),
            choices = design$choices,
            multiple = T,
            selected = inherited("limma_formula", design$selected, unlist(design$choices))
          ) %>% helper(type = "markdown", content = module_help("preprocessing", "voom"))
          )
        )
      }
    })

    output$violin_color_ui <- renderUI({
      selectInput(
        inputId = ns("violin_color"),
        label = "Color the violin plot by:",
        choices = c(colnames(colData(raw))),
        selected = inherited("violin_color", colnames(colData(raw))[1], colnames(colData(raw))),
        multiple = F
      )
    })

    # the summary of the last run, or why it failed
    summary_text <- reactiveVal("Press 'Get-Preprocessing' to start!")
    output$summary <- renderText(summary_text())

## Plots ----
    # The violin colour is not part of a run: the screen, the saved figure,
    # the report and the R code all use the control's current value, which
    # must be a sample annotation of the run's data (a new Upload rebuilds
    # the control before the next run).
    violin_color <- reactive({
      req(result(), input$violin_color %in% colnames(colData(run_data(result()))))
      input$violin_color
    })
    raw_violin <- reactive({
      violin_plot(run_data(result(), "raw"), violin_color = violin_color())
    })
    # with a batch column, the batch-corrected data
    processed_violin <- reactive({
      violin_plot(run_data(result(), "batch_corrected"), violin_color = violin_color())
    })
    # the plots of the current run (none after a failed run, a new Upload or
    # Selection)
    output$raw_violin_plot <- renderPlot({
      req(result())
      raw_violin()
    })
    output$processed_violin_plot <- renderPlot({
      req(result())
      processed_violin()
    })
    output$mean_sd_plot <- renderPlot({
      req(result())
      req(react_mean_sd_plot())
      react_mean_sd_plot()
    })

## Console output ----
    hasConsoleOutput <- reactive({
      length(console_output()) > 0 || length(warnings()) > 0
    })
    observe({
      if(hasConsoleOutput()) {
        shinyjs::show("console_toggle_button")
      } else {
        shinyjs::hide("console_toggle_button")
      }
    })
    observeEvent(input$console_toggle_button, {
      shinyjs::toggle(id = "console_toggle")
    })
    output$console_display <- renderUI({
      # Only show if we have output
      if (!hasConsoleOutput()) return(NULL)
      tagList(
        div(
          class = "console-output-container",
          if (length(console_output()) > 0) {
            tagList(
              h4("Console Output:"),
              tags$pre(paste(console_output(), collapse = "\n"))
            )
          },
          if (length(warnings()) > 0) {
            tagList(
              h4("Warnings and Messages:"),
              tags$pre(paste(warnings(), collapse = "\n"))
            )
          }
        )
      )
    })

## Preprocessing ----
    # one run of the Pre-processing, behind the loading screen (a function, so
    # that it can return early)
    run_clicked <- function(){
      # ---- Options, named like the arguments of preprocessing() ----
      options <- list(
        preprocessing_procedure = input$preprocessing_procedure,
        preprocessing_filtering = input$preprocessing_filtering,
        deseq_factors = input$deseq_factors,
        filter_threshold = input$filter_threshold,
        filter_threshold_samplewise = input$filter_threshold_samplewise,
        filter_samplesize = input$filter_samplesize,
        limma_intercept = input$limma_intercept,
        limma_formula = input$limma_formula
      )
      # the input's "NULL" choice is none
      batch_column <- if (!identical(input$batch_column, "NULL")) input$batch_column
      upload <- origin$upload
      selection <- origin$selection
      selected_data <- selection$data

      # returns NULL for `res`
      preprocessing_failed <- function(message, additional_text = NULL){
        error_modal(message, additional_text = additional_text)
        summary_text(ERROR_PREPROC)
        result(NULL)
        count_up(failed)
        NULL
      }
      res <- tryCatch(
        run_preprocessing(
          data = selected_data,
          omic_type = upload$omic_type,
          options = options,
          batch_column = batch_column
        ),
        batch_error = function(e){
          preprocessing_failed(conditionMessage(e), additional_text = ifelse(
            options$preprocessing_procedure == "vst_DESeq", ERROR_BATCH_DESEQ, ERROR_BATCH_CORR
          ))
        },
        error = function(e) preprocessing_failed(conditionMessage(e))
      )
      if (is.null(res)) return()
      run <- new_preprocessing_run(
        res, options, batch_column, selection,
        raw = upload$raw, omic_type = upload$omic_type, organism = upload$organism,
        run = input$get_preprocessing
      )
      data <- run_data(run)

      # everything that can fail before anything is shown or returned
      summary <- preprocessing_summary(
        dim(upload$raw), data, options$preprocessing_procedure, res$warnings
      )
      mean_and_obj <- vsn::meanSdPlot(as.matrix(assay(data)), plot=FALSE)
      mean_sd <- mean_and_obj$gg + CUSTOM_THEME + ggtitle("Mean and SD per entity")

## Log preprocessing ----
      fun_LogIt(session, report_heading(module_title("preprocessing")))
      fun_LogIt(session, message = "### Info")
      for (line in preprocessing_log_lines(run$params, dim(data))) {
        fun_LogIt(session, message = line)
      }
      fun_LogIt(session, message = "### Publication Snippet")
      fun_LogIt(session, message = snippet_preprocessing(
        data = list(data = data),
        params = run$params
      ))
      fun_LogIt(session, message = "<br>")

      console_output(res$console_output)
      warnings(res$warnings)
      summary_text(summary)
      react_mean_sd_plot(mean_sd)
      result(run)
      # set the warning as toast
      show_toast(
        title = "Attention",
        text = HTML(create_warning_preproc(
          options$preprocessing_procedure, res$n_processed, nrow(data)
        )),
        position = "top",
        timer = 2500,
        timerProgressBar = T
      )
    }
    observeEvent(input$get_preprocessing, {
      # only enter this when you actually click data
      req(input$get_preprocessing > 0)
      with_loading(run_clicked())
    })

## Preprocessing save, Report and Code Snippet ----
    # the raw and the pre-processed violin plot side by side
    combined_violin_plot <- function(){
      raw_plot <- raw_violin() +
        ggtitle("Count distribution per sample - raw") + theme(legend.position = "none")

      preprocessed_plot <- processed_violin() +
        ggtitle("Count distribution per sample - preprocessed")

      # Arrange the plots side by side with more space for the right plot
      grid.arrange(
        raw_plot,
        preprocessed_plot,
        ncol = 2,
        widths = c(1, 1.3)
      )
    }
    # "Save plot" (`save_id`) and "Send only to Report" (`report_id`) for
    # `plot()`: downloaded as download_name("preprocessing", <ext>, `item`, `dataset_name`)
    # with the extension chosen in `ext_id`; saving also sends it to the
    # Report, stored there as `file_stem`_<time>. The Report gets `heading`,
    # the line `info()` and the plot, titled `title`.
    plot_downloads <- function(save_id, report_id, ext_id, item, file_stem, plot, heading, info, title){
      save_plot <- function(file){
        ggsave(
          filename = file,
          plot = plot(),
          width = 16,  # Increase the width of the figure
          height = 8,  # Adjust height if necessary
          units = "in",
          device = gsub("\\.","",input[[ext_id]])
        )
      }
      output[[save_id]] <- downloadHandler(
        filename = function() {
          download_name("preprocessing", input[[ext_id]], item, dataset_name)
        },
        content = function(file) {
          save_plot(file)
          on.exit({shinyjs::click(ns(report_id))})
        }
      )
      observeEvent(input[[report_id]],{
        notificationID <- showNotification("Saving to Report...",duration = 0)
        tmp_filename <- report_file(
          session,
          paste0(file_stem, "_", format(Sys.time(), "%Y_%m_%d_%H_%M_%S"), input[[ext_id]])
        )
        save_plot(tmp_filename)
        fun_LogIt(session, message = report_heading(heading))
        fun_LogIt(session, message = "### Info")
        fun_LogIt(session, message = info())
        fun_LogIt(session,
          message = module_report_line("preprocessing", "![", title, "](",tmp_filename,")")
        )
        if(isTruthy(input$notes) & !(isEmpty(input$notes))){
          fun_LogIt(session, message = add_notes_report(shiny::markdown(input$notes)))
        }
        # no publication snippet as thats already in the log
        removeNotification(notificationID)
        showNotification("Report Saved!",type = "message", duration = 1)
      })
    }

    plot_downloads(
      save_id = "save_violin",
      report_id = "report_violin",
      ext_id = "violin_file_type",
      item = "ViolinPlot",
      file_stem = "Preprocessing_ViolinPlot",
      plot = combined_violin_plot,
      heading = "Pre-processing Violin Plot",
      info = function() module_report_line("preprocessing", "The Samples were plotted after: ", violin_color()),
      title = "Violin Plot"
    )
    output$rcode_violin <- rcode_download("preprocessing", dataset_name, "ViolinPlot", function(file) {
      rcode_zip(
        file, code_context(result()), PREPROCESSING_VIOLIN_PIPELINE,
        "ViolinPlot", list(violin_color = violin_color())
      )
    })

    plot_downloads(
      save_id = "save_mean_sd",
      report_id = "report_mean_sd",
      ext_id = "mean_sd_file_type",
      item = "MeanSD",
      file_stem = "Preprocessing_mean_sd_plot",
      plot = react_mean_sd_plot,
      heading = "Pre-processing Mean and SD Plot",
      info = function() "The means of the preprocessed data are plotted against their standard deviation to check for heteroskedasticity.",
      title = "Mean and SD Plot"
    )
    output$rcode_mean_sd <- rcode_download("preprocessing", dataset_name, "MeanSD", function(file) {
      rcode_zip(file, code_context(result()), PREPROCESSING_MEAN_SD_PIPELINE)
    })

    list(
      result = reactive(result()),
      failed = reactive(failed()),
      settings = reactive(
        setNames(lapply(PREPROCESSING_SETTINGS, function(id) input[[id]]), PREPROCESSING_SETTINGS)
      )
    )
  })
}
