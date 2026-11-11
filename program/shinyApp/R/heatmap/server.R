# Heatmap Server Module
# Reads its Dataset through the handle (`dataset`, see dataset_handle()).
# Returns a reactive: NULL before a run and after a new Dataset version,
# otherwise list(entities, gene_list, params, version) with
#   entities: the row names shown, in selection order (Top K: highest
#     fold change first)
#   gene_list: the labels saved with "Save genes shown in Heatmap for OA"
#     (Ensembl IDs, for Enrichment), NULL until saved; a new run clears it
#   params: what the selection and the plot use (the R-code template reads
#     them as parameters$heatmap): data_stage, selection_type, n_top_k,
#     top_k_type, select_by, selection, compare_within, reference,
#     treatment, significance_level, title, cluster_rows, cluster_cols,
#     scale_rows, n_max_row_labels, row_labels, row_annotations,
#     col_annotations
#   version: the Dataset version it was computed on
heatmap_server <- function(id, dataset){moduleServer(
  id,
  function(input,output,session){
    ns <- session$ns
    START_TEXT <- "Press 'Get Heatmap' to start!"

    # list(selected, data, params): the selection waiting for "Continue"
    pending <- reactiveVal(NULL)
    info_text <- reactiveVal(START_TEXT)
    # its run is the selection of the shown heatmap, list(selected, data,
    # params); data is the object it was selected from (batch corrected or not)
    result <- module_result(dataset, on_clear = function(){
      pending(NULL)
      info_text(START_TEXT)
    })
    # the heatmap and its buttons show while there is a result whose heatmap
    # could be drawn
    observe({
      drawn <- !is.null(result$get()) &&
        !is.null(tryCatch(heatmap_plot(), shiny.silent.error = function(e) NULL))
      shinyjs::toggleElement(id = "Heatmap_div", condition = drawn)
    })

    ## UI Section ----
    # the data the next run uses (DATA_STAGES), from the batch picker
    data_stage <- batch_toggle(input, output, ns, dataset)
    ### Aesthetic Settings
    output$anno_options_ui <- annotation_picker(
      id = "anno_options", label = "Choose the variable to color the samples after (Multiples are possible)",
      ns = ns, dataset = dataset, side = "samples", multiple = TRUE, selected = NULL
    )
    output$row_anno_options_ui <- annotation_picker(
      id = "row_anno_options", label = "Choose the variable to color the rows after (Multiples are possible)",
      ns = ns, dataset = dataset, side = "entities", multiple = TRUE, selected = NULL
    )
    output$row_label_options_ui <- annotation_picker(
      id = "row_label_options", label = "Choose the label of rows",
      ns = ns, dataset = dataset, side = "entities"
    )
    ### Row selection
    output$sample_annotation_types_cmp_heatmap_ui <- annotation_picker(
      id = "sample_annotation_types_cmp_heatmap", label = "Choose type for LFC-based ordering",
      ns = ns, dataset = dataset, side = "samples"
    )
    # picks a group (a value) of the LFC column, the `position`th by default
    group_picker <- function(input_id, label, position){
      renderUI({
        data <- req(dataset$processed())
        req(input$sample_annotation_types_cmp_heatmap %in% colnames(colData(data)))
        groups <- unique(colData(data)[,input$sample_annotation_types_cmp_heatmap])
        selectInput(
          inputId = ns(input_id),
          label = label,
          choices = groups,
          multiple = F,
          selected = groups[position]
        )
      })
    }
    output$Groups2Compare_ref_heatmap_ui <- group_picker(
      input_id = "Groups2Compare_ref_heatmap", label = "Choose reference of log2 FoldChange", position = 1
    )
    output$Groups2Compare_treat_heatmap_ui <- group_picker(
      input_id = "Groups2Compare_treat_heatmap", label = "Choose treatment group of log2 FoldChange", position = 2
    )
    output$comparison_hint_ui <- renderUI({
      req(dataset$processed())
      # the stage the next run compares
      comparison_hint(!is.null(dataset$deseq(data_stage())))
    })
    output$anno_options_heatmap_ui <- annotation_picker(
      id = "anno_options_heatmap", label = "Choose the variable to select the rows after (Multiples are not possible)",
      ns = ns, dataset = dataset, side = "entities"
    )
    output$row_anno_options_heatmap_ui <- renderUI({
      data <- req(dataset$processed())
      req(input$anno_options_heatmap %in% colnames(rowData(data)))
      shinyWidgets::virtualSelectInput(
        search = T,
        showSelectedOptionsFirst = T,
        inputId = ns("row_anno_options_heatmap"),
        label = "Which entities to use?",
        choices = c("all",unique(rowData(data)[,input$anno_options_heatmap])),
        selected = "all",
        multiple = T
      )
    })

    output$Heatmap_Info <- renderText(info_text())

    # what the plot shows; part of the result's params (the title is the run's)
    display_params <- function(run){
      row_label <- input$row_label_options %||% colnames(rowData(run$data))[1]
      list(
        cluster_rows = input$cluster_rows %||% TRUE,
        cluster_cols = input$cluster_cols %||% TRUE,
        scale_rows = input$rowWiseScaled %||% FALSE,
        n_max_row_labels = input$row_label_no %||% 25,
        row_labels = rowData(run$data)[rownames(run$selected), row_label],
        row_annotations = input$row_anno_options,
        col_annotations = input$anno_options
      )
    }

    # the shown heatmap: a new run, its gene list cleared
    accept <- function(selection){
      pending(NULL)
      result$set(list(
        entities = rownames(selection$selected),
        gene_list = NULL,
        params = c(selection$params, display_params(selection))
      ), run = selection)
      info_text(paste0(
        "The heatmap is being calculated and displays a matrix with: ",
        nrow(selection$selected), " rows and ", ncol(selection$selected), " columns."
      ))
    }

    # Workflow: "Get Heatmap" selects the rows; fewer than two rows stop,
    # more than 100 ask first ("Continue"), otherwise the heatmap is shown
    observeEvent(input$Do_Heatmap, {
      req(dataset$processed(), input$row_selection_options)
      # a run that fails or is cancelled leaves no result
      result$clear()
      stage <- data_stage()
      data <- dataset$data(stage)
      params <- list(
        data_stage = stage,
        selection_type = input$row_selection_options,
        n_top_k = input$TopK,
        top_k_type = input$TopK_order,
        select_by = input$anno_options_heatmap,
        selection = input$row_anno_options_heatmap,
        compare_within = input$sample_annotation_types_cmp_heatmap,
        reference = input$Groups2Compare_ref_heatmap,
        treatment = input$Groups2Compare_treat_heatmap,
        significance_level = input$psig_threshold_heatmap
      )
      # Top K compares the groups like Differential (compare_groups())
      dds <- if (params$selection_type == "Top K") dataset$deseq(stage)
      if (params$selection_type == "Top K") {
        params$comparison_method <- comparison_method(!is.null(dds))
      }
      params$title <- generate_title_heatmap(
        selection_type = params$selection_type,
        top_k_type = params$top_k_type,
        n_top_k = params$n_top_k,
        comparison = params$compare_within
      )
      # a comparison that can't be computed (e.g. a column outside the DESeq2
      # design) shows its error; no selection is NULL (info text below)
      selected <- tryCatch(with_loading(
        entity_selection(
          data,
          selection_type = params$selection_type,
          n_top_k = params$n_top_k,
          top_k_type = params$top_k_type,
          select_by = params$select_by,
          selection = params$selection,
          compare_within = params$compare_within,
          reference = params$reference,
          treatment = params$treatment,
          significance_level = params$significance_level,
          preprocessing = dataset$preprocessing()$preprocessing_procedure,
          dds = dds
        ),
        color = "#70BF4F47"
      ), error = function(e) e)
      if (inherits(selected, "error")) {
        error_modal(conditionMessage(selected))
        return()
      }
      selection <- list(selected = selected, data = data, params = params)
      # entity_selection() gives NULL without annotation or groups
      if (is.null(selected) || nrow(selected) < 2){
        info_text(paste0("The selection results in fewer than two rows. Please revise to have at least two. For a single entity check out the tab ", module_title("single_entity"), "."))
      } else if (nrow(selected) > 100) {
        pending(selection)
        showModal(modalDialog(
          title = "Warning",
          "The dataset has more than 100 rows. This may cause a high runtime. Do you want to continue?",
          footer = tagList(
            actionButton(ns("cancel_heatmap"), "Cancel"),
            actionButton(ns("continue_heatmap"), "Continue")
          )
        ))
      } else {
        accept(selection)
      }
    })

    observeEvent(input$continue_heatmap, {
      removeModal()
      # taken before accept() clears it
      selection <- req(pending())
      accept(selection)
    })

    observeEvent(input$cancel_heatmap, {
      pending(NULL)
      info_text("The heatmap not calculated due to user's choice.")
      removeModal()
    })

    # a display change re-draws and updates the result's params; the
    # selection stays
    observeEvent(list(
      input$row_label_options, input$cluster_rows, input$cluster_cols,
      input$rowWiseScaled, input$row_label_no, input$row_anno_options,
      input$anno_options
    ), {
      # req() outside display_params(): inside its rowData() argument it would
      # be an error that ends the session, not a silent stop
      run <- req(result$run())
      result$set_params(display_params(run))
    }, ignoreInit = TRUE, ignoreNULL = FALSE)

    heatmap_plot <- reactive({
      run <- req(result$run())
      params <- req(result$get())$params
      tryCatch({
        plot_heatmap(
          selected_data = run$selected,
          cluster_rows = params$cluster_rows,
          cluster_cols = params$cluster_cols,
          scale_rows = params$scale_rows,
          n_max_row_labels = params$n_max_row_labels,
          row_labels = params$row_labels,
          title = params$title,
          row_annotation = custom_rowAnnotation(
            data = run$data,
            row_selected = rownames(run$selected),
            row_annotations = params$row_annotations
          ),
          col_annotation = custom_colAnnotation(
            data = run$data,
            col_annotations = params$col_annotations
          )
        )
      }, error = function(e) {
        error_modal(e$message, additional_text = "Something went wrong with the heatmap plot. Please check your data selection and settings")
        NULL
      })
    })

    output$HeatmapPlot <- renderPlot({
      req(heatmap_plot())
    })

    observeEvent(input$SaveGeneList_Heatmap, {
      # Save the gene list for Enrichment when asked
      genes2send <- req(result$get())$params$row_labels
      if(!length(which(grepl("ENS.*",genes2send) == TRUE)) == length(genes2send)){
        error_modal(
          error_message = paste("No genes were saved.", ERROR_NON_ENSEMBL_GENES),
          additional_text = ERROR_SEND_GENES_ADD
        )
        req(FALSE)
      }
      result$update(function(res){
        res$gene_list <- genes2send
        res
      })
      showNotification("Heatmap Genes Saved!",type = "message", duration = 2)
    })

    output$getR_Code_Heatmap <- dataset$rcode_download(
      "heatmap", NULL, HEATMAP_PIPELINE, "heatmap",
      params = function() result$get()$params
    )

    output$SavePlot_Heatmap <- plot_download(
      "heatmap", NULL,
      ext = reactive(input$file_ext_Heatmap),
      save = function(file, device){
        save_complex_heatmap(isolate(heatmap_plot()), filename = file, type = device)
      },
      report_button = ns("only2Report_Heatmap")
    )

    observeEvent(input$only2Report_Heatmap,{
      params <- req(result$get())$params
      plot_report(
        session, module_title("heatmap"), "Heatmap_",
        save = function(file) save_complex_heatmap(heatmap_plot(), filename = file, type = "png"),
        info = c(
          module_report_line("heatmap", "The heatmap was constructed based on the following row selection: ", params$selection_type),
          if (params$selection_type == "Select based on Annotation") module_report_line(
            "heatmap", "The rows were subsetted based on ", params$select_by, " :",
            paste0(params$selection, collapse = ",")
          ),
          if (params$selection_type == "Top K") c(
            module_report_line("heatmap", "The selection was reduced to the top entities. Total Number: ", params$n_top_k),
            module_report_line("heatmap", "Note that the order depends on ", params$top_k_type),
            module_report_line("heatmap", "Fold changes and p-values: ", params$comparison_method)
          ),
          module_report_line("heatmap", "The heatmap samples were colored after ", paste0(params$col_annotations, collapse = ", ")),
          module_report_line("heatmap", "The heatmap entities were colored after ", paste0(params$row_annotations, collapse = ", ")),
          if (isTRUE(params$cluster_cols)) module_report_line("heatmap", "columns were clustered based on: euclidean-distance & agglomeration method: complete"),
          if (isTRUE(params$cluster_rows)) module_report_line("heatmap", "rows were clustered based on: euclidean-distance & agglomeration method: complete")
        ),
        notes = input$NotesHeatmap,
        snippet = snippet_heatmap(data = NULL, params = list(heatmap = params))
      )
    })

    result$get
  }
)}
