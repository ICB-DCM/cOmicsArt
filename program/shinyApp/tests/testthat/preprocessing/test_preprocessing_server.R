# tests for the Pre-processing module in R/preprocessing/server.R
lipids <- test_data("Lipidomics")

# The module's arguments: the origin of an "Add as Dataset" of all of `data`
module_args <- function(data, omic_type){
  list(
    origin = new_dataset_origin(resolve_selection(data, list()), test_upload(data, omic_type)),
    downloads = dataset_downloads(dataset_name(omic_type, 1))
  )
}
# testServer on the module after a log10 run of all Lipidomics data, the
# violins coloured by diet and both plots saved as PNG; `expr` can read the
# report with report()
test_log10_run <- function(expr){
  expr <- substitute(expr)
  test_env <- parent.frame()
  eval(bquote(testServer(preprocessing_server, args = module_args(lipids, "Lipidomics"), {
    report <- local_session_report(session, .(test_env))
    session$setInputs(
      processing_type = "Log-Based", preprocessing_procedure = "log10",
      preprocessing_filtering = "filterOnly", filter_threshold = 0,
      batch_column = "NULL", violin_color = "diet",
      violin_file_type = ".png", mean_sd_file_type = ".png"
    )
    session$setInputs(get_preprocessing = 1)
    .(expr)
  })))
}
# grid.arrange() also draws the combined violin plot on the open device; a
# null device keeps it from writing Rplots.pdf
local_null_device <- function(env = parent.frame()){
  pdf(NULL)
  withr::defer(dev.off(), envir = env)
}
# every text label in a figure (a ggplot turned into grobs, or a gtable)
figure_labels <- function(grob){
  c(
    if (is.character(grob$label)) grob$label,
    unlist(lapply(c(grob$grobs, grob$children), figure_labels))
  )
}

test_that("a log10 run returns the processed object and its parameters", {
  test_log10_run({
    result <- session$returned$result()
    expect_false(is.null(result))
    expected <- suppressMessages(run_preprocessing(
      lipids, "Lipidomics",
      list(preprocessing_procedure = "log10", preprocessing_filtering = "filterOnly", filter_threshold = 0)
    ))
    expect_equal(
      SummarizedExperiment::assay(run_data(result)),
      SummarizedExperiment::assay(run_data(expected))
    )
    expect_equal(run_data(result, "raw"), lipids)
    params <- result$params
    expect_equal(params$preprocessing_procedure, "log10")
    expect_equal(params$filter_threshold, 0)
    # the control's "NULL" choice: no batch column, kept as an entry
    expect_true("batch_column" %in% names(params))
    expect_null(params$batch_column)
    # the violin colour follows the control, it is not part of the run
    expect_null(params$violin_color)
    expect_null(run_deseq(result))
    expect_match(report(), "**Pre-processing** - Procedure: log10", fixed = TRUE)
    expect_match(output$summary, "logX(data+1) is done", fixed = TRUE)
  })
})

test_that("DESeq2 on Transcriptomics returns a DESeq object", {
  transcripts <- test_data("Transcriptomics")
  test_env <- environment()
  testServer(preprocessing_server, args = module_args(transcripts, "Transcriptomics"), {
    local_session_report(session, test_env)
    session$setInputs(
      processing_type = "Omic-Specific", preprocessing_procedure = "vst_DESeq",
      preprocessing_filtering = "filterOnly", filter_threshold = 10,
      deseq_factors = "condition", batch_column = "NULL"
    )
    session$setInputs(get_preprocessing = 1)
    expect_s4_class(run_deseq(session$returned$result()), "DESeqDataSet")
    expect_equal(session$returned$result()$params$deseq_factors, "condition")
  })
})

test_that("a failed run returns no result", {
  test_env <- environment()
  testServer(preprocessing_server, args = module_args(lipids, "Lipidomics"), {
    local_session_report(session, test_env)
    session$setInputs(
      processing_type = "Filtering", preprocessing_procedure = "filterOnly",
      filter_threshold = 1e9, batch_column = "NULL"
    )
    session$setInputs(get_preprocessing = 1)
    expect_null(session$returned$result())
    expect_false(is.null(session$returned$failed()))
  })
})

test_that("repeating a run returns a new result", {
  test_log10_run({
    first <- session$returned$result()
    session$setInputs(get_preprocessing = 2)
    expect_false(identical(session$returned$result(), first))
  })
})

test_that("Send only to Report saves each plot and adds it to the report", {
  local_null_device()
  test_log10_run({
    session$setInputs(report_violin = 1)
    session$setInputs(report_mean_sd = 1)
    expect_match(report(), "## Pre-processing - Violin Plot {.tabset .tabset-fade}", fixed = TRUE)
    expect_match(report(), "The Samples were plotted after: diet", fixed = TRUE)
    expect_match(report(), "## Pre-processing - Mean and SD Plot {.tabset .tabset-fade}", fixed = TRUE)
    plots <- regmatches(report(), gregexpr("(?<=\\]\\()[^)]+\\.png", report(), perl = TRUE))[[1]]
    expect_length(plots, 2)
    expect_true(all(file.exists(plots)))
  })
})

test_that("a run with 2 samples succeeds without the normality test", {
  two_samples <- lipids[, 1:2]
  test_env <- environment()
  testServer(preprocessing_server, args = module_args(two_samples, "Lipidomics"), {
    local_session_report(session, test_env)
    session$setInputs(
      processing_type = "Log-Based", preprocessing_procedure = "log10",
      preprocessing_filtering = "filterOnly", filter_threshold = 0,
      batch_column = "NULL", violin_color = "diet"
    )
    session$setInputs(get_preprocessing = 1)
    expect_false(is.null(session$returned$result()))
    expect_null(session$returned$failed())
    expect_match(output$summary, "The normality test was not possible", fixed = TRUE)
  })
})

test_that("a failed batch correction counts as a failed run", {
  # the app's functions are not in a package; replace it where the module finds it
  app_env <- environment(preprocessing_server)
  original <- app_env$run_preprocessing
  app_env$run_preprocessing <- function(...) stop(errorCondition("no batch", class = "batch_error"))
  withr::defer(app_env$run_preprocessing <- original)
  test_env <- environment()
  testServer(preprocessing_server, args = module_args(lipids, "Lipidomics"), {
    local_session_report(session, test_env)
    session$setInputs(
      processing_type = "Log-Based", preprocessing_procedure = "log10",
      batch_column = "diet"
    )
    session$setInputs(get_preprocessing = 1)
    expect_null(session$returned$result())
    expect_equal(session$returned$failed(), 1)
    expect_equal(output$summary, as.character(ERROR_PREPROC))
  })
})

test_that("the result area shows only while there is a run: not after a failed one", {
  shown <- local_shown()
  test_env <- environment()
  args <- module_args(lipids, "Lipidomics")
  testServer(preprocessing_server, args = args, {
    local_session_report(session, test_env)
    session$flushReact()
    expect_false(shown("data_summary"))
    # nothing passes the filter: the run fails
    session$setInputs(
      processing_type = "Filtering", preprocessing_procedure = "filterOnly",
      filter_threshold = 1e9, batch_column = "NULL"
    )
    session$setInputs(get_preprocessing = 1)
    expect_false(shown("data_summary"))
    session$setInputs(filter_threshold = 0)
    session$setInputs(get_preprocessing = 2)
    expect_true(shown("data_summary"))
    # a failed run after a successful one
    session$setInputs(filter_threshold = 1e9)
    session$setInputs(get_preprocessing = 3)
    expect_false(shown("data_summary"))
    expect_null(session$returned$result())
    session$setInputs(filter_threshold = 0)
    session$setInputs(get_preprocessing = 4)
    expect_true(shown("data_summary"))
  })
})

test_that("Save plot also sends the plot to the report", {
  local_null_device()
  # shinyjs::click() messages the browser; record the clicked IDs instead
  local_mocked_bindings(
    click = function(id, ...) {
      user_data <- getDefaultReactiveDomain()$userData
      user_data$clicks <- c(user_data$clicks, id)
    },
    .package = "shinyjs"
  )
  test_log10_run({
    expect_true(file.exists(output$save_violin))
    expect_true(file.exists(output$save_mean_sd))
    expect_equal(
      session$userData$clicks,
      c(session$ns("report_violin"), session$ns("report_mean_sd"))
    )
  })
})

test_that("both violin plots follow the colour control after a run", {
  test_log10_run({
    session$setInputs(violin_color = "ID")
    expect_equal(raw_violin()$labels$fill, "ID")
    expect_equal(processed_violin()$labels$fill, "ID")
  })
})

test_that("the pre-processed violin plot shows the batch-corrected data", {
  test_env <- environment()
  testServer(preprocessing_server, args = module_args(lipids, "Lipidomics"), {
    local_session_report(session, test_env)
    session$setInputs(
      processing_type = "Log-Based", preprocessing_procedure = "log10",
      preprocessing_filtering = "filterOnly", filter_threshold = 0,
      batch_column = "diet", violin_color = "diet"
    )
    session$setInputs(get_preprocessing = 1)
    corrected <- unlist(SummarizedExperiment::assay(run_data(session$returned$result(), "batch_corrected")))
    expect_equal(sort(processed_violin()$data$Counts), sort(unname(corrected)))
  })
})

test_that("the saved violin figure and its report line follow the colour control", {
  # keep the figure ggsave() is given instead of writing it
  local_mocked_bindings(
    ggsave = function(filename, plot, ...) {
      user_data <- getDefaultReactiveDomain()$userData
      user_data$saved <- plot
    },
    .package = "ggplot2"
  )
  local_null_device()
  test_log10_run({
    session$setInputs(violin_color = "ID")
    session$setInputs(report_violin = 1)
    labels <- figure_labels(session$userData$saved)
    expect_true("ID" %in% labels)
    expect_false("diet" %in% labels)
    expect_match(report(), "The Samples were plotted after: ID", fixed = TRUE)
  })
})

test_that("the violin R code draws the colouring the control shows", {
  test_log10_run({
    session$setInputs(violin_color = "ID")
    expect_equal(rcode_parameters(output$rcode_violin)$ViolinPlot$violin_color, "ID")
  })
})

test_that("the downloads are named after the Dataset", {
  test_log10_run({
    expect_match(basename(output$rcode_violin), "^cOmicsArt_Lipidomics_1_Preprocessing_ViolinPlot_RCode_")
  })
})

test_that("the R code carries the Dataset's organism after a gene annotation", {
  test_env <- environment()
  args <- list(origin = test_origin(organism = "Mouse genes (GRCm39)"), downloads = dataset_downloads("Lipidomics_1"))
  testServer(preprocessing_server, args = args, {
    local_session_report(session, test_env)
    session$setInputs(
      processing_type = "Log-Based", preprocessing_procedure = "log10",
      preprocessing_filtering = "filterOnly", filter_threshold = 0,
      batch_column = "NULL", violin_color = "diet"
    )
    session$setInputs(get_preprocessing = 1)
    expect_equal(rcode_parameters(output$rcode_mean_sd)$organism, "Mouse genes (GRCm39)")
  })
})

test_that("the R code of a run without a batch column keeps the batch_column entry and runs", {
  test_log10_run({
    zip <- output$rcode_mean_sd
    preprocessing <- rcode_parameters(zip)$preprocessing
    expect_true("batch_column" %in% names(preprocessing))
    expect_null(preprocessing$batch_column)
    expect_rcode_figure(zip, "mean and SD plot")
  })
})

test_that("the controls start from inherited settings without a run; settings() are the controls", {
  inherited <- list(
    processing_type = "Log-Based", preprocessing_procedure = "log2",
    preprocessing_filtering = "filterPerSample", filter_threshold_samplewise = 7,
    filter_samplesize = 3, batch_column = "diet", violin_color = "ID"
  )
  origin <- modifyList(module_args(lipids, "Lipidomics")$origin, list(preprocessing = inherited))
  testServer(preprocessing_server, args = list(origin = origin, downloads = dataset_downloads("Lipidomics_1")), {
    expect_match(output$processing_type_ui$html, '<option value="Log-Based" selected>', fixed = TRUE)
    session$setInputs(processing_type = "Log-Based")
    expect_match(output$dynamic_options_ui$html, '<option value="log2" selected>', fixed = TRUE)
    expect_match(output$dynamic_options_ui$html, '<option value="filterPerSample" selected>', fixed = TRUE)
    session$setInputs(preprocessing_procedure = "log2", preprocessing_filtering = "filterPerSample")
    expect_match(output$additional_inputs_filter_ui$html, 'value="7"', fixed = TRUE)
    expect_match(output$additional_inputs_filter_ui$html, 'value="3"', fixed = TRUE)
    expect_match(output$batch_effect_ui$html, '<option value="diet" selected>', fixed = TRUE)
    expect_match(output$violin_color_ui$html, '<option value="ID" selected>', fixed = TRUE)
    # nothing is run
    expect_null(session$returned$result())

    session$setInputs(batch_column = "NULL")
    settings <- session$returned$settings()
    expect_named(settings, PREPROCESSING_SETTINGS)
    expect_equal(settings$preprocessing_procedure, "log2")
    expect_equal(settings$batch_column, "NULL")
  })
})

test_that("without inherited settings the controls keep their defaults", {
  testServer(preprocessing_server, args = module_args(lipids, "Lipidomics"), {
    expect_match(output$processing_type_ui$html, '<option value="No pre-processing" selected>', fixed = TRUE)
    session$setInputs(processing_type = "Log-Based")
    expect_match(output$dynamic_options_ui$html, '<option value="log10" selected>', fixed = TRUE)
    expect_match(output$batch_effect_ui$html, '<option value="NULL" selected>', fixed = TRUE)
  })
})

test_that("PREPROCESSING_SETTINGS are exactly the module's controls", {
  # the input ids in `html` (selects, number inputs, radio buttons) without
  # the namespace `prefix`
  control_ids <- function(html, prefix){
    ids <- c(
      regmatches(html, gregexpr('<(select|input)[^>]* id="[^"]+"', html))[[1]],
      regmatches(html, gregexpr('id="[^"]+" class="form-group shiny-input-radiogroup', html))[[1]]
    )
    sub(prefix, "", sub('.*id="([^"]+)".*', "\\1", ids), fixed = TRUE)
  }
  ids <- control_ids(as.character(preprocessing_sidebar_ui("p")), "p-")
  testServer(preprocessing_server, args = module_args(lipids, "Lipidomics"), {
    prefix <- session$ns("")
    rendered <- function() unlist(lapply(
      c("processing_type_ui", "dynamic_options_ui", "additional_inputs_filter_ui",
        "formula_sub_ui", "batch_effect_ui", "violin_color_ui"),
      function(output_id) control_ids(as.character(output[[output_id]]$html %||% ""), prefix)
    ))
    # every control shows in one of these
    configs <- list(
      list(processing_type = "Log-Based", preprocessing_procedure = "log10", preprocessing_filtering = "filterOnly"),
      list(preprocessing_filtering = "filterPerSample"),
      list(processing_type = "Omic-Specific", preprocessing_procedure = "vst_DESeq"),
      list(preprocessing_procedure = "limma_voom")
    )
    for (config in configs) {
      do.call(session$setInputs, config)
      ids <<- c(ids, tryCatch(rendered(), error = function(e) character()))
    }
  })
  expect_setequal(unique(ids), PREPROCESSING_SETTINGS)
})
