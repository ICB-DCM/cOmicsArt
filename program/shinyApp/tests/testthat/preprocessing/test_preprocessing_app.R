# Pre-processing in the whole app server: report and analysis tabs

# Lipidomics test data, "Go to Preprocessing", pre-processing with `options`
# (inputs), then `expr`; `report` holds the report text after the run
run_app_preprocessed <- function(options, expr){
  expr <- substitute(expr)
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE)
  eval(bquote(testServer(shinyAppDir("."), {
    on.exit(unlink(file.path("www", session$token), recursive = TRUE), add = TRUE)
    # the report of Dataset 1, whose Pre-processing it is
    report_file <- file.path("www", session$token, "dataset_1", "Report.md")
    session$setInputs(`upload-omic_type_testdata` = "Lipidomics", first_visit = FALSE)
    session$setInputs(`upload-EasyTestForUser` = 1)
    session$setInputs(`selection-use_full_data` = 1)
    do.call(session$setInputs, .(options))
    session$setInputs(`dataset_1-preprocessing-get_preprocessing` = 1)
    report <- paste(readLines(report_file), collapse = "\n")
    .(expr)
  })))
}

LOG2_FILTERED_BATCH <- list(
  `dataset_1-preprocessing-processing_type` = "Log-Based", `dataset_1-preprocessing-preprocessing_procedure` = "log2",
  `dataset_1-preprocessing-preprocessing_filtering` = "filterOnly", `dataset_1-preprocessing-filter_threshold` = 100,
  `dataset_1-preprocessing-batch_column` = "diet"
)

test_that("the report describes a filtered log2 run with a batch column", {
  run_app_preprocessed(LOG2_FILTERED_BATCH, {
    expect_match(report, "Filtering: global, sum across all samples > 100", fixed = TRUE)
    expect_match(report, "Procedure: log2", fixed = TRUE)
    expect_match(report, "Batch Effect Correction: diet", fixed = TRUE)
    expect_match(report, "The resulting dimensions are: 231, 28", fixed = TRUE)
    expect_match(report, "less than or equal to 100 were removed", fixed = TRUE)
    expect_match(report, "after 1 was added to all values", fixed = TRUE)
    expect_match(report, "using the information about: diet.", fixed = TRUE)
  })
})

test_that("changing the processing type after a run keeps the summary and the analysis tabs", {
  # shinyjs::click() messages the browser; record the clicked IDs instead
  local_mocked_bindings(
    click = function(id, ...) {
      user_data <- getDefaultReactiveDomain()$userData
      user_data$clicks <- c(user_data$clicks, id)
    },
    .package = "shinyjs"
  )
  run_app_preprocessed(LOG2_FILTERED_BATCH, {
    clicks <- function() session$userData$clicks
    summary <- output$`dataset_1-preprocessing-summary`
    expect_match(summary, "logX(data+1) is done", fixed = TRUE)
    # every analysis tab follows the Dataset handle: no refresh clicks (issue 36)
    expect_length(clicks(), 0)
    session$setInputs(`dataset_1-preprocessing-processing_type` = "Filtering")
    expect_equal(output$`dataset_1-preprocessing-summary`, summary)
    expect_length(clicks(), 0)
  })
})
