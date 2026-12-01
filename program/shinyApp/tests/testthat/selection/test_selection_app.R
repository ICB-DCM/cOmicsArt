# The Selection in the whole app server: what Dataset 1 gets

# Lipidomics test data, "Add as Dataset", log10 pre-processing
run_app_preprocessed <- function(expr){
  expr <- substitute(expr)
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE)
  eval(bquote(testServer(shinyAppDir("."), {
    session$setInputs(`upload-omic_type_testdata` = "Lipidomics", first_visit = FALSE)
    session$setInputs(`upload-EasyTestForUser` = 1)
    session$setInputs(`selection-add_dataset` = 1)
    session$setInputs(
      `dataset_1-preprocessing-processing_type` = "Log-Based", `dataset_1-preprocessing-preprocessing_procedure` = "log10",
      `dataset_1-preprocessing-preprocessing_filtering` = "filterOnly", `dataset_1-preprocessing-batch_column` = "NULL"
    )
    session$setInputs(`dataset_1-preprocessing-get_preprocessing` = 1)
    .(expr)
  })))
}

test_that("changing the Selection after pre-processing keeps the processed data", {
  run_app_preprocessed({
    processed <- registry$datasets()$dataset_1$handle$processed()
    expect_lt(max(SummarizedExperiment::assay(processed)), 10)  # log10
    invisible(output$`dataset_1-preprocessing-violin_color_ui`)
    session$setInputs(
      `selection-providedSampleAnnotationTypes` = "diet",
      `selection-sample_selection` = c("CD_CD_HFD", "HFD_HFD_CD")
    )
    invisible(output$`dataset_1-preprocessing-violin_color_ui`)
    expect_identical(registry$datasets()$dataset_1$handle$processed(), processed)
  })
})

# The publication snippet the report holds after "Add as Dataset" with the
# Lipidomics test data and the Selection `choices`
report_after_adding <- function(choices){
  report <- NULL
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE)
  testServer(shinyAppDir("."), {
    on.exit(unlink(file.path("www", session$token), recursive = TRUE), add = TRUE)
    # the Selection's lines are in the Dataset's report
    report_file <- file.path("www", session$token, "dataset_1", "Report.md")
    session$setInputs(`upload-omic_type_testdata` = "Lipidomics", first_visit = FALSE)
    session$setInputs(`upload-EasyTestForUser` = 1)
    do.call(session$setInputs, choices)
    session$setInputs(`selection-add_dataset` = 1)
    report <<- paste(readLines(report_file), collapse = "\n")
  })
  report
}

test_that("the report's snippet says no selection was made for the whole Upload", {
  report <- report_after_adding(list())
  expect_match(report, "No sample selection was performed.", fixed = TRUE)
  expect_match(report, "No entity selection was performed.", fixed = TRUE)
})

test_that("the report's snippet names the Selection", {
  report <- report_after_adding(list(
    `selection-providedSampleAnnotationTypes` = "diet",
    `selection-sample_selection` = c("CD_CD_HFD", "HFD_HFD_CD"),
    `selection-providedRowAnnotationTypes` = "CLASS",
    `selection-row_selection` = c("TACG_sat", "PETA")
  ))
  expect_match(
    report, "All samples with diet being CD_CD_HFD, HFD_HFD_CD were selected.",
    fixed = TRUE
  )
  expect_match(
    report, "All entities with CLASS being TACG_sat, PETA were selected.",
    fixed = TRUE
  )
})
