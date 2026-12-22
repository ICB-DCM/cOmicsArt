# Dataset 1 in the whole app server: the Upload and Selection modules feed it,
# its own Pre-processing runs it (issues 37, 64)

test_that("Upload, Selection and the Dataset's Pre-processing fill Dataset 1", {
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE)
  testServer(shinyAppDir("."), {
    on.exit(unlink(file.path("www", session$token), recursive = TRUE), add = TRUE)
    dataset <- datasets[["1"]]
    session$setInputs(`upload-omic_type_testdata` = "Lipidomics", first_visit = FALSE)
    session$setInputs(`upload-EasyTestForUser` = 1)
    session$setInputs(`selection-use_full_data` = 1)
    # a Dataset is its run
    expect_null(dataset$data("raw"))
    session$setInputs(
      `dataset_1-preprocessing-processing_type` = "Log-Based",
      `dataset_1-preprocessing-preprocessing_procedure` = "log10",
      `dataset_1-preprocessing-preprocessing_filtering` = "filterOnly",
      `dataset_1-preprocessing-batch_column` = "NULL"
    )
    session$setInputs(`dataset_1-preprocessing-get_preprocessing` = 1)
    expect_equal(dim(dataset$data("raw")), dim(test_data("Lipidomics")))
    expect_equal(dataset$omic_type(), "Lipidomics")
    expect_equal(dataset$preprocessing()$preprocessing_procedure, "log10")
    expect_lt(max(SummarizedExperiment::assay(dataset$processed())), 10)  # log10

    # the Dataset's report: the Upload and Selection lines, then its own
    dataset_report <- readLines(file.path("www", session$token, "dataset_1", "Report.md"))
    line_of <- function(report, pattern) grep(pattern, report, fixed = TRUE)[1]
    upload <- line_of(dataset_report, "**Upload**")
    selection <- line_of(dataset_report, "**Selection**")
    preprocessing <- line_of(dataset_report, "**Pre-processing** - Procedure: log10")
    expect_true(upload < selection && selection < preprocessing)
    # the session's report has no lines of the Dataset
    session_report <- readLines(file.path("www", session$token, "Report.md"))
    expect_false(is.na(line_of(session_report, "**Selection**")))
    expect_true(is.na(line_of(session_report, "**Pre-processing**")))
  })
})
