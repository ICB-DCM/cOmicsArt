# Dataset 1 in the whole app server: the Upload and Selection modules feed it,
# its own Pre-processing runs it (issues 37, 64)

test_that("Upload, Selection and the Dataset's Pre-processing fill Dataset 1", {
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE)
  testServer(shinyAppDir("."), {
    on.exit(unlink(file.path("www", session$token), recursive = TRUE), add = TRUE)
    session$setInputs(`upload-omic_type_testdata` = "Lipidomics", first_visit = FALSE)
    session$setInputs(`upload-EasyTestForUser` = 1)
    session$setInputs(`selection-add_dataset` = 1)
    dataset <- registry$datasets()$dataset_1$handle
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
    # the session's report has the Upload's lines only
    session_report <- readLines(file.path("www", session$token, "Report.md"))
    expect_false(is.na(line_of(session_report, "**Upload**")))
    expect_true(is.na(line_of(session_report, "**Selection**")))
    expect_true(is.na(line_of(session_report, "**Pre-processing**")))
  })
})

# "Add as Dataset" (issue 66, ADR 0003): Dataset 1 gets the Upload's Selection
# as it is on the click, fixed for the Dataset; adding and removing more
# Datasets: test_dataset_registry.R

test_that("'Add as Dataset' gives Dataset 1 the Selection; changing the Upload's Selection afterwards doesn't", {
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE)
  testServer(shinyAppDir("."), {
    on.exit(unlink(file.path("www", session$token), recursive = TRUE), add = TRUE)
    select <- function(diets) session$setInputs(
      `selection-providedSampleAnnotationTypes` = "diet", `selection-sample_selection` = diets
    )
    preprocess <- function(n) {
      session$setInputs(
        `dataset_1-preprocessing-processing_type` = "Log-Based",
        `dataset_1-preprocessing-preprocessing_procedure` = "log10",
        `dataset_1-preprocessing-preprocessing_filtering` = "filterOnly",
        `dataset_1-preprocessing-batch_column` = "NULL"
      )
      session$setInputs(`dataset_1-preprocessing-get_preprocessing` = n)
    }
    session$setInputs(`upload-omic_type_testdata` = "Lipidomics", first_visit = FALSE)
    session$setInputs(`upload-EasyTestForUser` = 1)
    select(c("CD_CD_HFD", "HFD_HFD_CD"))  # 6 + 6 samples
    session$setInputs(`selection-add_dataset` = 1)
    dataset <- registry$datasets()$dataset_1$handle
    # the Upload's Selection keeps its state and stays editable
    select("CD_CD_HFD")
    expect_equal(input$`selection-sample_selection`, "CD_CD_HFD")
    preprocess(1)
    expect_equal(ncol(dataset$processed()), 12)
    expect_length(dataset$selection()$sample_ids, 12)
    # a run again: still the Dataset's own Selection
    preprocess(2)
    expect_equal(ncol(dataset$processed()), 12)
    expect_match(
      paste(readLines(file.path("www", session$token, "dataset_1", "Report.md")), collapse = "\n"),
      "All samples with diet being CD_CD_HFD, HFD_HFD_CD were selected.", fixed = TRUE
    )
  })
})
