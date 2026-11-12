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
    session$setInputs(`selection-add_dataset` = 1)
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
# as it is on the click, fixed for the Dataset

# the Lipidomics test data uploaded; `expr` runs in the app's testServer()
# with `dataset` (Dataset 1), `select(...)` (sets the Upload's sample
# Selection by diet), `preprocess(n)` (log10, the n-th click) and `modals()`
# (the texts of the dialogs shown so far)
with_uploaded_app <- function(expr){
  expr <- substitute(expr)
  local_mocked_bindings(
    showModal = function(ui, ...) {
      user_data <- getDefaultReactiveDomain()$userData
      user_data$modals <- c(user_data$modals, as.character(ui))
    },
    removeModal = function(...) invisible(),
    .package = "shiny"
  )
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE)
  eval(bquote(testServer(shinyAppDir("."), {
    on.exit(unlink(file.path("www", session$token), recursive = TRUE), add = TRUE)
    dataset <- datasets[["1"]]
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
    modals <- function() session$userData$modals
    session$setInputs(`upload-omic_type_testdata` = "Lipidomics", first_visit = FALSE)
    session$setInputs(`upload-EasyTestForUser` = 1)
    .(expr)
  })))
}
TWO_DIETS <- c("CD_CD_HFD", "HFD_HFD_CD")  # 6 + 6 samples

test_that("'Add as Dataset' gives Dataset 1 the Selection; changing the Upload's Selection afterwards doesn't", {
  with_uploaded_app({
    select(TWO_DIETS)
    session$setInputs(`selection-add_dataset` = 1)
    # the Upload's Selection keeps its state and stays editable
    select("CD_CD_HFD")
    expect_equal(input$`selection-sample_selection`, "CD_CD_HFD")
    preprocess(1)
    expect_equal(ncol(dataset$processed()), 12)
    expect_length(dataset$selection()$sample_ids, 12)
    # a run again: still the Dataset's own Selection
    preprocess(2)
    expect_equal(ncol(dataset$processed()), 12)
    expect_length(modals(), 0)
  })
})

test_that("'Add as Dataset' without a run replaces Dataset 1 without asking", {
  with_uploaded_app({
    session$setInputs(`selection-add_dataset` = 1)
    select(TWO_DIETS)
    session$setInputs(`selection-add_dataset` = 2)
    expect_length(modals(), 0)
    preprocess(1)
    expect_equal(ncol(dataset$processed()), 12)
  })
})

test_that("a second 'Add as Dataset' with a run asks first: Cancel keeps Dataset 1, Replace resets it", {
  with_uploaded_app({
    session$setInputs(`selection-add_dataset` = 1)
    preprocess(1)
    processed <- dataset$processed()
    expect_equal(ncol(processed), 28)
    select(TWO_DIETS)
    session$setInputs(`selection-add_dataset` = 2)
    expect_length(modals(), 1)
    expect_match(
      modals(), "This replaces Dataset 1 and discards its Pre-processing and analyses.",
      fixed = TRUE
    )
    # Cancel only closes the dialog: Dataset 1 as it was
    expect_identical(dataset$processed(), processed)
    preprocess(2)
    expect_equal(ncol(dataset$processed()), 28)

    session$setInputs(`selection-add_dataset` = 3)
    expect_length(modals(), 2)
    session$setInputs(replace_dataset = 1)
    expect_null(dataset$processed())
    preprocess(3)
    expect_equal(ncol(dataset$processed()), 12)
    # the new Dataset's report: the Upload's lines, its own Selection only and
    # none of the replaced Dataset's Pre-processing
    report <- readLines(file.path("www", session$token, "dataset_1", "Report.md"))
    expect_length(grep("**Pre-processing** - Procedure: log10", report, fixed = TRUE), 1)
    expect_length(grep("The following selection was conducted", report, fixed = TRUE), 1)
    expect_length(grep("**Upload**", report, fixed = TRUE), 1)
    expect_match(paste(report, collapse = "\n"), "All samples with diet being CD_CD_HFD, HFD_HFD_CD were selected.", fixed = TRUE)
  })
})

test_that("a new Upload drops Dataset 1 until the next 'Add as Dataset'", {
  with_uploaded_app({
    select(TWO_DIETS)
    session$setInputs(`selection-add_dataset` = 1)
    preprocess(1)
    session$setInputs(`upload-EasyTestForUser` = 2)
    expect_null(dataset$processed())
    # its report goes with it
    expect_false(dir.exists(file.path("www", session$token, "dataset_1")))
    # Add again, without asking: the new Upload's Selection
    select("all")
    session$setInputs(`selection-add_dataset` = 2)
    expect_length(modals(), 0)
    preprocess(2)
    expect_equal(ncol(dataset$processed()), 28)
    # the report: the new Upload's lines and Selection only
    report <- readLines(file.path("www", session$token, "dataset_1", "Report.md"))
    expect_length(grep("**Upload**", report, fixed = TRUE), 1)
    expect_length(grep("The following selection was conducted", report, fixed = TRUE), 1)
  })
})
