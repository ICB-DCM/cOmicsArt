# The session's Datasets: "Add as Dataset" adds a Dataset dataset_<k>
# (dataset_registry()); removing one destroys its module scope. The soft cap
# before the registry: test_dataset_cap.R

# The Lipidomics test data uploaded, no warning before 5 Datasets; `expr`
# runs in the app's testServer() with `add()` ("Add as Dataset"),
# `remove(id)`, `ids()` (the ids of the Datasets), `handle(id)` and
# `folder(id)`
with_registry <- function(expr){
  expr <- substitute(expr)
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE, cOmicsArt.max_datasets = 5)
  eval(bquote(testServer(shinyAppDir("."), {
    on.exit(unlink(file.path("www", session$token), recursive = TRUE), add = TRUE)
    clicks <- 0
    add <- function() {
      clicks <<- clicks + 1
      session$setInputs(`selection-add_dataset` = clicks)
    }
    remove <- function(id) session$setInputs(remove_dataset = id)
    ids <- function() names(registry$datasets())
    handle <- function(id) registry$datasets()[[id]]$handle
    folder <- function(id) file.path("www", session$token, id)
    session$setInputs(`upload-omic_type_testdata` = "Lipidomics", first_visit = FALSE)
    session$setInputs(`upload-EasyTestForUser` = 1)
    .(expr)
  })))
}

# log10 Pre-processing of the Dataset `id`, the n-th click
preprocess_inputs <- function(session, id, n){
  inputs <- list("Log-Based", "log10", "filterOnly", "NULL", n)
  names(inputs) <- paste0(id, "-preprocessing-", c(
    "processing_type", "preprocessing_procedure", "preprocessing_filtering",
    "batch_column", "get_preprocessing"
  ))
  do.call(session$setInputs, inputs[-5])
  do.call(session$setInputs, inputs[5])
}

test_that("'Add as Dataset' adds a Dataset each time, with its folder and a default name", {
  with_registry({
    expect_length(ids(), 0)
    expect_null(registry$current())
    add()
    add()
    expect_equal(ids(), c("dataset_1", "dataset_2"))
    expect_equal(registry$datasets()$dataset_2$name, "Lipidomics_2")
    expect_equal(handle("dataset_2")$name(), "Lipidomics_2")
    expect_equal(registry$datasets()$dataset_2$origin$omic_type, "Lipidomics")
    expect_true(file.exists(file.path(folder("dataset_1"), "Report.md")))
    expect_true(file.exists(file.path(folder("dataset_2"), "Report.md")))
    # each its own Pre-processing
    preprocess_inputs(session, "dataset_2", 1)
    expect_null(handle("dataset_1")$processed())
    expect_equal(ncol(handle("dataset_2")$processed()), 28)
  })
})

test_that("current() is the open Dataset, else the last one added", {
  with_registry({
    add()
    add()
    session$setInputs(tabsetPanel1 = "dataset_1")
    expect_equal(registry$current(), "dataset_1")
    session$setInputs(tabsetPanel1 = "upload")
    expect_equal(registry$current(), "dataset_2")
  })
})

test_that("removing a Dataset destroys its scope, inputs and folder; the others go on", {
  with_registry({
    add()
    add()
    removed <- handle("dataset_1")
    pca_destroyed <- FALSE
    session$makeScope("dataset_1-pca")$onDestroy(function() pca_destroyed <<- TRUE)
    preprocess_inputs(session, "dataset_1", 1)
    expect_true(any(startsWith(names(reactiveValuesToList(input)), "dataset_1-")))

    remove("dataset_1")
    expect_equal(ids(), "dataset_2")
    # every module in it is torn down, its reactives can't be read
    expect_true(pca_destroyed)
    expect_error(removed$processed(), class = "shiny.destroyed.error")
    expect_false(any(startsWith(names(reactiveValuesToList(input)), "dataset_1-")))
    expect_false(dir.exists(folder("dataset_1")))

    preprocess_inputs(session, "dataset_2", 1)
    expect_equal(ncol(handle("dataset_2")$processed()), 28)
    remove("dataset_2")
    expect_null(registry$current())
  })
})

test_that("ids are never reused; a removed Dataset's name may be", {
  with_registry({
    add()
    add()
    remove("dataset_2")
    add()
    expect_equal(ids(), c("dataset_1", "dataset_3"))
    expect_equal(registry$datasets()$dataset_3$name, "Lipidomics_3")
  })
})

test_that("a new Upload keeps the Datasets", {
  with_registry({
    add()
    preprocess_inputs(session, "dataset_1", 1)
    session$setInputs(`upload-omic_type_testdata` = "Metabolomics")
    session$setInputs(`upload-EasyTestForUser` = 2)
    add()
    expect_equal(ncol(handle("dataset_1")$processed()), 28)
    expect_equal(handle("dataset_1")$omic_type(), "Lipidomics")
    expect_equal(registry$datasets()$dataset_2$name, "Metabolomics_2")
    expect_true(dir.exists(folder("dataset_1")))
  })
})

test_that("the app warns before a Dataset beyond the cap", {
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE, cOmicsArt.max_datasets = 1)
  seen <- local_cap_ui()
  testServer(shinyAppDir("."), {
    on.exit(unlink(file.path("www", session$token), recursive = TRUE), add = TRUE)
    session$setInputs(`upload-omic_type_testdata` = "Lipidomics", first_visit = FALSE)
    session$setInputs(`upload-EasyTestForUser` = 1)
    session$setInputs(`selection-add_dataset` = 1)
    session$setInputs(`selection-add_dataset` = 2)
    expect_equal(seen$warnings, 1)
    expect_equal(names(registry$datasets()), "dataset_1")
    session$setInputs(`dataset_cap-add_anyway` = 1)
    expect_equal(names(registry$datasets()), c("dataset_1", "dataset_2"))
  })
})
