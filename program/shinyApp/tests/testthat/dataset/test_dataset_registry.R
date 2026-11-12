# The session's Datasets: "Add as Dataset" adds a Dataset
# dataset_<k> (dataset_registry()); removing one destroys its module scope;
# beyond the soft cap (max_datasets()) "Add as Dataset" warns first

# The Lipidomics test data uploaded, `max` Datasets before the warning; `expr`
# runs in the app's testServer() with `add()` ("Add as Dataset"), `remove(id)`,
# `live()` (the ids of the live Datasets), `handle(id)`, `modals()` (the
# texts of the dialogs shown so far) and `cookies()` (the JavaScript run so far
# that sets the soft cap's cookie)
with_registry <- function(expr, max = 5){
  expr <- substitute(expr)
  local_mocked_bindings(
    showModal = function(ui, ...) {
      user_data <- getDefaultReactiveDomain()$userData
      user_data$modals <- c(user_data$modals, as.character(ui))
    },
    removeModal = function(...) invisible(),
    .package = "shiny"
  )
  local_mocked_bindings(
    runjs = function(code) {
      user_data <- getDefaultReactiveDomain()$userData
      user_data$js <- c(user_data$js, code)
    },
    .package = "shinyjs"
  )
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE, cOmicsArt.max_datasets = max)
  eval(bquote(testServer(shinyAppDir("."), {
    on.exit(unlink(file.path("www", session$token), recursive = TRUE), add = TRUE)
    clicks <- 0
    add <- function() {
      clicks <<- clicks + 1
      session$setInputs(`selection-add_dataset` = clicks)
    }
    remove <- function(id) session$setInputs(remove_dataset = id)
    live <- function() names(datasets$live())
    handle <- function(id) datasets$live()[[id]]$handle
    modals <- function() session$userData$modals
    cookies <- function() grep("skipDatasetCapWarning", session$userData$js, value = TRUE)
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
    expect_length(live(), 0)
    add()
    add()
    expect_equal(live(), c("dataset_1", "dataset_2"))
    expect_equal(datasets$live()$dataset_2$name, "Lipidomics_2")
    expect_true(file.exists(file.path(folder("dataset_1"), "Report.md")))
    expect_true(file.exists(file.path(folder("dataset_2"), "Report.md")))
    # each its own Pre-processing
    preprocess_inputs(session, "dataset_2", 1)
    expect_null(handle("dataset_1")$processed())
    expect_equal(ncol(handle("dataset_2")$processed()), 28)
    expect_length(modals(), 0)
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
    expect_equal(live(), "dataset_2")
    # every module in it is torn down, its reactives can't be read
    expect_true(pca_destroyed)
    expect_error(removed$processed(), class = "shiny.destroyed.error")
    expect_false(any(startsWith(names(reactiveValuesToList(input)), "dataset_1-")))
    expect_false(dir.exists(folder("dataset_1")))
    # the registry keeps what it knew of it
    expect_true(datasets$all()$dataset_1$removed)
    expect_equal(datasets$all()$dataset_1$name, "Lipidomics_1")

    preprocess_inputs(session, "dataset_2", 1)
    expect_equal(ncol(handle("dataset_2")$processed()), 28)
  })
})

test_that("ids are never reused; a removed Dataset's name may be", {
  with_registry({
    add()
    add()
    remove("dataset_2")
    add()
    expect_equal(live(), c("dataset_1", "dataset_3"))
    expect_equal(datasets$live()$dataset_3$name, "Lipidomics_3")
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
    expect_equal(datasets$live()$dataset_2$name, "Metabolomics_2")
    expect_true(dir.exists(folder("dataset_1")))
  })
})

test_that("beyond the soft cap 'Add as Dataset' warns; Cancel adds nothing, 'Add anyway' adds", {
  with_registry(max = 1, {
    add()
    expect_length(modals(), 0)
    add()
    expect_length(modals(), 1)
    expect_match(modals(), "Add anyway", fixed = TRUE)
    expect_equal(live(), "dataset_1")
    # Cancel only closes the dialog; the next "Add" asks again
    add()
    expect_length(modals(), 2)
    session$setInputs(add_anyway = 1)
    expect_equal(live(), c("dataset_1", "dataset_2"))
    # shown again: the default choice
    add()
    expect_length(modals(), 3)
  })
})

test_that("'Don't show again' skips the warning for this session or, by a cookie, for good", {
  with_registry(max = 1, {
    add()
    add()
    session$setInputs(dataset_cap_dont_show = "session", add_anyway = 1)
    add()
    expect_length(modals(), 1)
    expect_length(live(), 3)
    expect_length(cookies(), 0)
  })
  with_registry(max = 1, {
    add()
    add()
    session$setInputs(dataset_cap_dont_show = "always", add_anyway = 1)
    expect_match(cookies(), "setCookie('skipDatasetCapWarning'", fixed = TRUE)
  })
  # the cookie, read when the page loads
  with_registry(max = 1, {
    session$setInputs(skip_dataset_cap = TRUE)
    add()
    add()
    expect_length(modals(), 0)
    expect_length(live(), 2)
  })
})
